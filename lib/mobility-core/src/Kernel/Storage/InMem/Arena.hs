{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE UnboxedTuples #-}

{-
  Copyright 2022-23, Juspay India Pvt Ltd

  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program is

  distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS

  FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of the GNU Affero

  General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Storage for the in-memory cache's values: compact regions ("arenas").
--
-- The GC treats a compact region as ONE object. It never traverses or
-- copies the values inside, however large they are, so cached values add
-- nothing to major-GC pauses. Only the index (keys plus small fixed-size
-- entries) is traced.
--
-- * 'placeValue' deep-copies a value into the current arena (the one copy a
--   miss pays) and returns the copy, the arena id and its exact size.
-- * When the current arena passes 'arenaLimitBytes' it is sealed and a new
--   one is started. Sealing copies nothing.
-- * Replaced, expired and evicted values become dead bytes in their arena.
--   The cleanup cycle forgets arenas with no live entries (no copying) and
--   moves the live entries out of sealed arenas that are under half live,
--   copying only those entries. A forgotten arena is freed at the next major
--   GC, once nothing points into it.
--
-- Worst-case footprint: about 2x live bytes plus one arena.
module Kernel.Storage.InMem.Arena
  ( Arenas,
    newArenas,
    placeValue,
    planReclaim,
    forgetArenas,
    arenaFootprint,
  )
where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar, readMVar)
import Control.Exception (CompactionFailed, try)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.Text as T
import GHC.Compact (Compact, compactAdd, compactSized, getCompact)
import GHC.Exts (Ptr (..), anyToAddr#)
import GHC.IO (IO (..))
import Prelude

foreign import ccall unsafe "hs_inmem_arena_used_bytes" c_usedBytes :: Ptr () -> IO Word

foreign import ccall unsafe "hs_inmem_rts_uses_nonmoving" c_usesNonmoving :: IO Word

-- | Seal the current arena once it holds this many bytes.
arenaLimitBytes :: Int
arenaLimitBytes = 32 * 1024 * 1024

-- | Size of each block an arena grows by (must stay under a 1 MB megablock).
arenaBlockBytes :: Int
arenaBlockBytes = 512 * 1024

-- | Defragment a sealed arena when less than this fraction of it is live.
defragBelowLiveFraction :: Double
defragBelowLiveFraction = 0.5

data Cur = Cur {curId :: !Int, curCompact :: !(Compact ()), curUsed :: !Int}

data Arenas = Arenas
  { -- | False under +RTS --nonmoving-gc: every value then stays on the heap.
    -- GHC 9.8.4 and 9.10.3 crash when the nonmoving collector meets compact
    -- regions that become unreachable while other threads still read them.
    enabled :: !Bool,
    current :: !(MVar Cur),
    -- | sealed arena id -> its total bytes
    sealed :: !(IORef (IM.IntMap Int))
  }

-- | Exact bytes used so far by the arena containing this compacted value.
usedBytesOf :: a -> IO Int
usedBytesOf x = do
  p <- IO (\s -> case anyToAddr# x s of (# s', a #) -> (# s', Ptr a #))
  fromIntegral <$> c_usedBytes p

newCur :: Int -> IO Cur
newCur i = do
  cmp <- compactSized arenaBlockBytes False ()
  -- a heap-allocated probe, so there is a pointer inside the arena to measure from
  probe <- compactAdd cmp (T.pack ("inmem-arena-" <> show i))
  let !x = getCompact probe
  Cur i cmp <$> usedBytesOf x

newArenas :: IO Arenas
newArenas = do
  nonmoving <- (/= 0) <$> c_usesNonmoving
  Arenas (not nonmoving) <$> (newMVar =<< newCur 0) <*> newIORef IM.empty

-- | Deep-copy a value into the current arena, sealing it first if it is full.
-- Returns the value as it lives in the arena, the arena id and the exact
-- bytes it took. 'Nothing' if arenas are off (nonmoving GC) or the value
-- cannot be compacted (it contains functions, mutable references or pinned
-- byte arrays such as a strict ByteString); the caller then keeps it on the
-- ordinary heap.
-- Any other exception from forcing the value propagates, as it would have
-- from the JSON encode this replaces.
placeValue :: Arenas -> a -> IO (Maybe (a, Int, Int))
placeValue arenas v
  | not (enabled arenas) = pure Nothing
  | otherwise = either (\(_ :: CompactionFailed) -> Nothing) Just <$> try (place arenas v)

place :: Arenas -> a -> IO (a, Int, Int)
place arenas v = modifyMVar (current arenas) $ \c0 -> do
  c <-
    if curUsed c0 >= arenaLimitBytes
      then do
        atomicModifyIORef' (sealed arenas) (\s -> (IM.insert (curId c0) (curUsed c0) s, ()))
        newCur (curId c0 + 1)
      else pure c0
  cv <- compactAdd (curCompact c) v
  let !x = getCompact cv
  u <- usedBytesOf x
  pure (c {curUsed = u}, (x, curId c, u - curUsed c))

-- | Given the live bytes per arena (summed from the index), returns the
-- sealed arenas with no live entries (to forget, no copying) and those under
-- the defrag threshold (whose live entries should be re-placed).
planReclaim :: Arenas -> IM.IntMap Int -> IO ([Int], IS.IntSet)
planReclaim arenas liveBy = do
  s <- readIORef (sealed arenas)
  let liveOf a = IM.findWithDefault 0 a liveBy
      empty_ = [a | a <- IM.keys s, liveOf a == 0]
      sparse = IS.fromList [a | (a, total) <- IM.toList s, let l = liveOf a, l > 0, fromIntegral l < defragBelowLiveFraction * fromIntegral total]
  pure (empty_, sparse)

-- | Stop tracking these sealed arenas. Once no entry points into one, the
-- next major GC frees its blocks.
forgetArenas :: Arenas -> IS.IntSet -> IO ()
forgetArenas arenas gone =
  atomicModifyIORef' (sealed arenas) (\s -> (IM.filterWithKey (\a _ -> not (a `IS.member` gone)) s, ()))

-- | Bytes reserved in arenas (sealed plus current), live or dead.
arenaFootprint :: Arenas -> IO Int
arenaFootprint arenas = do
  s <- readIORef (sealed arenas)
  c <- readMVar (current arenas)
  pure (sum (IM.elems s) + curUsed c)
