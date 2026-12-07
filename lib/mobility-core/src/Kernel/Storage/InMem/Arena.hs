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
--   miss pays), preserving sharing inside the value, and returns the copy,
--   the arena id and its exact size.
-- * When the current arena passes 'arenaLimitBytes' it is sealed and a new
--   one is started. Sealing copies nothing.
-- * Replaced, expired and evicted values become dead bytes in their arena.
--   The cleanup cycle forgets arenas with no live entries (no copying) and
--   moves the live entries out of sealed arenas that are under half live,
--   copying only those entries. A forgotten arena is freed at the next major
--   GC, once nothing points into it.
-- * A type whose value fails to compact is remembered and kept on the heap
--   from then on, so it does not leave a partial copy in an arena on every
--   miss.
--
-- Worst-case footprint: live bytes / 'defragBelowLiveFraction' plus one
-- arena. The cache's size cap is applied to 'arenaFootprint' (dead bytes
-- included), not to live bytes alone.
module Kernel.Storage.InMem.Arena
  ( Arenas,
    newArenas,
    placeValue,
    planReclaim,
    forgetArenas,
    arenaFootprint,
    ArenaStats (..),
    arenaStats,
  )
where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar, readMVar)
import Control.Exception (CompactionFailed, SomeException, fromException, throwIO, try)
import Control.Monad (unless)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Typeable (TypeRep, Typeable, typeOf)
import GHC.Compact (Compact, compactAdd, compactAddWithSharing, compactSized, getCompact, inCompact)
import GHC.Exts (Ptr (..), anyToAddr#)
import GHC.IO (IO (..))
import Prelude

foreign import ccall unsafe "hs_inmem_arena_used_bytes" c_usedBytes :: Ptr () -> IO Word

foreign import ccall unsafe "hs_inmem_rts_uses_nonmoving" c_usesNonmoving :: IO Word

-- | Seal the current arena once it holds this many bytes. Small arenas empty
-- (and are freed without copying) sooner, and one stray reference pins less.
arenaLimitBytes :: Int
arenaLimitBytes = 8 * 1024 * 1024

-- | Size of each block an arena grows by (must stay under a 1 MB megablock).
arenaBlockBytes :: Int
arenaBlockBytes = 512 * 1024

-- | Defragment a sealed arena when less than this fraction of it is live.
-- At 0.5 up to half of all arena bytes could be dead and uncounted.
defragBelowLiveFraction :: Double
defragBelowLiveFraction = 0.75

data Cur = Cur
  { curId :: !Int,
    curCompact :: !(Compact ()),
    -- | address of a value inside this arena (compact regions never move).
    -- Sizes are always measured through it, never through a value: compactAdd
    -- may return one that lives outside the arena (see 'place'), and the
    -- optimiser may re-box a value held in a strict field.
    curProbe :: !(Ptr ()),
    curUsed :: !Int
  }

data Arenas = Arenas
  { -- | False under +RTS --nonmoving-gc: every value then stays on the heap.
    -- GHC 9.8.4 and 9.10.3 crash when the nonmoving collector meets compact
    -- regions that become unreachable while other threads still read them.
    enabled :: !Bool,
    current :: !(MVar Cur),
    -- | sealed arena id -> its total bytes
    sealed :: !(IORef (IM.IntMap Int)),
    -- | types whose values failed to compact; kept on the heap from then on
    uncompactable :: !(IORef (Set.Set TypeRep)),
    -- | compaction failures so far (each may have left a partial copy behind)
    failedCompactions :: !(IORef Int)
  }

data ArenaStats = ArenaStats
  { -- | bytes reserved in arenas (sealed plus current), live or dead
    footprintBytes :: !Int,
    sealedArenaCount :: !Int,
    compactionFailures :: !Int,
    uncompactableTypeCount :: !Int
  }

-- | Exact bytes used so far by an arena, through the address of a value
-- inside it. The address MUST be inside a compact region: the C side reads
-- its block descriptor.
usedBytesAt :: Ptr () -> IO Int
usedBytesAt p = fromIntegral <$> c_usedBytes p

addressOf :: a -> IO (Ptr ())
addressOf x = IO (\s -> case anyToAddr# x s of (# s', a #) -> (# s', Ptr a #))

newCur :: Int -> IO Cur
newCur i = do
  cmp <- compactSized arenaBlockBytes False ()
  -- a heap-allocated Text, so the arena holds a value to measure through
  probe <- compactAdd cmp (T.pack ("inmem-arena-" <> show i))
  let !x = getCompact probe
  inside <- inCompact cmp x
  unless inside $ ioError (userError "Kernel.Storage.InMem.Arena: probe is not inside its arena")
  p <- addressOf x
  Cur i cmp p <$> usedBytesAt p

newArenas :: IO Arenas
newArenas = do
  nonmoving <- (/= 0) <$> c_usesNonmoving
  Arenas (not nonmoving) <$> (newMVar =<< newCur 0) <*> newIORef IM.empty <*> newIORef Set.empty <*> newIORef 0

-- | Deep-copy a value into the current arena, sealing it first if it is full.
-- Returns the value as it lives in the arena, the arena id and the exact
-- bytes it took. 'Nothing' means the caller keeps the value on the ordinary
-- heap: arenas are off (nonmoving GC), the value cannot be compacted (it
-- contains functions, mutable references or pinned byte arrays such as a
-- strict ByteString), or the value is a static constructor (Nothing, [],
-- (), True, ...) that costs the GC nothing anyway.
-- After one failure the value's type is not tried again: every attempt can
-- leave a partial copy (dead bytes) in the arena.
-- Any other exception from forcing the value propagates, as it would have
-- from the JSON encode this replaces.
placeValue :: Typeable a => Arenas -> a -> IO (Maybe (a, Int, Int))
placeValue arenas v
  | not (enabled arenas) = pure Nothing
  | otherwise = do
    let ty = typeOf v
    skip <- Set.member ty <$> readIORef (uncompactable arenas)
    if skip
      then pure Nothing
      else
        place arenas v >>= \case
          Right placed -> pure placed
          Left e
            | Just (_ :: CompactionFailed) <- fromException e -> do
              atomicModifyIORef' (uncompactable arenas) (\s -> (Set.insert ty s, ()))
              atomicModifyIORef' (failedCompactions arenas) (\n -> (n + 1, ()))
              pure Nothing
            | otherwise -> throwIO e

place :: Arenas -> a -> IO (Either SomeException (Maybe (a, Int, Int)))
place arenas v = modifyMVar (current arenas) $ \c0 -> do
  c <-
    if curUsed c0 >= arenaLimitBytes
      then do
        atomicModifyIORef' (sealed arenas) (\s -> (IM.insert (curId c0) (curUsed c0) s, ()))
        newCur (curId c0 + 1)
      else pure c0
  -- With sharing: a value that references one object many times (records
  -- sharing a Text, an outer cached value built from inner ones) is copied
  -- once, as it is on the heap. Plain compactAdd copies it once per reference.
  r <- try (compactAddWithSharing (curCompact c) v)
  -- Measured through the arena's own probe, never through the result:
  -- compactAdd returns a static constructor (Nothing, [], ...) as-is, outside
  -- any arena. Measured on failure too, because compactAdd may have copied
  -- part of the value before raising, and those bytes must count towards
  -- sealing the arena.
  u <- usedBytesAt (curProbe c)
  let c' = c {curUsed = u}
  case r of
    Left e -> pure (c', Left e)
    Right cv -> do
      let !x = getCompact cv
      inside <- inCompact (curCompact c) x
      pure (c', Right (if inside then Just (x, curId c, u - curUsed c) else Nothing))

-- | Given the live bytes of the entries referencing each arena (summed from
-- the index; an arena with no referencing entry is absent), returns the
-- sealed arenas that no entry references (to forget, no copying) and those
-- under the defrag threshold (whose entries should be re-placed).
-- Emptiness is decided by reference, not by bytes: an entry that reused a
-- value already in the arena (an inner cache hit returned by an outer cache's
-- fn) is recorded with 0 bytes but still keeps the arena alive.
planReclaim :: Arenas -> IM.IntMap Int -> IO ([Int], IS.IntSet)
planReclaim arenas liveBy = do
  s <- readIORef (sealed arenas)
  let empty_ = [a | a <- IM.keys s, not (a `IM.member` liveBy)]
      sparse = IS.fromList [a | (a, total) <- IM.toList s, Just l <- [IM.lookup a liveBy], fromIntegral l < defragBelowLiveFraction * fromIntegral total]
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

arenaStats :: Arenas -> IO ArenaStats
arenaStats arenas = do
  fp <- arenaFootprint arenas
  s <- readIORef (sealed arenas)
  f <- readIORef (failedCompactions arenas)
  u <- readIORef (uncompactable arenas)
  pure ArenaStats {footprintBytes = fp, sealedArenaCount = IM.size s, compactionFailures = f, uncompactableTypeCount = Set.size u}
