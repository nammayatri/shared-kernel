{-
  Copyright 2022-23, Juspay India Pvt Ltd

  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program is

  distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS

  FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of the GNU Affero

  General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
module Kernel.Types.InMemEnv where

import qualified Data.HashMap.Strict as HM
import qualified Data.List as DL
import qualified Data.Text as T
import Data.Time.Clock (diffUTCTime)
import EulerHS.Prelude
import Kernel.Prelude
import Kernel.Types.Time (Seconds)
import qualified Network.HTTP.Client as HTTP

type Bytes = Integer

-- | A cached value together with the dictionaries needed to read it back
-- ('Typeable', for a checked 'Data.Typeable.cast') and to render it for the
-- management inspection endpoint ('ToJSON', encoded on demand).
--
-- Do not store an encoded copy (e.g. a 'ByteString' of the JSON) next to the
-- value: once anything forces it, every entry keeps its full JSON alive for
-- the whole TTL, roughly doubling the cache's share of the live heap that
-- every major GC has to copy.
data InMemValue where
  InMemValue :: (Typeable a, ToJSON a) => a -> InMemValue

data InMemKeyInfo = InMemKeyInfo
  { lastUsed :: UTCTime,
    cachedValue :: InMemValue,
    -- | Size of the value's JSON encoding, measured when the value is stored
    -- ('Kernel.Storage.InMem.runRebuild'), up to 'maxInMemSize' + 1.
    cacheDataSize :: Bytes,
    createdAt :: UTCTime,
    ttlInSeconds :: Seconds,
    -- | When a clear marked this key stale instead of dropping it. Only keys listed in
    -- 'backgroundRefreshKeys' are marked; every other key is dropped by a clear.
    staleSince :: Maybe UTCTime
  }

data InMemCacheInfo = InMemCacheInfo
  { cache :: HashMap Text InMemKeyInfo,
    cacheSize :: Bytes,
    createdAt :: UTCTime,
    -- | Number of clears applied so far, local or from other pods. A rebuild records it
    -- when it starts and stores its result only if no matching clear came after.
    clearCount :: Int,
    -- | For each clear infix ('Nothing' = clear all), its latest clear: (clear number, when).
    -- A repeated infix replaces its entry, so a burst of clears of the same keys adds nothing.
    -- The cleanup cycle drops infixes not cleared for 'inFlightPruneAge' ('pruneClearLog').
    latestClears :: HashMap (Maybe Text) (Int, UTCTime),
    -- | Every clear numbered at or below this may have been dropped from 'latestClears'.
    clearsForgottenThrough :: Int
  }

-- | How the cache rebuilds keys. Read from env vars in 'Kernel.Storage.InMem.setupInMemEnv';
-- the defaults ('defaultInMemSettings') keep the behaviour of a cache without them.
data InMemSettings = InMemSettings
  { -- | One rebuild per key per pod: concurrent requests for a missing key wait for it.
    singleFlight :: Bool,
    -- | Keys containing one of these infixes are refreshed in the background: on expiry
    -- or a clear the old value is kept and served while one rebuild runs.
    backgroundRefreshKeys :: [Text],
    -- | How long the read that starts a background rebuild waits for it before returning
    -- the old value. Other reads of the stale key never wait.
    backgroundRefreshWait :: NominalDiffTime,
    -- | A stale value is never served for longer than this; past it the read waits for
    -- the rebuild.
    maxStale :: NominalDiffTime,
    -- | Background rebuilds running at once on a pod, counted from the in-flight records.
    maxBackgroundRebuilds :: Int,
    -- | A rebuild's lease: how long, from its start, other requests join it and wait on it. When
    -- it runs out, one waiter starts a new shared rebuild and the rest wait on that. A request
    -- waits at most twice this in all, then loads the value alone, as without single-flight. Set
    -- it above the slowest normal load: a load slower than it gets a second one next to it.
    rebuildWaitLimit :: NominalDiffTime,
    -- | Each stored entry's TTL is shortened by up to this percentage (whole seconds), so
    -- entries loaded together do not expire together. 0 = off.
    ttlJitterPercent :: Int
  }

-- | How long a background rebuild may run: it is cancelled this long after its claim, so a
-- stuck loader can neither hold a slot nor leak a thread for good.
inFlightMaxAge :: InMemSettings -> NominalDiffTime
inFlightMaxAge settings = 2 * max settings.rebuildWaitLimit settings.maxStale

-- | How long an in-flight record is kept at most. A rebuild drops its own record when it ends
-- (a cancelled one included), and until then the record counts as a running rebuild of its key
-- and against the background cap. The cleanup cycle prunes only records older than this: ones
-- a thread that died unseen left behind, or whose loader swallows even the cancel.
inFlightPruneAge :: InMemSettings -> NominalDiffTime
inFlightPruneAge settings = 2 * inFlightMaxAge settings

defaultInMemSettings :: InMemSettings
defaultInMemSettings =
  InMemSettings
    { singleFlight = False,
      backgroundRefreshKeys = [],
      backgroundRefreshWait = 0.1,
      maxStale = 30,
      maxBackgroundRebuilds = 4,
      rebuildWaitLimit = 5,
      ttlJitterPercent = 0
    }

-- | A rebuild in progress for one key on this pod. Requests that need the key wait on
-- 'inFlightResult' instead of rebuilding it themselves; it is filled with 'Nothing' when
-- the rebuild fails.
data InMemInFlight = InMemInFlight
  { inFlightStartedAt :: UTCTime,
    inFlightClearCount :: Int,
    inFlightResult :: MVar (Maybe InMemValue),
    -- | Filled when waiters should look again: by the rebuild once its result is in
    -- 'inFlightResult', or by a clear that overtook it. A clear leaves 'inFlightResult' alone,
    -- so the rebuild can still hand its own value to a waiter that will take an overtaken one.
    inFlightWake :: MVar (),
    -- | A background rebuild: it holds one of the 'maxBackgroundRebuilds' slots for as long
    -- as this record is in the in-flight map.
    inFlightBackground :: Bool
  }

data InMemSidecarEnv = InMemSidecarEnv
  { sidecarBaseUrl :: BaseUrl,
    sidecarManager :: HTTP.Manager
  }

data InMemEnv = InMemEnv
  { enableInMem :: Bool,
    maxInMemSize :: Bytes,
    inMemHashMap :: IORef InMemCacheInfo,
    inMemSidecarEnv :: Maybe InMemSidecarEnv,
    inMemManagementToken :: Maybe Text,
    inMemServiceName :: Maybe Text,
    inMemSettings :: InMemSettings,
    inMemInFlight :: IORef (HashMap Text InMemInFlight)
  }

type HasInMemEnv r = HasField "inMemEnv" r InMemEnv

-- | Whether a clear for this infix ('Nothing' = everything) covers the key.
inMemClearMatches :: Maybe Text -> Text -> Bool
inMemClearMatches Nothing _ = True
inMemClearMatches (Just keyInfix) key = keyInfix `T.isInfixOf` key

isBackgroundRefreshKey :: InMemSettings -> Text -> Bool
isBackgroundRefreshKey settings key = DL.any (`T.isInfixOf` key) settings.backgroundRefreshKeys

-- | Apply one clear to the cache. A matching background-refresh key is kept but marked
-- stale, so it is served while one rebuild runs (up to 'maxStale'); every other matching
-- key is dropped, as before. The clear is recorded so a rebuild that was running across it
-- does not store its result.
applyInMemClear :: InMemSettings -> UTCTime -> Maybe Text -> InMemCacheInfo -> InMemCacheInfo
applyInMemClear settings now mbInfix old =
  let step key keyInfo
        | not (inMemClearMatches mbInfix key) = Just keyInfo
        | isBackgroundRefreshKey settings key =
          -- Forced here: left lazy, it would keep the previous record alive until read.
          let since = fromMaybe now keyInfo.staleSince
           in since `seq` Just keyInfo {staleSince = Just since}
        | otherwise = Nothing
      newCache = HM.mapMaybeWithKey step old.cache
      newSize = HM.foldl' (\acc keyInfo -> acc + keyInfo.cacheDataSize) 0 newCache
      n = old.clearCount + 1
      latest = HM.insert mbInfix (n, now) old.latestClears
   in newCache `seq` newSize `seq` n `seq` latest
        `seq` old {cache = newCache, cacheSize = newSize, clearCount = n, latestClears = latest}

-- | Whether a clear covering the key was applied after clear number @n@. When a clear after
-- @n@ may have been dropped from the log ('clearsForgottenThrough'), this cannot be ruled
-- out, so it answers True. That only happens to a rebuild running longer than
-- 'inFlightPruneAge'.
--
-- A rebuild that started after this snapshot was taken (@n@ at or past its clear count) has
-- seen every clear the snapshot knows of: False. Without this, a caller holding a snapshot
-- from just before a clear would take a rebuild registered just after it as overtaken.
clearedSince :: InMemCacheInfo -> Int -> Text -> Bool
clearedSince info n key
  | n >= info.clearCount = False
  | n < info.clearsForgottenThrough = True
  | otherwise = HM.foldrWithKey (\mbInfix (i, _) found -> found || (i > n && inMemClearMatches mbInfix key)) False info.latestClears

-- | Drop the clear infixes not cleared for @keepFor@ ('inFlightPruneAge'), remembering the
-- newest clear number dropped. No rebuild that started before such a clear can still be running
-- unless it is older than @keepFor@, and for that one 'clearedSince' answers True.
pruneClearLog :: NominalDiffTime -> UTCTime -> InMemCacheInfo -> InMemCacheInfo
pruneClearLog keepFor now info =
  let dropped = HM.filter (\(_, clearedAt) -> diffUTCTime now clearedAt >= keepFor) info.latestClears
   in if HM.null dropped
        then info
        else
          let kept = HM.difference info.latestClears dropped
              forgotten = HM.foldl' (\acc (i, _) -> max acc i) info.clearsForgottenThrough dropped
           in kept `seq` forgotten `seq` info {latestClears = kept, clearsForgottenThrough = forgotten}
