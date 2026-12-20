{-
  Copyright 2022-23, Juspay India Pvt Ltd

  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program is

  distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS

  FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of the GNU Affero

  General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
module Kernel.Types.InMemEnv where

import qualified Data.List as DL
import qualified Data.Text as T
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
    -- | Size of the value's JSON encoding, measured when it was stored, up to
    -- 'maxInMemSize' + 1 (the encoding itself is not kept).
    cacheDataSize :: Bytes,
    -- | When the load that produced the value started.
    createdAt :: UTCTime,
    ttlInSeconds :: Seconds,
    -- | Set when a clear marked this background-refresh key stale instead of
    -- dropping it: the old value is still served while it is reloaded.
    staleSince :: Maybe UTCTime
  }

data InMemCacheInfo = InMemCacheInfo
  { cache :: HashMap Text InMemKeyInfo,
    cacheSize :: Bytes,
    createdAt :: UTCTime,
    -- | Clears applied so far: a load another claim replaced, or one that loads
    -- alone, stores its value only if none came after it started.
    clearCount :: !Int,
    -- | Loads running now, at most one registered per key. Kept in the same
    -- IORef as the cache, so claiming a load, clearing keys and storing a
    -- value are each one atomic update.
    loading :: !(HashMap Text InMemLoad),
    -- | Background loads running now, registered or not: counts against
    -- 'maxBackgroundRebuilds'.
    backgroundLoads :: !Int
  }

-- | A load of one key that other requests can wait on.
data InMemLoad = InMemLoad
  { loadStartedAt :: UTCTime,
    -- | Filled when the load ends: 'Nothing' if it failed.
    loadResult :: MVar (Maybe InMemValue),
    -- | A clear covering the key came after the load started: its value goes
    -- to the requests waiting on it but is not stored.
    loadCleared :: Bool,
    -- | 'clearCount' when the load started.
    loadClearCount :: !Int
  }

-- | Read from env vars at startup ('Kernel.Storage.InMem.readInMemSettings').
-- The defaults keep today's behaviour.
data InMemSettings = InMemSettings
  { -- | One load per key per pod: concurrent requests for a missing key wait for it.
    singleFlight :: Bool,
    -- | Key infixes whose old value is served, marked stale, while a background
    -- load refreshes it (after a clear or expiry). Do not list a key that the
    -- loader of another cached key reads: that key could be built from the old value.
    backgroundRefreshKeys :: [Text],
    -- | A stale value is never served for longer than this.
    maxStale :: NominalDiffTime,
    -- | Background loads running at once on a pod.
    maxBackgroundRebuilds :: Int,
    -- | A load's lease: requests wait on it for this long from its start, then
    -- one of them starts a new shared load. A request waits at most twice this
    -- in all, then loads alone.
    rebuildWaitLimit :: NominalDiffTime,
    -- | A background load still running this long after it started is cancelled.
    backgroundLoadLimit :: NominalDiffTime
  }

defaultInMemSettings :: InMemSettings
defaultInMemSettings =
  InMemSettings
    { singleFlight = False,
      backgroundRefreshKeys = [],
      maxStale = 30,
      maxBackgroundRebuilds = 4,
      rebuildWaitLimit = 5,
      backgroundLoadLimit = 60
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
    inMemSettings :: InMemSettings
  }

type HasInMemEnv r = HasField "inMemEnv" r InMemEnv

isBackgroundRefreshKey :: InMemSettings -> Text -> Bool
isBackgroundRefreshKey settings key = DL.any (`T.isInfixOf` key) settings.backgroundRefreshKeys
