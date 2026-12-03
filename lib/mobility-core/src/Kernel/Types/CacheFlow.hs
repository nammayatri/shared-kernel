{-
  Copyright 2022-23, Juspay India Pvt Ltd

  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program is

  distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS

  FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of the GNU Affero

  General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
module Kernel.Types.CacheFlow where

import EulerHS.Prelude
import Kernel.Prelude
import Kernel.Storage.Hedis (HedisFlow)
import Kernel.Types.Common
import Kernel.Utils.Dhall
import qualified Network.HTTP.Client as HTTP

newtype CacheConfig = CacheConfig
  { configsExpTime :: Seconds
  }
  deriving (Generic, FromDhall)

data CacConfig = CacConfig
  { host :: String,
    interval :: Natural,
    tenant :: String,
    retryConnection :: Bool,
    cacExpTime :: Seconds,
    enablePolling :: Bool,
    enableCac :: Bool
  }
  deriving (Generic, FromDhall)

data SuperPositionConfig = SuperPositionConfig
  { host :: String,
    interval :: Natural,
    tenants :: [String],
    retryConnection :: Bool,
    enablePolling :: Bool,
    enableSuperPosition :: Bool
  }
  deriving (Generic, FromDhall)

type HasCacheConfig r = HasField "cacheConfig" r CacheConfig

type HasCacConfig r = HasField "cacConfig" r CacConfig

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
    -- | Size of the value's JSON encoding, measured once when it was cached
    -- (the encoding itself is not kept).
    cacheDataSize :: Bytes,
    createdAt :: UTCTime,
    ttlInSeconds :: Seconds
  }

data InMemCacheInfo = InMemCacheInfo
  { cache :: HashMap Text InMemKeyInfo,
    cacheSize :: Bytes,
    createdAt :: UTCTime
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
    inMemServiceName :: Maybe Text
  }

data InMemConfig = InMemConfig
  { enableInMem :: Bool,
    maxInMemSize :: Bytes
  }
  deriving (Generic, FromDhall)

data ForceCleanupExpiryValue = ForceCleanupExpiryValue
  { forceCleanupTimestamp :: TimeOfDay,
    forceCleanupKeyPrefix :: Maybe Text
  }
  deriving (Generic, FromJSON, ToJSON)

type HasInMemEnv r = HasField "inMemEnv" r InMemEnv

type HasInMemConfig r = HasField "inMemConfig" r InMemConfig

type HasTxnId r = HasField "txnId" r Text

type CacheFlow m r = (HasCacheConfig r, HedisFlow m r, HasCacConfig r, HasInMemEnv r)
