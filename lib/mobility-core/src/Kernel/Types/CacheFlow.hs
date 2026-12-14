{-
  Copyright 2022-23, Juspay India Pvt Ltd

  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program is

  distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS

  FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of the GNU Affero

  General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
module Kernel.Types.CacheFlow
  ( module Kernel.Types.CacheFlow,
    module Kernel.Types.InMemEnv,
  )
where

import Kernel.Prelude
import Kernel.Storage.Hedis (HedisFlow)
import Kernel.Types.Common
import Kernel.Types.InMemEnv
import Kernel.Utils.Dhall

newtype CacheConfig = CacheConfig
  { configsExpTime :: Seconds
  }
  deriving (Generic, FromDhall)

type HasCacheConfig r = HasField "cacheConfig" r CacheConfig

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

type HasInMemConfig r = HasField "inMemConfig" r InMemConfig

type HasTxnId r = HasField "txnId" r Text

type CacheFlow m r = (HasCacheConfig r, HedisFlow m r, HasInMemEnv r)
