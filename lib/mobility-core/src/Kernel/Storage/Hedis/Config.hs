{-
  Copyright 2022-23, Juspay India Pvt Ltd

  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program is

  distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS

  FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of the GNU Affero

  General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Kernel.Storage.Hedis.Config where

import qualified Control.Monad.Catch as C
import Data.Word (Word16)
import qualified Database.Redis as Redis
import Kernel.Beam.Connection.EnvVars (RedisMigrationStep (..), getRedisMigrationStep)
import Kernel.Prelude
import Kernel.Tools.Metrics.CoreMetrics
import Kernel.Types.Forkable (PeerFork)
import Kernel.Types.Logging
import Kernel.Types.Time
import Kernel.Types.TryException
import Kernel.Types.Version (CloudType, localCloudType)
import Kernel.Utils.ConnectRetry (withConnectRetry)
import Kernel.Utils.Dhall (FromDhall)
import Network.Socket (HostName)

type HedisFlow m env =
  (MonadTime m, MonadClock m, CoreMetrics m, MonadCatch m, MonadReader env m, HedisFlowEnv env, MonadIO m, C.MonadThrow m, Log m, TryException m, PeerFork m)

type HedisFlowEnv env =
  ( HasField "hedisMigrationStage" env Bool,
    HasFieldUpd "hedisClusterEnv" env HedisEnv,
    HasFieldUpd "hedisNonCriticalClusterEnv" env HedisEnv,
    HasFieldUpd "hedisEnv" env HedisEnv,
    HasFieldUpd "hedisNonCriticalEnv" env HedisEnv,
    HasField "enablePrometheusMetricLogging" env Bool,
    HasField "enableRedisLatencyLogging" env Bool,
    HasField "peerHedisClusterEnvs" env [(CloudType, HedisEnv)]
  )

type HedisLTSFlow m env = (HedisFlow m env, HedisLTSFlowEnv env)

type HedisLTSFlowEnv env = (HasField "ltsHedisEnv" env HedisEnv, HasField "peerLTSHedisEnvs" env [(CloudType, HedisEnv)], HasField "ltsReplicaHedisEnv" env (Maybe HedisEnv), HasField "cloudType" env (Maybe CloudType))

type KeyModifierFunc = (Text -> Text)

data HedisCfg = HedisCfg
  { connectHost :: HostName,
    connectPort :: Word16,
    connectAuth :: Maybe Text,
    connectDatabase :: Integer,
    connectMaxConnections :: Int,
    connectMaxIdleTime :: NominalDiffTime,
    connectTimeout :: Maybe NominalDiffTime,
    connectReadOnly :: Bool
  }
  deriving (Generic, Show, FromDhall)

data HedisCloudCfg = HedisCloudCfg
  { hedisCloud :: CloudType,
    hedisCloudCfg :: HedisCfg
  }
  deriving (Generic, Show, FromDhall)

data HedisEnv = HedisEnv
  { hedisConnection :: Redis.Connection,
    keyModifier :: KeyModifierFunc,
    isMigrationSecondary :: Bool,
    runningOnMigrationSecondary :: Bool,
    secondaryIsNewRedis :: Bool,
    storeAddress :: Text
  }
  deriving (Generic)

hedisStoreAddress :: HedisCfg -> Text
hedisStoreAddress cfg = toText cfg.connectHost <> ":" <> show cfg.connectPort <> "/" <> show cfg.connectDatabase

defaultHedisCfg :: HedisCfg
defaultHedisCfg =
  HedisCfg
    { connectHost = "localhost",
      connectPort = 6379,
      connectAuth = Nothing,
      connectDatabase = 0,
      connectMaxConnections = 50,
      connectMaxIdleTime = 30,
      connectTimeout = Nothing,
      connectReadOnly = False
    }

withHedisEnv :: HedisCfg -> KeyModifierFunc -> (HedisEnv -> IO a) -> IO a
withHedisEnv cfg keyModifier = C.bracket (connectHedis cfg keyModifier) disconnectHedis

connectHedisCluster :: HedisCfg -> KeyModifierFunc -> IO HedisEnv
connectHedisCluster cfg keyModifier = do
  conn <- withConnectRetry "redis cluster" $ Redis.connectCluster connectInfo
  return $
    HedisEnv
      { hedisConnection = conn,
        keyModifier = keyModifier,
        isMigrationSecondary = False,
        runningOnMigrationSecondary = False,
        secondaryIsNewRedis = False,
        storeAddress = hedisStoreAddress cfg
      }
  where
    connectInfo :: Redis.ConnectInfo
    connectInfo =
      Redis.defaultConnectInfo
        { Redis.connectHost = cfg.connectHost,
          Redis.connectPort = Redis.PortNumber $ toEnum $ fromEnum cfg.connectPort,
          Redis.connectAuth = encodeUtf8 <$> cfg.connectAuth,
          Redis.connectDatabase = cfg.connectDatabase,
          Redis.connectMaxConnections = cfg.connectMaxConnections,
          Redis.connectMaxIdleTime = cfg.connectMaxIdleTime,
          Redis.connectTimeout = cfg.connectTimeout,
          Redis.connectReadOnly = cfg.connectReadOnly
        }

splitLocalCloud :: [HedisCloudCfg] -> Either String (HedisCloudCfg, [HedisCloudCfg])
splitLocalCloud clouds =
  case break isLocal clouds of
    (before, localCfg : after) -> Right (localCfg, before ++ after)
    (_, []) -> case clouds of
      [] -> Left "Redis cloud list is empty"
      [onlyCfg] -> Right (onlyCfg, [])
      firstCfg : restCfgs -> case localCloudType of
        Just cloud -> Left $ "CLOUD_TYPE " <> show cloud <> " is not present in the Redis cloud list"
        Nothing -> Right (firstCfg, restCfgs)
  where
    isLocal cloudCfg = Just cloudCfg.hedisCloud == localCloudType

connectHedisClouds :: (HedisCfg -> KeyModifierFunc -> IO HedisEnv) -> [HedisCloudCfg] -> KeyModifierFunc -> IO (HedisEnv, [(CloudType, HedisEnv)])
connectHedisClouds connectOne clouds keyModifier = do
  (localCfg, peerCfgs) <- either (ioError . userError) pure (splitLocalCloud clouds)
  localEnv <- connectOne localCfg.hedisCloudCfg keyModifier
  peerEnvs <- catMaybes <$> mapM tryPeer peerCfgs
  pure (localEnv, peerEnvs)
  where
    tryPeer :: HedisCloudCfg -> IO (Maybe (CloudType, HedisEnv))
    tryPeer cloudCfg =
      try (connectOne cloudCfg.hedisCloudCfg keyModifier) >>= \case
        Left (e :: SomeException) -> do
          putStrLn $ ("ERROR: Failed to connect to " :: Text) <> show cloudCfg.hedisCloud <> " redis: " <> show e
          pure Nothing
        Right env -> pure (Just (cloudCfg.hedisCloud, env))

connectHedisClusterClouds :: [HedisCloudCfg] -> KeyModifierFunc -> IO (HedisEnv, [(CloudType, HedisEnv)])
connectHedisClusterClouds = connectHedisClouds connectHedisCluster

connectHedisStandaloneClouds :: [HedisCloudCfg] -> KeyModifierFunc -> IO (HedisEnv, [(CloudType, HedisEnv)])
connectHedisStandaloneClouds = connectHedisClouds connectHedis

connectHedis :: HedisCfg -> KeyModifierFunc -> IO HedisEnv
connectHedis cfg keyModifier = do
  conn <- withConnectRetry "redis" $ Redis.checkedConnect connectInfo
  return $
    HedisEnv
      { hedisConnection = conn,
        keyModifier = keyModifier,
        isMigrationSecondary = False,
        runningOnMigrationSecondary = False,
        secondaryIsNewRedis = False,
        storeAddress = hedisStoreAddress cfg
      }
  where
    connectInfo :: Redis.ConnectInfo
    connectInfo =
      Redis.defaultConnectInfo
        { Redis.connectHost = cfg.connectHost,
          Redis.connectPort = Redis.PortNumber $ toEnum $ fromEnum cfg.connectPort,
          Redis.connectAuth = encodeUtf8 <$> cfg.connectAuth,
          Redis.connectDatabase = cfg.connectDatabase,
          Redis.connectMaxConnections = cfg.connectMaxConnections,
          Redis.connectMaxIdleTime = cfg.connectMaxIdleTime,
          Redis.connectTimeout = cfg.connectTimeout
        }

connectHedisMigrationSecondary :: Bool -> HedisCfg -> KeyModifierFunc -> IO HedisEnv
connectHedisMigrationSecondary migrating cfg keyModifier
  | migrating = do
    step <- getRedisMigrationStep
    (\env -> env {isMigrationSecondary = True, secondaryIsNewRedis = step == MigrationStepA}) <$> connectHedisCluster cfg keyModifier
  | otherwise = connectHedis cfg keyModifier

disconnectHedis :: HedisEnv -> IO ()
disconnectHedis HedisEnv {..} =
  Redis.disconnect hedisConnection
