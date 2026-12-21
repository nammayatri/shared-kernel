module Kernel.Beam.Connection.EnvVars where

import Data.Char (toLower, toUpper)
import qualified Data.Text as T
import EulerHS.Prelude
import System.Environment (lookupEnv)

data RedisMigrationStep = MigrationStepA | MigrationStepB
  deriving (Eq, Show)

getRedisMigrationStep :: IO RedisMigrationStep
getRedisMigrationStep = do
  envVal <- lookupEnv "REDIS_MIGRATION_STEP"
  case map toUpper <$> envVal of
    Just "A" -> pure MigrationStepA
    Just "B" -> pure MigrationStepB
    Nothing -> fail "REDIS_MIGRATION_STEP must be set to A or B when hedisMigrationStage is on"
    Just other -> fail $ "Invalid REDIS_MIGRATION_STEP " <> other <> ", expected A or B"

postgresConnectionName :: IO Text
postgresConnectionName = T.pack . fromMaybe "postgres" <$> lookupEnv "POSTGRES_CONNECTION_NAME"

postgresR1ConnectionName :: IO Text
postgresR1ConnectionName = T.pack . fromMaybe "postgresR1" <$> lookupEnv "POSTGRES_R1_CONNECTION_NAME"

getPostgresPoolStripes :: IO Int
getPostgresPoolStripes = fromMaybe 1 . (readMaybe =<<) <$> lookupEnv "POSTGRES_POOL_STRIPES"

getPostgresPoolIdleTime :: IO Integer
getPostgresPoolIdleTime = fromMaybe 20000 . (readMaybe =<<) <$> lookupEnv "POSTGRES_POOL_IDLE_TIME"

getPostgresPoolMax :: IO Int
getPostgresPoolMax = fromMaybe 5 . (readMaybe =<<) <$> lookupEnv "POSTGRES_POOL_MAX"

postgresLocationDBConnectionName :: IO Text
postgresLocationDBConnectionName = T.pack . fromMaybe "postgresLocationDB" <$> lookupEnv "POSTGRES_LOCATION_DB_CONNECTION_NAME"

postgresLocationDBReplicaConnectionName :: IO Text
postgresLocationDBReplicaConnectionName = T.pack . fromMaybe "postgresLocationDBReplica" <$> lookupEnv "POSTGRES_LOCATION_DB_REPLICA_CONNECTION_NAME"

postgresDashboardConnectionName :: IO Text
postgresDashboardConnectionName = T.pack . fromMaybe "postgresDashboard" <$> lookupEnv "POSTGRES_DASHBOARD_CONNECTION_NAME"

postgresDashboardReplicaConnectionName :: IO Text
postgresDashboardReplicaConnectionName = T.pack . fromMaybe "postgresDashboardReplica" <$> lookupEnv "POSTGRES_DASHBOARD_REPLICA_CONNECTION_NAME"

toTitle :: String -> String
toTitle "" = ""
toTitle (x : xs) = toUpper x : map toLower xs

getPreparePosgreSqlConnection :: IO Bool
getPreparePosgreSqlConnection = do
  envVal <- lookupEnv "PREPARE_POSGRESQL_CONNECTION"
  pure (Just False /= (readMaybe . toTitle =<< envVal))

getPreparePosgreSqlR1Connection :: IO Bool
getPreparePosgreSqlR1Connection = do
  envVal <- lookupEnv "PREPARE_POSGRESQL_R1_CONNECTION"
  pure (Just False /= (readMaybe . toTitle =<< envVal))

getPrepareRedisClusterConnection :: IO Bool
getPrepareRedisClusterConnection = do
  envVal <- lookupEnv "PREPARE_REDIS_CLUSTER_CONNECTION"
  pure (Just False /= (readMaybe . toTitle =<< envVal))

getPrepareLocationDBConnection :: IO Bool
getPrepareLocationDBConnection = do
  envVal <- lookupEnv "PREPARE_LOCATION_DB_CONNECTION"
  pure (Just False /= (readMaybe . toTitle =<< envVal))

getPrepareLocationDBReplicaConnection :: IO Bool
getPrepareLocationDBReplicaConnection = do
  envVal <- lookupEnv "PREPARE_LOCATION_DB_REPLICA_CONNECTION"
  pure (Just False /= (readMaybe . toTitle =<< envVal))

getRunInMasterCloudRedisCell :: IO Bool
getRunInMasterCloudRedisCell = do
  envVal <- lookupEnv "RUN_IN_MASTER_REDIS_CELL"
  pure (fromMaybe False (readMaybe =<< envVal))

getKvMigrationPeerRedis :: (Read port, Num port) => IO (Maybe (String, port))
getKvMigrationPeerRedis = do
  mbHost <- lookupEnv "KV_MIGRATION_PEER_REDIS_HOST"
  mbPort <- lookupEnv "KV_MIGRATION_PEER_REDIS_PORT"
  pure $ case mbHost of
    Just host | not (null host) -> Just (host, fromMaybe 6379 (readMaybe =<< mbPort))
    _ -> Nothing

getRunInMasterLTSRedisCell :: IO Bool
getRunInMasterLTSRedisCell = do
  envVal <- lookupEnv "RUN_IN_MASTER_LTS_REDIS_CELL"
  pure (fromMaybe False (readMaybe =<< envVal))
