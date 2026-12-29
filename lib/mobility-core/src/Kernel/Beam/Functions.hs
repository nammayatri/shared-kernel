module Kernel.Beam.Functions
  ( FromTType' (..),
    ToTType' (..),
    FromTType'' (..),
    ToTType'' (..),
    IsOwner (..),
    meshConfig,
    runInReplica,
    runInDashboardDb,
    runWithLenientDecode,
    runInMasterDb,
    getMasterBeamConfig,
    getLocationDbBeamConfig,
    findOneWithKV,
    findOneWithKVScheduler,
    findAllWithKV,
    findAllWithKVScheduler,
    findAllWithOptionsKV,
    findAllWithOptionsKV',
    findAllWithOptionsKVScheduler,
    findOneWithDb, -- not used
    findAllWithDb,
    findAllWithOptionsDb,
    updateWithKV,
    updateWithKVScheduler,
    updateOneWithKV,
    updateOneWithKVReturning,
    updateOneWithLockKV,
    defaultKVLockConfig,
    KVLockConfig (..),
    createWithKV,
    createWithKVScheduler,
    deleteWithKV,
    deleteWithDb, -- not used
    findAllWithKVAndConditionalDB,
    findAllWithKVInBatch,
    atLeastOneExist,
    findOneWithKVRedis,
    logQueryData,
    findAllFromKvRedis,
    createWithKVWithOptions,
    createWithKVSchedulerWithOptions,
    updateWithKVWithOptions,
    updateWithKVSchedulerWithOptions,
    updateOneWithKVWithOptions,
    getReplicaBeamConfig,
    runInMasterRedis,
    runInMasterDbAndRedis,
    runInMultiCloud,
  )
where

import Data.Aeson
import Data.Default.Class
import qualified Data.HashMap.Strict as HM
import qualified Data.Serialize as Serialize
import qualified Data.Text as T
import Database.Beam hiding (timestamp)
import qualified Database.Beam as B
import Database.Beam.MySQL ()
import Database.Beam.Postgres
import qualified Database.Beam.Schema.Tables as B (setEntitySchema)
import EulerHS.Extra.Monitoring.Types (LenientDecodeEnabled (..), UseMasterRedis (..))
import EulerHS.JsonbFallback (GFieldNames)
import qualified EulerHS.KVConnector.Flow as KV
import EulerHS.KVConnector.Types (KVConnector (..), KVLockConfig (..), MeshConfig (..), MeshMeta, TableMappings, defaultKVLockConfig)
import EulerHS.KVConnector.Utils
import qualified EulerHS.Language as L
import EulerHS.Types hiding (Log, V1)
import GHC.Generics (Rep)
import Kernel.Beam.Lib.Utils
import Kernel.Beam.Types hiding (Tables)
import qualified Kernel.Beam.Types as KBT
import Kernel.Prelude
import qualified Kernel.Storage.Beam.SystemConfigs as BeamSC
import qualified Kernel.Storage.InMem as IM
import qualified Kernel.Tools.ARTUtils as A
import qualified Kernel.Tools.IOProfiler as IOP
import Kernel.Types.CacheFlow (CacheFlow)
import Kernel.Types.CloudTag (kvCloudDigitReadEnabledFor, kvCloudFallbackEnabledFor, kvMultiCloudReadEnabledFor)
import Kernel.Types.Common
import Kernel.Types.Error
import Kernel.Utils.Error.Throwing (throwError)
import Kernel.Utils.Logging (logDebug, logError)
import Kernel.Utils.Text (decodeFromText')
import Sequelize

-- classes for converting from beam types to ttypes and vice versa
class
  FromTType' t a
    | t -> a
  where
  fromTType' :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => t -> m (Maybe a)

class
  ToTType' t a
    | a -> t
  where
  toTType' :: a -> t

-- Below class FromTType'' and ToTType'' are only to be used with scheduler
class
  FromTType'' t a
    | a -> t
  where
  fromTType'' :: (MonadThrow m, Log m, L.MonadFlow m) => t -> m (Maybe a)

class
  ToTType'' t a
    | a -> t
  where
  toTType'' :: a -> t

-- | Typeclass for ownership checks. Instances are defined in the app layer
class IsOwner a where
  isOwner :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => a -> m Bool

-- | Default: no ownership check for any type without a specific instance.
instance {-# OVERLAPPABLE #-} IsOwner a where
  isOwner _ = pure True

meshConfig :: MeshConfig
meshConfig =
  MeshConfig
    { meshEnabled = False,
      memcacheEnabled = False,
      meshDBName = "postgres",
      ecRedisDBStream = "driver-db-sync-stream",
      kvRedisClouds = [],
      kvRedisCloudFallback = False,
      multiCloudReadEnabled = False,
      kvCloudCodeRouting = True,
      kvCloudCodeWrite = False,
      kvRedisMigrationPeers = [],
      redisTtl = 18000,
      kvHardKilled = True,
      cerealEnabled = False,
      tableShardModRange = (0, 128),
      redisKeyPrefix = "",
      forceDrainToDB = False,
      recacheFindEnabled = False,
      exactPagingEnabled = False
    }

runInReplica :: (L.MonadFlow m, Log m) => m a -> m a
runInReplica m = do
  L.setOptionLocal ReplicaEnabled True
  res <- m
  L.setOptionLocal ReplicaEnabled False
  pure res

runInDashboardDb :: (L.MonadFlow m, MonadMask m) => m a -> m a
runInDashboardDb m = do
  previous <- L.getOptionLocal DashboardDbEnabled
  L.setOptionLocal DashboardDbEnabled True
  m `finally` restore previous
  where
    restore = \case
      Just prev -> L.setOptionLocal DashboardDbEnabled prev
      Nothing -> L.setOptionLocal DashboardDbEnabled False

runWithLenientDecode :: (L.MonadFlow m, TryException m) => m a -> m a
runWithLenientDecode m = do
  previous <- L.getOptionLocal LenientDecodeEnabled
  L.setOptionLocal LenientDecodeEnabled True
  result <- withTryCatch "runWithLenientDecode" m
  L.setOptionLocal LenientDecodeEnabled (fromMaybe False previous)
  either L.throwException pure result

fromTTypeRows :: MonadFlow m => Text -> (row -> m (Maybe a)) -> [row] -> m [a]
fromTTypeRows modelName fromTType rows = do
  lenient <- fromMaybe False <$> L.getOptionLocal LenientDecodeEnabled
  catMaybes <$> mapM (if lenient then skipOnFailure else fromTType) rows
  where
    skipOnFailure row =
      withTryCatch "fromTTypeRows" (fromTType row) >>= \case
        Right decoded -> pure decoded
        Left err -> do
          logError $ "Skipping undecodable row table=" <> modelName <> " error=" <> show err
          pure Nothing

runInMasterRedis :: (L.MonadFlow m, Log m) => m a -> m a
runInMasterRedis m = do
  L.setOptionLocal UseMasterRedis True
  res <- m
  L.setOptionLocal UseMasterRedis False
  pure res

runInMasterDb :: (L.MonadFlow m, Log m) => m a -> m a
runInMasterDb m = do
  L.setOptionLocal MasterReadEnabled True
  res <- m
  L.setOptionLocal MasterReadEnabled False
  pure res

runInMasterDbAndRedis :: (L.MonadFlow m, Log m) => m a -> m a
runInMasterDbAndRedis m = do
  L.setOptionLocal MasterReadEnabled True
  L.setOptionLocal UseMasterRedis True
  res <- m
  L.setOptionLocal MasterReadEnabled False
  L.setOptionLocal UseMasterRedis False
  pure res

-- | Run a findAll query with multi-cloud Redis enabled.
-- When enabled, findAll queries read from every configured cloud's Redis.
-- It is also enabled globally when multi-cloud read is on for this cloud.
-- Note: This only affects findAll KV helpers (see 'withUpdatedMeshConfigForFindAll').
-- Other operations (findOne, update, delete, create) are not affected.
runInMultiCloud :: (L.MonadFlow m, Log m) => m a -> m a
runInMultiCloud m = do
  L.setOptionLocal MultiCloudEnabled True
  res <- m
  L.setOptionLocal MultiCloudEnabled False
  pure res

allowedSchema :: [Text]
allowedSchema = ["atlas_driver_offer_bpp", "atlas_app"]

getRedisStreamName :: Text -> Text -> Tables -> Text
getRedisStreamName modelName schema tables'
  | isCriticalTable = baseStream <> "-critical"
  | otherwise = baseStream
  where
    baseStream
      | schema == "atlas_driver_offer_bpp" = "driver-db-sync-stream"
      | otherwise = "rider-db-sync-stream" -- lets change when we enable for dashboards
    isCriticalTable = modelName `elem` fromMaybe [] tables'.tablesForCriticalStream

data KvSystemConfigsDb f = KvSystemConfigsDb
  { kvSystemConfigs :: f (B.TableEntity BeamSC.SystemConfigsT)
  }
  deriving (Generic, B.Database be)

kvSystemConfigsDb :: Text -> B.DatabaseSettings Postgres KvSystemConfigsDb
kvSystemConfigsDb schema =
  B.defaultDbSettings
    `B.withDbModification` B.dbModification
      { kvSystemConfigs =
          B.setEntitySchema (Just schema)
            <> B.setEntityName "system_configs"
            <> B.modifyTableFields B.tableModification {BeamSC.id = B.fieldNamed "id", BeamSC.configValue = B.fieldNamed "config_value"}
      }

-- | Which clouds have KV cloud fallback and multi-cloud read on, read from the
-- querying table's own schema and held only in the in-memory cache.
getKvCloudConfig :: (EsqDBFlow m r, HasCallStack) => Text -> m KvCloudConfig
getKvCloudConfig schema = do
  isDashboard <- inDashboardDb
  IM.withInMemCache ["kv_cloud_configs", schema, show isDashboard] 3600 $ do
    let allOff = KvCloudConfig Nothing Nothing Nothing
        unreadable = KvCloudConfig Nothing Nothing (Just [])
    result <-
      withTryCatch "getKvCloudConfig" $ do
        conn <- getMasterBeamConfig
        either (L.throwException . InternalError . show) pure
          =<< L.runDB
            conn
            ( L.findRow . B.select $ do
                row <- B.all_ (kvSystemConfigs (kvSystemConfigsDb schema))
                B.guard_ (BeamSC.id row B.==. B.val_ "kv_cloud_configs")
                pure (BeamSC.configValue row)
            )
    case result of
      Left err -> do
        logError $ "Could not read system config kv_cloud_configs: " <> show err
        pure unreadable
      Right Nothing -> pure allOff
      Right (Just raw) -> case decodeFromText' @KvCloudConfig (Just raw) of
        Just cloudConfig -> pure cloudConfig
        Nothing -> do
          logError "Invalid system config kv_cloud_configs"
          pure unreadable

-- | Resolve schema, enforce 'allowedSchema', then merge KV/Redis settings from @tables'@.
-- Schema check lives only here — callers pass an already-loaded 'Tables' so it is fetched once.
setMeshConfigWithTables :: (EsqDBFlow m r, HasCallStack) => Text -> Maybe Text -> MeshConfig -> Tables -> m MeshConfig
setMeshConfigWithTables modelName mSchema meshConfig' tables' = do
  schema <- maybe (L.throwException $ InternalError "Schema not found in setMeshConfig") pure mSchema
  if schema `notElem` allowedSchema
    then pure meshConfig'
    else
      let redisStream = getRedisStreamName modelName schema tables'
       in if modelName `elem` tables'.disableForKV || allTablesDisabled tables' == Just True
            then pure meshConfig' {ecRedisDBStream = redisStream}
            else do
              cloudConfig <- getKvCloudConfig schema
              let perTableConfigured = isJust tables'.kvEnabledTablesWithCondition
                  mbTableCondition = maybe (Just (KvTableCondition Nothing Nothing Nothing)) (HM.lookup modelName) tables'.kvEnabledTablesWithCondition
                  redisTtl' = fromMaybe (HM.lookupDefault meshConfig'.redisTtl modelName tables'.kvTablesTtl) (mbTableCondition >>= (.tableTtl))
                  tableShardModRange' = HM.lookupDefault (0, tables'.defaultShardMod) modelName tables'.tableShardModRange
                  redisKeyPrefix' = HM.lookupDefault meshConfig'.redisKeyPrefix modelName tables'.tableRedisKeyPrefix
                  recacheEnabled = modelName `elem` fromMaybe [] tables'.tablesForRecacheFind
                  exactPagingEnabled' = modelName `elem` fromMaybe [] tables'.tablesForExactPaging
                  listReadsBothClouds = isJust mbTableCondition && (perTableConfigured || kvMultiCloudReadEnabledFor cloudConfig.kvMultiCloudReadClouds)
                  cloudCodeRouting'
                    | perTableConfigured = kvCloudDigitReadEnabledFor cloudConfig.kvCloudDigitReadClouds && maybe False (fromMaybe True . (.tableCloudCodePriority)) mbTableCondition
                    | otherwise = kvMultiCloudReadEnabledFor cloudConfig.kvMultiCloudReadClouds
                  fallbackOn = kvCloudFallbackEnabledFor cloudConfig.kvCloudFallbackClouds && (not perTableConfigured || maybe False (fromMaybe False . (.tableFallbackNeeded)) mbTableCondition)
              pure
                meshConfig'
                  { meshEnabled = True,
                    kvHardKilled = False,
                    ecRedisDBStream = redisStream,
                    redisTtl = redisTtl',
                    tableShardModRange = tableShardModRange',
                    redisKeyPrefix = redisKeyPrefix',
                    kvRedisCloudFallback = fallbackOn,
                    multiCloudReadEnabled = listReadsBothClouds,
                    kvCloudCodeRouting = cloudCodeRouting',
                    kvCloudCodeWrite = perTableConfigured && cloudCodeRouting',
                    recacheFindEnabled = recacheEnabled,
                    exactPagingEnabled = exactPagingEnabled'
                  }

getTablesOption :: (L.MonadFlow m, HasCallStack) => m Tables
getTablesOption =
  L.getOption KBT.Tables >>= maybe (L.throwException $ InternalError "Tables not found in setMeshConfig") pure

setMeshConfig :: (EsqDBFlow m r, HasCallStack) => Text -> Maybe Text -> MeshConfig -> m MeshConfig
setMeshConfig modelName mSchema meshConfig' = do
  tables' <- getTablesOption
  setMeshConfigWithTables modelName mSchema meshConfig' tables' >>= withKvRedisClouds

withUpdatedMeshConfig :: forall table m r a. (EsqDBFlow m r, HasCallStack, ModelMeta table) => Proxy table -> (MeshConfig -> m a) -> m a
withUpdatedMeshConfig _ mkAction = do
  updatedMeshConfig <- setMeshConfig (modelTableName @table) (modelSchemaName @table) meshConfig
  mkAction updatedMeshConfig

-- | Get mesh config for findAll queries with multi-cloud support.
-- Sets multiCloudReadEnabled when multi-cloud read is on for this cloud or
-- runInMultiCloud is active; otherwise forces it off for findAll.
setMeshConfigForFindAll :: (EsqDBFlow m r, HasCallStack) => Text -> Maybe Text -> MeshConfig -> m MeshConfig
setMeshConfigForFindAll modelName mSchema meshConfig' = do
  tables' <- getTablesOption
  baseMeshConfig <- setMeshConfigWithTables modelName mSchema meshConfig' tables'
  isMultiCloudEnabled <- L.getOptionLocal MultiCloudEnabled
  let findAllMultiCloudOn = baseMeshConfig.multiCloudReadEnabled || fromMaybe False isMultiCloudEnabled
  withKvRedisClouds baseMeshConfig {multiCloudReadEnabled = findAllMultiCloudOn}

withKvRedisClouds :: L.MonadFlow m => MeshConfig -> m MeshConfig
withKvRedisClouds cfg = do
  mbClouds <- L.getOption KBT.KvRedisClouds
  pure $ maybe cfg (\clouds -> cfg {kvRedisClouds = clouds.cloudCodes, kvRedisMigrationPeers = clouds.migrationPeers}) mbClouds

withUpdatedMeshConfigForFindAll :: forall table m r a. (EsqDBFlow m r, HasCallStack, ModelMeta table) => Proxy table -> (MeshConfig -> m a) -> m a
withUpdatedMeshConfigForFindAll _ mkAction = do
  updatedMeshConfig <- setMeshConfigForFindAll (modelTableName @table) (modelSchemaName @table) meshConfig
  mkAction updatedMeshConfig

getMasterDBConfig :: (HasCallStack, L.MonadFlow m) => m (DBConfig Pg)
getMasterDBConfig = do
  -- Inside a runInDashboardDb scope this resolves the dashboard database
  -- instead. Outside one the flag is unset and the behaviour is unchanged.
  isDashboard <- inDashboardDb
  if isDashboard
    then getDashboardDbConfig
    else do
      dbConf <- L.getOption KBT.PsqlDbCfg
      case dbConf of
        Just dbCnf' -> pure dbCnf'
        Nothing -> L.throwException $ InternalError "masterDb Config not found"

getLocDbConfig :: (HasCallStack, L.MonadFlow m) => m (DBConfig Pg)
getLocDbConfig = do
  dbConf <- L.getOption KBT.PsqlLocDbCfg
  case dbConf of
    Just dbCnf' -> pure dbCnf'
    Nothing -> L.throwException $ InternalError "LocationDb Config not found"

getMasterBeamConfig :: (HasCallStack, L.MonadFlow m) => m (SqlConn Pg)
getMasterBeamConfig = do
  isDashboard <- inDashboardDb
  inReplica <- L.getOptionLocal ReplicaEnabled
  dbConf <-
    if isDashboard
      then maybe getDashboardDbConfig (\inReplica' -> if inReplica' then getDashboardReplicaDbConfig else getDashboardDbConfig) inReplica
      else maybe getMasterDBConfig (\inReplica' -> if inReplica' then getReplicaDbConfig else getMasterDBConfig) inReplica
  conn <- L.getOrInitSqlConn dbConf
  case conn of
    Right conn' -> pure conn'
    Left _ -> L.throwException $ InternalError "MasterDb Beam Config not found"

-- | Like 'getMasterBeamConfig', this must honour a 'runInDashboardDb' scope.
-- Raw Beam queries (L.runDB) go through here rather than the KV helpers, so
-- without the check an application server reading the dashboard database would
-- open its OWN replica instead. Locally that hides -- both databases live in one
-- Postgres and only the schema differs -- but against a separate dashboard
-- database it reads the wrong server.
getReplicaBeamConfig :: (HasCallStack, L.MonadFlow m) => m (SqlConn Pg)
getReplicaBeamConfig = do
  isDashboard <- inDashboardDb
  dbConf <- if isDashboard then getDashboardReplicaDbConfig else getReplicaDbConfig
  conn <- L.getOrInitSqlConn dbConf
  case conn of
    Right conn' -> pure conn'
    Left _ -> L.throwException $ InternalError "ReplicaDb Beam Config not found"

getLocationDbBeamConfig :: (HasCallStack, L.MonadFlow m) => m (SqlConn Pg)
getLocationDbBeamConfig = do
  inReplica <- L.getOptionLocal ReplicaEnabled
  dbConf <- maybe getLocDbConfig (\inReplica' -> if inReplica' then getReplicaLocationDbConfig else getLocDbConfig) inReplica
  conn <- L.getOrInitSqlConn dbConf
  case conn of
    Right conn' -> pure conn'
    Left _ -> L.throwException $ InternalError "LocationDb Beam Config not found"

----- replica db functions---------------

getReplicaDbConfig :: (HasCallStack, L.MonadFlow m) => m (DBConfig Pg)
getReplicaDbConfig = do
  dbConf <- L.getOption KBT.PsqlDbCfgR1
  case dbConf of
    Just dbCnf' -> pure dbCnf'
    Nothing -> L.throwException $ InternalError "ReplicaDb Config not found"

getReplicaLocationDbConfig :: (HasCallStack, L.MonadFlow m) => m (DBConfig Pg)
getReplicaLocationDbConfig = do
  dbConf <- L.getOption KBT.PsqlLocReplicaDbCfg
  case dbConf of
    Just dbCnf' -> pure dbCnf'
    Nothing -> L.throwException $ InternalError "Replica LocationDB Config not found"

getDashboardDbConfig :: (HasCallStack, L.MonadFlow m) => m (DBConfig Pg)
getDashboardDbConfig = do
  dbConf <- L.getOption KBT.PsqlDashboardDbCfg
  case dbConf of
    Just dbCnf' -> pure dbCnf'
    Nothing -> L.throwException $ InternalError "DashboardDb Config not found"

-- | Falls back to the dashboard master when no dashboard replica is
-- registered, so an app may configure just the one connection.
getDashboardReplicaDbConfig :: (HasCallStack, L.MonadFlow m) => m (DBConfig Pg)
getDashboardReplicaDbConfig = do
  dbConf <- L.getOption KBT.PsqlDashboardReplicaDbCfg
  case dbConf of
    Just dbCnf' -> pure dbCnf'
    Nothing -> getDashboardDbConfig

-- | True only when a caller has opened a 'runInDashboardDb' scope.
inDashboardDb :: (HasCallStack, L.MonadFlow m) => m Bool
inDashboardDb = fromMaybe False <$> L.getOptionLocal DashboardDbEnabled

type BeamTableFlow table m =
  ( HasCallStack,
    BeamTable table,
    MonadFlow m
  )

type BeamTable table =
  ( Model Postgres table,
    MeshMeta Postgres table,
    KVConnector (table Identity),
    FromJSON (table Identity),
    ToJSON (table Identity),
    TableMappings (table Identity),
    Serialize.Serialize (table Identity),
    GFieldNames (Rep (table Identity)),
    Show (table Identity)
  )

-- findOne --

findOneWithKV ::
  forall table m r a.
  ( BeamTableFlow table m,
    CacheFlow m r,
    EsqDBFlow m r,
    IsOwner a,
    FromTType' (table Identity) a
  ) =>
  Where Postgres table ->
  m (Maybe a)
findOneWithKV where' = withUpdatedMeshConfig (Proxy @table) $ \updatedMeshConfig -> do
  result <- findOneInternal updatedMeshConfig fromTType' where'
  case result of
    Nothing -> pure Nothing
    Just row -> do
      confirmed <- isOwner row
      if confirmed
        then pure (Just row)
        else throwError AccessDenied

findOneWithKVRedis ::
  forall table m r a.
  ( BeamTableFlow table m,
    CacheFlow m r,
    EsqDBFlow m r,
    FromTType' (table Identity) a
  ) =>
  Where Postgres table ->
  m (Maybe a)
findOneWithKVRedis where' = do
  updatedMeshConfig <- setMeshConfig (modelTableName @table) (modelSchemaName @table) meshConfig
  dbConf' <- getReadDBConfigInternal (modelTableName @table)
  result <- KV.findOneFromKvRedis dbConf' updatedMeshConfig where'
  case result of
    Right (Just res) -> fromTType' res
    Right Nothing -> pure Nothing
    Left err -> throwError $ InternalError $ show err

findOneWithKVScheduler ::
  forall table m r a.
  ( BeamTableFlow table m,
    EsqDBFlow m r,
    FromTType'' (table Identity) a
  ) =>
  Where Postgres table ->
  m (Maybe a)
findOneWithKVScheduler where' = withUpdatedMeshConfig (Proxy @table) $ \updatedMeshConfig -> do
  findOneInternal updatedMeshConfig fromTType'' where'

findOneWithDb ::
  forall table m r a.
  ( BeamTableFlow table m,
    CacheFlow m r,
    EsqDBFlow m r,
    FromTType' (table Identity) a
  ) =>
  Where Postgres table ->
  m (Maybe a)
findOneWithDb = findOneInternal meshConfig fromTType'

-- findAll --

findAllWithKV ::
  forall table m r a.
  ( BeamTableFlow table m,
    CacheFlow m r,
    EsqDBFlow m r,
    FromTType' (table Identity) a
  ) =>
  Where Postgres table ->
  m [a]
findAllWithKV where' = withUpdatedMeshConfigForFindAll (Proxy @table) $ \updatedMeshConfig -> do
  findAllInternal updatedMeshConfig fromTType' where'

findAllWithKVScheduler ::
  forall table m r a.
  ( BeamTableFlow table m,
    EsqDBFlow m r,
    FromTType'' (table Identity) a
  ) =>
  Where Postgres table ->
  m [a]
findAllWithKVScheduler where' = withUpdatedMeshConfigForFindAll (Proxy @table) $ \updatedMeshConfig -> do
  findAllInternal updatedMeshConfig fromTType'' where'

findAllWithDb ::
  forall table m r a.
  ( BeamTableFlow table m,
    CacheFlow m r,
    EsqDBFlow m r,
    FromTType' (table Identity) a
  ) =>
  Where Postgres table ->
  m [a]
findAllWithDb = findAllInternal meshConfig fromTType'

findAllWithKVAndConditionalDB ::
  forall table m r a.
  ( BeamTableFlow table m,
    CacheFlow m r,
    EsqDBFlow m r,
    FromTType' (table Identity) a
  ) =>
  Where Postgres table ->
  Maybe (OrderBy table) ->
  m [a]
findAllWithKVAndConditionalDB where' orderBy = withUpdatedMeshConfig (Proxy @table) $ \updatedMeshConfig -> do
  dbConf' <- getReadDBConfigInternal (modelTableName @table)
  result <- KV.findAllWithKVAndConditionalDBInternal dbConf' updatedMeshConfig where' orderBy
  case result of
    Right res -> do
      fromTTypeRows (modelTableName @table) fromTType' res
    Left err -> throwError $ InternalError $ show err

atLeastOneExist ::
  forall table m r.
  ( BeamTableFlow table m,
    CacheFlow m r,
    EsqDBFlow m r
  ) =>
  Where Postgres table ->
  m Bool
atLeastOneExist where' = withUpdatedMeshConfigForFindAll (Proxy @table) $ \updatedMeshConfig -> do
  dbConf' <- getReadDBConfigInternal (modelTableName @table)
  result <- KV.atLeastOneExistKVConnector dbConf' updatedMeshConfig where'
  either (throwError . InternalError . show) pure result

-- | Redis-first find-all for an IN list over one key column. Postgres is queried only for the
-- requested keys with no live KV row, instead of on every call as 'findAllWithKV' does.
-- A key with a live KV row is taken as complete, so use it where the clause returns at most one row per key.
--
-- IMPORTANT (for humans and AI assistants): query on the table's PRIMARY KEY fields ONLY.
--   * The clause (and the clause built by @mkWhere@) must constrain every primary key field of the table.
--   * Never use a secondary key field (e.g. mobileNumberHash) in it; that can silently miss rows that exist only in Postgres.
--   * @rowKey@ must be the primary key column that the IN list is over.
--   * Extra filters on plain, non-key columns are allowed.
-- A clause that breaks this rule throws an 'InternalError' at runtime (see 'primaryKeyOnlyViolation').
-- For any other kind of lookup use 'findAllWithKV' instead.
findAllWithKVInBatch ::
  forall table m r a.
  ( BeamTableFlow table m,
    CacheFlow m r,
    EsqDBFlow m r,
    FromTType' (table Identity) a
  ) =>
  Where Postgres table ->
  -- | The row's value for the key column
  (table Identity -> Text) ->
  -- | The requested key values (the IN list)
  [Text] ->
  -- | The clause for a subset of the key values
  ([Text] -> Where Postgres table) ->
  m [a]
findAllWithKVInBatch where' rowKey keys mkWhere = withUpdatedMeshConfigForFindAll (Proxy @table) $ \updatedMeshConfig -> do
  whenJust (primaryKeyOnlyViolation @table (where' : [mkWhere keys])) $ \missing ->
    throwError . InternalError $
      "findAllWithKVInBatch on " <> modelTableName @table <> " must query on the primary key only (no secondary keys): " <> missing
  dbConf' <- getReadDBConfigInternal (modelTableName @table)
  result <- KV.findAllWithKVInBatchConnector dbConf' updatedMeshConfig where' rowKey keys mkWhere
  case result of
    Right res -> fromTTypeRows (modelTableName @table) fromTType' res
    Left err -> throwError $ InternalError $ show err

primaryKeyOnlyViolation ::
  forall table.
  (Model Postgres table, MeshMeta Postgres table, KVConnector (table Identity)) =>
  [Where Postgres table] ->
  Maybe Text
primaryKeyOnlyViolation clauses =
  listToMaybe
    [ reason
      | clause <- clauses,
        combo <- getFieldsAndValuesFromClause (meshModelTableEntityDescriptor @table @Postgres) (And clause),
        let fields = map fst combo
            missing = filter (`notElem` fields) primaryFields
            secondary = filter (\f -> HM.lookup f keyFlags == Just False) fields
            reason =
              "missing primary key field(s) [" <> T.intercalate ", " missing <> "], secondary key field(s) used [" <> T.intercalate ", " secondary <> "]",
        not (null missing) || not (null secondary) || null primaryFields
    ]
  where
    keyFlags = keyMap @(table Identity)
    primaryFields = [f | (f, True) <- HM.toList keyFlags]

findAllFromKvRedis ::
  forall table m r a.
  ( BeamTableFlow table m,
    CacheFlow m r,
    EsqDBFlow m r,
    FromTType' (table Identity) a
  ) =>
  Where Postgres table ->
  Maybe (OrderBy table) ->
  m [a]
findAllFromKvRedis where' orderBy = withUpdatedMeshConfig (Proxy @table) $ \updatedMeshConfig -> do
  dbConf' <- getReadDBConfigInternal (modelTableName @table)
  result <- KV.findAllFromKvRedis dbConf' updatedMeshConfig where' orderBy
  case result of
    Right res -> do
      fromTTypeRows (modelTableName @table) fromTType' res
    Left err -> throwError $ InternalError $ show err

-- findAllWithOptions --

findAllWithOptionsKV ::
  forall table m r a.
  ( BeamTableFlow table m,
    CacheFlow m r,
    EsqDBFlow m r,
    FromTType' (table Identity) a
  ) =>
  Where Postgres table ->
  OrderBy table ->
  Maybe Int ->
  Maybe Int ->
  m [a]
findAllWithOptionsKV where' orderBy mbLimit mbOffset = withUpdatedMeshConfigForFindAll (Proxy @table) $ \updatedMeshConfig -> do
  findAllWithOptionsInternal updatedMeshConfig fromTType' where' orderBy mbLimit mbOffset

findAllWithOptionsKV' ::
  forall table m r a.
  ( BeamTableFlow table m,
    CacheFlow m r,
    EsqDBFlow m r,
    FromTType' (table Identity) a
  ) =>
  Where Postgres table ->
  Maybe Int ->
  Maybe Int ->
  m [a]
findAllWithOptionsKV' where' mbLimit mbOffset = do
  updatedMeshConfig <- setMeshConfigForFindAll (modelTableName @table) (modelSchemaName @table) meshConfig
  dbConf' <- getReadDBConfigInternal (modelTableName @table)
  result <- KV.findAllWithOptionsKVConnector' dbConf' updatedMeshConfig where' mbLimit mbOffset
  case result of
    Right res -> do
      fromTTypeRows (modelTableName @table) fromTType' res
    Left err -> throwError $ InternalError $ show err

findAllWithOptionsKVScheduler ::
  forall table m r a.
  ( BeamTableFlow table m,
    EsqDBFlow m r,
    FromTType'' (table Identity) a
  ) =>
  Where Postgres table ->
  OrderBy table ->
  Maybe Int ->
  Maybe Int ->
  m [a]
findAllWithOptionsKVScheduler where' orderBy mbLimit mbOffset = withUpdatedMeshConfigForFindAll (Proxy @table) $ \updatedMeshConfig -> do
  findAllWithOptionsInternal updatedMeshConfig fromTType'' where' orderBy mbLimit mbOffset

findAllWithOptionsDb ::
  forall table m r a.
  ( BeamTableFlow table m,
    CacheFlow m r,
    EsqDBFlow m r,
    FromTType' (table Identity) a
  ) =>
  Where Postgres table ->
  OrderBy table ->
  Maybe Int ->
  Maybe Int ->
  m [a]
findAllWithOptionsDb = findAllWithOptionsInternal meshConfig fromTType'

-- update --

updateWithKV ::
  forall table m r.
  (BeamTableFlow table m, EsqDBFlow m r) =>
  [Set Postgres table] ->
  Where Postgres table ->
  m ()
updateWithKV setClause whereClause = withUpdatedMeshConfig (Proxy @table) $ \updatedMeshConfig -> do
  updateInternal updatedMeshConfig setClause whereClause

updateWithKVWithOptions ::
  forall table m r.
  (BeamTableFlow table m, EsqDBFlow m r) =>
  Maybe Integer ->
  Bool ->
  [Set Postgres table] ->
  Where Postgres table ->
  m ()
updateWithKVWithOptions ttl forceDrain setClause whereClause = withUpdatedMeshConfig (Proxy @table) $ \updatedMeshConfig -> do
  let updatedMeshConfig' = updatedMeshConfig {redisTtl = fromMaybe (redisTtl updatedMeshConfig) ttl, forceDrainToDB = forceDrain}
  updateInternal updatedMeshConfig' setClause whereClause

updateWithKVScheduler ::
  forall table m r.
  (BeamTableFlow table m, EsqDBFlow m r) =>
  [Set Postgres table] ->
  Where Postgres table ->
  m ()
updateWithKVScheduler setClause whereClause = withUpdatedMeshConfig (Proxy @table) $ \updatedMeshConfig -> do
  updateInternal updatedMeshConfig setClause whereClause

updateWithKVSchedulerWithOptions ::
  forall table m r.
  (BeamTableFlow table m, EsqDBFlow m r) =>
  Maybe Integer ->
  Bool ->
  [Set Postgres table] ->
  Where Postgres table ->
  m ()
updateWithKVSchedulerWithOptions ttl forceDrain setClause whereClause = withUpdatedMeshConfig (Proxy @table) $ \updatedMeshConfig -> do
  let updatedMeshConfig' = updatedMeshConfig {redisTtl = fromMaybe (redisTtl updatedMeshConfig) ttl, forceDrainToDB = forceDrain}
  updateInternal updatedMeshConfig' setClause whereClause

-- updateOne --

updateOneWithKV ::
  forall table m r.
  (BeamTableFlow table m, EsqDBFlow m r) =>
  [Set Postgres table] ->
  Where Postgres table ->
  m ()
updateOneWithKV setClause whereClause = withUpdatedMeshConfig (Proxy @table) $ \updatedMeshConfig -> do
  void $ updateOneInternal updatedMeshConfig setClause whereClause

updateOneWithKVReturning ::
  forall table m r a.
  ( BeamTableFlow table m,
    CacheFlow m r,
    EsqDBFlow m r,
    FromTType' (table Identity) a
  ) =>
  [Set Postgres table] ->
  Where Postgres table ->
  m (Maybe a)
updateOneWithKVReturning setClause whereClause = withUpdatedMeshConfig (Proxy @table) $ \updatedMeshConfig -> do
  updatedRow <- updateOneInternal updatedMeshConfig setClause whereClause
  maybe (pure Nothing) fromTType' updatedRow

updateOneWithKVWithOptions ::
  forall table m r.
  (BeamTableFlow table m, EsqDBFlow m r) =>
  Maybe Integer ->
  Bool ->
  [Set Postgres table] ->
  Where Postgres table ->
  m ()
updateOneWithKVWithOptions ttl forceDrain setClause whereClause = withUpdatedMeshConfig (Proxy @table) $ \updatedMeshConfig -> do
  let updatedMeshConfig' = updatedMeshConfig {redisTtl = fromMaybe (redisTtl updatedMeshConfig) ttl, forceDrainToDB = forceDrain}
  void $ updateOneInternal updatedMeshConfig' setClause whereClause

updateOneWithLockKV ::
  forall table m r.
  (BeamTableFlow table m, EsqDBFlow m r) =>
  KVLockConfig ->
  (table Identity -> [Set Postgres table]) ->
  Where Postgres table ->
  m ()
updateOneWithLockKV lockCfg mkSetClause whereClause = withUpdatedMeshConfig (Proxy @table) $ \updatedMeshConfig ->
  runInMasterRedis $ do
    dbConf <- getMasterDBConfig
    replicaDbConf <- getReplicaDbConfig
    res <- KV.updateOneWithLockKVConnector dbConf replicaDbConf updatedMeshConfig lockCfg mkSetClause whereClause
    case res of
      Right obj ->
        unless (updatedMeshConfig.meshEnabled && not updatedMeshConfig.kvHardKilled) $
          whenJust obj $ \object' -> do
            topicName <- getKafkaTopic (modelSchemaName @table) (modelTableName @table)
            let newObject = replaceMappings (toJSON object') (getMappings [object'])
            handle (\(e :: SomeException) -> L.logError ("KAFKA_PUSH_FAILED" :: Text) $ "Kafka push error while update: " <> show e <> "in topic" <> topicName) $
              void $ pushToKafka newObject topicName (getKeyForKafka updatedMeshConfig.tableShardModRange $ getLookupKeyByPKey updatedMeshConfig.redisKeyPrefix object')
      Left err -> throwError $ InternalError $ show err

-- create --

createWithKV ::
  forall table m r a.
  ( BeamTableFlow table m,
    EsqDBFlow m r,
    ToTType' (table Identity) a
  ) =>
  a ->
  m ()
createWithKV a = withUpdatedMeshConfig (Proxy @table) $ \updatedMeshConfig -> do
  createInternal updatedMeshConfig toTType' a

createWithKVWithOptions ::
  forall table m r a.
  ( BeamTableFlow table m,
    EsqDBFlow m r,
    ToTType' (table Identity) a
  ) =>
  Maybe Integer ->
  Bool ->
  a ->
  m ()
createWithKVWithOptions ttl forceDrain a = withUpdatedMeshConfig (Proxy @table) $ \updatedMeshConfig -> do
  let updatedMeshConfig' = updatedMeshConfig {redisTtl = fromMaybe (redisTtl updatedMeshConfig) ttl, forceDrainToDB = forceDrain}
  createInternal updatedMeshConfig' toTType' a

createWithKVScheduler ::
  forall table m r a.
  ( BeamTableFlow table m,
    EsqDBFlow m r,
    ToTType'' (table Identity) a
  ) =>
  a ->
  m ()
createWithKVScheduler a = withUpdatedMeshConfig (Proxy @table) $ \updatedMeshConfig -> do
  createInternal updatedMeshConfig toTType'' a

createWithKVSchedulerWithOptions ::
  forall table m r a.
  ( BeamTableFlow table m,
    EsqDBFlow m r,
    ToTType'' (table Identity) a
  ) =>
  Maybe Integer ->
  Bool ->
  a ->
  m ()
createWithKVSchedulerWithOptions ttl forceDrain a = withUpdatedMeshConfig (Proxy @table) $ \updatedMeshConfig -> do
  let updatedMeshConfig' = updatedMeshConfig {redisTtl = fromMaybe (redisTtl updatedMeshConfig) ttl, forceDrainToDB = forceDrain}
  createInternal updatedMeshConfig' toTType'' a

-- delete --

deleteWithKV ::
  forall table m r.
  (BeamTableFlow table m, EsqDBFlow m r) =>
  Where Postgres table ->
  m ()
deleteWithKV whereClause = withUpdatedMeshConfig (Proxy @table) $ \updatedMeshConfig -> do
  deleteInternal updatedMeshConfig whereClause

deleteWithDb ::
  forall table m r.
  (BeamTableFlow table m, EsqDBFlow m r) =>
  Where Postgres table ->
  m ()
deleteWithDb = deleteInternal meshConfig

-- internal --

findOneInternal ::
  forall table m r a.
  (BeamTableFlow table m, EsqDBFlow m r) =>
  MeshConfig ->
  (table Identity -> m (Maybe a)) ->
  Where Postgres table ->
  m (Maybe a)
findOneInternal updatedMeshConfig fromTType where' = profileDb @table "findOne" (Just where') $ do
  dbConf' <- getReadDBConfigInternal (modelTableName @table)
  -- KV connector automatically queries every cloud's Redis when multiCloudReadEnabled = True
  result <- KV.findWithKVConnector dbConf' updatedMeshConfig where'
  case result of
    Right (Just res) -> fromTType res
    Right Nothing -> pure Nothing
    Left err -> throwError $ InternalError $ show err

findAllInternal ::
  forall table m r a.
  (BeamTableFlow table m, EsqDBFlow m r) =>
  MeshConfig ->
  (table Identity -> m (Maybe a)) ->
  Where Postgres table ->
  m [a]
findAllInternal updatedMeshConfig fromTType where' = profileDb @table "findAll" (Just where') $ do
  dbConf' <- getReadDBConfigInternal (modelTableName @table)
  -- KV connector automatically handles multi-cloud when multiCloudReadEnabled = True:
  -- - Fetches from primary Redis, secondary Redis, and DB in parallel
  -- - Merges and deduplicates results from all sources
  result <- KV.findAllWithKVConnector dbConf' updatedMeshConfig where'
  case result of
    Right res -> do
      fromTTypeRows (modelTableName @table) fromTType res
    Left err -> throwError $ InternalError $ show err

findAllWithOptionsInternal ::
  forall table m r a.
  (BeamTableFlow table m, EsqDBFlow m r) =>
  MeshConfig ->
  (table Identity -> m (Maybe a)) ->
  Where Postgres table ->
  OrderBy table ->
  Maybe Int ->
  Maybe Int ->
  m [a]
findAllWithOptionsInternal updatedMeshConfig fromTType where' orderBy mbLimit mbOffset = profileDb @table "findAllWithOptions" (Just where') $ do
  dbConf' <- getReadDBConfigInternal (modelTableName @table)
  -- KV connector automatically handles multi-cloud when multiCloudReadEnabled = True:
  -- - Fetches from both Redis instances in parallel
  -- - Applies offset/limit after merging and deduplicating
  result <- KV.findAllWithOptionsKVConnector dbConf' updatedMeshConfig where' orderBy mbLimit mbOffset
  case result of
    Right res -> do
      fromTTypeRows (modelTableName @table) fromTType res
    Left err -> throwError $ InternalError $ show err

getReadDBConfigInternal :: (HasCallStack, L.MonadFlow m) => Text -> m (DBConfig Pg)
getReadDBConfigInternal modelName = do
  -- This path never consults ReplicaEnabled, so the dashboard branch mirrors
  -- the logic actually in use here: replica by default, master when the caller
  -- has opened a runInMasterDb scope.
  isDashboard <- inDashboardDb
  if isDashboard
    then do
      isMasterReadEnabled <- L.getOptionLocal MasterReadEnabled
      if isMasterReadEnabled == Just True then getDashboardDbConfig else getDashboardReplicaDbConfig
    else do
      tables <- L.getOption KBT.Tables
      let dbConfig = maybe getReplicaDbConfig (\tables' -> if modelName `elem` tables'.readFromMasterDb then getMasterDBConfig else getReplicaDbConfig) tables
      isMasterReadEnabled <- L.getOptionLocal MasterReadEnabled
      maybe dbConfig (\isMasterReadEnabled' -> if isMasterReadEnabled' then getMasterDBConfig else getReplicaDbConfig) isMasterReadEnabled

updateInternal ::
  forall table m r.
  (BeamTableFlow table m, EsqDBFlow m r) =>
  MeshConfig ->
  [Set Postgres table] ->
  Where Postgres table ->
  m ()
updateInternal updatedMeshConfig setClause whereClause = profileDb @table "update" (Just whereClause) $
  runInMasterRedis $ do
    dbConf <- getMasterDBConfig
    replicaDbConf <- getReplicaDbConfig
    -- KV connector automatically handles multi-cloud when multiCloudReadEnabled = True:
    -- - Fetches from primary Redis, secondary Redis, and DB in parallel
    -- - Updates primary Redis matches in primary Redis
    -- - Updates secondary Redis matches in secondary Redis
    res <- KV.updateAllReturningWithKVConnector dbConf replicaDbConf updatedMeshConfig setClause whereClause
    case res of
      Right res' -> do
        if updatedMeshConfig.meshEnabled && not updatedMeshConfig.kvHardKilled
          then logDebug $ "Updated rows KV: " <> show res'
          else do
            topicName <- getKafkaTopic (modelSchemaName @table) (modelTableName @table)
            let mappings = getMappings res'
            handle (\(e :: SomeException) -> L.logError ("KAFKA_PUSH_FAILED" :: Text) $ "Kafka push error while update:  " <> show e <> "in topic" <> topicName) $
              mapM_ (\object' -> void $ pushToKafka (replaceMappings (toJSON object') mappings) topicName (getKeyForKafka updatedMeshConfig.tableShardModRange $ getLookupKeyByPKey updatedMeshConfig.redisKeyPrefix object')) res'
            logDebug $
              "Updated rows DB: " <> show res'
      Left err -> throwError $ InternalError $ show err

updateOneInternal ::
  forall table m r.
  (BeamTableFlow table m, EsqDBFlow m r) =>
  MeshConfig ->
  [Set Postgres table] ->
  Where Postgres table ->
  m (Maybe (table Identity))
updateOneInternal updatedMeshConfig setClause whereClause = profileDb @table "updateOne" (Just whereClause) $
  runInMasterRedis $ do
    dbConf <- getMasterDBConfig
    replicaDbConf <- getReplicaDbConfig
    -- KV connector automatically handles multi-cloud when multiCloudReadEnabled = True:
    -- - First checks primary Redis, then secondary Redis if not found
    -- - Updates in the Redis instance where data was found
    res <- KV.updateWithKVConnector dbConf replicaDbConf updatedMeshConfig setClause whereClause
    case res of
      Right obj -> do
        if updatedMeshConfig.meshEnabled && not updatedMeshConfig.kvHardKilled
          then logDebug $ "Updated row KV: " <> show obj
          else do
            whenJust obj $ \object' -> do
              topicName <- getKafkaTopic (modelSchemaName @table) (modelTableName @table)
              let newObject = replaceMappings (toJSON object') (getMappings [object'])
              handle (\(e :: SomeException) -> L.logError ("KAFKA_PUSH_FAILED" :: Text) $ "Kafka push error while update: " <> show e <> "in topic" <> topicName) $
                void $ pushToKafka newObject topicName (getKeyForKafka updatedMeshConfig.tableShardModRange $ getLookupKeyByPKey updatedMeshConfig.redisKeyPrefix object')
              logDebug $
                "Updated row DB: " <> show obj
        pure obj
      Left err -> throwError $ InternalError $ show err

createInternal ::
  forall table m r a.
  (BeamTableFlow table m, EsqDBFlow m r) =>
  MeshConfig ->
  (a -> table Identity) ->
  a ->
  m ()
createInternal updatedMeshConfig toTType a = profileDb @table "create" Nothing $ do
  let tType = toTType a
  dbConf' <- getMasterDBConfig
  -- New rows are always created in the local cloud Redis
  -- Secondary Redis is only for read fallback and update routing
  result <- KV.createWoReturingKVConnector dbConf' updatedMeshConfig tType
  case result of
    Right _ -> do
      if updatedMeshConfig.meshEnabled && not updatedMeshConfig.kvHardKilled
        then logDebug $ "Created row in KV: " <> show tType
        else do
          topicName <- getKafkaTopic (modelSchemaName @table) (modelTableName @table)
          let newObject = replaceMappings (toJSON tType) (getMappings [tType])
          handle (\(e :: SomeException) -> L.logError ("KAFKA_PUSH_FAILED" :: Text) $ "Kafka push error while create: " <> show e <> "in topic" <> topicName) $
            void $ pushToKafka newObject topicName (getKeyForKafka updatedMeshConfig.tableShardModRange $ getLookupKeyByPKey updatedMeshConfig.redisKeyPrefix tType)
          logDebug $
            "Created row in DB: " <> show tType
    Left err -> throwError $ InternalError $ show err

deleteInternal ::
  forall table m r.
  (BeamTableFlow table m, EsqDBFlow m r) =>
  MeshConfig ->
  Where Postgres table ->
  m ()
deleteInternal updatedMeshConfig whereClause = profileDb @table "delete" (Just whereClause) $
  runInMasterRedis $ do
    dbConf <- getMasterDBConfig
    -- KV connector automatically handles multi-cloud when multiCloudReadEnabled = True:
    -- - Fetches from both Redis instances and DB in parallel
    -- - Deletes from primary Redis if found there
    -- - Deletes from secondary Redis if found there
    res <- KV.deleteAllReturningWithKVConnector dbConf updatedMeshConfig whereClause
    case res of
      Right _ -> do
        if updatedMeshConfig.meshEnabled && not updatedMeshConfig.kvHardKilled
          then logDebug $ "Deleted rows in KV: " <> show res
          else logDebug $ "Deleted rows in DB: " <> show res
      Left err -> throwError $ InternalError $ show err

-- | Records one logical DB operation for the request's IO profile (no-op when
-- profiling is off): the table and, for reads/updates/deletes, the where clause
-- as @column=#hash@ pairs. The values are hashed (see 'IOP.redactWhere'), never
-- written: they carry ids, tokens and phone numbers. Equal values give equal
-- hashes, so repeated identical queries can still be detected.
profileDb :: forall table m a. BeamTableFlow table m => Text -> Maybe (Where Postgres table) -> m a -> m a
profileDb op mbWhere =
  withIOProfile "db" op $
    modelTableName @table <> maybe "" (\w -> " " <> IOP.redactWhere (getFieldsAndValuesFromClause (meshModelTableEntityDescriptor @table @Postgres) (And w))) mbWhere

logQueryData ::
  (MonadFlow m, EsqDBFlow m r) =>
  Text ->
  Text ->
  Text ->
  Text ->
  Bool ->
  Text ->
  m ()
logQueryData queryType whereClause setClause tableObject kvEnabled table = do
  shouldLogRequestId <- asks (.shouldLogRequestId)
  timestamp <- getCurrentTime
  when shouldLogRequestId $
    fork "ArtData" $ do
      kafkaConn <- L.getOption KBT.KafkaConn
      requestId <- fromMaybe "" <$> asks (.requestId)
      let queryData = A.QueryData {..}
      handle (\(e :: SomeException) -> L.logError ("ART_QUERY_LOG_FAILED" :: Text) $ "Error while logging query data: " <> show e) $ do
        liftIO $ A.pushToKafka kafkaConn (encode def {A.requestId = requestId, A.queryData = Just queryData, A.timestamp = Just timestamp}) "ART-Logs" requestId
