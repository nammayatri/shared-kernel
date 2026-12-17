{-# LANGUAGE BangPatterns #-}

{-
  Copyright 2022-23, Juspay India Pvt Ltd

  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program is

  distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS

  FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of the GNU Affero

  General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Kernel.Storage.Hedis.Queries (module Reexport, module Kernel.Storage.Hedis.Queries) where

import qualified Data.Aeson as Ae
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import Data.Either (partitionEithers)
import Data.Hashable (Hashable, hash)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.List as DL
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import Data.String.Conversions
import Data.Text hiding (any, chunksOf, concat, concatMap, length, map, null, replicate, zip)
import qualified Data.Text as Text
import qualified Data.Time.Clock as Clock
import qualified Data.Vector as V
import Database.Redis (keyToSlot)
import Database.Redis as Reexport
  ( GeoBy (..),
    GeoFrom (..),
    Queued,
    Redis,
    RedisTx,
    Reply,
    TxResult (..),
    XClaimOpts (..),
    XPendingDetailRecord (..),
    XPendingSummaryResponse (..),
    defaultXClaimOpts,
  )
import qualified Database.Redis as Hedis
import qualified Database.Redis.Cluster as Cluster
import qualified EulerHS.Language as L
import EulerHS.Prelude (whenLeft)
import Kernel.Beam.Connection.EnvVars (getRunInMasterCloudRedisCell, getRunInMasterLTSRedisCell)
import Kernel.Prelude
import Kernel.Storage.Hedis.Config
import Kernel.Storage.Hedis.Error
import Kernel.Types.Common
import Kernel.Types.Version (CloudType, localCloudType, masterCloudType)
import Kernel.Utils.DatastoreLatencyCalculator
import qualified Kernel.Utils.Error.Throwing as Error
import Kernel.Utils.Logging

type ExpirationTime = Int

data XReadResponse = XReadResponse
  { stream :: BS.ByteString,
    records :: [StreamsRecord]
  }
  deriving (Show)

data StreamsRecord = StreamsRecord
  { recordId :: BS.ByteString,
    keyValues :: [(BS.ByteString, BS.ByteString)]
  }
  deriving (Show)

convertFromHedisResponse :: Hedis.XReadResponse -> XReadResponse
convertFromHedisResponse hedisResponse =
  XReadResponse
    { stream = Hedis.stream hedisResponse,
      records = map convertFromHedisRecord (Hedis.records hedisResponse)
    }

decodeJSONWithErrorHandler ::
  (FromJSON a, HedisFlow m env, TryException m) =>
  Text ->
  BS.ByteString ->
  m () ->
  m (Maybe a)
decodeJSONWithErrorHandler key bs errorHandler = do
  case Ae.eitherDecode (BSL.fromStrict bs) of
    Left e -> do
      logTagError "REDIS" $ "Decode Failure for key:" <> key <> ", with value:" <> cs bs <> ", error:" <> cs e
      errorHandler
      pure Nothing
    Right a -> do
      pure $ Just a

convertFromHedisRecord :: Hedis.StreamsRecord -> StreamsRecord
convertFromHedisRecord hedisRecord =
  StreamsRecord
    { recordId = Hedis.recordId hedisRecord,
      keyValues = Hedis.keyValues hedisRecord
    }

runHedis ::
  (HedisFlow m env, TryException m) => Redis (Either Reply a) -> m a
runHedis action = do
  eithRes <- runHedisEither action
  Error.fromEitherM (HedisReplyError . show) eithRes

runHedisEither ::
  (HedisFlow m env, TryException m) => Redis (Either Reply a) -> m (Either Reply a)
runHedisEither action = do
  con <- asks (.hedisClusterEnv.hedisConnection)
  liftIO $ Hedis.runRedis con action

runHedisTransaction ::
  (HedisFlow m env, TryException m) => RedisTx (Queued a) -> m a
runHedisTransaction action = do
  con <- asks (.hedisClusterEnv.hedisConnection)
  res <- liftIO . Hedis.runRedis con $ Hedis.multiExec action
  case res of
    TxError err -> Error.throwError $ HedisReplyError err
    TxAborted -> Error.throwError HedisTransactionAborted
    TxSuccess a -> return a

----------------------------------------------------

modifyMasterOnlyConnection :: Hedis.Connection -> Hedis.Connection
modifyMasterOnlyConnection (Hedis.ClusteredConnection connInfo (Cluster.Connection mvar infoMap clusterCfg)) =
  Hedis.ClusteredConnection connInfo (Cluster.Connection mvar infoMap (clusterCfg {Cluster.useMasterOnly = Just True}))
modifyMasterOnlyConnection nonClustered = nonClustered -- If it's NonClusteredConnection, return it unchanged

withMasterRedis ::
  (HedisFlow m env, TryException m) => m f -> m f
withMasterRedis f = do
  local
    ( \env ->
        env
          & field' @"hedisEnv" . field' @"hedisConnection" %~ modifyMasterOnlyConnection
          & field' @"hedisClusterEnv" . field' @"hedisConnection" %~ modifyMasterOnlyConnection
          & field' @"hedisNonCriticalEnv" . field' @"hedisConnection" %~ modifyMasterOnlyConnection
          & field' @"hedisNonCriticalClusterEnv" . field' @"hedisConnection" %~ modifyMasterOnlyConnection
    )
    f

-- Just remove key modifier, so it won't modify the key with app prefixes
withCrossAppRedis ::
  (HedisFlow m env, TryException m) => m f -> m f
withCrossAppRedis f = do
  local (\env -> env & field' @"hedisEnv" . field' @"keyModifier" .~ identity & field' @"hedisClusterEnv" . field' @"keyModifier" .~ identity) f

withNonCriticalCrossAppRedis ::
  (HedisFlow m env, TryException m) => m f -> m f
withNonCriticalCrossAppRedis f =
  local
    ( \env ->
        env
          & field' @"hedisEnv" .~ (env.hedisNonCriticalEnv & field' @"keyModifier" .~ identity)
          & field' @"hedisClusterEnv" .~ (env.hedisNonCriticalClusterEnv & field' @"keyModifier" .~ identity)
    )
    f

withNonCriticalRedis ::
  (HedisFlow m env, TryException m) => m f -> m f
withNonCriticalRedis f = do
  local (\env -> env & field' @"hedisEnv" .~ env.hedisNonCriticalEnv & field' @"hedisClusterEnv" .~ env.hedisNonCriticalClusterEnv) f

masterEnvFrom :: [(CloudType, HedisEnv)] -> Maybe HedisEnv
masterEnvFrom envs = masterCloudType >>= \cloud -> lookup cloud envs

withCloudRedisEnv ::
  (HedisFlowEnv env) =>
  HedisEnv ->
  env ->
  env
withCloudRedisEnv cloudEnv env =
  env
    & field' @"hedisEnv" .~ cloudEnv
    & field' @"hedisClusterEnv" .~ cloudEnv
    & field' @"hedisNonCriticalEnv" .~ cloudEnv
    & field' @"hedisNonCriticalClusterEnv" .~ cloudEnv

withLTSCloudEnv :: (HedisFlowEnv env) => HedisEnv -> env -> env
withLTSCloudEnv cloudEnv env =
  env
    & field' @"hedisEnv" .~ cloudEnv
    & field' @"hedisClusterEnv" .~ cloudEnv

peerHedisEnvs :: (HedisFlow m env) => m [HedisEnv]
peerHedisEnvs = map snd <$> asks (.peerHedisClusterEnvs)

type MultiCloudRedisFlow m env = (HedisFlow m env, TryException m)

forkOnPeerRedis ::
  (MultiCloudRedisFlow m env) => m a -> m [(CloudType, m (Either Text a))]
forkOnPeerRedis action = do
  peers <- asks (.peerHedisClusterEnvs)
  forM peers $ \(cloud, cloudEnv) ->
    (cloud,) <$> forkPeer "runOnPeerRedis" (local (withCloudRedisEnv cloudEnv) action)

awaitPeerRedis :: (MultiCloudRedisFlow m env) => Text -> [(CloudType, m (Either Text a))] -> m [a]
awaitPeerRedis label handles =
  fmap catMaybes . forM handles $ \(cloud, await') ->
    await' >>= \case
      Right result -> pure (Just result)
      Left err -> do
        logError $ "MULTI_CLOUD_REDIS: Peer " <> label <> " failed for " <> show cloud <> " " <> show err
        pure Nothing

runOnAllPeerRedis :: (MultiCloudRedisFlow m env) => Text -> m a -> m [a]
runOnAllPeerRedis label action = forkOnPeerRedis action >>= awaitPeerRedis label

runInMultiCloudRedisMaybeResult ::
  (MultiCloudRedisFlow m env) => m (Maybe a) -> m (Maybe a)
runInMultiCloudRedisMaybeResult action = do
  localResult <- action
  peerEnvs <- peerHedisEnvs
  case localResult of
    Nothing | not (null peerEnvs) -> do
      logWarning "MULTI_CLOUD_REDIS: Local cloud returned Nothing, trying peer clouds in parallel"
      peerResults <- runOnAllPeerRedis "read" action
      pure $ listToMaybe (catMaybes peerResults)
    _ -> pure localResult

runInMultiCloudRedisWrite ::
  (MultiCloudRedisFlow m env) => m a -> m a
runInMultiCloudRedisWrite action = do
  peerEnvs <- peerHedisEnvs
  if null peerEnvs
    then action
    else do
      peerAwaitables <- forkOnPeerRedis action
      localResult <- action
      void $ awaitPeerRedis "write" peerAwaitables
      pure localResult

runInMultiCloudRedisForList ::
  (MultiCloudRedisFlow m env) => m [a] -> m [a]
runInMultiCloudRedisForList action = do
  localResult <- action
  peerEnvs <- peerHedisEnvs
  case localResult of
    [] | not (null peerEnvs) -> do
      logInfo "MULTI_CLOUD_REDIS: Local cloud returned empty list, trying peer clouds in parallel"
      peerResults <- runOnAllPeerRedis "read" action
      pure $ fromMaybe [] (listToMaybe (Kernel.Prelude.filter (not . null) peerResults))
    _ -> pure localResult

runInMasterCloudRedisCell ::
  (HedisFlow m env, TryException m) => m f -> m f
runInMasterCloudRedisCell f = do
  shouldRunInMasterCloudRedisCell <- liftIO getRunInMasterCloudRedisCell
  if shouldRunInMasterCloudRedisCell && localCloudType /= masterCloudType
    then do
      mbMasterEnv <- masterEnvFrom <$> asks (.peerHedisClusterEnvs)
      case mbMasterEnv of
        Nothing -> do logError "MASTER_CLOUD_REDIS_CELL: No master cloud environment found using local"; f
        Just masterEnv -> local (withCloudRedisEnv masterEnv) f
    else f

runInMasterCloudRedisCellWithCrossAppRedis ::
  (HedisFlow m env, TryException m) => m f -> m f
runInMasterCloudRedisCellWithCrossAppRedis f =
  runInMasterCloudRedisCell $ withCrossAppRedis f

runInMasterLTSRedisCell ::
  (HedisFlow m env, TryException m, HasField "peerLTSHedisEnvs" env [(CloudType, HedisEnv)]) => m f -> m f
runInMasterLTSRedisCell f = do
  shouldRunInMasterLTSRedisCell <- liftIO getRunInMasterLTSRedisCell
  logInfo $ "LTS_REDIS_ROUTING: RUN_IN_MASTER_LTS_REDIS_CELL=" <> show shouldRunInMasterLTSRedisCell
  if shouldRunInMasterLTSRedisCell && localCloudType /= masterCloudType
    then do
      mbMasterEnv <- masterEnvFrom <$> asks (.peerLTSHedisEnvs)
      case mbMasterEnv of
        Nothing -> do
          logError "LTS_REDIS_ROUTING: No master cloud LTS Redis configured! Using local LTS Redis (may have no data)"
          f
        Just masterEnv -> do
          logInfo "LTS_REDIS_ROUTING: Switching to the master cloud LTS Redis"
          local (withLTSCloudEnv masterEnv) f
    else do
      logInfo "LTS_REDIS_ROUTING: Using local LTS Redis (current deployment Redis)"
      f

runInMultiCloudLTSRedisForList ::
  (HedisLTSFlow m env, TryException m) =>
  m [a] ->
  m [a]
runInMultiCloudLTSRedisForList action = do
  ltsEnv <- asks (.ltsHedisEnv)
  runInMultiCloudLTSRedisForListWith ltsEnv action

runInMultiCloudLTSRedisForListFromReplica ::
  (HedisLTSFlow m env, TryException m) =>
  m [a] ->
  m [a]
runInMultiCloudLTSRedisForListFromReplica action = do
  readEnv <- ltsReadEnv
  runInMultiCloudLTSRedisForListWith readEnv action

runInMultiCloudLTSRedisForListWith ::
  (HedisLTSFlow m env, TryException m) =>
  HedisEnv ->
  m [a] ->
  m [a]
runInMultiCloudLTSRedisForListWith localEnv action = do
  localResult <- local (withLTSCloudEnv localEnv) action
  peers <- asks (.peerLTSHedisEnvs)
  case localResult of
    [] | not (null peers) -> do
      logInfo "MULTI_CLOUD_LTS: Local cloud returned empty, trying peer clouds in parallel"
      peerResults <- runOnAllPeerLTSRedis action
      pure $ fromMaybe [] (listToMaybe (Kernel.Prelude.filter (not . null) peerResults))
    _ -> pure localResult

runInMultiCloudLTSRedisForMaybeList ::
  (HedisLTSFlow m env, TryException m) =>
  m [Maybe a] ->
  m [Maybe a]
runInMultiCloudLTSRedisForMaybeList action = do
  ltsEnv <- asks (.ltsHedisEnv)
  runInMultiCloudLTSRedisForMaybeListWith ltsEnv action

runInMultiCloudLTSRedisForMaybeListFromReplica ::
  (HedisLTSFlow m env, TryException m) =>
  m [Maybe a] ->
  m [Maybe a]
runInMultiCloudLTSRedisForMaybeListFromReplica action = do
  readEnv <- ltsReadEnv
  runInMultiCloudLTSRedisForMaybeListWith readEnv action

runInMultiCloudLTSRedisForMaybeListWith ::
  (HedisLTSFlow m env, TryException m) =>
  HedisEnv ->
  m [Maybe a] ->
  m [Maybe a]
runInMultiCloudLTSRedisForMaybeListWith localEnv action = do
  localResult <- local (withLTSCloudEnv localEnv) action
  peers <- asks (.peerLTSHedisEnvs)
  if not (null localResult) && Kernel.Prelude.all isNothing localResult && not (null peers)
    then do
      logInfo "MULTI_CLOUD_LTS: Local cloud returned all Nothing, trying peer clouds in parallel"
      peerResults <- runOnAllPeerLTSRedis action
      pure $ fromMaybe localResult (listToMaybe (Kernel.Prelude.filter (not . Kernel.Prelude.all isNothing) peerResults))
    else pure localResult

withLTSRedis ::
  (HedisFlow m env, TryException m, HasField "ltsHedisEnv" env HedisEnv) => m f -> m f
withLTSRedis f =
  local (\env -> env & field' @"hedisEnv" .~ env.ltsHedisEnv & field' @"hedisClusterEnv" .~ env.ltsHedisEnv) f

ltsReadEnv ::
  (HedisFlow m env, HasField "ltsHedisEnv" env HedisEnv, HasField "ltsReplicaHedisEnv" env (Maybe HedisEnv)) => m HedisEnv
ltsReadEnv =
  asks (.ltsReplicaHedisEnv) >>= \case
    Just replicaEnv -> pure replicaEnv
    Nothing -> asks (.ltsHedisEnv)

withLTSReplicaRedis ::
  (HedisFlow m env, TryException m, HasField "ltsHedisEnv" env HedisEnv, HasField "ltsReplicaHedisEnv" env (Maybe HedisEnv)) => m f -> m f
withLTSReplicaRedis f = do
  readEnv <- ltsReadEnv
  local (\env -> env & field' @"hedisEnv" .~ readEnv & field' @"hedisClusterEnv" .~ readEnv) f

withPeerLTSRedis ::
  (HedisFlow m env, TryException m, HasField "ltsHedisEnv" env HedisEnv, HasField "peerLTSHedisEnvs" env [(CloudType, HedisEnv)]) => Maybe CloudType -> m f -> m f
withPeerLTSRedis mbCloud f
  | isJust mbCloud && mbCloud == localCloudType = withLTSRedis f
  | otherwise = do
    peers <- asks (.peerLTSHedisEnvs)
    case mbCloud >>= (`lookup` peers) of
      Nothing -> do
        logError $ "LTS_REDIS: No LTS Redis configured for cloud " <> show mbCloud <> ", falling back to local LTS"
        withLTSRedis f
      Just cloudEnv -> local (withLTSCloudEnv cloudEnv) f

runOnAllPeerLTSRedis ::
  (HedisFlow m env, TryException m, HasField "peerLTSHedisEnvs" env [(CloudType, HedisEnv)]) => m a -> m [a]
runOnAllPeerLTSRedis action = do
  peers <- asks (.peerLTSHedisEnvs)
  handles <- forM peers $ \(cloud, cloudEnv) ->
    (cloud,) <$> forkPeer "runOnAllPeerLTSRedis" (local (withLTSCloudEnv cloudEnv) action)
  fmap catMaybes . forM handles $ \(cloud, await') ->
    await' >>= \case
      Right result -> pure (Just result)
      Left err -> do
        logError $ "LTS_REDIS: Peer read failed for " <> show cloud <> " " <> show err
        pure Nothing

buildKey :: (HedisFlow m env, TryException m) => Text -> m BS.ByteString
buildKey key = do
  keyModifier <- asks (.hedisEnv.keyModifier)
  return . cs $ keyModifier key

runWithPrefixEither :: (HedisFlow m env, TryException m) => Text -> (BS.ByteString -> Redis (Either Reply a)) -> m (Either Reply a)
runWithPrefixEither key action = do
  prefKey <- buildKey key
  runHedisEither $ action prefKey

runWithPrefix :: (HedisFlow m env, TryException m) => Text -> (BS.ByteString -> Redis (Either Reply a)) -> m a
runWithPrefix key action = do
  prefKey <- buildKey key
  runHedis $ action prefKey

runWithPrefix_ :: (HedisFlow m env, TryException m) => Text -> (BS.ByteString -> Redis (Either Reply a)) -> m ()
runWithPrefix_ key action = void $ runWithPrefix key action

runWithPrefix'_ :: (HedisFlow m env, TryException m) => Text -> (BS.ByteString -> Redis (Either Reply a)) -> m ()
runWithPrefix'_ key action = void $ runWithPrefix' key action

runWithPrefix' :: (HedisFlow m env, TryException m) => Text -> (BS.ByteString -> Redis (Either Reply a)) -> m a
runWithPrefix' key action = do
  prefKey <- buildKey key
  runHedis' $ action prefKey

runHedisTransaction' ::
  (HedisFlow m env, TryException m) => RedisTx (Queued a) -> m a
runHedisTransaction' action = do
  con <- asks (.hedisEnv.hedisConnection)
  res <- liftIO . Hedis.runRedis con $ Hedis.multiExec action
  case res of
    TxError err -> Error.throwError $ HedisReplyError err
    TxAborted -> Error.throwError HedisTransactionAborted
    TxSuccess a -> return a

runHedis' ::
  (HedisFlow m env, TryException m) => Redis (Either Reply a) -> m a
runHedis' action = do
  eithRes <- runHedisEither' action
  Error.fromEitherM (HedisReplyError . show) eithRes

runHedisEither' ::
  (HedisFlow m env, TryException m) => Redis (Either Reply a) -> m (Either Reply a)
runHedisEither' action = do
  con <- asks (.hedisEnv.hedisConnection)
  liftIO $ Hedis.runRedis con action

tryGetFromStandalone :: (HedisFlow m env, TryException m) => Text -> m (Maybe BS.ByteString)
tryGetFromStandalone key = withLogTag "STANDALONE" $ do
  eitherMaybeBS <- withTimeRedis "RedisStandalone" "get" $ withTryCatch "tryGetFromStandalone" (runWithPrefix' key Hedis.get)
  case eitherMaybeBS of
    Left err -> logTagInfo "ERROR_WHILE_GET" (show err) $> Nothing
    Right maybeBS -> pure maybeBS

tryGetFromCluster :: (HedisFlow m env, TryException m) => Text -> m (Maybe BS.ByteString)
tryGetFromCluster key = withLogTag "CLUSTER" $ do
  eitherMaybeBS <- withTimeRedis "RedisCluster" "get" $ withTryCatch "tryGetFromCluster" (runWithPrefix key Hedis.get)
  case eitherMaybeBS of
    Left err -> logTagInfo "ERROR_WHILE_GET" (show err) $> Nothing
    Right maybeBS -> pure maybeBS

getImpl :: (FromJSON a, HedisFlow m env, TryException m) => (BS.ByteString -> m (Maybe a)) -> Text -> m (Maybe a)
getImpl decodeResult key = withLogTag "Redis" $ do
  res <- tryGetFromCluster key
  case res of
    Nothing -> do
      migrating <- asks (.hedisMigrationStage)
      if migrating
        then do
          res' <- tryGetFromStandalone key
          maybe (pure Nothing) decodeResult res'
        else pure Nothing
    Just res' -> decodeResult res'

get :: (FromJSON a, HedisFlow m env, TryException m) => Text -> m (Maybe a)
get = safeGet

get' ::
  (FromJSON a, HedisFlow m env, TryException m) => Text -> m () -> m (Maybe a)
get' key decodeErrHandler = getImpl decodeResult key
  where
    decodeResult bs = decodeJSONWithErrorHandler key bs decodeErrHandler

safeGet ::
  (FromJSON a, HedisFlow m env, TryException m) => Text -> m (Maybe a)
safeGet key = get' key (del key)

-- | Hard cap on concurrent forks so a request with keys spanning many slots
-- can't unbounded-fan-out into a fork storm.
clusterMGetForkLimit :: Int
clusterMGetForkLimit = 32

runPipelined ::
  (HedisFlow m env, TryException m) =>
  Text ->
  (a -> Redis (Either Reply b)) ->
  [a] ->
  m (Either SomeException [Either Reply b])
runPipelined _ _ [] = pure (Right [])
runPipelined opName command items =
  withTimeRedis "RedisCluster" opName . withTryCatch opName . runHedis $ do
    replies <- mapM command items
    traverse_ (\reply -> reply `seq` pure ()) replies
    pure (Right replies)

runPipelinedByKey ::
  (HedisFlow m env, TryException m) =>
  Text ->
  (BS.ByteString -> Redis (Either Reply a)) ->
  [Text] ->
  m [Maybe a]
runPipelinedByKey opName command keys = do
  prefKeys <- mapM buildKey keys
  result <- runPipelined opName command prefKeys
  pure $ case result of
    Right replies | length replies == length keys -> either (const Nothing) Just <$> replies
    _ -> Nothing <$ keys

mGetClusterRaw ::
  (HedisFlow m env, TryException m) =>
  [Text] ->
  m (V.Vector (Maybe BS.ByteString))
mGetClusterRaw [] = pure V.empty
mGetClusterRaw keys = withLogTag "CLUSTER" $ do
  let !nKeys = length keys
  prefKeys <- mapM buildKey keys
  let !groups =
        IntMap.elems $
          IntMap.fromListWith
            (<>)
            [(fromEnum (keyToSlot pk), NE.singleton (i, pk)) | (i, pk) <- zip [0 ..] prefKeys]
  result <- runPipelined "mGetCluster" (Hedis.mget . NE.toList . fmap snd) groups
  case result of
    Left exc -> do
      logTagError "ERROR_WHILE_MGET" $ "Cluster MGET pipeline threw: " <> show exc
      pure $ V.replicate nKeys Nothing
    Right replies -> do
      aligned <- forM (DL.zip groups replies) $ \(grp, reply) -> case reply of
        Left err -> do
          logTagError "ERROR_WHILE_MGET" $ "Cluster MGET failed: " <> show err
          pure []
        Right found -> pure $ DL.zip (NE.toList (fst <$> grp)) found
      pure $! V.replicate nKeys Nothing V.// concat aligned

-- | Cluster MGET returning just the decoded values that were found. No
-- order guarantee on the output. Decode failures are logged and dropped.
mGetCluster ::
  (FromJSON a, HedisFlow m env, TryException m) =>
  [Text] ->
  m [a]
mGetCluster keys = do
  raw <- mGetClusterRaw keys
  catMaybes . V.toList <$> V.mapM decodeBytesLogging raw

-- | Cluster MGET returning (key, value) pairs in input-key order. Decode
-- failures are logged (with the offending key) and dropped; the key is
-- left in Redis for the writer to fix or overwrite.
mGetClusterWithKeys ::
  (FromJSON a, HedisFlow m env, TryException m) =>
  [Text] ->
  m [(Text, a)]
mGetClusterWithKeys keys = do
  raw <- mGetClusterRaw keys
  catMaybes . V.toList
    <$> V.zipWithM decodeKeyedPair (V.fromList keys) raw

-- | Internal: standalone MGET returning a Vector aligned by input index.
-- Hits → @Just bs@; misses and Redis errors → @Nothing@.
mGetStandaloneRaw ::
  (HedisFlow m env, TryException m) =>
  [Text] ->
  m (V.Vector (Maybe BS.ByteString))
mGetStandaloneRaw [] = pure V.empty
mGetStandaloneRaw keys = withLogTag "STANDALONE" $ do
  let !nKeys = length keys
  prefKeys <- mapM buildKey keys
  result <-
    withTimeRedis "RedisStandalone" "mget" $
      withTryCatch "mGetStandalone" $
        runHedisEither' $ Hedis.mget prefKeys
  case result of
    Left exc -> do
      logTagError "ERROR_WHILE_MGET" $ "Standalone MGET threw: " <> show exc
      pure $ V.replicate nKeys Nothing
    Right (Left reply) -> do
      logTagError "ERROR_WHILE_MGET" $ "Standalone MGET failed: " <> show reply
      pure $ V.replicate nKeys Nothing
    Right (Right listBS) ->
      pure $ V.fromList listBS

-- | Standalone MGET returning just the decoded values that were found.
mGetStandalone :: (FromJSON a, HedisFlow m env, TryException m) => [Text] -> m [a]
mGetStandalone keys = do
  raw <- mGetStandaloneRaw keys
  catMaybes . V.toList <$> V.mapM decodeBytesLogging raw

-- | Standalone MGET returning (key, value) pairs in input-key order. Decode
-- failures are logged (with the offending key) and dropped.
mGetStandaloneWithKeys ::
  (FromJSON a, HedisFlow m env, TryException m) =>
  [Text] ->
  m [(Text, a)]
mGetStandaloneWithKeys keys = do
  raw <- mGetStandaloneRaw keys
  catMaybes . V.toList
    <$> V.zipWithM decodeKeyedPair (V.fromList keys) raw

-- | Decode raw bytes; on failure log and return Nothing. Used by the
-- values-only paths where the key isn't tracked.
decodeBytesLogging ::
  (FromJSON a, HedisFlow m env, TryException m) =>
  Maybe BS.ByteString ->
  m (Maybe a)
decodeBytesLogging Nothing = pure Nothing
decodeBytesLogging (Just bs) = case Ae.eitherDecode (BSL.fromStrict bs) of
  Right v -> pure (Just v)
  Left e -> do
    logTagError "REDIS" $ "MGet decode failure: " <> cs e
    pure Nothing

-- | Decode bytes paired with their originating key. On bad JSON, log with the
-- key for traceability and drop the entry — does NOT delete the key from Redis.
decodeKeyedPair ::
  (FromJSON a, HedisFlow m env, TryException m) =>
  Text ->
  Maybe BS.ByteString ->
  m (Maybe (Text, a))
decodeKeyedPair _ Nothing = pure Nothing
decodeKeyedPair k (Just bs) = case Ae.eitherDecode (BSL.fromStrict bs) of
  Right v -> pure (Just (k, v))
  Left e -> do
    logTagError "REDIS" $ "MGet decode failure for key " <> k <> ": " <> cs e
    pure Nothing

decodeMGetResult ::
  (FromJSON a, HedisFlow m env, TryException m) =>
  Text ->
  Maybe BS.ByteString ->
  m (Maybe a)
decodeMGetResult _ Nothing = pure Nothing
decodeMGetResult key (Just bs) = decodeJSONWithErrorHandler key bs (del key)

set ::
  (ToJSON a, HedisFlow m env, TryException m) => Text -> a -> m ()
set key val = withLogTag "Redis" $ do
  migrating <- asks (.hedisMigrationStage)
  if migrating
    then do
      res <- withTimeRedis "RedisStandalone" "set" $ withTryCatch "set" (runWithPrefix'_ key $ \prefKey -> Hedis.set prefKey $ BSL.toStrict $ Ae.encode val)
      whenLeft res (\err -> withLogTag "STANDALONE" $ logTagInfo "FAILED_TO_SET" $ show err)
    else pure ()
  res <- withTimeRedis "RedisCluster" "set" $ withTryCatch "set" (runWithPrefix_ key $ \prefKey -> Hedis.set prefKey $ BSL.toStrict $ Ae.encode val)
  whenLeft res (\err -> withLogTag "CLUSTER" $ logTagInfo "FAILED_TO_SET" $ show err)

setExp ::
  (ToJSON a, HedisFlow m env, TryException m) => Text -> a -> ExpirationTime -> m ()
setExp key val expirationTime = withTimeRedis "Redis" "setExp" . withLogTag "Redis" $ do
  prefKey <- buildKey key
  migrating <- asks (.hedisMigrationStage)
  if migrating
    then do
      standaloneRes <-
        withTimeRedis "RedisStandalone" "setExp" $
          withTryCatch "setExp" $ do
            void . runHedisTransaction' $ do
              void . Hedis.set prefKey $ BSL.toStrict $ Ae.encode val
              Hedis.expire prefKey (toInteger expirationTime)
      whenLeft standaloneRes (\err -> withLogTag "STANDALONE" $ logTagInfo "FAILED_TO_SETEXP" $ show err)
    else pure ()
  clusterRes <-
    withTimeRedis "RedisCluster" "setExp" $
      withTryCatch "setExp" $ do
        void . runHedisTransaction $ do
          void . Hedis.set prefKey $ BSL.toStrict $ Ae.encode val
          Hedis.expire prefKey (toInteger expirationTime)
  whenLeft clusterRes (\err -> withLogTag "CLUSTER" $ logTagInfo "FAILED_TO_SETEXP" $ show err)

setNx ::
  (ToJSON a, HedisFlow m env, TryException m) => Text -> a -> m Bool
setNx key val = withLogTag "Redis" $ do
  migrating <- asks (.hedisMigrationStage)
  writtenInStandalone <-
    if migrating
      then do
        standaloneRes <- withTimeRedis "RedisStandalone" "setNx" $ withTryCatch "setNx" $ runWithPrefix' key $ \prefKey -> Hedis.setnx prefKey $ BSL.toStrict $ Ae.encode val
        case standaloneRes of
          Left err -> withLogTag "STANDALONE" (logTagInfo "FAILED_TO_SETNX" $ show err) $> False
          Right res -> pure res
      else pure False
  clusterRes <- withTimeRedis "RedisCluster" "setNx" $ withTryCatch "setNx" $ runWithPrefix key $ \prefKey -> Hedis.setnx prefKey $ BSL.toStrict $ Ae.encode val
  case clusterRes of
    Left err -> withLogTag "CLUSTER" (logTagInfo "FAILED_TO_SETNX" $ show err) $> (writtenInStandalone || False)
    Right res -> pure $ writtenInStandalone || res

del :: (HedisFlow m env, TryException m) => Text -> m ()
del key = withLogTag "Redis" do
  migrating <- asks (.hedisMigrationStage)
  if migrating
    then do
      res <- withTimeRedis "RedisStandalone" "del" $ withTryCatch "del" (runWithPrefix'_ key $ \prefKey -> Hedis.del [prefKey])
      whenLeft res (\err -> withLogTag "STANDALONE" $ logTagInfo "FAILED_TO_DELETE" $ show err)
    else pure ()
  res <- withTimeRedis "RedisCluster" "del" $ withTryCatch "del" (runWithPrefix_ key $ \prefKey -> Hedis.del [prefKey])
  whenLeft res (\err -> withLogTag "CLUSTER" $ logTagInfo "FAILED_TO_DELETE" $ show err)

-- | Delete multiple keys from standalone Redis in a single DEL call.
delStandalone :: (HedisFlow m env, TryException m) => [Text] -> m ()
delStandalone [] = pure ()
delStandalone keys = withLogTag "STANDALONE" $ do
  prefKeys <- mapM buildKey keys
  res <-
    withTimeRedis "RedisStandalone" "del" $
      withTryCatch "delStandalone" $
        runHedisEither' $ Hedis.del prefKeys
  case res of
    Left exc -> logTagError "FAILED_TO_DELETE" $ "Standalone DEL threw: " <> show exc
    Right (Left reply) -> logTagError "FAILED_TO_DELETE" $ "Standalone DEL failed: " <> show reply
    Right (Right _) -> pure ()

rPushExp :: (HedisFlow m env, TryException m, ToJSON a) => Text -> [a] -> ExpirationTime -> m ()
rPushExp key list ex = withLogTag "Redis" $ do
  prefKey <- buildKey key
  unless (null list) $ do
    migrating <- asks (.hedisMigrationStage)
    if migrating
      then do
        standaloneRes <-
          withTimeRedis "RedisStandalone" "rPushExp" $ do
            withTryCatch "rPushExp" $ do
              void . runHedisTransaction' $ do
                void . Hedis.rpush prefKey $ map (BSL.toStrict . Ae.encode) list
                Hedis.expire prefKey (toInteger ex)
        whenLeft standaloneRes (\err -> withLogTag "STANDALONE" $ logTagInfo "FAILED_TO_PUSHEXP" $ show err)
      else pure ()
    clusterRes <-
      withTimeRedis "RedisCluster" "rPushExp" $ do
        withTryCatch "rPushExp" $ do
          void . runHedisTransaction $ do
            void . Hedis.rpush prefKey $ map (BSL.toStrict . Ae.encode) list
            Hedis.expire prefKey (toInteger ex)
    whenLeft clusterRes (\err -> withLogTag "CLUSTER" $ logTagInfo "FAILED_TO_PUSHEXP" $ show err)

lPush :: (HedisFlow m env, TryException m, ToJSON a) => Text -> NonEmpty a -> m ()
lPush key list = withTimeRedis "RedisCluster" "lPush" . runWithPrefix_ key $ \prefKey ->
  Hedis.lpush prefKey $ map (BSL.toStrict . Ae.encode) (toList list)

rPush :: (HedisFlow m env, TryException m, ToJSON a) => Text -> NonEmpty a -> m ()
rPush key list = withTimeRedis "RedisCluster" "rPush" . runWithPrefix_ key $ \prefKey ->
  Hedis.rpush prefKey $ map (BSL.toStrict . Ae.encode) (toList list)

rPop :: (HedisFlow m env, TryException m, FromJSON a) => Text -> m (Maybe a)
rPop key = withTimeRedis "RedisCluster" "rPop" $ do
  res <- runWithPrefix key $ \prefKey -> Hedis.rpop prefKey
  pure $ Ae.decode . BSL.fromStrict =<< res

lTrim :: (HedisFlow m env, TryException m) => Text -> Integer -> Integer -> m ()
lTrim key start stop = withTimeRedis "RedisCluster" "lTrim" . runWithPrefix_ key $ \prefKey ->
  Hedis.ltrim prefKey start stop

clearList :: (HedisFlow m env, TryException m) => Text -> m ()
clearList key = lTrim key 2 1

lLen :: (HedisFlow m env, TryException m) => Text -> m Integer
lLen key = withTimeRedis "RedisCluster" "lLen" $ runWithPrefix key Hedis.llen

lRange :: (HedisFlow m env, TryException m, FromJSON a) => Text -> Integer -> Integer -> m [a]
lRange key start stop = withTimeRedis "RedisCluster" "lRange" $ do
  res <- runWithPrefix key $ \prefKey ->
    Hedis.lrange prefKey start stop
  mapM (\a -> Error.fromMaybeM (HedisDecodeError $ cs a) . Ae.decode $ cs a) res

getList :: (HedisFlow m env, TryException m, FromJSON a) => Text -> m [a]
getList key = lRange key 0 (-1)

incr :: (HedisFlow m env, TryException m) => Text -> m Integer
incr key = withTimeRedis "RedisCluster" "incr" $ runWithPrefix key Hedis.incr

incrby :: (HedisFlow m env, TryException m) => Text -> Integer -> m Integer
incrby key val = withTimeRedis "RedisCluster" "incrBy" $ runWithPrefix key $ flip Hedis.incrby val

decr :: (HedisFlow m env, TryException m) => Text -> m Integer
decr key = withTimeRedis "RedisCluster" "decr" $ runWithPrefix key Hedis.decr

decrby :: (HedisFlow m env, TryException m) => Text -> Integer -> m Integer
decrby key val = withTimeRedis "RedisCluster" "decrBy" $ runWithPrefix key $ flip Hedis.decrby val

incrByFloat :: (HedisFlow m env, TryException m) => Text -> Double -> m Double
incrByFloat key toAdd = withTimeRedis "RedisCluster" "incrByFloat" . runWithPrefix key $ \prefKey ->
  Hedis.incrbyfloat prefKey toAdd

expire :: (HedisFlow m env, TryException m) => Text -> ExpirationTime -> m ()
expire key expirationTime = do
  migrating <- asks (.hedisMigrationStage)
  when migrating . withTimeRedis "RedisStandalone" "expire" . runWithPrefix'_ key $ \prefKey -> Hedis.expire prefKey (toInteger expirationTime)
  withTimeRedis "RedisCluster" "expire" . runWithPrefix_ key $ \prefKey -> Hedis.expire prefKey (toInteger expirationTime)

setNxExpire :: (ToJSON a, HedisFlow m env, TryException m) => Text -> ExpirationTime -> a -> m Bool
setNxExpire key expirationTime val = withTimeRedis "RedisCluster" "setNxExpire" $ do
  eithRes <- runWithPrefixEither key $ \prefKey ->
    Hedis.setOpts prefKey (cs $ Ae.encode val) $
      Hedis.SetOpts (Just $ toInteger expirationTime) Nothing (Just Hedis.Nx)
  pure $ case eithRes of
    Right Hedis.Ok -> True
    _ -> False

decrIfExist :: (HedisFlow m env, TryException m) => Text -> m Integer
decrIfExist key = do
  res <- withTimeRedis "RedisCluster" "decrIfExist" $
    runWithPrefix key $ \prefKey ->
      Hedis.eval
        "if tonumber(redis.call('GET', KEYS[1]) or '0') > 0 then return redis.call('DECR', KEYS[1]) else return nil end"
        [prefKey]
        []
  case res of
    Just (Hedis.Integer i) -> pure i
    _ -> pure (-1)

zAddIfPossibleScript :: String
zAddIfPossibleScript =
  "if redis.call('ZCOUNT', KEYS[1], ARGV[1], ARGV[2]) < tonumber(ARGV[3]) then "
    ++ "redis.call('ZADD', KEYS[1], ARGV[2], ARGV[4]); return 1 "
    ++ "else return 0 end"

zAddIfPossibleArgs :: (Text, Double) -> Int -> Double -> [BS.ByteString]
zAddIfPossibleArgs (member, score) maxSize fromScore = [cs (show fromScore :: String), cs (show score :: String), cs (show maxSize :: String), cs member]

zAddIfPossible :: (HedisFlow m env, TryException m) => Text -> (Text, Double) -> Int -> Double -> m Integer
zAddIfPossible key (member, score) maxSize fromScore = do
  result <- withTimeRedis "RedisCluster" "zAddIfPossible" $
    runWithPrefix key $ \prefKey ->
      Hedis.eval (cs zAddIfPossibleScript) [prefKey] (zAddIfPossibleArgs (member, score) maxSize fromScore)

  case result of
    Just (Hedis.Integer i) -> pure i
    _ -> pure (-1)

zAddIfPossibleMany :: (HedisFlow m env, TryException m) => [Text] -> (Text, Double) -> Int -> Double -> m [Integer]
zAddIfPossibleMany keys (member, score) maxSize fromScore =
  map (fromMaybe (-1))
    <$> runPipelinedByKey "zAddIfPossibleMany" (\prefKey -> Hedis.eval (cs zAddIfPossibleScript) [prefKey] (zAddIfPossibleArgs (member, score) maxSize fromScore)) keys

tryLockRedis :: (HedisFlow m env, TryException m) => Text -> ExpirationTime -> m Bool
tryLockRedis key timeout = setNxExpire (buildLockResourceName key) timeout ()

unlockRedis :: (HedisFlow m env, TryException m) => Text -> m ()
unlockRedis key = void . del $ buildLockResourceName key

whenWithLockRedis :: (HedisFlow m env, TryException m, MonadMask m) => Text -> ExpirationTime -> m () -> m ()
whenWithLockRedis key timeout func = do
  whenM (tryLockRedis key timeout) $ do
    finally func $ unlockRedis key

whenWithLockRedisAndReturnValue :: (HedisFlow m env, TryException m, MonadMask m) => Text -> ExpirationTime -> m a -> m (Either () a)
whenWithLockRedisAndReturnValue key timeout func = do
  locked <- tryLockRedis key timeout
  if locked
    then do
      res <- finally func $ unlockRedis key
      return $ Right res
    else return $ Left ()

withWaitAndLockRedis :: (HedisFlow m env, TryException m, MonadMask m) => Text -> ExpirationTime -> Int -> m a -> m a
withWaitAndLockRedis key timeout delay func = do
  getLock
  finally func (unlockRedis key)
  where
    getLock = do
      lockAvailable <- tryLockRedis key timeout
      unless lockAvailable $ do
        threadDelay delay
        getLock

-- | Like 'withWaitAndLockRedis' but gives up waiting once @waitTimeout@ seconds have passed
-- (tracked with the local clock). Same contract as the old 'withWaitOnLockRedisWithExpiry':
-- after the deadline the lock is tried one last time and, if still contended, @func@ is skipped.
-- @delay@ is in microseconds and is only slept when the lock is contended.
withWaitAndLockRedisWithTimeout :: (HedisFlow m env, TryException m, MonadMask m) => Text -> ExpirationTime -> ExpirationTime -> Int -> m () -> m ()
withWaitAndLockRedisWithTimeout key timeout waitTimeout delay func = do
  startTime <- liftIO Clock.getCurrentTime
  acquired <- getLock startTime
  when acquired $ finally func (unlockRedis key)
  where
    getLock startTime = do
      lockAvailable <- tryLockRedis key timeout
      if lockAvailable
        then pure True
        else do
          now <- liftIO Clock.getCurrentTime
          if Clock.diffUTCTime now startTime >= fromIntegral waitTimeout
            then pure False
            else do
              threadDelay delay
              getLock startTime

whenWithMasterCloudLockRedis :: (HedisFlow m env, TryException m, MonadMask m) => Text -> ExpirationTime -> m () -> m ()
whenWithMasterCloudLockRedis key timeout func = do
  whenM (runInMasterCloudRedisCell $ tryLockRedis key timeout) $ do
    finally func $ runInMasterCloudRedisCell $ unlockRedis key

whenWithMasterCloudLockRedisAndReturnValue :: (HedisFlow m env, TryException m, MonadMask m) => Text -> ExpirationTime -> m a -> m (Either () a)
whenWithMasterCloudLockRedisAndReturnValue key timeout func = do
  locked <- runInMasterCloudRedisCell $ tryLockRedis key timeout
  if locked
    then do
      res <- finally func $ runInMasterCloudRedisCell $ unlockRedis key
      return $ Right res
    else return $ Left ()

withWaitAndMasterCloudLockRedisWithTimeout :: (HedisFlow m env, TryException m, MonadMask m) => Text -> ExpirationTime -> ExpirationTime -> Int -> m () -> m ()
withWaitAndMasterCloudLockRedisWithTimeout key timeout waitTimeout delay func = do
  startTime <- liftIO Clock.getCurrentTime
  acquired <- getLock startTime
  when acquired $ finally func (runInMasterCloudRedisCell $ unlockRedis key)
  where
    getLock startTime = do
      lockAvailable <- runInMasterCloudRedisCell $ tryLockRedis key timeout
      if lockAvailable
        then pure True
        else do
          now <- liftIO Clock.getCurrentTime
          if Clock.diffUTCTime now startTime >= fromIntegral waitTimeout
            then pure False
            else do
              threadDelay delay
              getLock startTime

-- | datastoreName/operationName label the wait-for-lock time in the
-- datastore_operation_duration metric (via withTimeRedis), so different callers'
-- contention shows up as distinct series instead of one shared, meaningless total.
withWaitAndLockMasterCloudCrossAppRedis :: (HedisFlow m env, TryException m, MonadMask m) => Text -> Text -> Text -> ExpirationTime -> Int -> m a -> m a
withWaitAndLockMasterCloudCrossAppRedis datastoreName operationName key timeout delay func = do
  withTimeRedis datastoreName operationName $ runInMasterCloudRedisCellWithCrossAppRedis getLock
  finally func (runInMasterCloudRedisCellWithCrossAppRedis $ unlockRedis key)
  where
    getLock = do
      lockAvailable <- tryLockRedis key timeout
      threadDelay delay
      unless lockAvailable getLock

buildLockResourceName :: (IsString a) => Text -> a
buildLockResourceName key = fromString $ "mobility:locker:" <> Text.unpack key

hSetExp :: (ToJSON a, HedisFlow m env, TryException m) => Text -> Text -> a -> ExpirationTime -> m ()
hSetExp key field value expirationTime = withLogTag "Redis" $ do
  prefKey <- buildKey key
  migrating <- asks (.hedisMigrationStage)
  if migrating
    then do
      standaloneRes <-
        withTimeRedis "RedisStandalone" "hSetExp" $ do
          withTryCatch "hSetExp" $ do
            void . runHedisTransaction' $ do
              void . Hedis.hset prefKey (cs field) $ BSL.toStrict $ Ae.encode value
              Hedis.expire prefKey (toInteger expirationTime)
      whenLeft standaloneRes (\err -> withLogTag "STANDALONE" $ logTagInfo "FAILED_TO_HSETEXP" $ show err)
    else pure ()
  clusterRes <-
    withTimeRedis "RedisCluster" "hSetExp" $ do
      withTryCatch "hSetExp" $ do
        void . runHedisTransaction $ do
          void . Hedis.hset prefKey (cs field) $ BSL.toStrict $ Ae.encode value
          Hedis.expire prefKey (toInteger expirationTime)
  whenLeft clusterRes (\err -> withLogTag "CLUSTER" $ logTagInfo "FAILED_TO_HSETEXP" $ show err)

-- | HSET a field, then give the hash a TTL only when it does not already have
-- one. Unlike 'hSetExp', a later write does not push the expiry out.
-- HSET and the conditional EXPIRE run as one Lua script: as two round trips
-- the key would be left with no expiry at all if the pod died in between.
hSetExpIfNoTtl :: (ToJSON a, HedisFlow m env, TryException m) => Text -> Text -> a -> ExpirationTime -> m ()
hSetExpIfNoTtl key field value expirationTime = withLogTag "Redis" $ do
  prefKey <- buildKey key
  let args =
        [ cs field,
          BSL.toStrict $ Ae.encode value,
          cs (show (toInteger expirationTime) :: String)
        ]
  migrating <- asks (.hedisMigrationStage)
  when migrating $ do
    standaloneRes <-
      withTimeRedis "RedisStandalone" "hSetExpIfNoTtl" $ do
        withTryCatch "hSetExpIfNoTtl" $ do
          void . runHedis' $ (Hedis.eval script [prefKey] args :: Redis (Either Reply Reply))
    whenLeft standaloneRes (\err -> withLogTag "STANDALONE" $ logTagInfo "FAILED_TO_HSETEXPIFNOTTL" $ show err)
  clusterRes <-
    withTimeRedis "RedisCluster" "hSetExpIfNoTtl" $ do
      withTryCatch "hSetExpIfNoTtl" $ do
        void . runHedis $ (Hedis.eval script [prefKey] args :: Redis (Either Reply Reply))
  whenLeft clusterRes (\err -> withLogTag "CLUSTER" $ logTagInfo "FAILED_TO_HSETEXPIFNOTTL" $ show err)
  where
    script :: BS.ByteString
    script =
      "redis.call('HSET', KEYS[1], ARGV[1], ARGV[2]) "
        <> "if redis.call('TTL', KEYS[1]) < 0 then "
        <> "redis.call('EXPIRE', KEYS[1], tonumber(ARGV[3])) "
        <> "end "
        <> "return 'OK'"

safeHGet :: (FromJSON a, HedisFlow m env, TryException m) => Text -> Text -> m (Maybe a)
safeHGet key field =
  withTimeRedis "RedisCluster" "safeHGet" $ do
    maybeBS <- runWithPrefix key (`Hedis.hget` cs field)
    case maybeBS of
      Nothing -> pure Nothing
      Just bs -> decodeJSONWithErrorHandler key bs (hDel key [field])

hGet :: (FromJSON a, HedisFlow m env, TryException m) => Text -> Text -> m (Maybe a)
hGet key field =
  withTimeRedis "RedisCluster" "hGet" $ do
    maybeBS <- runWithPrefix key (`Hedis.hget` cs field)
    case maybeBS of
      Nothing -> pure Nothing
      Just bs -> Error.fromMaybeM (HedisDecodeError $ cs bs) $ Ae.decode $ BSL.fromStrict bs

hmGet :: (FromJSON a, HedisFlow m env, TryException m) => Text -> [Text] -> m [Maybe a]
hmGet _ [] = pure [] -- HMGET with no fields is a redis syntax error ("wrong number of arguments")
hmGet key fields =
  withTimeRedis "RedisCluster" "hmGet" $ do
    listBS <- runWithPrefix key (`Hedis.hmget` map cs fields)
    mapM decodeBS listBS
  where
    decodeBS :: (FromJSON a, HedisFlow m env, TryException m) => Maybe BS.ByteString -> m (Maybe a)
    decodeBS Nothing = pure Nothing
    decodeBS (Just bs) = Error.fromMaybeM (HedisDecodeError $ cs bs) $ Ae.decode $ BSL.fromStrict bs

hDel :: (HedisFlow m env, TryException m) => Text -> [Text] -> m ()
hDel _ [] = pure () -- HDEL with no fields is a redis syntax error ("wrong number of arguments")
hDel key fields = withTimeRedis "RedisCluster" "hDel" $ runWithPrefix_ key (`Hedis.hdel` map cs fields)

hGetAll :: (FromJSON a, HedisFlow m env, TryException m) => Text -> m [(Text, a)]
hGetAll key = withTimeRedis "RedisCluster" "hGetAll" $ do
  hMap <- runWithPrefix key Hedis.hgetall
  pure $ mapMaybe (\(k, val) -> (cs k,) <$> Ae.decode (BSL.fromStrict val)) hMap

hLen :: (HedisFlow m env, TryException m) => Text -> m Integer
hLen key = withTimeRedis "RedisCluster" "hLen" $ runWithPrefix key Hedis.hlen

zAddExp :: (ToJSON Integer, HedisFlow m env, TryException m) => Text -> Text -> Integer -> ExpirationTime -> m ()
zAddExp key field value expirationTime = withLogTag "Redis" $ do
  prefKey <- buildKey key
  migrating <- asks (.hedisMigrationStage)
  if migrating
    then do
      standaloneRes <-
        withTryCatch "zAddExp" $ do
          void . runHedisTransaction' $ do
            void . Hedis.zadd prefKey $ [(fromIntegral value, cs field)]
            Hedis.expire prefKey (toInteger expirationTime)
      whenLeft standaloneRes (\err -> withLogTag "STANDALONE" $ logTagInfo "FAILED_TO_ZADDEXP" $ show err)
    else pure ()
  clusterRes <-
    withTryCatch "zAddExp" $ do
      void . runHedisTransaction $ do
        void . Hedis.zadd prefKey $ [(fromIntegral value, cs field)]
        Hedis.expire prefKey (toInteger expirationTime)
  whenLeft clusterRes (\err -> withLogTag "CLUSTER" $ logTagInfo "FAILED_TO_ZADDEXP" $ show err)

zrevrangeWithscores :: (HedisFlow m env, TryException m) => Text -> Integer -> Integer -> m [(Text, Double)]
zrevrangeWithscores key start stop = do
  res <- runWithPrefix key $ \prefKey ->
    Hedis.zrevrangeWithscores prefKey start stop
  pure $ map (\(k, score) -> (cs' k, score)) res
  where
    cs' :: BS.ByteString -> Text
    cs' = cs

zScore :: (FromJSON Double, HedisFlow m env, TryException m) => Text -> Text -> m (Maybe Double)
zScore key member = do
  maybeZS <- runWithPrefix key (`Hedis.zscore` cs member)
  pure maybeZS

zRevRank :: (FromJSON Integer, HedisFlow m env, TryException m) => Text -> Text -> m (Maybe Integer)
zRevRank key member = do
  maybeZr <- runWithPrefix key (`Hedis.zrevrank` cs member)
  pure maybeZr

zCard :: (HedisFlow m env, TryException m) => Text -> m Integer
zCard key = runWithPrefix key Hedis.zcard

zAdd ::
  (ToJSON member, HedisFlow m env, TryException m) =>
  Text ->
  [(Double, member)] ->
  m ()
zAdd key members = withLogTag "Redis" $ do
  migrating <- asks (.hedisMigrationStage)
  if migrating
    then do
      res <- withTimeRedis "RedisStandalone" "zAdd" $ withTryCatch "zAdd" (runWithPrefix'_ key $ \prefKey -> Hedis.zadd prefKey $ map (\(score, member) -> (score, BSL.toStrict $ Ae.encode member)) members)
      whenLeft res (\err -> withLogTag "STANDALONE" $ logTagInfo "FAILED_TO_ZADD" $ show err)
    else pure ()
  res <- withTimeRedis "RedisCluster" "zAdd" $ withTryCatch "zAdd" (runWithPrefix_ key $ \prefKey -> Hedis.zadd prefKey $ map (\(score, member) -> (score, BSL.toStrict $ Ae.encode member)) members)
  whenLeft res (\err -> withLogTag "CLUSTER" $ logTagInfo "FAILED_TO_ZADD" $ show err)

zCount :: (HedisFlow m env, TryException m) => Text -> Double -> Double -> m Integer
zCount key mn mx = withTimeRedis "RedisStandalone" "zCount" $ runWithPrefix key $ \prefKey -> Hedis.zcount prefKey mn mx

zIncrBy ::
  (ToJSON member, HedisFlow m env, TryException m) =>
  Text ->
  Integer ->
  member ->
  m ()
zIncrBy key increment member = withLogTag "Redis" $ do
  migrating <- asks (.hedisMigrationStage)
  if migrating
    then do
      res <- withTimeRedis "RedisStandalone" "zIncrBy" $ withTryCatch "zIncrBy" (runWithPrefix'_ key $ \prefKey -> Hedis.zincrby prefKey increment (BSL.toStrict $ Ae.encode member))
      whenLeft res (\err -> withLogTag "STANDALONE" $ logTagInfo "FAILED_TO_ZINCRBY" $ show err)
    else pure ()
  res <- withTimeRedis "RedisCluster" "zIncrBy" $ withTryCatch "zIncrBy" (runWithPrefix_ key $ \prefKey -> Hedis.zincrby prefKey increment (BSL.toStrict $ Ae.encode member))
  whenLeft res (\err -> withLogTag "CLUSTER" $ logTagInfo "FAILED_TO_ZINCRBY" $ show err)

xInfoGroups ::
  (HedisFlow m env, TryException m) =>
  Text -> -- Stream key
  m Bool
xInfoGroups key = do
  migrating <- asks (.hedisMigrationStage)
  eitherMaybeBS <-
    if migrating
      then withTimeRedis "RedisStandalone" "xInfoGroups" $ withTryCatch "xInfoGroups" (runWithPrefix' key Hedis.xinfoGroups)
      else withTimeRedis "RedisCluster" "xInfoGroups" $ withTryCatch "xInfoGroups" (runWithPrefix key Hedis.xinfoGroups)
  ls <-
    case eitherMaybeBS of
      Left err -> logTagInfo "ERROR_WHILE_GET_XInfoGroups" (show err) $> []
      Right maybeBS -> pure maybeBS
  return $ not (null ls)

-- Function to create a new consumer group for a stream
xGroupCreate ::
  (HedisFlow m env, TryException m) =>
  Text -> -- Stream key
  Text -> -- Group name
  Text -> -- Start ID
  m ()
xGroupCreate key groupName startId = withLogTag "Redis" $ do
  migrating <- asks (.hedisMigrationStage)
  when migrating $ do
    res <- withTimeRedis "RedisStandalone" "xGroupCreate" $ withTryCatch "xGroupCreate" (runWithPrefix'_ key $ \prefKey -> Hedis.xgroupCreate prefKey (cs groupName) (cs startId))
    whenLeft res (withLogTag "STANDALONE" . logTagInfo "FAILED_TO_xGroupCreate" . show)
  res <- withTimeRedis "RedisCluster" "xGroupCreate" $ withTryCatch "xGroupCreate" (runWithPrefix_ key $ \prefKey -> Hedis.xgroupCreate prefKey (cs groupName) (cs startId))
  whenLeft res (withLogTag "CLUSTER" . logTagInfo "FAILED_TO_xGroupCreate" . show)

extractKeyValuePairs :: [StreamsRecord] -> [(Text, Text)]
extractKeyValuePairs = concatMap (\(StreamsRecord _ keyVals) -> map (\(k, v) -> (cs k, cs v)) keyVals)

extractRecordIds :: [StreamsRecord] -> [BS.ByteString]
extractRecordIds = map (\(StreamsRecord recordId _) -> recordId)

xReadGroup ::
  (HedisFlow m env, TryException m) =>
  Text -> -- group name
  Text -> -- consumer name
  [(Text, Text)] -> -- (stream, id) pairs
  m (Maybe [XReadResponse])
xReadGroup groupName consumerName pairsList = do
  let bsPairsList = map (\(stream, id) -> (cs stream, cs id)) pairsList
  let mbKeyVal = listToMaybe bsPairsList
  case mbKeyVal of
    Just keyVal -> do
      migrating <- asks (.hedisMigrationStage)
      eitherMaybeBS <-
        if migrating
          then withTimeRedis "RedisStandalone" "XReadGroup" $ withTryCatch "xReadGroup" (runWithPrefix' (cs $ fst keyVal) $ \_ -> Hedis.xreadGroup (cs groupName) (cs consumerName) bsPairsList)
          else withTimeRedis "RedisCluster" "XReadGroup" $ withTryCatch "xReadGroup" (runWithPrefix (cs $ fst keyVal) $ \_ -> Hedis.xreadGroup (cs groupName) (cs consumerName) bsPairsList)
      mbRes <-
        case eitherMaybeBS of
          Left err -> logTagInfo "ERROR_WHILE_GET_XReadGroup" (show err) $> Nothing
          Right maybeBS -> pure maybeBS
      case mbRes of
        Just res -> return $ Just (map convertFromHedisResponse res)
        Nothing -> pure Nothing
    Nothing -> pure Nothing

xReadGroupOpts ::
  (HedisFlow m env, TryException m) =>
  Text -> -- group name
  Text -> -- consumer name
  [(Text, Text)] -> -- (stream, id) pairs
  Maybe Integer ->
  Maybe Integer ->
  m (Maybe [XReadResponse])
xReadGroupOpts groupName consumerName pairsList block_ recordCount_ = do
  let opts = Hedis.XReadOpts {block = block_, recordCount = recordCount_, noack = False}
  let bsPairsList = map (\(stream, id) -> (cs stream, cs id)) pairsList
  let mbKeyVal = listToMaybe bsPairsList
  case mbKeyVal of
    Just keyVal -> do
      migrating <- asks (.hedisMigrationStage)
      eitherMaybeBS <-
        if migrating
          then withTimeRedis "RedisStandalone" "xReadGroupOpts" $ withTryCatch "xReadGroupOpts" (runWithPrefix' (cs $ fst keyVal) $ \_ -> Hedis.xreadGroupOpts (cs groupName) (cs consumerName) bsPairsList opts)
          else withTimeRedis "RedisCluster" "xReadGroupOpts" $ withTryCatch "xReadGroupOpts" (runWithPrefix (cs $ fst keyVal) $ \_ -> Hedis.xreadGroupOpts (cs groupName) (cs consumerName) bsPairsList opts)
      mbRes <-
        case eitherMaybeBS of
          Left err -> logTagInfo "ERROR_WHILE_GET_XReadGroupOpts" (show err) $> Nothing
          Right maybeBS -> pure maybeBS
      case mbRes of
        Just res -> return $ Just (map convertFromHedisResponse res)
        Nothing -> pure Nothing
    Nothing -> pure Nothing

xAdd :: (HedisFlow m env, TryException m) => Text -> Text -> [(BS.ByteString, BS.ByteString)] -> m BS.ByteString
xAdd key entryId fieldValues = withLogTag "Redis" $ do
  migrating <- asks (.hedisMigrationStage)
  when migrating $ do
    res <- withTimeRedis "RedisStandalone" "xadd" $ withTryCatch "xAdd" (runWithPrefix'_ key $ \prefKey -> Hedis.xadd prefKey (cs entryId) fieldValues)
    whenLeft res (withLogTag "STANDALONE" . logTagInfo "FAILED_TO_xadd" . show)
  res <- withTimeRedis "RedisCluster" "xadd" $ withTryCatch "xAdd" (runWithPrefix key $ \prefKey -> Hedis.xadd prefKey (cs entryId) fieldValues)
  case res of
    Left err -> do
      withLogTag "CLUSTER" $ logTagInfo "xadd" $ show err
      pure ""
    Right items -> pure items

xAddExp :: (HedisFlow m env, TryException m) => Text -> Text -> [(BS.ByteString, BS.ByteString)] -> ExpirationTime -> m ()
xAddExp key entryId fieldValues expirationTime = withLogTag "Redis" $ do
  prefKey <- buildKey key
  migrating <- asks (.hedisMigrationStage)
  when migrating $ do
    res <-
      withTimeRedis "RedisStandalone" "xaddExp" $
        withTryCatch "xAddExp" $ do
          void $
            runHedisTransaction' $ do
              void $ Hedis.xadd prefKey (cs entryId) fieldValues
              Hedis.expire prefKey (toInteger expirationTime)
    whenLeft res (withLogTag "STANDALONE" . logTagInfo "FAILED_TO_xaddExp" . show)
  clusterRes <-
    withTimeRedis "RedisCluster" "xaddExp" $
      withTryCatch "xAddExp" $ do
        void $
          runHedisTransaction $ do
            void $ Hedis.xadd prefKey (cs entryId) fieldValues
            Hedis.expire prefKey (toInteger expirationTime)
  whenLeft clusterRes (withLogTag "CLUSTER" . logTagInfo "FAILED_TO_XADDEXP" . show)

zRangeByScoreByCount :: (HedisFlow m env, TryException m) => Text -> Double -> Double -> Integer -> Integer -> m [BS.ByteString]
zRangeByScoreByCount key start end offset limit = withLogTag "Redis" $ do
  migrating <- asks (.hedisMigrationStage)
  when migrating $ do
    res <- withTimeRedis "RedisStandalone" "zRangeByScoreByCount" $ withTryCatch "zRangeByScoreByCount" (runWithPrefix'_ key $ \prefKey -> Hedis.zrangebyscoreLimit prefKey start end offset limit)
    whenLeft res (withLogTag "STANDALONE" . logTagInfo "FAILED_TO_ZRANGEBYSCOREBYCOUNT" . show)
  res <- withTimeRedis "RedisCluster" "zRangeByScoreByCount" $ withTryCatch "zRangeByScoreByCount" (runWithPrefix key $ \prefKey -> Hedis.zrangebyscoreLimit prefKey start end offset limit)
  case res of
    Left err -> do
      withLogTag "CLUSTER" $ logTagInfo "FAILED_TO_ZRANGEBYSCOREBYCOUNT" $ show err
      pure [] -- Return an empty list if there was an error
    Right items -> pure items

zRangeByScore :: (HedisFlow m env, TryException m) => Text -> Double -> Double -> m [BS.ByteString]
zRangeByScore key start end = withLogTag "Redis" $ do
  migrating <- asks (.hedisMigrationStage)
  when migrating $ do
    res <- withTimeRedis "RedisStandalone" "zRangeByScore" $ withTryCatch "zRangeByScore" (runWithPrefix'_ key $ \prefKey -> Hedis.zrangebyscore prefKey start end)
    whenLeft res (withLogTag "STANDALONE" . logTagInfo "FAILED_TO_ZRANGEBYSCORE" . show)
  res <- withTimeRedis "RedisCluster" "zRangeByScore" $ withTryCatch "zRangeByScore" (runWithPrefix key $ \prefKey -> Hedis.zrangebyscore prefKey start end)
  case res of
    Left err -> do
      withLogTag "CLUSTER" $ logTagInfo "FAILED_TO_ZRANGEBYSCORE" $ show err
      pure [] -- Return an empty list if there was an error
    Right items -> pure items

zRange :: (HedisFlow m env, TryException m) => Text -> Integer -> Integer -> m [BS.ByteString]
zRange key start end = withLogTag "Redis" $ do
  migrating <- asks (.hedisMigrationStage)
  when migrating $ do
    res <- withTimeRedis "RedisStandalone" "zRange" $ withTryCatch "zRange" (runWithPrefix'_ key $ \prefKey -> Hedis.zrange prefKey start end)
    whenLeft res (withLogTag "STANDALONE" . logTagInfo "FAILED_TO_ZRANGE" . show)
  res <- withTimeRedis "RedisCluster" "zRange" $ withTryCatch "zRange" (runWithPrefix key $ \prefKey -> Hedis.zrange prefKey start end)
  case res of
    Left err -> do
      withLogTag "CLUSTER" $ logTagInfo "FAILED_TO_ZRANGE" $ show err
      pure [] -- Return an empty list if there was an error
    Right items -> pure items

zRangeWithScores :: (HedisFlow m env, TryException m) => Text -> Integer -> Integer -> m [(BS.ByteString, Double)]
zRangeWithScores key start end = withLogTag "Redis" $ do
  migrating <- asks (.hedisMigrationStage)
  when migrating $ do
    res <- withTimeRedis "RedisStandalone" "zRangeWithScores" $ withTryCatch "zRangeWithScores" (runWithPrefix'_ key $ \prefKey -> Hedis.zrangeWithscores prefKey start end)
    whenLeft res (withLogTag "STANDALONE" . logTagInfo "FAILED_TO_ZRANGE_WITH_SCORES" . show)
  res <- withTimeRedis "RedisCluster" "zRangeWithScores" $ withTryCatch "zRangeWithScores" (runWithPrefix key $ \prefKey -> Hedis.zrangeWithscores prefKey start end)
  case res of
    Left err -> do
      withLogTag "CLUSTER" $ logTagInfo "FAILED_TO_ZRANGE_WITH_SCORES" $ show err
      pure [] -- Return an empty list if there was an error
    Right items -> pure items

zRemRangeByScore :: (HedisFlow m env, TryException m) => Text -> Double -> Double -> m Integer
zRemRangeByScore key start end = withLogTag "Redis" $ do
  migrating <- asks (.hedisMigrationStage)
  when migrating $ do
    res <- withTimeRedis "RedisStandalone" "zRemRangeByScore" $ withTryCatch "zRemRangeByScore" (runWithPrefix'_ key $ \prefKey -> Hedis.zremrangebyscore prefKey start end)
    case res of
      Left err -> withLogTag "STANDALONE" $ logTagInfo "FAILED_TO_ZREMRANGEBYSCORE" $ show err
      Right items -> pure items
  res <- withTimeRedis "RedisCluster" "zRemRangeByScore" $ withTryCatch "zRemRangeByScore" (runWithPrefix key $ \prefKey -> Hedis.zremrangebyscore prefKey start end)
  case res of
    Left err -> do
      withLogTag "CLUSTER" $ logTagInfo "FAILED_TO_ZREMRANGEBYSCORE" $ show err
      pure (-1) -- Return -1 if there was an error
    Right items -> pure items

zRem :: (HedisFlow m env, TryException m) => Text -> [Text] -> m Integer
zRem key members = withLogTag "Redis" $ do
  migrating <- asks (.hedisMigrationStage)
  when migrating $ do
    res <- withTimeRedis "RedisStandalone" "zRem" $ withTryCatch "zRem" (runWithPrefix'_ key $ \prefKey -> Hedis.zrem prefKey (map cs members))
    case res of
      Left err -> withLogTag "STANDALONE" $ logTagInfo "FAILED_TO_ZREM" $ show err
      Right items -> pure items
  res <- withTimeRedis "RedisCluster" "zRem" $ withTryCatch "zRem" (runWithPrefix key $ \prefKey -> Hedis.zrem prefKey (map cs members))
  case res of
    Left err -> do
      withLogTag "CLUSTER" $ logTagInfo "FAILED_TO_ZREM" $ show err
      pure (-1) -- Return -1 if there was an error
    Right items -> pure items

zRem' :: (ToJSON member, HedisFlow m env, TryException m) => Text -> [member] -> m ()
zRem' key members = withLogTag "Redis" $ do
  migrating <- asks (.hedisMigrationStage)
  if migrating
    then do
      res <- withTimeRedis "RedisStandalone" "zRem" $ withTryCatch "zRem'" (runWithPrefix'_ key $ \prefKey -> Hedis.zrem prefKey $ map (\val -> BSL.toStrict $ Ae.encode val) members)
      whenLeft res (\err -> withLogTag "STANDALONE" $ logTagInfo "FAILED_TO_ZREM" $ show err)
    else pure ()
  res <- withTimeRedis "RedisCluster" "zRem" $ withTryCatch "zRem'" (runWithPrefix_ key $ \prefKey -> Hedis.zrem prefKey $ map (\val -> BSL.toStrict $ Ae.encode val) members)
  whenLeft res (\err -> withLogTag "CLUSTER" $ logTagInfo "FAILED_TO_ZREM" $ show err)

xDel :: (HedisFlow m env, TryException m) => Text -> [BS.ByteString] -> m Integer
xDel key entryId = withLogTag "Redis" $ do
  migrating <- asks (.hedisMigrationStage)
  when migrating $ do
    res <- withTimeRedis "RedisStandalone" "xDel" $ withTryCatch "xDel" (runWithPrefix'_ key $ \prefKey -> Hedis.xdel prefKey entryId)
    case res of
      Left err -> withLogTag "STANDALONE" $ logTagInfo "FAILED_TO_XDEL" $ show err
      Right items -> pure items
  res <- withTimeRedis "RedisCluster" "xDel" $ withTryCatch "xDel" (runWithPrefix key $ \prefKey -> Hedis.xdel prefKey entryId)
  case res of
    Left err -> do
      withLogTag "CLUSTER" $ logTagInfo "FAILED_TO_XDEL" $ show err
      pure (-1) -- Return -1 if there was an error
    Right items -> pure items

xAck :: (HedisFlow m env, TryException m) => Text -> Text -> [BS.ByteString] -> m Integer
xAck key groupName entryId = withLogTag "Redis" $ do
  migrating <- asks (.hedisMigrationStage)
  when migrating $ do
    res <- withTimeRedis "RedisStandalone" "xAck" $ withTryCatch "xAck" (runWithPrefix'_ key $ \prefKey -> Hedis.xack prefKey (cs groupName) entryId)
    case res of
      Left err -> withLogTag "STANDALONE" $ logTagInfo "FAILED_TO_xAck" $ show err
      Right items -> pure items
  res <- withTimeRedis "RedisCluster" "xAck" $ withTryCatch "xAck" (runWithPrefix key $ \prefKey -> Hedis.xack prefKey (cs groupName) entryId)
  case res of
    Left err -> do
      withLogTag "CLUSTER" $ logTagInfo "FAILED_TO_xAck" $ show err
      pure (-1) -- Return -1 if there was an error
    Right items -> pure items

-- | Number of entries currently in a stream (XLEN). Returns -1 on error.
xLen :: (HedisFlow m env, TryException m) => Text -> m Integer
xLen key = withLogTag "Redis" $ do
  migrating <- asks (.hedisMigrationStage)
  when migrating $ do
    res <- withTimeRedis "RedisStandalone" "xLen" $ withTryCatch "xLen" (runWithPrefix'_ key $ \prefKey -> Hedis.xlen prefKey)
    case res of
      Left err -> withLogTag "STANDALONE" $ logTagInfo "FAILED_TO_xLen" $ show err
      Right _ -> pure ()
  res <- withTimeRedis "RedisCluster" "xLen" $ withTryCatch "xLen" (runWithPrefix key $ \prefKey -> Hedis.xlen prefKey)
  case res of
    Left err -> do
      withLogTag "CLUSTER" $ logTagInfo "FAILED_TO_xLen" $ show err
      pure (-1) -- Return -1 if there was an error
    Right count' -> pure count'

xPendingSummary ::
  (HedisFlow m env, TryException m) =>
  Text -> -- stream key
  Text -> -- group name
  m (Maybe XPendingSummaryResponse)
xPendingSummary key groupName = do
  migrating <- asks (.hedisMigrationStage)
  eitherRes <-
    if migrating
      then withTimeRedis "RedisStandalone" "xPendingSummary" $ withTryCatch "xPendingSummary" (runWithPrefix' key $ \prefKey -> sendXPendingSummary prefKey)
      else withTimeRedis "RedisCluster" "xPendingSummary" $ withTryCatch "xPendingSummary" (runWithPrefix key $ \prefKey -> sendXPendingSummary prefKey)
  case eitherRes of
    Left err -> logTagInfo "ERROR_WHILE_xPendingSummary" (show err) $> Nothing
    Right res -> pure (Just res)
  where
    sendXPendingSummary :: BS.ByteString -> Redis (Either Reply XPendingSummaryResponse)
    sendXPendingSummary prefKey = (>>= decodeXPendingSummary) <$> Hedis.sendRequest ["XPENDING", prefKey, cs groupName]

decodeXPendingSummary :: Reply -> Either Reply XPendingSummaryResponse
decodeXPendingSummary (Hedis.MultiBulk (Just [Hedis.Integer total, smallest, largest, consumers])) = do
  perConsumer <- case consumers of
    Hedis.MultiBulk Nothing -> Right []
    Hedis.MultiBulk (Just entries) -> mapM decodeConsumer entries
    other -> Left other
  pure
    XPendingSummaryResponse
      { numPendingMessages = total,
        smallestPendingMessageId = bulkOrEmpty smallest,
        largestPendingMessageId = bulkOrEmpty largest,
        numPendingMessagesByconsumer = perConsumer
      }
  where
    bulkOrEmpty (Hedis.Bulk (Just bs)) = bs
    bulkOrEmpty _ = ""
    decodeConsumer (Hedis.MultiBulk (Just [consumerName, pendingCount])) = (,) <$> Hedis.decode consumerName <*> Hedis.decode pendingCount
    decodeConsumer other = Left other
decodeXPendingSummary other = Left other

xPendingDetail ::
  (HedisFlow m env, TryException m) =>
  Text -> -- stream key
  Text -> -- group name
  BS.ByteString -> -- start id (use "-" for min)
  BS.ByteString -> -- end id (use "+" for max)
  Integer -> -- max entries to return
  Maybe BS.ByteString -> -- optional consumer filter
  m [XPendingDetailRecord]
xPendingDetail key groupName startId endId maxCount mbConsumer = do
  migrating <- asks (.hedisMigrationStage)
  eitherRes <-
    if migrating
      then withTimeRedis "RedisStandalone" "xPendingDetail" $ withTryCatch "xPendingDetail" (runWithPrefix' key $ \prefKey -> Hedis.xpendingDetail prefKey (cs groupName) startId endId maxCount mbConsumer)
      else withTimeRedis "RedisCluster" "xPendingDetail" $ withTryCatch "xPendingDetail" (runWithPrefix key $ \prefKey -> Hedis.xpendingDetail prefKey (cs groupName) startId endId maxCount mbConsumer)
  case eitherRes of
    Left err -> logTagInfo "ERROR_WHILE_xPendingDetail" (show err) $> []
    Right res -> pure res

xClaim ::
  (HedisFlow m env, TryException m) =>
  Text -> -- stream key
  Text -> -- group name
  Text -> -- consumer name (new owner)
  Integer -> -- min idle time (ms)
  XClaimOpts ->
  [BS.ByteString] -> -- entry ids to claim
  m [StreamsRecord]
xClaim key groupName consumerName minIdleMs opts entryIds = do
  migrating <- asks (.hedisMigrationStage)
  eitherRes <-
    if migrating
      then withTimeRedis "RedisStandalone" "xClaim" $ withTryCatch "xClaim" (runWithPrefix' key $ \prefKey -> Hedis.xclaim prefKey (cs groupName) (cs consumerName) minIdleMs opts entryIds)
      else withTimeRedis "RedisCluster" "xClaim" $ withTryCatch "xClaim" (runWithPrefix key $ \prefKey -> Hedis.xclaim prefKey (cs groupName) (cs consumerName) minIdleMs opts entryIds)
  case eitherRes of
    Left err -> logTagInfo "ERROR_WHILE_xClaim" (show err) $> []
    Right res -> pure (map convertFromHedisRecord res)

lrem :: (HedisFlow m env, TryException m) => Text -> Integer -> Text -> m Integer
lrem key cnt value = withTimeRedis "RedisCluster" "lrem" $ runWithPrefix key $ \prefKey -> Hedis.lrem prefKey cnt (BSL.toStrict $ Ae.encode value)

sAddExp :: (ToJSON a, HedisFlow m env, TryException m) => Text -> [a] -> ExpirationTime -> m ()
sAddExp key members expirationTime = withLogTag "Redis" $ do
  prefKey <- buildKey key
  migrating <- asks (.hedisMigrationStage)
  if migrating
    then do
      standaloneRes <-
        withTryCatch "sAddExp" $ do
          void . runHedisTransaction' $ do
            void . Hedis.sadd prefKey $ map (BSL.toStrict . Ae.encode) members
            Hedis.expire prefKey (toInteger expirationTime)
      whenLeft standaloneRes (\err -> withLogTag "STANDALONE" $ logTagInfo "FAILED_TO_SADDEXP" $ show err)
    else pure ()
  clusterRes <-
    withTryCatch "sAddExp" $ do
      void . runHedisTransaction $ do
        void . Hedis.sadd prefKey $ map (BSL.toStrict . Ae.encode) members
        Hedis.expire prefKey (toInteger expirationTime)
  whenLeft clusterRes (\err -> withLogTag "CLUSTER" $ logTagInfo "FAILED_TO_SADDEXP" $ show err)

srem :: (ToJSON a, HedisFlow m env, TryException m) => Text -> [a] -> m Integer
srem key members = withLogTag "Redis" $ do
  migrating <- asks (.hedisMigrationStage)
  when migrating $ do
    res <- withTimeRedis "RedisStandalone" "srem" $ withTryCatch "srem" (runWithPrefix'_ key $ \prefKey -> Hedis.srem prefKey $ map (BSL.toStrict . Ae.encode) members)
    case res of
      Left err -> withLogTag "STANDALONE" $ logTagInfo "FAILED_TO_SREM" $ show err
      Right items -> pure items
  res <- withTimeRedis "RedisCluster" "srem" $ withTryCatch "srem" (runWithPrefix key $ \prefKey -> Hedis.srem prefKey $ map (BSL.toStrict . Ae.encode) members)
  case res of
    Left err -> do
      withLogTag "CLUSTER" $ logTagInfo "FAILED_TO_SREM" $ show err
      pure (-1) -- Returning -1 if there was an error
    Right items -> pure items

sMembers :: (FromJSON a, HedisFlow m env, TryException m) => Text -> m [a]
sMembers key = withTimeRedis "RedisCluster" "sMembers" $ do
  res <- runWithPrefix key Hedis.smembers
  mapM (\a -> Error.fromMaybeM (HedisDecodeError $ cs a) . Ae.decode $ cs a) res

ttl :: (HedisFlow m env, TryException m) => Text -> m Integer
ttl key = withLogTag "Redis" $ do
  migrating <- asks (.hedisMigrationStage)
  when migrating $ do
    res <- withTimeRedis "RedisStandalone" "ttl" $ withTryCatch "ttl" (runWithPrefix'_ key $ \prefKey -> Hedis.ttl prefKey)
    case res of
      Left err -> withLogTag "STANDALONE" $ logTagInfo "FAILED_TO_TTL" $ show err
      Right expSec -> pure expSec
  res <- withTimeRedis "RedisCluster" "ttl" $ withTryCatch "ttl" (runWithPrefix key $ \prefKey -> Hedis.ttl prefKey)
  case res of
    Left err -> do
      withLogTag "CLUSTER" $ logTagInfo "FAILED_TO_TTL" $ show err
      pure (-1) -- Returning -1 if there was an error
    Right expSec -> pure expSec

publish :: (HedisFlow m env, TryException m, ToJSON a) => Text -> a -> m ()
publish channel message = withLogTag "Redis" $ do
  migrating <- asks (.hedisMigrationStage)
  let encodedMessage = BSL.toStrict $ Ae.encode message
  when migrating $ do
    res <- withTimeRedis "RedisStandalone" "publish" $
      withTryCatch "publish" $
        runWithPrefix'_ channel $ \prefChannel ->
          Hedis.publish prefChannel encodedMessage
    whenLeft res $ \err ->
      withLogTag "STANDALONE" $
        logTagInfo "FAILED_TO_PUBLISH" (show err)

  res <- withTimeRedis "RedisCluster" "publish" $
    withTryCatch "publish" $
      runWithPrefix_ channel $ \prefChannel ->
        Hedis.publish prefChannel encodedMessage
  whenLeft res $ \err ->
    withLogTag "CLUSTER" $
      logTagInfo "FAILED_TO_PUBLISH" (show err)

geoAdd :: (HedisFlow m env, TryException m) => Text -> [(Double, Double, BS.ByteString)] -> m Integer
geoAdd key geoInfo = withLogTag "Redis" $ do
  migrating <- asks (.hedisMigrationStage)
  when migrating $ do
    res <- withTimeRedis "RedisStandalone" "geoAdd" $ withTryCatch "geoAdd" (runWithPrefix'_ key $ \prefKey -> Hedis.geoadd prefKey geoInfo)
    case res of
      Left err -> withLogTag "STANDALONE" $ logTagInfo "FAILED_TO_GEOADD" $ show err
      Right items -> pure items
  res <- withTimeRedis "RedisCluster" "geoAdd" $ withTryCatch "geoAdd" (runWithPrefix key $ \prefKey -> Hedis.geoadd prefKey geoInfo)
  case res of
    Left err -> do
      withLogTag "CLUSTER" $ logTagInfo "FAILED_TO_GEOADD" $ show err
      pure (-1) -- Return -1 if there was an error
    Right items -> pure items

geoSearch ::
  (HedisFlow m env, TryException m) =>
  Text ->
  -- | Search origin: either a member or coordinates.
  Hedis.GeoFrom ->
  -- | Search shape: radius or bounding box.
  Hedis.GeoBy ->
  -- | Search results.
  m [BS.ByteString]
geoSearch key from by = withLogTag "Redis" $ do
  migrating <- asks (.hedisMigrationStage)
  if migrating
    then do
      res <- withTimeRedis "RedisStandalone" "geosearch" $ withTryCatch "geoSearch" (runWithPrefix' key $ \prefKey -> Hedis.geosearch prefKey from by)
      case res of
        Left err -> do
          withLogTag "STANDALONE" $ logTagInfo "FAILED_TO_GEOSEARCH" $ show err
          pure []
        Right items -> pure items
    else do
      res <- withTimeRedis "RedisCluster" "geosearch" $ withTryCatch "geoSearch" (runWithPrefix key $ \prefKey -> Hedis.geosearch prefKey from by)
      case res of
        Left err -> do
          withLogTag "CLUSTER" $ logTagInfo "FAILED_TO_GEOSEARCH" $ show err
          pure [] -- Return an empty list if there was an error
        Right items -> pure items

geoSearchDecoded ::
  (FromJSON a, HedisFlow m env, TryException m) =>
  Text ->
  -- | Search origin: either a member or coordinates.
  Hedis.GeoFrom ->
  -- | Search shape: radius or bounding box.
  Hedis.GeoBy ->
  -- | Search results.
  m [a]
geoSearchDecoded key from by = withLogTag "Redis" $ do
  let decodeGeoItems :: (FromJSON a, HedisFlow m env) => [BS.ByteString] -> m [a]
      decodeGeoItems = mapM (\a -> Error.fromMaybeM (HedisDecodeError $ cs a) . Ae.decode $ cs a)
  migrating <- asks (.hedisMigrationStage)
  if migrating
    then do
      res <- withTimeRedis "RedisStandalone" "geosearch" $ withTryCatch "geoSearchDecoded" (runWithPrefix' key $ \prefKey -> Hedis.geosearch prefKey from by)
      case res of
        Left err -> do
          withLogTag "STANDALONE" $ logTagInfo "FAILED_TO_GEOSEARCH" $ show err
          pure []
        Right items -> decodeGeoItems items
    else do
      res <- withTimeRedis "RedisCluster" "geosearch" $ withTryCatch "geoSearchDecoded" (runWithPrefix key $ \prefKey -> Hedis.geosearch prefKey from by)
      case res of
        Left err -> do
          withLogTag "CLUSTER" $ logTagInfo "FAILED_TO_GEOSEARCH" $ show err
          pure [] -- Return an empty list if there was an error
        Right items -> decodeGeoItems items

setTtlIfNone :: (HedisFlow m env, TryException m) => Text -> ExpirationTime -> m ()
setTtlIfNone key secs = do
  current <- ttl key
  when (current < 0) $
    expire key secs

sAdd ::
  (ToJSON a, HedisFlow m env, TryException m) =>
  Text ->
  [a] ->
  m ()
sAdd key members = withLogTag "Redis" $ do
  let encoded = map (BSL.toStrict . Ae.encode) members
  migrating <- asks (.hedisMigrationStage)
  when migrating $ do
    standaloneRes <-
      withTimeRedis "RedisStandalone" "sAdd" $
        withTryCatch "sAdd" $
          runWithPrefix' key $ \prefKey ->
            Hedis.sadd prefKey encoded
    whenLeft standaloneRes $
      \err ->
        withLogTag "STANDALONE" $
          logTagInfo "FAILED_TO_SADD" (show err)
  clusterRes <-
    withTimeRedis "RedisCluster" "sAdd" $
      withTryCatch "sAdd" $
        runWithPrefix key $ \prefKey ->
          Hedis.sadd prefKey encoded
  whenLeft clusterRes $
    \err ->
      withLogTag "CLUSTER" $
        logTagInfo "FAILED_TO_SADD" (show err)

-- =============================================================================
-- Cluster-aware bulk Redis. Groups items by their cluster hash slot
-- (CRC16 → 0..16383) so every command targeting a single shard runs inside
-- ONE 'runRedis' block: hedis pipelines automatically inside a Redis monad
-- action, so N commands cost one TCP round-trip per shard. Shards run in
-- parallel via awaitableFork+await (same pattern as Domain.Utils.mapConcurrently),
-- so total wallclock is (slowest shard), not (sum of all shards).
--
-- Same prefix semantics as the rest of the wrapper: keys go through
-- 'buildKey' (which reads 'hedisEnv.keyModifier'), so callers wrapping in
-- 'withCrossAppRedis' get raw keys; without it, the configured app prefix
-- applies. Either way, writes via these helpers are interchangeable with
-- reads via 'get' / 'setExp' / etc.
--
-- Two flavours:
--
-- 1. 'bulkShardedRedis' — per-item action. Use when each command operates on
--    one key (GET / SET / SETEX / SETNX / DEL / EXPIRE / TTL / EXISTS / INCR
--    / DECR / HGET / HSET / SADD / ZADD / LPUSH / RPUSH / etc.). Action
--    receives the original item plus the already-prefixed key bytes — same
--    shape as 'runWithPrefix'\'s action.
--
-- 2. 'bulkShardedRedisBatch' — per-shard batch action receiving the bucket
--    of items for one slot. Use for multi-key single commands — every key
--    in a bucket already shares a slot by construction, so cluster's
--    same-slot rule for these commands is satisfied: MGET / MSET / MSETNX /
--    SUNION / SINTER / SDIFF / DEL [k1,k2..] / EXISTS [k1,k2..] / TOUCH /
--    UNLINK / ZUNIONSTORE / etc. Returns per-shard results concatenated;
--    pair items with results inside the action ('zip' inputs with reply)
--    if you need to align them back to input order.
--
-- Out of scope: MULTI/EXEC transactions — use 'runHedisTransaction' instead.
--
-- Standalone (non-clustered) Redis: 'keyToSlot' still buckets keys but every
-- bucket resolves to the same connection, so grouping is harmless overhead.
-- =============================================================================

-- | Produce a Redis-cluster hash-tag segment "{shard-N}" that buckets the input
--   into one of 'shards' synthetic slots. Embedding it anywhere in a Redis key
--   forces all keys sharing a bucket onto the same cluster slot (Redis hashes
--   the first '{...}' segment), which is the precondition for the bulk
--   helpers below to actually pipeline a batch.
--
--   Tuning: 8–32 is the sweet spot for batches of 5–50 on 3–6 cluster shards.
--   Smaller (1–4) risks write hotspots; larger (256+) erodes the pipelining
--   win because per-batch slot count approaches batch size.
shardHashTag :: Hashable a => Int -> a -> Text
shardHashTag shards x =
  let n = max 1 shards
   in "{shard-" <> show (hash x `mod` n) <> "}"

-- | Per-call key cap inside a single shard. A shard's items are split into
-- batches of this size and the caller's action runs once per batch, so a
-- single MGET/MSET never balloons past this many keys.
bulkShardBatchSize :: Int
bulkShardBatchSize = 100

bulkShardedRedisBatch ::
  (HedisFlow m env, TryException m, Forkable m, L.MonadFlow m) =>
  -- | extracts the raw (un-prefixed) routing key from each item
  (a -> Text) ->
  -- | per-shard action — invoked once per slot. All items in the input list
  --   share a cluster slot, so the caller should use a multi-key wrapper
  --   ('mGetCluster', 'mSet', etc.) to get one pipelined round-trip per shard.
  ([a] -> m [b]) ->
  [a] ->
  m [b]
bulkShardedRedisBatch _ _ [] = pure []
bulkShardedRedisBatch keyOf shardOp items = do
  slotted <- forM items $ \x -> do
    keyBs <- buildKey (keyOf x)
    let slot = fromIntegral (Hedis.keyToSlot keyBs) :: Int
    pure (slot, x)
  let groups = Map.elems $ Kernel.Prelude.foldl' insertItem Map.empty slotted
  Kernel.Prelude.concat <$> traverse runChunk (chunksOf clusterMGetForkLimit groups)
  where
    insertItem acc (slot, x) = Map.insertWith (++) slot [x] acc
    runShard shardItems = Kernel.Prelude.concat <$> mapM shardOp (chunksOf bulkShardBatchSize shardItems)
    runChunk chunk = do
      awaitables <- mapM (awaitableFork "bulkShardedRedisBatch" . runShard) chunk
      results <- mapM (L.await Nothing) awaitables
      case partitionEithers results of
        ([], successes) -> pure (Kernel.Prelude.concat successes)
        (err : _, _) ->
          Error.throwError $ HedisReplyError $ "bulkShardedRedisBatch shard fork failed: " <> show err
    chunksOf k = DL.unfoldr step
      where
        step [] = Nothing
        step xs = Just (DL.splitAt k xs)

-- | Bulk SET-with-TTL via a single Lua script — one Redis command per call,
-- atomic on the server side. Designed to be passed as the per-shard action to
-- 'bulkShardedRedisBatch': all input pairs MUST hash to the same cluster slot
-- (use 'shardHashTag' to bucket), otherwise cluster will return a CROSSSLOT
-- error. Reply errors propagate via 'runHedis'.
-- Use it for less number of keys per call (up to ~100) to get the pipelining and atomicity benefits;
setExpMany ::
  (HedisFlow m env, TryException m, ToJSON a) =>
  ExpirationTime ->
  [(Text, a)] ->
  m ()
setExpMany _ [] = pure ()
setExpMany expirationTime pairs = withTimeRedis "RedisCluster" "setExpMany" . withLogTag "Redis" $ do
  prefKeys <- mapM (buildKey . fst) pairs
  let vals = map (BSL.toStrict . Ae.encode . snd) pairs
      ttlArg = cs (show (toInteger expirationTime) :: String) :: BS.ByteString
      script =
        "local ttl = tonumber(ARGV[1]) "
          <> "for i = 1, #KEYS do "
          <> "redis.call('SET', KEYS[i], ARGV[i + 1], 'EX', ttl) "
          <> "end "
          <> "return 'OK'"
  void . runHedis $ (Hedis.eval script prefKeys (ttlArg : vals) :: Redis (Either Reply Reply))
