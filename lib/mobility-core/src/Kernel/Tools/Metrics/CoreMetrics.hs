{-
  Copyright 2022-23, Juspay India Pvt Ltd

  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program is

  distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS

  FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of the GNU Affero

  General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Kernel.Tools.Metrics.CoreMetrics
  ( module Kernel.Tools.Metrics.CoreMetrics,
    module Reexport,
  )
where

import qualified Control.Monad.Catch as C
import qualified Data.Set as Set
import Data.Text as DT
import qualified EulerHS.Language as L
import EulerHS.Prelude as E
import Kernel.Beam.Types (ConfigVersionKey (..))
import Kernel.Tools.Metrics.CoreMetrics.Types as Reexport
import Kernel.Types.Error (GenericError (InternalError))
import Kernel.Types.Error.BaseError.HTTPError (BaseException (..), HTTPException (..), IsBaseError (toMessage), IsHTTPError (toErrorCode, toHttpCode), IsHTTPException)
import Kernel.Types.Time (Milliseconds, Seconds, getMilliseconds)
import Kernel.Utils.Servant.BaseUrl
import Prometheus as P
import Servant.Client (BaseUrl, ClientError (..), ResponseF (..))
import qualified Text.Regex as TR

incrementErrorCounterImplementation ::
  ( HasCoreMetrics r,
    L.MonadFlow m,
    MonadReader r m
  ) =>
  Text ->
  SomeException ->
  m ()
incrementErrorCounterImplementation errorContext err = do
  cmContainer <- asks (.coreMetrics)
  version <- asks (.version)
  url <- asks (.url)
  incrementErrorCounterImplementation' cmContainer errorContext err version url

addUrlCallRetriesImplementation ::
  ( HasCoreMetrics r,
    L.MonadFlow m,
    MonadReader r m
  ) =>
  BaseUrl ->
  Int ->
  m ()
addUrlCallRetriesImplementation url retryCount = do
  cmContainer <- asks (.coreMetrics)
  version <- asks (.version)
  addUrlCallRetriesImplementation' cmContainer url retryCount version

addUrlCallFailuresImplementation ::
  ( HasCoreMetrics r,
    L.MonadFlow m,
    MonadReader r m
  ) =>
  BaseUrl ->
  m ()
addUrlCallFailuresImplementation url = do
  cmContainer <- asks (.coreMetrics)
  version <- asks (.version)
  addUrlCallFailuresImplementation' cmContainer url version

addRequestLatencyImplementation ::
  ( HasCoreMetrics r,
    L.MonadFlow m,
    MonadReader r m
  ) =>
  Text ->
  Text ->
  Milliseconds ->
  Either ClientError a ->
  m ()
addRequestLatencyImplementation host serviceName dur status = do
  cmContainer <- asks (.coreMetrics)
  version <- asks (.version)
  url <- asks (.url)
  addRequestLatencyImplementation' cmContainer host serviceName dur status url version

addDatastoreLatencyImplementation ::
  ( HasCoreMetrics r,
    L.MonadFlow m,
    MonadReader r m
  ) =>
  Text ->
  Text ->
  Milliseconds ->
  m ()
addDatastoreLatencyImplementation storeType operation latency = do
  cmContainer <- asks (.coreMetrics)
  version <- asks (.version)
  L.runIO $
    whenM (shouldSampleLatency cmContainer.latencySampleRate) $
      withCachedLabel
        cmContainer.datastoresLatency
        (storeType, operation, version.getDeploymentVersion)
        (`P.observe` ((/ 1000) . fromIntegral $ getMilliseconds latency))

incrementSortedSetCounterImplementation ::
  ( HasCoreMetrics r,
    L.MonadFlow m,
    MonadReader r m
  ) =>
  Text ->
  m ()
incrementSortedSetCounterImplementation context = do
  cmContainer <- asks (.coreMetrics)
  version <- asks (.version)
  incrementSortedSetCounterImplementation' cmContainer context version

incrementStreamCounterImplementation ::
  ( HasCoreMetrics r,
    L.MonadFlow m,
    MonadReader r m
  ) =>
  Text ->
  m ()
incrementStreamCounterImplementation context = do
  cmContainer <- asks (.coreMetrics)
  version <- asks (.version)
  incrementStreamCounterImplementation' cmContainer context version

incrementStreamFailedCounterImplementation ::
  ( HasCoreMetrics r,
    L.MonadFlow m,
    MonadReader r m
  ) =>
  Text ->
  m ()
incrementStreamFailedCounterImplementation context = do
  cmContainer <- asks (.coreMetrics)
  version <- asks (.version)
  incrementStreamFailedCounterImplementation' cmContainer context version

incrementSchedulerFailureCounterImplementation ::
  ( HasCoreMetrics r,
    L.MonadFlow m,
    MonadReader r m
  ) =>
  Text ->
  m ()
incrementSchedulerFailureCounterImplementation context = do
  cmContainer <- asks (.coreMetrics)
  version <- asks (.version)
  incrementSchedulerFailureCounterImplementation' cmContainer context version

incrementSchedulerJobDisabledCounterImplementation ::
  ( HasCoreMetrics r,
    L.MonadFlow m,
    MonadReader r m
  ) =>
  Text ->
  m ()
incrementSchedulerJobDisabledCounterImplementation context = do
  cmContainer <- asks (.coreMetrics)
  version <- asks (.version)
  incrementSchedulerJobDisabledCounterImplementation' cmContainer context version

incrementProducerErrorImplementation ::
  ( HasCoreMetrics r,
    L.MonadFlow m,
    MonadReader r m
  ) =>
  Text ->
  m ()
incrementProducerErrorImplementation operation = do
  cmContainer <- asks (.coreMetrics)
  version <- asks (.version)
  L.runIO $
    P.withLabel
      cmContainer.producerError
      (operation, version.getDeploymentVersion)
      P.incCounter

addRequestLatencyImplementation' ::
  L.MonadFlow m =>
  CoreMetricsContainer ->
  Text ->
  Text ->
  Milliseconds ->
  Either ClientError a ->
  Maybe Text ->
  DeploymentVersion ->
  m ()
addRequestLatencyImplementation' cmContainer host serviceName dur status mbUrl version = do
  let requestLatencyMetric = cmContainer.requestLatency
  let sanitizedUrl =
        case mbUrl of
          Just url -> removeUUIDs url
          Nothing -> ""
  L.runIO $
    withCachedLabel
      requestLatencyMetric
      (host, serviceName, status', version.getDeploymentVersion, sanitizedUrl)
      (`P.observe` ((/ 1000) . fromIntegral $ getMilliseconds dur))
  where
    removeUUIDs :: Text -> Text
    removeUUIDs path = DT.pack . flip (TR.subRegex (TR.mkRegex "[0-9a-z]{8}-([0-9a-z]{4}-){3}[0-9a-z]{12}")) ":id" $ DT.unpack path
    status' =
      case status of
        Right _ -> "200"
        Left (FailureResponse _ (Response code _ _ _)) -> show code
        Left (DecodeFailure _ (Response code _ _ _)) -> show code
        Left (InvalidContentTypeHeader (Response code _ _ _)) -> show code
        Left (UnsupportedContentType _ (Response code _ _ _)) -> show code
        Left (ConnectionError _) -> "Connection error"

incrementErrorCounterImplementation' :: L.MonadFlow m => CoreMetricsContainer -> Text -> SomeException -> DeploymentVersion -> Maybe Text -> m ()
incrementErrorCounterImplementation' cmContainers errorContext exc version mbUrl
  | Just (HTTPException err) <- fromException exc = incCounter' err
  | Just (BaseException err) <- fromException exc = incCounter' . InternalError . fromMaybe (show err) $ toMessage err
  | otherwise = incCounter' . InternalError $ show exc
  where
    errorCounterMetric = cmContainers.errorCounter

    sanitizedUrl =
      case mbUrl of
        Just url -> removeUUIDs url
        Nothing -> ""
    removeUUIDs :: Text -> Text
    removeUUIDs path = DT.pack . flip (TR.subRegex (TR.mkRegex "[0-9a-z]{8}-([0-9a-z]{4}-){3}[0-9a-z]{12}")) ":id" $ DT.unpack path

    incCounter' :: (L.MonadFlow m, IsHTTPException e) => e -> m ()
    incCounter' err = do
      configVersion <- fromMaybe "none" <$> L.getOptionLocal ConfigVersionKey
      L.runIO $
        P.withLabel
          errorCounterMetric
          (show $ toHttpCode err, errorContext, toErrorCode err, version.getDeploymentVersion, sanitizedUrl, configVersion)
          P.incCounter

addUrlCallRetriesImplementation' :: L.MonadFlow m => CoreMetricsContainer -> BaseUrl -> Int -> DeploymentVersion -> m ()
addUrlCallRetriesImplementation' cmContainers url retryCount version = do
  let urlCallRetriesMetric = cmContainers.urlCallRetries
  L.runIO $
    P.withLabel
      urlCallRetriesMetric
      (showBaseUrlText url, show retryCount, version.getDeploymentVersion)
      P.incCounter

addUrlCallFailuresImplementation' :: L.MonadFlow m => CoreMetricsContainer -> BaseUrl -> DeploymentVersion -> m ()
addUrlCallFailuresImplementation' cmContainers url version = do
  let urlCallRetriesMetric = cmContainers.urlCallRetryFailures
  L.runIO $
    P.withLabel
      urlCallRetriesMetric
      (showBaseUrlText url, version.getDeploymentVersion)
      P.incCounter

incrementSortedSetCounterImplementation' :: L.MonadFlow m => CoreMetricsContainer -> Text -> DeploymentVersion -> m ()
incrementSortedSetCounterImplementation' cmContainers context version = do
  let sortedSetMetric = cmContainers.sortedSetCounter
  L.runIO $
    P.withLabel
      sortedSetMetric
      (context, version.getDeploymentVersion)
      P.incCounter

incrementStreamCounterImplementation' :: L.MonadFlow m => CoreMetricsContainer -> Text -> DeploymentVersion -> m ()
incrementStreamCounterImplementation' cmContainers context version = do
  let sortedSetMetric = cmContainers.streamCounter
  L.runIO $
    P.withLabel
      sortedSetMetric
      (context, version.getDeploymentVersion)
      P.incCounter

incrementStreamFailedCounterImplementation' :: L.MonadFlow m => CoreMetricsContainer -> Text -> DeploymentVersion -> m ()
incrementStreamFailedCounterImplementation' cmContainers context version = do
  let sortedSetMetric = cmContainers.streamFailedCounter
  L.runIO $
    P.withLabel
      sortedSetMetric
      (context, version.getDeploymentVersion)
      P.incCounter

addGenericLatencyImplementation ::
  ( HasCoreMetrics r,
    L.MonadFlow m,
    MonadReader r m
  ) =>
  Text ->
  Milliseconds ->
  m ()
addGenericLatencyImplementation operation latency = do
  cmContainer <- asks (.coreMetrics)
  version <- asks (.version)
  L.runIO $
    whenM (shouldSampleLatency cmContainer.latencySampleRate) $
      withCachedLabel
        cmContainer.genericLatency
        (operation, version.getDeploymentVersion)
        (`P.observe` ((/ 1000) . fromIntegral $ getMilliseconds latency))

incrementSchedulerFailureCounterImplementation' :: L.MonadFlow m => CoreMetricsContainer -> Text -> DeploymentVersion -> m ()
incrementSchedulerFailureCounterImplementation' cmContainers context version = do
  let sortedSetMetric = cmContainers.schedulerFailureCounter
  L.runIO $
    P.withLabel
      sortedSetMetric
      (context, version.getDeploymentVersion)
      P.incCounter

incrementSchedulerJobLifecycleCounterImplementation ::
  ( HasCoreMetrics r,
    L.MonadFlow m,
    MonadReader r m
  ) =>
  Text ->
  Text ->
  Text ->
  m ()
incrementSchedulerJobLifecycleCounterImplementation jobType status merchantOperatingCityId = do
  cmContainer <- asks (.coreMetrics)
  version <- asks (.version)
  incrementSchedulerJobLifecycleCounterImplementation' cmContainer jobType status merchantOperatingCityId version

incrementRedisMigrationErrorCounterImplementation ::
  ( HasCoreMetrics r,
    L.MonadFlow m,
    MonadReader r m
  ) =>
  Text ->
  Text ->
  Text ->
  m ()
incrementRedisMigrationErrorCounterImplementation operation store kind = do
  cmContainer <- asks (.coreMetrics)
  version <- asks (.version)
  L.runIO $
    P.withLabel
      cmContainer.redisMigrationErrorCounter
      (operation, store, kind, version.getDeploymentVersion)
      P.incCounter

incrementSchedulerJobLifecycleCounterImplementation' :: L.MonadFlow m => CoreMetricsContainer -> Text -> Text -> Text -> DeploymentVersion -> m ()
incrementSchedulerJobLifecycleCounterImplementation' cmContainers jobType status merchantOperatingCityId version =
  L.runIO $
    P.withLabel
      cmContainers.schedulerJobLifecycleCounter
      (jobType, status, merchantOperatingCityId, version.getDeploymentVersion)
      P.incCounter

addSchedulerProducerStageCountImplementation ::
  ( HasCoreMetrics r,
    L.MonadFlow m,
    MonadReader r m
  ) =>
  Text ->
  Int ->
  m ()
addSchedulerProducerStageCountImplementation stage n = do
  cmContainer <- asks (.coreMetrics)
  version <- asks (.version)
  addSchedulerProducerStageCountImplementation' cmContainer stage n version

addSchedulerProducerStageCountImplementation' :: L.MonadFlow m => CoreMetricsContainer -> Text -> Int -> DeploymentVersion -> m ()
addSchedulerProducerStageCountImplementation' cmContainers stage n version =
  -- addCounter rejects negative deltas; skip the no-op case entirely.
  when (n > 0) $
    L.runIO $
      P.withLabel
        cmContainers.schedulerProducerStageCounter
        (stage, version.getDeploymentVersion)
        (\c -> void $ P.addCounter c (fromIntegral n))

incrementSchedulerJobDisabledCounterImplementation' :: L.MonadFlow m => CoreMetricsContainer -> Text -> DeploymentVersion -> m ()
incrementSchedulerJobDisabledCounterImplementation' cmContainers context version = do
  let sortedSetMetric = cmContainers.schedulerJobDisabledCounter
  L.runIO $
    P.withLabel
      sortedSetMetric
      (context, version.getDeploymentVersion)
      P.incCounter

incrementGenericMetrics' ::
  ( HasCoreMetrics r,
    L.MonadFlow m,
    MonadReader r m
  ) =>
  Text ->
  m ()
incrementGenericMetrics' operation = do
  cmContainer <- asks (.coreMetrics)
  L.runIO $
    P.withLabel
      cmContainer.genericCounter
      operation
      P.incCounter

incrementConfigPilotSuccessCounter' ::
  ( HasCoreMetrics r,
    L.MonadFlow m,
    MonadReader r m
  ) =>
  Text ->
  m ()
incrementConfigPilotSuccessCounter' tableName = do
  cmContainer <- asks (.coreMetrics)
  L.runIO $
    P.withLabel
      cmContainer.configPilotSuccessCounter
      tableName
      P.incCounter

incrementConfigPilotFailureCounter' ::
  ( HasCoreMetrics r,
    L.MonadFlow m,
    MonadReader r m
  ) =>
  Text ->
  m ()
incrementConfigPilotFailureCounter' tableName = do
  cmContainer <- asks (.coreMetrics)
  L.runIO $
    P.withLabel
      cmContainer.configPilotFailureCounter
      tableName
      P.incCounter

incrementSystemConfigsFailedCounter' ::
  ( HasCoreMetrics r,
    L.MonadFlow m,
    MonadReader r m
  ) =>
  Text ->
  m ()
incrementSystemConfigsFailedCounter' operation = do
  cmContainer <- asks (.coreMetrics)
  L.runIO $
    P.withLabel
      cmContainer.systemConfigsFailedCounter
      operation
      P.incCounter

incrementRideStartCounter' ::
  ( HasCoreMetrics r,
    L.MonadFlow m,
    MonadReader r m
  ) =>
  Text ->
  m ()
incrementRideStartCounter' operation = do
  cmContainer <- asks (.coreMetrics)
  L.runIO $
    P.withLabel
      cmContainer.rideStartCounter
      operation
      P.incCounter

incrementRideEndCounter' ::
  ( HasCoreMetrics r,
    L.MonadFlow m,
    MonadReader r m
  ) =>
  Text ->
  m ()
incrementRideEndCounter' operation = do
  cmContainer <- asks (.coreMetrics)
  L.runIO $
    P.withLabel
      cmContainer.rideEndCounter
      operation
      P.incCounter

incrementRedisStreamProcessedImplementation ::
  ( HasCoreMetrics r,
    L.MonadFlow m,
    MonadReader r m
  ) =>
  m ()
incrementRedisStreamProcessedImplementation = do
  cmContainer <- asks (.coreMetrics)
  L.runIO $ P.incCounter cmContainer.redisStreamProcessedCounter

incrementRedisStreamDeadImplementation ::
  ( HasCoreMetrics r,
    L.MonadFlow m,
    MonadReader r m
  ) =>
  Int ->
  m ()
incrementRedisStreamDeadImplementation shardId = do
  cmContainer <- asks (.coreMetrics)
  L.runIO $ P.withLabel cmContainer.redisStreamDeadCounter (show shardId) P.incCounter

setRedisStreamLengthImplementation ::
  ( HasCoreMetrics r,
    L.MonadFlow m,
    MonadReader r m
  ) =>
  Int ->
  Integer ->
  m ()
setRedisStreamLengthImplementation shardId n = do
  cmContainer <- asks (.coreMetrics)
  L.runIO $ P.withLabel cmContainer.redisStreamLengthGauge (show shardId) (\g -> P.setGauge g (fromIntegral n))

setRedisStreamPendingImplementation ::
  ( HasCoreMetrics r,
    L.MonadFlow m,
    MonadReader r m
  ) =>
  Int ->
  Integer ->
  m ()
setRedisStreamPendingImplementation shardId n = do
  cmContainer <- asks (.coreMetrics)
  L.runIO $ P.withLabel cmContainer.redisStreamPendingGauge (show shardId) (\g -> P.setGauge g (fromIntegral n))

addGenericLatencyMetricsImplementation ::
  ( HasCoreMetrics r,
    L.MonadFlow m,
    MonadReader r m
  ) =>
  Text ->
  Seconds ->
  m ()
addGenericLatencyMetricsImplementation operation latency = do
  cmContainer <- asks (.coreMetrics)
  version <- asks (.version)
  L.runIO $
    withCachedLabel
      cmContainer.genericLatencyMetrics
      (operation, version.getDeploymentVersion)
      (`P.observe` fromIntegral latency)

addOpenTripPlannerResponseImplementation ::
  ( HasCoreMetrics r,
    L.MonadFlow m,
    MonadReader r m
  ) =>
  Text ->
  Text ->
  Text ->
  m ()
addOpenTripPlannerResponseImplementation queryType status errorCode = do
  cmContainer <- asks (.coreMetrics)
  version <- asks (.version)
  L.runIO $
    P.withLabel
      cmContainer.openTripPlannerResponseMetric
      (queryType, status, errorCode, version.getDeploymentVersion)
      P.incCounter

addOpenTripPlannerLatencyImplementation ::
  ( HasCoreMetrics r,
    L.MonadFlow m,
    MonadReader r m
  ) =>
  Text ->
  Text ->
  Milliseconds ->
  m ()
addOpenTripPlannerLatencyImplementation queryType status latency = do
  cmContainer <- asks (.coreMetrics)
  version <- asks (.version)
  L.runIO $
    withCachedLabel
      cmContainer.openTripPlannerLatencyMetric
      (queryType, status, version.getDeploymentVersion)
      (`P.observe` ((/ 1000) . fromIntegral $ getMilliseconds latency))

incrementSmsProviderResponseCounterImplementation ::
  ( HasCoreMetrics r,
    L.MonadFlow m,
    MonadReader r m
  ) =>
  Text ->
  Text ->
  m ()
incrementSmsProviderResponseCounterImplementation provider status = do
  cmContainer <- asks (.coreMetrics)
  version <- asks (.version)
  L.runIO $
    P.withLabel
      cmContainer.smsProviderResponseCounter
      (provider, status, version.getDeploymentVersion)
      P.incCounter

incrementTryExceptionCounterImplementation ::
  ( HasCoreMetrics r,
    L.MonadFlow m,
    MonadReader r m
  ) =>
  Text ->
  SomeException ->
  m ()
incrementTryExceptionCounterImplementation errorContext err = do
  cmContainer <- asks (.coreMetrics)
  version <- asks (.version)
  url <- asks (.url)
  incrementTryExceptionCounterImplementation' cmContainer errorContext err version url

incrementTryExceptionCounterImplementation' :: L.MonadFlow m => CoreMetricsContainer -> Text -> SomeException -> DeploymentVersion -> Maybe Text -> m ()
incrementTryExceptionCounterImplementation' cmContainers errorContext exc version mbUrl
  | Just (HTTPException err) <- fromException exc = incCounter' err
  | Just (BaseException err) <- fromException exc = incCounter' . InternalError . fromMaybe (show err) $ toMessage err
  | otherwise = incCounter' . InternalError $ show exc
  where
    tryExceptionCounterMetric = cmContainers.tryExceptionCounter

    sanitizedUrl =
      case mbUrl of
        Just url -> removeUUIDs url
        Nothing -> ""
    removeUUIDs :: Text -> Text
    removeUUIDs path = DT.pack . flip (TR.subRegex (TR.mkRegex "[0-9a-z]{8}-([0-9a-z]{4}-){3}[0-9a-z]{12}")) ":id" $ DT.unpack path

    incCounter' :: (L.MonadFlow m, IsHTTPException e) => e -> m ()
    incCounter' err = do
      configVersion <- fromMaybe "none" <$> L.getOptionLocal ConfigVersionKey
      L.runIO $
        P.withLabel
          tryExceptionCounterMetric
          (show $ toHttpCode err, errorContext, toErrorCode err, version.getDeploymentVersion, sanitizedUrl, configVersion)
          P.incCounter

withForkCountersImplementation ::
  ( HasCoreMetrics r,
    L.MonadFlow m,
    MonadReader r m
  ) =>
  Text ->
  Text ->
  m a ->
  m a
withForkCountersImplementation tag forkType action = do
  cmContainer :: CoreMetricsContainer <- asks (.coreMetrics)
  version :: DeploymentVersion <- asks (.version)
  tagLabel <- L.runIO $ forkTagLabel cmContainer.forkTagLabels tag
  let increment metric = L.runIO $ P.withLabel metric (tagLabel, forkType, version.getDeploymentVersion) P.incCounter
  C.bracket_ (increment cmContainer.forkStartedCounter) (increment cmContainer.forkFinishedCounter) action

forkTagLabelLimit :: Int
forkTagLabelLimit = 300

forkTagLabelLength :: Int
forkTagLabelLength = 32

{-# NOINLINE uuidRegex #-}
uuidRegex :: TR.Regex
uuidRegex = TR.mkRegex "[0-9a-fA-F]{8}-([0-9a-fA-F]{4}-){3}[0-9a-fA-F]{12}"

sanitizeForkTag :: Text -> Text
sanitizeForkTag tag =
  DT.take forkTagLabelLength $
    if DT.length tag < 36
      then tag
      else DT.pack $ TR.subRegex uuidRegex (DT.unpack tag) ":id"

forkTagLabel :: IORef (Set.Set Text) -> Text -> IO Text
forkTagLabel knownLabels tag = do
  let label = sanitizeForkTag tag
  atomicModifyIORef' knownLabels $ \known ->
    if Set.member label known
      then (known, label)
      else
        if Set.size known < forkTagLabelLimit
          then (Set.insert label known, label)
          else (known, "other")
