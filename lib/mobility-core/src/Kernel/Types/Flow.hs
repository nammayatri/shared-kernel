{-
  Copyright 2022-23, Juspay India Pvt Ltd

  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program is

  distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS

  FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of the GNU Affero

  General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Kernel.Types.Flow (FlowR, runFlowR, HasFlowHandlerR, logRequestIdForFork) where

import Control.Concurrent (myThreadId)
import qualified Control.Monad.Catch as C
import Control.Monad.IO.Unlift
import Data.Aeson
import Data.Default.Class
import qualified Data.Map.Strict as M
import qualified EulerHS.Extra.IOProfile as EIOP
import qualified EulerHS.Interpreters as I
import qualified EulerHS.Language as L
import EulerHS.Prelude
import qualified EulerHS.Runtime as R
import Kernel.Beam.Lib.UtilsTH
import qualified Kernel.Beam.Types as KBT
import Kernel.Prelude hiding (forM_, mapM_)
import Kernel.Storage.Beam.SystemConfigs
import Kernel.Storage.Esqueleto.Config
import Kernel.Storage.Hedis.Config
import Kernel.Tools.ARTUtils (ArtData (..), HasARTFlow, pushToKafka)
import qualified Kernel.Tools.IOProfiler as IOP
import qualified Kernel.Tools.Metrics.CoreMetrics as Metrics
import Kernel.Tools.Metrics.CoreMetrics.Types
import Kernel.Types.CacheFlow
import Kernel.Types.CloudTag (tagLocalGuid)
import Kernel.Types.Forkable
import Kernel.Types.Logging
import Kernel.Types.MonadGuid
import Kernel.Types.Time
import Kernel.Types.TryException
import qualified Kernel.Utils.IOLogging as IOLogging
import Kernel.Utils.Logging
import Prometheus (MonadMonitor (..))

runFlowR :: R.FlowRuntime -> r -> FlowR r a -> IO a
runFlowR flowRt r (FlowR x) = I.runFlow flowRt . runReaderT x $ r

newtype FlowR r a = FlowR {unFlowR :: ReaderT r L.Flow a}
  deriving newtype
    ( Functor,
      Applicative,
      Monad,
      MonadReader r,
      MonadThrow,
      MonadCatch,
      MonadMask
    )

type HasFlowHandlerR m r =
  ( HasCacheConfig r,
    HasCoreMetrics r,
    HasInMemEnv r,
    HedisFlow m r,
    EsqDBFlow m r,
    IOLogging.HasLog r,
    HasSchemaName SystemConfigsT
  )

instance L.MonadFlow (FlowR r) where
  {-# INLINEABLE callServantAPI #-}
  callServantAPI mbMgrSel url cl = FlowR $ L.callServantAPI mbMgrSel url cl
  {-# INLINEABLE callAPIUsingManager #-}
  callAPIUsingManager mgr url cl = FlowR $ L.callAPIUsingManager mgr url cl
  {-# INLINEABLE lookupHTTPManager #-}
  lookupHTTPManager mMgrSel = FlowR $ L.lookupHTTPManager mMgrSel
  {-# INLINEABLE getHTTPManager #-}
  getHTTPManager settings = FlowR $ L.getHTTPManager settings
  {-# INLINEABLE getConfig #-}
  getConfig k = FlowR $ L.getConfig k
  {-# INLINEABLE setConfig #-}
  setConfig k v = FlowR $ L.setConfig k v
  {-# INLINEABLE trySetConfig #-}
  trySetConfig k v = FlowR $ L.trySetConfig k v
  {-# INLINEABLE delConfig #-}
  delConfig k = FlowR $ L.delConfig k
  {-# INLINEABLE acquireConfigLock #-}
  acquireConfigLock k = FlowR $ L.acquireConfigLock k
  {-# INLINEABLE releaseConfigLock #-}
  releaseConfigLock k = FlowR $ L.releaseConfigLock k
  {-# INLINEABLE modifyConfig #-}
  modifyConfig k f = FlowR $ L.modifyConfig k f
  {-# INLINEABLE modifyOption #-}
  modifyOption k f = FlowR $ L.modifyOption k f
  {-# INLINEABLE delOptionLocal #-}
  delOptionLocal k = FlowR $ L.delOptionLocal k

  -- "callHTTPWithCert" seems DEPRECATED, it advises the following in Euler-hs comments:-
  -- Use "getHTTPManager"/"callHTTPUsingManager" instead. This method does not allow custom CA store
  -- Commenting it out, to be deleted in a later iteration.
  -- {-# INLINEABLE callHTTPWithCert #-}
  -- callHTTPWithCert url cert = FlowR $ L.callHTTPWithCert url cert

  {-# INLINEABLE evalLogger' #-}
  evalLogger' logAct = FlowR $ L.evalLogger' logAct
  {-# INLINEABLE runIO' #-}
  runIO' descr ioAct = FlowR $ L.runIO' descr ioAct
  {-# INLINEABLE getOption #-}
  getOption k = FlowR $ L.getOption k
  {-# INLINEABLE setOption #-}
  setOption k v = FlowR $ L.setOption k v
  {-# INLINEABLE getOptionLocal #-}
  getOptionLocal k = FlowR $ L.getOptionLocal k
  {-# INLINEABLE setOptionLocal #-}
  setOptionLocal k v = FlowR $ L.setOptionLocal k v
  {-# INLINEABLE delOption #-}
  delOption k = FlowR $ L.delOption k
  {-# INLINEABLE generateGUID #-}
  generateGUID = FlowR (tagLocalGuid <$> L.generateGUID)
  {-# INLINEABLE runSysCmd #-}
  runSysCmd cmd = FlowR $ L.runSysCmd cmd
  {-# INLINEABLE initSqlDBConnection #-}
  initSqlDBConnection cfg = FlowR $ L.initSqlDBConnection cfg
  {-# INLINEABLE deinitSqlDBConnection #-}
  deinitSqlDBConnection conn = FlowR $ L.deinitSqlDBConnection conn
  {-# INLINEABLE getSqlDBConnection #-}
  getSqlDBConnection cfg = FlowR $ L.getSqlDBConnection cfg
  {-# INLINEABLE initKVDBConnection #-}
  initKVDBConnection cfg = FlowR $ L.initKVDBConnection cfg
  {-# INLINEABLE deinitKVDBConnection #-}
  deinitKVDBConnection conn = FlowR $ L.deinitKVDBConnection conn
  {-# INLINEABLE getKVDBConnection #-}
  getKVDBConnection cfg = FlowR $ L.getKVDBConnection cfg
  {-# INLINEABLE runDB #-}
  runDB conn dbAct = FlowR $ L.runDB conn dbAct
  {-# INLINEABLE runTransaction #-}
  runTransaction conn dbAct = FlowR $ L.runTransaction conn dbAct
  {-# INLINEABLE await #-}
  await mbMcs awaitable = FlowR $ L.await mbMcs awaitable
  {-# INLINEABLE runSafeFlow #-}
  runSafeFlow flow = FlowR $ L.runSafeFlow flow
  {-# INLINEABLE runKVDB #-}
  runKVDB cName act = FlowR $ L.runKVDB cName act
  {-# INLINEABLE runPubSub #-}
  runPubSub act = FlowR $ L.runPubSub act
  {-# INLINEABLE publish #-}
  publish channel payload = FlowR $ L.publish channel payload
  {-# INLINEABLE subscribe #-}
  subscribe channels cb = FlowR $ L.subscribe channels cb
  {-# INLINEABLE psubscribe #-}
  psubscribe channels cb = FlowR $ L.psubscribe channels cb
  {-# INLINEABLE withModifiedRuntime #-}
  withModifiedRuntime f flow = FlowR $ L.withModifiedRuntime f flow
  {-# INLINEABLE setLoggerContext #-}
  setLoggerContext k v = FlowR $ L.setLoggerContext k v
  {-# INLINEABLE getLoggerContext #-}
  getLoggerContext k = FlowR $ L.getLoggerContext k
  {-# INLINEABLE setLoggerContextMap #-}
  setLoggerContextMap m = FlowR $ L.setLoggerContextMap m
  {-# INLINEABLE callHTTPUsingManager #-}
  callHTTPUsingManager mgr url = FlowR . L.callHTTPUsingManager mgr url
  {-# INLINEABLE fork #-}
  fork (FlowR f) = FlowR $ L.fork f
  {-# INLINEABLE awaitableFork #-}
  awaitableFork (FlowR f) = FlowR $ L.awaitableFork f

-- {-# INLINEABLE callAPIUsingManager #-}
-- callAPIUsingManager f flow = FlowR $ L.callAPIUsingManager f flow
-- {-# INLINEABLE lookupHTTPManager #-}
-- lookupHTTPManager f flow = FlowR $ L.lookupHTTPManager f flow
-- {-# INLINEABLE getHTTPManager #-}
-- getHTTPManager f flow = FlowR $ L.getHTTPManager f flow
-- {-# INLINEABLE callHTTPUsingManager #-}
-- callHTTPUsingManager f flow = FlowR $ L.callHTTPUsingManager f flow
-- {-# INLINEABLE setLoggerContext #-}
-- setLoggerContext f flow = FlowR $ L.setLoggerContext f flow
-- {-# INLINEABLE setLoggerContext #-}
-- setLoggerContext f flow = FlowR $ L.setLoggerContext f flow
-- {-# INLINEABLE setLoggerContext #-}
-- setLoggerContext f flow = FlowR $ L.setLoggerContext f flow
-- {-# INLINEABLE setLoggerContext #-}
-- setLoggerContext f flow = FlowR $ L.setLoggerContext f flow
-- {-# INLINEABLE setLoggerContext #-}
-- setLoggerContext f flow = FlowR $ L.setLoggerContext f flow
-- {-# INLINEABLE setLoggerContext #-}
-- setLoggerContext f flow = FlowR $ L.setLoggerContext f flow
-- {-# INLINEABLE setLoggerContext #-}
-- setLoggerContext f flow = FlowR $ L.setLoggerContext f flow
-- {-# INLINEABLE setLoggerContext #-}
-- setLoggerContext f flow = FlowR $ L.setLoggerContext f flow
-- {-# INLINEABLE setLoggerContext #-}
-- setLoggerContext f flow = FlowR $ L.setLoggerContext f flow
-- {-# INLINEABLE setLoggerContext #-}
-- setLoggerContext f flow = FlowR $ L.setLoggerContext f flow
-- {-# INLINEABLE setLoggerContext #-}
-- setLoggerContext f flow = FlowR $ L.setLoggerContext f flow

-- `L.callAPIUsingManager', `L.lookupHTTPManager', `L.getHTTPManager',
--       `L.callHTTPUsingManager', `L.getLoggerContext',
--       `L.setLoggerContextMap', `L.modifyOption', `L.delOptionLocal',
--       `L.getConfig', `L.setConfig', `L.modifyConfig', `L.trySetConfig',
--       `L.delConfig', `L.acquireConfigLock',
--       `L.releaseConfigLock', and `L.fork'

instance MonadIO (FlowR r) where
  liftIO = FlowR . L.runIO

instance {-# OVERLAPPABLE #-} IOLogging.HasLog r => Log (FlowR r) where
  logOutput = IOLogging.logOutputImplementation
  withLogTag lc (FlowR flowR) = FlowR $ IOLogging.withLogTagImplementation lc flowR
  withIOProfileChecked kind op target isOk action =
    asks (.loggerEnv.ioProfiler) >>= \case
      Nothing -> action
      Just profiler -> do
        t0 <- liftIO IOP.nowMs
        allocBefore <- liftIO $ IOP.allocCounter profiler -- Nothing unless IO_MEMPROFILE_DIR is set
        let record ok = do
              allocAfter <- liftIO $ IOP.allocCounter profiler
              t1 <- liftIO IOP.nowMs
              tid <- liftIO myThreadId
              liftIO . IOP.recordIOEvent profiler $
                IOP.IOProfEvent "logical" kind op target t0 t1 (show tid) Nothing ok (IOP.allocBetween allocBefore allocAfter)
        -- a call that throws is recorded as failed (ok = false), then the exception goes on as before
        res <- action `C.onException` record False
        record (isOk res)
        pure res

instance MonadTime (FlowR r) where
  getCurrentTime = liftIO getCurrentTime

instance MonadClock (FlowR r) where
  getClockTime = liftIO getClockTime

instance Metrics.HasCoreMetrics r => Metrics.CoreMetrics (FlowR r) where
  addRequestLatency = Metrics.addRequestLatencyImplementation
  addDatastoreLatency = Metrics.addDatastoreLatencyImplementation
  incrementErrorCounter = Metrics.incrementErrorCounterImplementation
  addUrlCallRetries = Metrics.addUrlCallRetriesImplementation
  addUrlCallRetryFailures = Metrics.addUrlCallFailuresImplementation
  incrementSortedSetCounter = Metrics.incrementSortedSetCounterImplementation
  incrementStreamCounter = Metrics.incrementStreamCounterImplementation
  incrementStreamFailedCounter = Metrics.incrementStreamFailedCounterImplementation
  addGenericLatency = Metrics.addGenericLatencyImplementation
  incrementSchedulerFailureCounter = Metrics.incrementSchedulerFailureCounterImplementation
  incrementSchedulerJobDisabledCounter = Metrics.incrementSchedulerJobDisabledCounterImplementation
  incrementSchedulerJobLifecycleCounter = Metrics.incrementSchedulerJobLifecycleCounterImplementation
  addSchedulerProducerStageCount = Metrics.addSchedulerProducerStageCountImplementation
  incrementProducerError = Metrics.incrementProducerErrorImplementation
  incrementGenericMetrics = Metrics.incrementGenericMetrics'
  incrementConfigPilotSuccessCounter = Metrics.incrementConfigPilotSuccessCounter'
  incrementConfigPilotFailureCounter = Metrics.incrementConfigPilotFailureCounter'
  incrementSystemConfigsFailedCounter = Metrics.incrementSystemConfigsFailedCounter'
  incrementRideStartCounter = Metrics.incrementRideStartCounter'
  incrementRideEndCounter = Metrics.incrementRideEndCounter'
  incrementRedisStreamProcessed = Metrics.incrementRedisStreamProcessedImplementation
  incrementRedisStreamDead = Metrics.incrementRedisStreamDeadImplementation
  setRedisStreamLength = Metrics.setRedisStreamLengthImplementation
  setRedisStreamPending = Metrics.setRedisStreamPendingImplementation
  addGenericLatencyMetrics = Metrics.addGenericLatencyMetricsImplementation
  addOpenTripPlannerResponse = Metrics.addOpenTripPlannerResponseImplementation
  addOpenTripPlannerLatency = Metrics.addOpenTripPlannerLatencyImplementation
  incrementTryExceptionCounter = Metrics.incrementTryExceptionCounterImplementation
  incrementSmsProviderResponseCounter = Metrics.incrementSmsProviderResponseCounterImplementation
  withForkCounters = Metrics.withForkCountersImplementation

instance MonadMonitor (FlowR r) where
  doIO = liftIO

instance MonadGuid (FlowR r) where
  generateGUIDText = FlowR (tagLocalGuid <$> L.generateGUID)

instance (Log (FlowR r), Metrics.CoreMetrics (FlowR r)) => PeerFork (FlowR r) where
  forkPeer tag action = do
    seedLocalOptions <- carryForkLocalOptions
    newLocalOptions <- newMVar mempty
    awaitable <- FlowR $ ReaderT $ L.forkFlow' tag . L.withModifiedRuntime (refreshLocalOptions newLocalOptions) . runReaderT (unFlowR $ Metrics.withForkCounters tag "awaitable_fork" (seedLocalOptions >> handlePeerForkExc tag action))
    pure (either (Left . show) Right <$> L.await Nothing awaitable)

handlePeerForkExc :: (Log (FlowR r), Metrics.CoreMetrics (FlowR r)) => Text -> FlowR r a -> FlowR r a
handlePeerForkExc tag f = do
  res <- try f
  case res of
    Right a -> return a
    Left e -> do
      logError $ "forkPeer Thread " <> show tag <> " died with error: " <> makeLogSomeException e
      Metrics.incrementErrorCounter "AWAITABLE_FORK_THREAD_ERROR" e
      liftIO $ throwIO e

instance (Log (FlowR r), Metrics.CoreMetrics (FlowR r), HasARTFlow r) => Forkable (FlowR r) where
  fork tag f = withLogTag ("Fork " <> tag) $ do
    seedLocalOptions <- carryForkLocalOptions
    newLocalOptions <- newMVar mempty
    profiledF <- profileFork tag (handleForkExecution tag f)
    -- logRequestIdForFork tag
    FlowR $ ReaderT $ L.forkFlow tag . L.withModifiedRuntime (refreshLocalOptions newLocalOptions) . runReaderT (unFlowR $ Metrics.withForkCounters tag "fork" (seedLocalOptions >> profiledF))

  forkMultiple tagAndFunction = do
    seedLocalOptions <- carryForkLocalOptions
    newLocalOptions <- newMVar mempty
    profiledF <- profileFork "multiple-Forks" (handleForkExecutionMultiple tagAndFunction)
    FlowR $ ReaderT $ L.forkFlow "multiple-Forks" . L.withModifiedRuntime (refreshLocalOptions newLocalOptions) . runReaderT (unFlowR $ Metrics.withForkCounters "multiple-Forks" "fork_multiple" (seedLocalOptions >> profiledF))

  awaitableFork tag f = do
    seedLocalOptions <- carryForkLocalOptions
    newLocalOptions <- newMVar mempty
    profiledF <- profileFork tag (handleExc f)
    FlowR $ ReaderT $ L.forkFlow' tag . L.withModifiedRuntime (refreshLocalOptions newLocalOptions) . runReaderT (unFlowR $ Metrics.withForkCounters tag "awaitable_fork" (seedLocalOptions >> profiledF))
    where
      handleExc f' = do
        res <- try f'
        case res of
          Right a -> return a
          Left e -> do
            logError $ "awaitableFork Thread " <> show tag <> " died with error: " <> makeLogSomeException e
            Metrics.incrementErrorCounter "AWAITABLE_FORK_THREAD_ERROR" e
            liftIO $ throwIO e

instance (Log (FlowR r), Metrics.CoreMetrics (FlowR r)) => TryException (FlowR r) where
  withTryCatch label action =
    handleExc action
    where
      handleExc f' = do
        res <- try f'
        case res of
          Right a -> return $ Right a
          Left e -> do
            logError $ "withTryCatch [" <> label <> "] died with error: " <> makeLogSomeException e
            Metrics.incrementTryExceptionCounter label e
            return $ Left e

logRequestIdForFork :: (Log (FlowR r), HasARTFlow r, Metrics.CoreMetrics (FlowR r)) => Text -> FlowR r ()
logRequestIdForFork tag = do
  shouldLogRequestId <- asks (.shouldLogRequestId)
  when (shouldLogRequestId && tag /= "ArtData") $ do
    requestId <- fromMaybe "" <$> asks (.requestId)
    kafkaConn <- asks (.kafkaProducerForART)
    timestamp <- getCurrentTime
    let response = def {requestId = requestId, forkedTag = Just tag, timestamp = Just timestamp}
    liftIO $ pushToKafka kafkaConn (encode response) "ART-Logs" requestId

handleForkExecutionMultiple :: (Log (FlowR r), Metrics.CoreMetrics (FlowR r), HasARTFlow r) => [(Text, FlowR r ())] -> FlowR r ()
handleForkExecutionMultiple tagAndFunction = forM_ tagAndFunction $ \(tag, f) -> do
  handleForkExecution tag f

handleForkExecution :: (Log (FlowR r), Metrics.CoreMetrics (FlowR r)) => Text -> FlowR r () -> FlowR r ()
handleForkExecution tag f = try f >>= (`whenLeft` err)
  where
    err (e :: SomeException) = do
      logError $ "Thread " <> tag <> " died with error: " <> makeLogSomeException e
      Metrics.incrementErrorCounter "FORKED_THREAD_ERROR" e

refreshLocalOptions :: MVar (M.Map Text Any) -> R.FlowRuntime -> R.FlowRuntime
refreshLocalOptions newLocalOptions flowRt = flowRt {R._optionsLocal = newLocalOptions}

-- | Local options that must be inherited by a forked flow.
carryForkLocalOptions :: FlowR r (FlowR r ())
carryForkLocalOptions = do
  mTxnId <- L.getOptionLocal KBT.TxnIdKey
  mConfigVersion <- L.getOptionLocal KBT.ConfigVersionKey
  mIOSink <- L.getOptionLocal EIOP.IOProfileSinkKey
  pure $ do
    maybe (pure ()) (L.setOptionLocal KBT.TxnIdKey) mTxnId
    maybe (pure ()) (L.setOptionLocal KBT.ConfigVersionKey) mConfigVersion
    maybe (pure ()) (L.setOptionLocal EIOP.IOProfileSinkKey) mIOSink

-- | With an IO profiler on the request: counts the fork as running (so the
-- profile is only closed once it ends) and records its start with the parent
-- thread. Call in the parent; run the returned flow in the child.
profileFork :: HasField "loggerEnv" r IOLogging.LoggerEnv => Text -> FlowR r a -> FlowR r (FlowR r a)
profileFork tag child =
  asks (.loggerEnv.ioProfiler) >>= \case
    Nothing -> pure child
    Just profiler -> do
      parentTid <- liftIO myThreadId
      liftIO $ IOP.forkStarted profiler
      -- the whole child, including recording its start, sits inside the 'finally': the fork count taken
      -- above is released exactly once, even if the child never gets as far as running its action
      pure $
        ( do
            tid <- liftIO myThreadId
            now <- liftIO IOP.nowMs
            liftIO . IOP.recordIOEvent profiler $
              IOP.IOProfEvent "meta" "fork" "start" tag now now (show tid) (Just (show parentTid)) True Nothing
            child
        )
          -- the fork's allocation line must be recorded before 'forkFinished', which may write the events out; the
          -- inner 'finally' still runs 'forkFinished' if recording that line fails or is interrupted, so the fork
          -- count is always released and the profile still gets written
          `C.finally` liftIO (IOP.recordForkEnd profiler tag `C.finally` IOP.forkFinished profiler)
