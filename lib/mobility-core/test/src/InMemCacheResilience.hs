{-
  Copyright 2022-23, Juspay India Pvt Ltd

  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program is

  distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS

  FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of the GNU Affero

  General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Adversarial tests for the in-memory cache's newest guarantees: cancelling a stuck background
-- rebuild, the exact background cap, a sweeper that nothing kills, clear wakes, and startup
-- globals that a cancelled request must not break.
--
-- The test binary runs the non-threaded RTS. Several tests rely on that to make a race
-- deterministic: an unsafe FFI call ('c_usleep') freezes every Haskell thread, as a long GC pause
-- would, and an allocation limit throws an asynchronous exception at a chosen allocation point.
module InMemCacheResilience (inMemCacheResilienceTests) where

import qualified Control.Concurrent as CC
import qualified Control.Concurrent.MVar as MVar
import qualified Control.Exception as CE
import qualified Control.Exception.Safe as Safe
import qualified Data.Aeson as Ae
import qualified Data.HashMap.Strict as HM
import qualified Data.List as DL
import qualified Data.Text as T
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime, getCurrentTime)
import qualified Data.Typeable as Typeable
import qualified EulerHS.Language as L
import EulerHS.Prelude
import qualified EulerHS.Runtime as R
import Foreign.C.Types (CInt (..), CUInt (..))
import qualified GHC.Conc.Sync as ConcSync
import qualified Kernel.Storage.InMem as IM
import qualified Kernel.Streaming.Kafka.Producer.Types as Kafka
import qualified Kernel.Tools.Metrics.CoreMetrics.Types as Metrics
import Kernel.Types.Flow (FlowR, runFlowR)
import Kernel.Types.Forkable (fork)
import Kernel.Types.InMemEnv
import Kernel.Types.Logging (Log (..), LogLevel (..), LoggerConfig (..))
import Kernel.Types.TryException (withTryCatch)
import qualified Kernel.Utils.IOLogging as IOLogging
import qualified Prometheus as Prom
import qualified System.Timeout as Timeout
import Test.Tasty
import Test.Tasty.HUnit
import qualified Prelude as P

-- | Blocks the calling OS thread. In the non-threaded RTS that freezes every Haskell thread.
foreign import ccall unsafe "unistd.h usleep" c_usleep :: CUInt -> IO CInt

------------------------------------------------------------------------------------------------
-- Harness (adapted from InMemCache.hs lines 1-180: same environment, plus a log recorder)
------------------------------------------------------------------------------------------------

type LogSink = IORef [(LogLevel, Text)]

data TestEnv = TestEnv
  { inMemEnv :: InMemEnv,
    requestId :: Maybe Text,
    sessionId :: Maybe Text,
    loggerEnv :: IOLogging.LoggerEnv,
    shouldLogRequestId :: Bool,
    kafkaProducerForART :: Maybe Kafka.KafkaProducerTools,
    coreMetrics :: Metrics.CoreMetricsContainer,
    version :: Metrics.DeploymentVersion,
    url :: Maybe Text,
    logSink :: LogSink
  }
  deriving (Generic)

-- | Every log line is recorded so a test can count them. It also goes to the real logger, so the
-- logger's own lazily built globals (secret redaction) are on the request path when a sink is set.
instance Log (FlowR TestEnv) where
  logOutput lvl msg = do
    sink <- asks (.logSink)
    logEnv <- asks (.loggerEnv)
    liftIO $ atomicModifyIORef' sink (\xs -> ((lvl, msg) : xs, ()))
    IOLogging.logOutputIO logEnv lvl msg Nothing Nothing
  withLogTag _ action = action

newtype LoaderFailed = LoaderFailed Int
  deriving (Show)

instance Exception LoaderFailed

silentLogger :: LoggerConfig
silentLogger =
  LoggerConfig
    { level = ERROR,
      logToFile = False,
      logFilePath = "/tmp/inmem-resilience-test.log",
      logToConsole = False,
      logRawSql = False,
      prettyPrinting = False
    }

fileLogger :: FilePath -> LoggerConfig
fileLogger path = silentLogger {level = INFO, logToFile = True, logFilePath = path}

newInMem :: InMemSettings -> UTCTime -> IO InMemEnv
newInMem settings now = do
  cacheRef <- newIORef (IM.defaultInMemCacheInfo now)
  inFlightRef <- newIORef HM.empty
  pure
    InMemEnv
      { enableInMem = True,
        maxInMemSize = 100000000,
        inMemHashMap = cacheRef,
        inMemSidecarEnv = Nothing,
        inMemManagementToken = Nothing,
        inMemServiceName = Nothing,
        inMemSettings = settings,
        inMemInFlight = inFlightRef
      }

withCacheCfg :: LoggerConfig -> InMemSettings -> (InMemEnv -> LogSink -> (forall a. FlowR TestEnv a -> IO a) -> IO b) -> IO b
withCacheCfg logCfg settings k =
  IOLogging.withLoggerEnv logCfg Nothing $ \logger -> do
    metrics <- Metrics.registerCoreMetricsContainer
    R.withFlowRuntime Nothing $ \flowRt -> do
      now <- getCurrentTime
      -- As 'IM.setupInMemEnv' does at startup.
      IM.initInMemGlobals
      inMem <- newInMem settings now
      sink <- newIORef []
      let env =
            TestEnv
              { inMemEnv = inMem,
                requestId = Nothing,
                sessionId = Nothing,
                loggerEnv = logger,
                shouldLogRequestId = False,
                kafkaProducerForART = Nothing,
                coreMetrics = metrics,
                version = Metrics.DeploymentVersion "test",
                url = Nothing,
                logSink = sink
              }
      k inMem sink (runFlowR flowRt env)

withCache :: InMemSettings -> (InMemEnv -> LogSink -> (forall a. FlowR TestEnv a -> IO a) -> IO b) -> IO b
withCache settings k = withCacheCfg silentLogger settings k

-- | Listed keys ("svc:list…") refresh in the background. maxStale 0.3 s and rebuildWaitLimit
-- 0.2 s, so inFlightMaxAge is 0.6 s.
baseBg :: InMemSettings
baseBg =
  defaultInMemSettings
    { backgroundRefreshKeys = ["svc:list"],
      backgroundRefreshWait = 0.02,
      maxStale = 0.3,
      rebuildWaitLimit = 0.2,
      maxBackgroundRebuilds = 4
    }

-- | Single flight with a long wait limit, so waits only end by a result or a clear.
dSettings :: InMemSettings
dSettings = defaultInMemSettings {singleFlight = True, rebuildWaitLimit = 2, maxStale = 0.3}

keyOf :: [Text] -> Text
keyOf parts = T.intercalate ":" parts <> "Int"

requestLabel :: String
requestLabel = "inmem-resilience-request"

-- | Run as a request: on a thread labelled as one, so a loader can tell a request's own (sync)
-- rebuild from a forked (background) one.
asRequest :: IO a -> IO a
asRequest action = do
  tid <- CC.myThreadId
  ConcSync.labelThread tid requestLabel
  action

spawnReqT :: IO a -> IO (ThreadId, MVar.MVar (Either SomeException a))
spawnReqT action = do
  resultVar <- MVar.newEmptyMVar
  tid <- forkIO $ CE.try (asRequest action) >>= MVar.putMVar resultVar
  pure (tid, resultVar)

spawnReq :: IO a -> IO (MVar.MVar (Either SomeException a))
spawnReq action = snd <$> spawnReqT action

awaitResult :: MVar.MVar (Either SomeException a) -> IO (Either SomeException a)
awaitResult resultVar =
  Timeout.timeout (20 * 1000000) (MVar.takeMVar resultVar)
    >>= maybe (assertFailure "a request never finished") pure

awaitValue :: MVar.MVar (Either SomeException Int) -> IO Int
awaitValue resultVar = awaitResult resultVar >>= either (\e -> assertFailure ("request failed: " <> P.show e)) pure

settleShort :: IO ()
settleShort = threadDelay 100000

cachedEntry :: InMemEnv -> Text -> IO (Maybe InMemKeyInfo)
cachedEntry inMem key = HM.lookup key . (.cache) <$> readIORef inMem.inMemHashMap

cachedInt :: Maybe InMemKeyInfo -> Maybe Int
cachedInt mbEntry = mbEntry >>= \keyInfo -> case keyInfo.cachedValue of InMemValue a -> Typeable.cast a

bgRecords :: InMemEnv -> IO Int
bgRecords inMem = HM.size . HM.filter (.inFlightBackground) <$> readIORef inMem.inMemInFlight

inFlightKeys :: InMemEnv -> IO [Text]
inFlightKeys inMem = DL.sort . HM.keys <$> readIORef inMem.inMemInFlight

waitUntil :: NominalDiffTime -> IO Bool -> IO Bool
waitUntil limit cond = do
  start <- getCurrentTime
  let go = do
        ok <- cond
        if ok
          then pure True
          else do
            t <- getCurrentTime
            if diffUTCTime t start > limit then pure False else threadDelay 10000 >> go
  go

sleepUntil :: UTCTime -> NominalDiffTime -> IO ()
sleepUntil t0 offset = do
  t <- getCurrentTime
  let remaining = offset - diffUTCTime t t0
  when (remaining > 0) $ threadDelay (P.ceiling (remaining * 1000000))

clearNow :: InMemEnv -> Text -> IO ()
clearNow inMem keyInfix = do
  t <- getCurrentTime
  void $ IM.clearInMem inMem t (Just keyInfix)

logsWith :: LogSink -> [Text] -> IO [Text]
logsWith sink needles = filter (\m -> all (`T.isInfixOf` m) needles) . map snd <$> readIORef sink

safeShow :: SomeException -> IO Text
safeShow e = either (\(_ :: SomeException) -> "<exception whose show throws>") T.pack <$> CE.try (CE.evaluate (let s = P.show e in length s `seq` s))

-- | Everything that reaches GHC's uncaught-exception handler while the action runs.
withUncaughtCapture :: (IORef [Text] -> IO a) -> IO a
withUncaughtCapture k = do
  seen <- newIORef []
  old <- ConcSync.getUncaughtExceptionHandler
  ConcSync.setUncaughtExceptionHandler (\e -> safeShow e >>= \s -> atomicModifyIORef' seen (\xs -> (s : xs, ())))
  k seen `CE.finally` ConcSync.setUncaughtExceptionHandler old

liveThreads :: IO [ThreadId]
liveThreads = do
  ts <- ConcSync.listThreads
  filterM (\t -> (`notElem` [ConcSync.ThreadFinished, ConcSync.ThreadDied]) <$> ConcSync.threadStatus t) ts

stuck :: IO ()
stuck = forever (threadDelay 1000000)

------------------------------------------------------------------------------------------------
-- Loader probes
------------------------------------------------------------------------------------------------

-- | Background loaders running across every key of a test.
data Meter = Meter {meterRunning :: IORef Int, meterMax :: IORef Int}

newMeter :: IO Meter
newMeter = Meter <$> newIORef 0 <*> newIORef 0

data Probe = Probe
  { probeStarted :: IORef Int,
    probeRunning :: IORef Int,
    probeMax :: IORef Int,
    probeBgRunning :: IORef Int,
    probeBgMax :: IORef Int,
    -- | (run, on a background thread, time)
    probeStarts :: IORef [(Int, Bool, UTCTime)],
    -- | (run, ended by an exception, time)
    probeEnds :: IORef [(Int, Bool, UTCTime)],
    probeScript :: Int -> IO (),
    probeMeter :: Meter
  }

newProbe :: Meter -> (Int -> IO ()) -> IO Probe
newProbe meter script =
  Probe <$> newIORef 0 <*> newIORef 0 <*> newIORef 0 <*> newIORef 0 <*> newIORef 0 <*> newIORef [] <*> newIORef [] <*> pure script <*> pure meter

onBackgroundThread :: IO Bool
onBackgroundThread = do
  tid <- CC.myThreadId
  lbl <- ConcSync.threadLabel tid
  pure (lbl /= Just requestLabel)

up :: IORef Int -> IORef Int -> IO ()
up cur mx = do
  n <- atomicModifyIORef' cur (\c -> (c + 1, c + 1))
  atomicModifyIORef' mx (\m -> (max m n, ()))

down :: IORef Int -> IO ()
down cur = atomicModifyIORef' cur (\c -> (c - 1, ()))

-- | Run @n@ of the probe's script, counted while it runs. Counting uses base exceptions, so a
-- cancel is counted too; the exception is rethrown unchanged.
probeRun :: Probe -> IO Int
probeRun p = CE.mask $ \restore -> do
  n <- atomicModifyIORef' p.probeStarted (\c -> (c + 1, c + 1))
  bg <- onBackgroundThread
  t0 <- getCurrentTime
  atomicModifyIORef' p.probeStarts (\xs -> ((n, bg, t0) : xs, ()))
  up p.probeRunning p.probeMax
  when bg $ up p.probeBgRunning p.probeBgMax >> up p.probeMeter.meterRunning p.probeMeter.meterMax
  r <- CE.try @SomeException (restore (p.probeScript n))
  down p.probeRunning
  when bg $ down p.probeBgRunning >> down p.probeMeter.meterRunning
  t1 <- getCurrentTime
  atomicModifyIORef' p.probeEnds (\xs -> ((n, isLeft r, t1) : xs, ()))
  either CE.throwIO (const (pure n)) r

probeLoader :: Probe -> FlowR TestEnv Int
probeLoader p = liftIO (probeRun p)

readVia :: (forall a. FlowR TestEnv a -> IO a) -> [Text] -> FlowR TestEnv Int -> IO Int
readVia run ks loader = asRequest (run (IM.withInMemCache ks 3600 loader))

runOf :: Int -> [(Int, Bool, UTCTime)] -> Maybe (Bool, UTCTime)
runOf n xs = (\(_, b, t) -> (b, t)) <$> DL.find (\(m, _, _) -> m == n) xs

------------------------------------------------------------------------------------------------
-- A value whose encoding never ends
------------------------------------------------------------------------------------------------

-- | Its encoding streams forever in constant memory: the list is built while it is encoded and
-- nothing holds its head (it depends on the field, so it is not floated to a retained constant).
newtype Endless = Endless Int

instance ToJSON Endless where
  toJSON _ = Ae.Null
  toEncoding (Endless start) = Ae.toEncoding (iterate (+ 1) start)

mkEntry :: InMemValue -> UTCTime -> UTCTime -> Int -> InMemKeyInfo
mkEntry value created used ttl =
  InMemKeyInfo {lastUsed = used, cachedValue = value, cacheDataSize = 0, createdAt = created, ttlInSeconds = fromIntegral ttl, staleSince = Nothing}

setEntries :: InMemEnv -> [(Text, InMemKeyInfo)] -> IO ()
setEntries inMem entries = atomicModifyIORef' inMem.inMemHashMap (\i -> (i {cache = HM.fromList entries}, ()))

------------------------------------------------------------------------------------------------
-- Tests
------------------------------------------------------------------------------------------------

inMemCacheResilienceTests :: TestTree
inMemCacheResilienceTests =
  testGroup
    "InMem resilience"
    [ testGroup "A cancel" [a1StuckLoaderCancelled, a2NoLateException],
      testGroup "B background cap" [b1BusyWhileSuperseded, b2CapUnderStorm],
      testGroup "C sweeper" [c6EndlessEncoding],
      testGroup "D clear wakes" [d1ClearWakeOneRebuilds, d2ClearWakeCap, d6FailuresCount, d6bOverdueCounts],
      testGroup "E startup globals" [e1KillSweep],
      testGroup "F regression" [f2NewerDataWins, f3RandomKills, f4BoundedGrowth]
    ]

------------------------------------------------------------------------------------------------
-- A. Cancelling a stuck background rebuild
------------------------------------------------------------------------------------------------

a1StuckLoaderCancelled :: TestTree
a1StuckLoaderCancelled =
  testCase "A1 stuck background loaders behind safe catch-alls are cancelled once at inFlightMaxAge and leave nothing behind" $
    withUncaughtCapture $ \uncaught ->
      withCache baseBg {maxBackgroundRebuilds = 20} $ \inMem sink run -> do
        meter <- newMeter
        caught <- newIORef ([] :: [Text])
        let noteCaught name = atomicModifyIORef' caught (\xs -> (name : xs, ()))
            seedThen act n = if n == 1 then pure () else act
            ioVariants :: [(Text, IO ())]
            ioVariants =
              [ ("iocatchany", stuck `Safe.catchAny` \_ -> noteCaught "iocatchany"),
                ("iotry", Safe.try stuck >>= either (\(_ :: SomeException) -> noteCaught "iotry") pure),
                ("iotryany", Safe.tryAny stuck >>= either (\_ -> noteCaught "iotryany") pure),
                ("iohandleany", Safe.handleAny (\_ -> noteCaught "iohandleany") stuck),
                ("ioretry", let go = stuck `Safe.catchAny` \_ -> noteCaught "ioretry" >> go in go)
              ]
            flowVariants :: [(Text, FlowR TestEnv Int -> FlowR TestEnv Int)]
            flowVariants =
              [ ("flowcatchany", \l -> l `Safe.catchAny` \_ -> liftIO (noteCaught "flowcatchany") >> pure (-1)),
                ("flowtry", \l -> Safe.try l >>= either (\(_ :: SomeException) -> liftIO (noteCaught "flowtry") >> pure (-1)) pure),
                ("flowhandleany", Safe.handleAny (\_ -> liftIO (noteCaught "flowhandleany") >> pure (-1))),
                ("flowretry", \l -> let go = l `Safe.catchAny` \_ -> liftIO (noteCaught "flowretry") >> go in go),
                ("flowtrycatch", \l -> withTryCatch "resilience" l >>= either (\_ -> liftIO (noteCaught "flowtrycatch") >> pure (-1)) pure)
              ]
        ioCases <- forM ioVariants $ \(name, act) -> do
          p <- newProbe meter (seedThen act)
          pure (name, p, probeLoader p)
        flowCases <- forM flowVariants $ \(name, wrap) -> do
          p <- newProbe meter (seedThen stuck)
          pure (name, p, wrap (probeLoader p))
        let cases = ioCases <> flowCases
            keysOf name = ["svc", "list", name]
        forM_ cases $ \(name, _, loader) -> readVia run (keysOf name) loader
        clearNow inMem "svc:list"
        before <- liveThreads
        forM_ cases $ \(name, _, loader) -> readVia run (keysOf name) loader
        ended <- waitUntil 3 $ allM (\(_, p, _) -> (== 0) <$> readIORef p.probeBgRunning) cases
        assertBool "every stuck background loader ended" ended
        threadDelay 100000
        forM_ cases $ \(name, p, _) -> do
          let key = keyOf (keysOf name)
              label = toString name <> ": "
          starts <- readIORef p.probeStarts
          ends <- readIORef p.probeEnds
          case (runOf 2 starts, runOf 2 ends) of
            (Just (bg, t1), Just (byException, t2)) -> do
              assertBool (label <> "run 2 ran in the background") bg
              assertBool (label <> "run 2 ended by the cancel") byException
              let took = diffUTCTime t2 t1
              assertBool (label <> "cancelled at about inFlightMaxAge (0.6 s); took " <> P.show took) (took >= 0.55 && took <= 1.2)
            _ -> assertFailure (label <> "background run 2 did not start and end")
          cancels <- logsWith sink ["in-mem background rebuild of " <> key <> " cancelled after"]
          failures <- logsWith sink ["in-mem background rebuild failed for " <> key]
          assertEqual (label <> "the cancel is logged once") 1 (length cancels)
          assertEqual (label <> "no failure is logged") 0 (length failures)
          assertEqual (label <> "the old value is still served") (Just 1) . cachedInt =<< cachedEntry inMem key
          assertEqual (label <> "one seed run and one background run") 2 =<< readIORef p.probeStarted
        assertEqual "no catch-all handler saw the cancel" [] =<< readIORef caught
        assertEqual "no in-flight record is left" [] =<< inFlightKeys inMem
        afterThreads <- liveThreads
        leakedLabels <- mapM ConcSync.threadLabel (afterThreads DL.\\ before)
        assertEqual "no rebuild or timer thread is left running" [] leakedLabels
        assertEqual "nothing reached the uncaught-exception handler" [] =<< readIORef uncaught

-- | Both deadlines pass while the runtime is frozen, so the timer and the action wake in the same
-- scheduler pass. Run in both orders: in one of them the action is scheduled first and finishes,
-- then 'withRebuildTimeout' kills the timer, which (forked masked) is runnable and about to throw.
a2NoLateException :: TestTree
a2NoLateException =
  testCaseInfo "A2 a rebuild that finishes just as the timer fires gets no late exception and logs no cancel" $ do
    outcomes <- forM (concat (replicate 3 [(100000 :: Int, 150000 :: Int), (150000, 100000)])) $ \(timerMicros, actionMicros) -> do
      cancels <- newIORef (0 :: Int)
      finished <- newIORef False
      _ <- forkIO $ threadDelay 30000 >> void (c_usleep 250000)
      let limit = fromIntegral timerMicros / 1000000 :: NominalDiffTime
      r <- CE.try @SomeException $ IM.withRebuildTimeout limit (atomicModifyIORef' cancels (\c -> (c + 1, ()))) (threadDelay actionMicros >> writeIORef finished True)
      done <- readIORef finished
      n <- readIORef cancels
      threadDelay 50000
      pure (done, either (Just . P.show) (const Nothing) r, n)
    let late = [(e, n) | (True, Just e, n) <- outcomes]
        spurious = [n | (True, _, n) <- outcomes, n > 0]
        completed = length [() | (True, _, _) <- outcomes]
        cancelled = length [() | (False, _, _) <- outcomes]
    assertEqual "no exception after the action finished (exception, cancels logged)" [] late
    assertEqual "no cancel logged for an action that finished" [] spurious
    pure ("attempts: " <> P.show completed <> " finished, " <> P.show cancelled <> " cancelled before finishing")

------------------------------------------------------------------------------------------------
-- B. Exact background cap and one loader per key
------------------------------------------------------------------------------------------------

b1BusyWhileSuperseded :: TestTree
b1BusyWhileSuperseded =
  testCase "B1 a stale read while a superseded background rebuild runs starts nothing; its cancel frees the slot" $
    withCache baseBg {backgroundRefreshWait = 0.01} $ \inMem sink run -> do
      meter <- newMeter
      p <- newProbe meter (\n -> when (n > 1) $ onBackgroundThread >>= \bg -> when bg stuck)
      let ks = ["svc", "list", "busy"]
          key = keyOf ks
          rd = readVia run ks (probeLoader p)
      _ <- rd
      t0 <- getCurrentTime
      clearNow inMem "svc:list:busy"
      v1 <- rd
      assertEqual "the stale read is served the old value" 1 v1
      sleepUntil t0 0.4
      v2 <- rd
      assertEqual "past maxStale a sync takeover rebuilds" 3 v2
      inFlight <- readIORef inMem.inMemInFlight
      assertBool "the stuck background record moved under supersededKey" (HM.member (IM.supersededKey key) inFlight)
      assertEqual "it keeps its slot" 1 =<< bgRecords inMem
      clearNow inMem "svc:list:busy"
      vs <- replicateM 5 rd
      assertEqual "busy: the old value, as Busy" (replicate 5 3) vs
      assertEqual "no loader starts while the superseded one may run" 3 =<< readIORef p.probeStarted
      cancelled <- waitUntil 2 ((== 0) <$> readIORef p.probeBgRunning)
      assertBool "the stuck superseded rebuild is cancelled" cancelled
      threadDelay 30000
      assertEqual "its record and slot are released" [] =<< inFlightKeys inMem
      cancels <- logsWith sink ["in-mem background rebuild of " <> key <> " cancelled after"]
      assertEqual "the cancel is logged once" 1 (length cancels)

b2CapUnderStorm :: TestTree
b2CapUnderStorm =
  testCase "B2 running background loaders never exceed maxBackgroundRebuilds, superseded ones included" $
    withCache baseBg {maxBackgroundRebuilds = 2, backgroundRefreshWait = 0.01} $ \inMem _ run -> do
      meter <- newMeter
      gate <- MVar.newEmptyMVar
      let names = ["k" <> show i <> "x" | i <- [1 .. 6 :: Int]]
      probes <- forM names $ \name -> do
        p <- newProbe meter (\n -> when (n > 1) $ onBackgroundThread >>= \bg -> when bg (MVar.readMVar gate))
        pure (name, p)
      let keysOf name = ["svc", "list", name]
          storm = do
            results <- forM (concat (replicate 5 probes)) $ \(name, p) -> spawnReq (run (IM.withInMemCache (keysOf name) 3600 (probeLoader p)))
            forM_ results awaitValue
      forM_ probes $ \(name, p) -> readVia run (keysOf name) (probeLoader p)
      t0 <- getCurrentTime
      clearNow inMem "svc:list"
      storm
      assertEqual "two background rebuilds hold the two slots" 2 =<< bgRecords inMem
      sleepUntil t0 0.35
      forM_ probes $ \(name, p) -> readVia run (keysOf name) (probeLoader p)
      clearNow inMem "svc:list"
      storm
      assertEqual "the two superseded records still hold both slots" 2 =<< bgRecords inMem
      MVar.putMVar gate ()
      ended <- waitUntil 2 ((== 0) <$> readIORef meter.meterRunning)
      assertBool "the held loaders ended" ended
      storm
      _ <- waitUntil 2 ((== 0) <$> readIORef meter.meterRunning)
      maxSeen <- readIORef meter.meterMax
      assertBool ("at most 2 background loaders ran at once; saw " <> P.show maxSeen) (maxSeen <= 2)
      _ <- waitUntil 1 (null <$> inFlightKeys inMem)
      assertEqual "nothing left in flight" [] =<< inFlightKeys inMem

------------------------------------------------------------------------------------------------
-- C. The sweeper survives everything
------------------------------------------------------------------------------------------------

-- | Not an exception: an endless value, put in directly. The cycle never encodes what it holds,
-- so it must not hang on one.
c6EndlessEncoding :: TestTree
c6EndlessEncoding =
  testCase "C6 a value whose encoding never ends does not stop the cycle (TTL expiry still runs)" $ do
    now <- getCurrentTime
    inMem <- newInMem baseBg now
    start <- length <$> readIORef inMem.inMemInFlight
    let expired = ("acct:expired", mkEntry (InMemValue (5 :: Int)) (addUTCTime (-10) now) now 1)
    setEntries inMem [expired, ("bad:endless", mkEntry (InMemValue (Endless start)) now now 3600)]
    ref <- newIORef Nothing
    done <- MVar.newEmptyMVar
    -- No exception is thrown into the cycle: the timeout is on this thread only.
    tid <- forkIO $ CE.try @SomeException (IM.inMemCleanupCycle Nothing inMem ref) >>= \_ -> MVar.putMVar done ()
    finished <- isJust <$> Timeout.timeout 3000000 (MVar.readMVar done)
    expiredLeft <- HM.member "acct:expired" . (.cache) <$> readIORef inMem.inMemHashMap
    -- Stop it either way before the next test.
    unless finished $ killThread tid >> void (Timeout.timeout 2000000 (MVar.readMVar done))
    assertBool "the cycle finished within 3 s" finished
    assertBool "the expired entry was dropped" (not expiredLeft)

------------------------------------------------------------------------------------------------
-- D. Clear wakes
------------------------------------------------------------------------------------------------

-- | A request W0 holding the key's rebuild and @n@ requests waiting on it; every loader run waits
-- for the gate.
heldWaiters :: (forall a. FlowR TestEnv a -> IO a) -> [Text] -> Int -> IO (Probe, MVar.MVar (), [MVar.MVar (Either SomeException Int)])
heldWaiters run ks n = do
  meter <- newMeter
  gate <- MVar.newEmptyMVar
  p <- newProbe meter (\_ -> MVar.readMVar gate)
  let req = spawnReq (run (IM.withInMemCache ks 3600 (probeLoader p)))
  w0 <- req
  settleShort
  ws <- replicateM n req
  settleShort
  pure (p, gate, w0 : ws)

d1ClearWakeOneRebuilds :: TestTree
d1ClearWakeOneRebuilds =
  testCase "D1 a clear wakes the waiters of an overtaken rebuild: one rebuilds, the rest wait on it, and the wakes use no attempt" $
    withCache dSettings $ \inMem _ run -> do
      let ks = ["acct", "dwake"]
      (p, gate, reqs) <- heldWaiters run ks 5
      assertEqual "one loader" 1 =<< readIORef p.probeStarted
      counts <- forM [1 .. 3 :: Int] $ \_ -> clearNow inMem "acct:dwake" >> settleShort >> readIORef p.probeStarted
      MVar.putMVar gate ()
      vs <- mapM awaitValue reqs
      assertEqual "exactly one more loader per clear, three times (more than maxClaimAttempts)" [2, 3, 4] counts
      assertEqual "each claimer gets its own load; the others share the last one" [1, 2, 3, 4, 4, 4] (DL.sort vs)
      assertEqual "no other loader" 4 =<< readIORef p.probeStarted
      assertEqual "nothing in flight" [] =<< inFlightKeys inMem
      assertEqual "the last rebuild is stored" (Just 4) . cachedInt =<< cachedEntry inMem (keyOf ks)

d2ClearWakeCap :: TestTree
d2ClearWakeCap =
  testCase "D2 clear wakes are capped at 8; then an overtaken wait counts as a failure; then the request builds alone" $
    withCache dSettings $ \inMem _ run -> do
      (p, gate, reqs) <- heldWaiters run ["acct", "dcap"] 12
      counts <- forM [1 .. 11 :: Int] $ \_ -> clearNow inMem "acct:dcap" >> settleShort >> readIORef p.probeStarted
      MVar.putMVar gate ()
      rs <- mapM awaitResult reqs
      -- Since a clear wakes through 'inFlightWake' and leaves the result for waiters on their
      -- lenient try (past 8 wakes they take an overtaken value loaded after they arrived): the
      -- 9th clear starts that try's one shared rebuild, and later clears start nothing more.
      -- It was [2, 3, 4, 5, 6, 7, 8, 9, 10, 13, 13]: the lenient try did not exist.
      assertEqual "loaders started after each clear" [2, 3, 4, 5, 6, 7, 8, 9, 10, 10, 10] counts
      assertEqual "every request got a value" 13 (length (filter isRight rs))
      assertEqual "nothing in flight" [] =<< inFlightKeys inMem

d6FailuresCount :: TestTree
d6FailuresCount =
  testCase "D6 failed rebuilds count against maxClaimAttempts: after two, the waiters build alone" $
    withCache dSettings $ \_ _ run -> do
      meter <- newMeter
      gate <- MVar.newEmptyMVar
      failGate1 <- MVar.newEmptyMVar
      failGate2 <- MVar.newEmptyMVar
      -- Each failing run fails only when told, so the other waiters have joined it by then.
      let script n
            | n == 1 = MVar.readMVar failGate1 >> CE.throwIO (LoaderFailed n)
            | n == 2 = MVar.readMVar failGate2 >> CE.throwIO (LoaderFailed n)
            | otherwise = MVar.readMVar gate
      p <- newProbe meter script
      let req = spawnReq (run (IM.withInMemCache ["acct", "dfail"] 3600 (probeLoader p)))
      w0 <- req
      settleShort
      ws <- replicateM 5 req
      settleShort
      MVar.putMVar failGate1 ()
      settleShort
      afterFirst <- readIORef p.probeStarted
      MVar.putMVar failGate2 ()
      settleShort
      afterSecond <- readIORef p.probeStarted
      MVar.putMVar gate ()
      r0 <- awaitResult w0
      rs <- mapM awaitResult ws
      assertEqual "run 1 fails: one waiter claims run 2, the rest wait on it" 2 afterFirst
      assertEqual "run 2 fails too: the other four build alone" 6 afterSecond
      assertBool "the first request gets run 1's failure" (isLeft r0)
      assertEqual "one waiter gets run 2's failure" 1 (length (filter isLeft rs))

d6bOverdueCounts :: TestTree
d6bOverdueCounts =
  testCase "D6b an overdue rebuild is taken over once; at the 2 x rebuildWaitLimit cap the remaining waiters build alone" $
    withCache defaultInMemSettings {singleFlight = True, rebuildWaitLimit = 0.2, maxStale = 0.3} $ \_ _ run -> do
      meter <- newMeter
      gate <- MVar.newEmptyMVar
      p <- newProbe meter (\_ -> MVar.readMVar gate)
      let req = spawnReq (run (IM.withInMemCache ["acct", "doverdue"] 3600 (probeLoader p)))
      t0 <- getCurrentTime
      w0 <- req
      ws <- replicateM 4 req
      sleepUntil t0 0.1
      s1 <- readIORef p.probeStarted
      sleepUntil t0 0.32
      s2 <- readIORef p.probeStarted
      sleepUntil t0 0.6
      s3 <- readIORef p.probeStarted
      MVar.putMVar gate ()
      mapM_ awaitResult (w0 : ws)
      -- Run 1's lease ends at 0.2 s: one waiter takes over with run 2. At 0.4 s run 2's lease and the
      -- waiters' caps (0.4 s from arrival) end together: the three still waiting build alone.
      assertEqual "one loader, one takeover, then the rest alone at the cap" [1, 2, 5] [s1, s2, s3]

------------------------------------------------------------------------------------------------
-- E. Startup globals
------------------------------------------------------------------------------------------------

-- | Run the action on a fresh request thread that receives 'CE.AllocationLimitExceeded', an
-- asynchronous exception like a cancelled request's 'CE.ThreadKilled', once it has allocated
-- @limit@ bytes (checked every 4 KiB block).
killedAt :: Int -> IO a -> IO (Either SomeException a)
killedAt limit action = do
  resultVar <- MVar.newEmptyMVar
  _ <- forkIO $ do
    r <- CE.try $ do
      ConcSync.setAllocationCounter (fromIntegral limit)
      ConcSync.enableAllocationLimit
      asRequest action
    ConcSync.disableAllocationLimit
    MVar.putMVar resultVar r
  fromMaybe (Left (toException (CE.ErrorCall "the killed request never ended"))) <$> Timeout.timeout 10000000 (MVar.takeMVar resultVar)

sweepSettings :: InMemSettings
sweepSettings =
  defaultInMemSettings
    { singleFlight = True,
      backgroundRefreshKeys = ["svc:list"],
      backgroundRefreshWait = 0.05,
      maxStale = 0.3,
      rebuildWaitLimit = 0.2,
      maxBackgroundRebuilds = 64,
      ttlJitterPercent = 10
    }

-- | Longer than 36 characters, with a UUID: the fork-counter label goes through its regex.
longForkTag :: Text
longForkTag = "resilience-fork-0f8e3a52-9c1d-4b7e-8f3a-2d6c9e1b7a40"

e1KillSweep :: TestTree
e1KillSweep =
  testCaseInfo "E1 kill-sweep: a request killed at every allocation point leaves forks, logs, metrics and cache paths working" $
    withUncaughtCapture $ \uncaught ->
      withCacheCfg (fileLogger "/tmp/inmem-resilience-sweep.log") sweepSettings $ \inMem _ run -> do
        let name i = "s" <> show i <> "x"
            pathOnce :: Int -> FlowR TestEnv ()
            pathOnce i = do
              L.logInfo ("inmem-resilience" :: Text) ("sweep " <> show i)
              logOutput ERROR ("sweep " <> show i <> " token=abcdef123456 session=xyz")
              fork "resilience-sweep" (pure ())
              fork longForkTag (pure ())
              _ <- IM.withInMemCache ["svc", "list", name i] 3600 (pure (i + 1))
              _ <- IM.withInMemCache ["acct", name i] 3600 (pure i)
              pure ()
            seed i = do
              _ <- readVia run ["svc", "list", name i] (pure i)
              clearNow inMem (name i)
            verify :: Int -> IO (Either Text ())
            verify i = do
              childA <- MVar.newEmptyMVar
              childB <- MVar.newEmptyMVar
              r <- CE.try @SomeException $
                asRequest $
                  run $ do
                    L.logInfo ("inmem-resilience" :: Text) "verify"
                    logOutput ERROR "verify token=abcdef123456 session=xyz"
                    fork "resilience-verify" (liftIO (void (MVar.tryPutMVar childA ())))
                    fork longForkTag (liftIO (void (MVar.tryPutMVar childB ())))
                    a <- IM.withInMemCache ["acct", "v" <> name i] 3600 (pure (i * 2))
                    b <- IM.withInMemCache ["svc", "list", "w" <> name i] 3600 (pure (i * 3))
                    pure (a, b)
              clearNow inMem ("w" <> name i)
              r2 <- CE.try @SomeException $ readVia run ["svc", "list", "w" <> name i] (pure (i * 5))
              refreshed <- waitUntil 2 ((== Just (i * 5)) . cachedInt <$> cachedEntry inMem (keyOf ["svc", "list", "w" <> name i]))
              ra <- Timeout.timeout 2000000 (MVar.readMVar childA)
              rb <- Timeout.timeout 2000000 (MVar.readMVar childB)
              case (r, r2) of
                (Left e, _) -> Left . ("a later request failed: " <>) <$> safeShow e
                (_, Left e) -> Left . ("a later stale read failed: " <>) <$> safeShow e
                (Right (a, b), Right _)
                  | a /= i * 2 || b /= i * 3 -> pure (Left "a later request got a wrong value")
                  | isNothing ra || isNothing rb -> pure (Left "a later fork never ran")
                  | not refreshed -> pure (Left "a later background rebuild never stored its value")
                  | otherwise -> pure (Right ())
            loop :: Int -> Int -> Int -> IO (Either Text Int)
            loop i limit okStreak
              | i >= 4000 = pure (Left ("no request completed within " <> show limit <> " bytes"))
              | okStreak >= 3 = pure (Right i)
              | otherwise = do
                seed i
                outcome <- killedAt limit (run (pathOnce i))
                v <- verify i
                case v of
                  Left err -> do
                    how <- either safeShow (const (pure "it completed")) outcome
                    pure (Left ("after a request was killed at " <> show limit <> " bytes (" <> how <> "): " <> err))
                  Right () -> loop (i + 1) (limit + 4096) (if isRight outcome then okStreak + 1 else 0)
        result <- loop 0 0 0
        _ <- waitUntil 2 (null <$> inFlightKeys inMem)
        leftover <- inFlightKeys inMem
        seen <- readIORef uncaught
        case result of
          Left err -> assertFailure (toString err)
          Right n -> do
            assertEqual "no in-flight record left by the killed requests" [] leftover
            assertEqual "nothing reached the uncaught-exception handler" [] seen
            pure ("requests killed at " <> P.show n <> " allocation points, 4 KiB apart; every later request worked")

------------------------------------------------------------------------------------------------
-- F. Regression
------------------------------------------------------------------------------------------------

f2NewerDataWins :: TestTree
f2NewerDataWins =
  testCase "F2 newer data wins: an older load never overwrites a newer one, createdAt is the load start, a matching clear blocks the store" $
    withCache defaultInMemSettings $ \inMem _ run -> do
      meter <- newMeter
      gateA <- MVar.newEmptyMVar
      loadStartB <- newIORef Nothing
      p <- newProbe meter (\n -> if n == 1 then MVar.readMVar gateA else when (n == 2) (getCurrentTime >>= writeIORef loadStartB . Just))
      let ks = ["acct", "f2"]
      a <- spawnReq (run (IM.withInMemCache ks 3600 (probeLoader p)))
      settleShort
      beforeB <- getCurrentTime
      vB <- readVia run ks (probeLoader p)
      MVar.putMVar gateA ()
      vA <- awaitValue a
      entry <- cachedEntry inMem (keyOf ks)
      mbLoadB <- readIORef loadStartB
      assertEqual "each request gets its own load" (1, 2) (vA, vB)
      assertEqual "the newer load stays cached" (Just 2) (cachedInt entry)
      assertBool "createdAt is when the newer load started" (fromMaybe False ((\e loadB -> e.createdAt >= beforeB && e.createdAt <= loadB) <$> entry <*> mbLoadB))
      let loadWithClear keyName clearInfix = do
            gate <- MVar.newEmptyMVar
            pc <- newProbe meter (\_ -> MVar.readMVar gate)
            c <- spawnReq (run (IM.withInMemCache ["acct", keyName] 3600 (probeLoader pc)))
            settleShort
            clearNow inMem clearInfix
            MVar.putMVar gate ()
            _ <- awaitValue c
            cachedInt <$> cachedEntry inMem (keyOf ["acct", keyName])
      matching <- loadWithClear "f2c" "acct:f2c"
      other <- loadWithClear "f2d" "zzz-other"
      assertEqual "a load a matching clear overtook is not stored" Nothing matching
      assertEqual "a clear of other keys does not block the store" (Just 1) other

f3RandomKills :: TestTree
f3RandomKills =
  testCase "F3 requests killed at random points leave no in-flight record and nothing uncaught" $
    withUncaughtCapture $ \uncaught ->
      withCache baseBg {singleFlight = True, maxBackgroundRebuilds = 64} $ \inMem _ run -> do
        meter <- newMeter
        p <- newProbe meter (\n -> threadDelay ((n * 7919) `mod` 15000))
        forM_ [1 .. 120 :: Int] $ \i -> do
          let ks = if even i then ["svc", "list", "r" <> show (i `mod` 7)] else ["acct", "r" <> show (i `mod` 5)]
          when (i `mod` 3 == 0) $ clearNow inMem "r"
          (tid, r) <- spawnReqT (run (IM.withInMemCache ks 3600 (probeLoader p)))
          threadDelay ((i * 3571) `mod` 12000)
          killThread tid
          void (awaitResult r)
        _ <- waitUntil 2 ((== 0) <$> readIORef p.probeRunning)
        _ <- waitUntil 1 (null <$> inFlightKeys inMem)
        assertEqual "no in-flight record left" [] =<< inFlightKeys inMem
        assertEqual "nothing reached the uncaught-exception handler" [] =<< readIORef uncaught

f4BoundedGrowth :: TestTree
f4BoundedGrowth =
  testCase "F4 bounded growth: entries, records, threads and the clear log return to baseline; metric labels stay bounded" $
    withCache baseBg {singleFlight = True, backgroundRefreshWait = 0.01} $ \inMem _ run -> do
      meter <- newMeter
      p <- newProbe meter (\_ -> pure ())
      before <- liveThreads
      let keyParts :: Int -> [Text]
          keyParts i = if even i then ["svc", "list", "g" <> show i] else ["acct", "g" <> show i]
      forM_ [1 .. 300 :: Int] $ \i -> do
        _ <- asRequest (run (IM.withInMemCache (keyParts i) 1 (probeLoader p)))
        clearNow inMem ("g" <> show i)
        when (i `mod` 3 == 0) $ void (asRequest (run (IM.withInMemCache (keyParts (i - 1)) 1 (probeLoader p))))
      _ <- waitUntil 2 ((== 0) <$> readIORef p.probeRunning)
      threadDelay 1700000 -- every TTL (1 s) has passed, and every stale listed key is past maxStale
      ref <- newIORef Nothing
      IM.inMemCleanupCycle Nothing inMem ref
      info <- readIORef inMem.inMemHashMap
      -- Let threads killed during the cycle finish exiting before counting: the non-threaded RTS
      -- forks a helper per 'System.Timeout.timeout', and a
      -- helper just killed still shows as running until it gets to run.
      threadDelay 100000
      afterThreads <- liveThreads
      metricsText <- decodeUtf8 <$> Prom.exportMetricsAsText :: IO Text
      let cacheMetricLines = filter ("inmem_cache_" `T.isPrefixOf`) (T.lines metricsText)
          keyLabels = filter (\l -> ":g" `T.isInfixOf` l) cacheMetricLines
      assertEqual "no entry is left" 0 (HM.size info.cache)
      assertEqual "cacheSize is back to 0" 0 info.cacheSize
      -- Spec change: the log keeps one entry per infix cleared within the prune age, not the last
      -- 256 clears.
      assertBool ("the clear log is bounded: " <> P.show (HM.size info.latestClears)) (HM.size info.latestClears <= 256)
      assertEqual "no in-flight record is left" [] =<< inFlightKeys inMem
      assertEqual "no thread is left" [] (afterThreads DL.\\ before)
      assertEqual "no cache key leaks into a metric label" [] keyLabels
