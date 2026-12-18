{-
  Copyright 2022-23, Juspay India Pvt Ltd

  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program is

  distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS

  FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of the GNU Affero

  General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Adversarial concurrency tests for the in-memory cache: re-claiming, cancellation at every
-- point of a claim, background refresh slots and staleness, and storms that mix all of it.
-- Interleavings are pinned with per-run gates wherever the code allows it; where a wait limit
-- is the thing under test, the margins are several hundred milliseconds.
module InMemCacheConcurrency (inMemCacheConcurrencyTests) where

import qualified Control.Concurrent as CC
import qualified Control.Concurrent.MVar as MVar
import qualified Control.Exception as CE
import qualified Data.HashMap.Strict as HM
import qualified Data.List as DL
import qualified Data.Text as T
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime, getCurrentTime)
import Data.Typeable (cast, typeOf)
import EulerHS.Prelude
import qualified EulerHS.Runtime as R
import qualified Kernel.Storage.InMem as IM
import qualified Kernel.Streaming.Kafka.Producer.Types as Kafka
import qualified Kernel.Tools.Metrics.CoreMetrics.Types as Metrics
import Kernel.Types.Flow (FlowR, runFlowR)
import Kernel.Types.InMemEnv
import Kernel.Types.Logging (LogLevel (..), LoggerConfig (..))
import Kernel.Types.Time (Seconds (..))
import qualified Kernel.Utils.IOLogging as IOLogging
import qualified System.Environment as Se
import qualified System.Random as Random
import qualified System.Timeout as Timeout
import Test.Tasty
import Test.Tasty.HUnit

inMemCacheConcurrencyTests :: TestTree
inMemCacheConcurrencyTests =
  testGroup
    "InMem cache concurrency (adversarial)"
    [ testGroup
        "single-flight re-claim"
        [ testCase "clear overtakes a sync rebuild (unlisted key): late arrivals never join it" (testClearOvertakesSync "pl:o;" sfSettings),
          testCase "a claim that finds a fresh value uses it and runs no loader" testClaimFindsFreshValue,
          testCase "a loader exception reaches the request that ran it, unchanged" testLoaderExceptionUnchanged
        ],
      testGroup
        "cancellation"
        [ testCase "random cancels of the read that starts a background rebuild (3ms wait)" (testRandomStarterKills 0.003),
          testCase "starter cancelled after the hand-off: the rebuild keeps its record and slot" testStarterCancelledAfterHandOff
        ],
      testGroup
        "background refresh"
        [ testCase "past maxBackgroundRebuilds stale reads start nothing" testCapAcrossKeys,
          testCase "after an overtaken rebuild ends, the next stale read starts a fresh one" testAfterOvertakenEndsNextStarts
        ],
      testGroup
        "settings and cleanup"
        [ testCase "huge wait settings still wait; overflowing counts keep defaults" testHugeWaitsStillWait,
          testCase "jittered TTL is never longer and at most ttlJitterPercent shorter" testJitterBounds,
          testCase "a dead in-flight record delays a request at most rebuildWaitLimit" testDeadRecordBounded
        ],
      testGroup
        "races and storms"
        [ testCase "a claim working from a pre-clear snapshot must not replace a live post-clear rebuild" testPreClearSnapshotTakeover,
          testCase "storm: listed and unlisted keys, clears, failures, cancellations, LRU and cleanup" (runStorm stormMixed),
          testCase "storm: loaders slower than the wait limits (takeovers, superseded records)" (runStorm stormSlow)
        ]
    ]

-- Harness (copied from InMemCache, lines 1-175).

data TestEnv = TestEnv
  { inMemEnv :: InMemEnv,
    requestId :: Maybe Text,
    sessionId :: Maybe Text,
    loggerEnv :: IOLogging.LoggerEnv,
    shouldLogRequestId :: Bool,
    kafkaProducerForART :: Maybe Kafka.KafkaProducerTools,
    coreMetrics :: Metrics.CoreMetricsContainer,
    version :: Metrics.DeploymentVersion,
    url :: Maybe Text
  }
  deriving (Generic)

newtype LoaderFailed = LoaderFailed Int
  deriving (Show, Eq)

instance Exception LoaderFailed

newtype Boom = Boom Text
  deriving (Show, Eq)

instance Exception Boom

silentLoggerConfig :: LoggerConfig
silentLoggerConfig =
  LoggerConfig
    { level = ERROR,
      logToFile = False,
      logFilePath = "/tmp/inmem-cache-test.log",
      logToConsole = False,
      logRawSql = False,
      prettyPrinting = False
    }

type Run = forall a. FlowR TestEnv a -> IO a

withCache :: InMemSettings -> (InMemEnv -> Run -> IO b) -> IO b
withCache = withCacheSized 100000000

-- | A cache with the given size limit and settings, and a way to run flows against it.
withCacheSized :: Integer -> InMemSettings -> (InMemEnv -> Run -> IO b) -> IO b
withCacheSized maxSize settings k =
  IOLogging.withLoggerEnv silentLoggerConfig Nothing $ \logger -> do
    metrics <- Metrics.registerCoreMetricsContainer
    R.withFlowRuntime Nothing $ \flowRt -> do
      now <- getCurrentTime
      -- As 'IM.setupInMemEnv' does at startup.
      IM.initInMemGlobals
      cacheRef <- newIORef (IM.defaultInMemCacheInfo now)
      inFlightRef <- newIORef HM.empty
      let inMem =
            InMemEnv
              { enableInMem = True,
                maxInMemSize = maxSize,
                inMemHashMap = cacheRef,
                inMemSidecarEnv = Nothing,
                inMemManagementToken = Nothing,
                inMemServiceName = Nothing,
                inMemSettings = settings,
                inMemInFlight = inFlightRef
              }
          env =
            TestEnv
              { inMemEnv = inMem,
                requestId = Nothing,
                sessionId = Nothing,
                loggerEnv = logger,
                shouldLogRequestId = False,
                kafkaProducerForART = Nothing,
                coreMetrics = metrics,
                version = Metrics.DeploymentVersion "test",
                url = Nothing
              }
      k inMem (runFlowR flowRt env)

sfSettings :: InMemSettings
sfSettings = defaultInMemSettings {singleFlight = True, rebuildWaitLimit = 20}

-- | "bg:" keys are refreshed in the background. Single-flight stays off: listed keys get it anyway.
bgSettings :: InMemSettings
bgSettings =
  defaultInMemSettings
    { backgroundRefreshKeys = ["bg:"],
      backgroundRefreshWait = 0,
      maxStale = 30,
      maxBackgroundRebuilds = 4,
      rebuildWaitLimit = 20
    }

clearLocally :: InMemEnv -> Maybe Text -> IO ()
clearLocally inMem mbInfix = do
  now <- getCurrentTime
  atomicModifyIORef' inMem.inMemHashMap (\old -> (applyInMemClear inMem.inMemSettings now mbInfix old, ()))

cachedEntry :: InMemEnv -> Text -> IO (Maybe InMemKeyInfo)
cachedEntry inMem key = HM.lookup key . (.cache) <$> readIORef inMem.inMemHashMap

-- | The cached Int and whether a clear marked it stale.
cachedState :: InMemEnv -> Text -> IO (Maybe (Int, Bool))
cachedState inMem key = do
  mbEntry <- cachedEntry inMem key
  pure $ do
    keyInfo <- mbEntry
    v <- case keyInfo.cachedValue of InMemValue a -> cast a
    pure (v, isJust keyInfo.staleSince)

-- Probe loader: run n returns n, and can be held at a gate or made to fail.

data Probe = Probe
  { pStarted :: IORef Int,
    pActive :: IORef Int,
    pPeak :: IORef Int,
    pHolds :: IORef (HM.HashMap Int (MVar.MVar ())),
    pFailing :: IORef [Int]
  }

newProbe :: IO Probe
newProbe = Probe <$> newIORef 0 <*> newIORef 0 <*> newIORef 0 <*> newIORef HM.empty <*> newIORef []

probeLoader :: Probe -> FlowR TestEnv Int
probeLoader p = liftIO $ do
  n <- atomicModifyIORef' p.pStarted (\c -> (c + 1, c + 1))
  a <- atomicModifyIORef' p.pActive (\c -> (c + 1, c + 1))
  atomicModifyIORef' p.pPeak (\pk -> (max pk a, ()))
  let body = do
        gate <- HM.lookup n <$> readIORef p.pHolds
        whenJust gate MVar.readMVar
        failing <- readIORef p.pFailing
        when (n `elem` failing) $ CE.throwIO (LoaderFailed n)
        pure n
  body `CE.finally` atomicModifyIORef' p.pActive (\c -> (c - 1, ()))

-- | Hold loader run n at a gate until 'release'.
hold :: Probe -> Int -> IO ()
hold p n = do
  gate <- MVar.newEmptyMVar
  atomicModifyIORef' p.pHolds (\m -> (HM.insert n gate m, ()))

release :: Probe -> Int -> IO ()
release p n = do
  gate <- HM.lookup n <$> readIORef p.pHolds
  whenJust gate $ \g -> void (MVar.tryPutMVar g ())

releaseAll :: Probe -> IO ()
releaseAll p = readIORef p.pHolds >>= mapM_ (\g -> void (MVar.tryPutMVar g ())) . HM.elems

startedRuns :: Probe -> IO Int
startedRuns p = readIORef p.pStarted

-- | Release every gate and wait until no loader runs and nothing is in flight.
finishUp :: InMemEnv -> Probe -> IO ()
finishUp inMem p = do
  releaseAll p
  waitUntil "every loader to end" 5 ((== 0) <$> readIORef p.pActive)
  waitUntil "the in-flight map to drain" 5 (inFlightEmpty inMem)

-- Threads and timing.

-- | Run in a new thread; the result, including an asynchronous exception that killed it, lands
-- in the MVar.
spawnK :: IO a -> IO (ThreadId, MVar.MVar (Either SomeException a))
spawnK action = do
  resultVar <- MVar.newEmptyMVar
  tid <- CE.mask_ $ CC.forkIOWithUnmask $ \unmask -> CE.try (unmask action) >>= MVar.putMVar resultVar
  pure (tid, resultVar)

micros :: Double -> Int
micros secs = round (secs * 1000000)

awaitWithin :: String -> Double -> MVar.MVar (Either SomeException a) -> IO (Either SomeException a)
awaitWithin what secs var =
  Timeout.timeout (micros secs) (MVar.readMVar var)
    >>= maybe (assertFailure (what <> ": did not finish within " <> show secs <> "s")) pure

expectValue :: String -> Double -> MVar.MVar (Either SomeException Int) -> IO Int
expectValue what secs var = awaitWithin what secs var >>= either (\e -> assertFailure (what <> ": failed with " <> show e)) pure

stillRunning :: MVar.MVar a -> IO Bool
stillRunning = fmap isNothing . MVar.tryReadMVar

waitUntil :: String -> Double -> IO Bool -> IO ()
waitUntil what secs cond = go (max 1 (ceiling (secs * 100)) :: Int)
  where
    go n = do
      ok <- cond
      unless ok $
        if n <= 0
          then assertFailure ("timed out waiting for " <> what)
          else threadDelay 10000 >> go (n - 1)

settle :: IO ()
settle = threadDelay 300000

timed :: IO a -> IO (a, Double)
timed action = do
  t0 <- getCurrentTime
  a <- action
  t1 <- getCurrentTime
  pure (a, realToFrac (diffUTCTime t1 t0))

-- In-flight inspection.

-- | Records for the key, under the key itself or under a superseded key derived from it.
-- Keys in these tests end in ';' (or are unique), so no key is a prefix of another.
recordsFor :: InMemEnv -> Text -> IO [InMemInFlight]
recordsFor inMem key = map snd . filter (\(k, _) -> key `T.isPrefixOf` k) . HM.toList <$> readIORef inMem.inMemInFlight

backgroundCount :: InMemEnv -> IO Int
backgroundCount inMem = HM.size . HM.filter (.inFlightBackground) <$> readIORef inMem.inMemInFlight

inFlightEmpty :: InMemEnv -> IO Bool
inFlightEmpty inMem = HM.null <$> readIORef inMem.inMemInFlight

sizeProblem :: InMemEnv -> IO (Maybe String)
sizeProblem inMem = do
  info <- readIORef inMem.inMemHashMap
  let total = foldl' (\acc (keyInfo :: InMemKeyInfo) -> acc + keyInfo.cacheDataSize) 0 (HM.elems info.cache)
  pure $
    if total == info.cacheSize
      then Nothing
      else Just ("cacheSize " <> show info.cacheSize <> " but the entries sum to " <> show total)

hour :: Seconds
hour = 3600

readKey :: Run -> InMemEnv -> Text -> FlowR TestEnv Int -> IO Int
readKey run inMem key loader = run (IM.readThrough inMem key hour loader)

-- | Cache the value through the normal path, then clear the key so it is stale (listed) or gone.
seedStale :: Run -> InMemEnv -> Text -> Int -> IO ()
seedStale run inMem key v = do
  _ <- readKey run inMem key (pure v)
  clearLocally inMem (Just key)

------------------------------------------------------------------------------------------------
-- A: single-flight re-claim

-- | A matching clear lands while a sync rebuild runs. Requests that arrive after the clear must
-- not wait on it (rebuildWaitLimit is 20s, so waiting would be visible); requests that joined
-- before it must not use its result, and must not start a third loader when a newer value is
-- already cached.
testClearOvertakesSync :: Text -> InMemSettings -> Assertion
testClearOvertakesSync key settings =
  withCache settings $ \inMem run -> do
    p <- newProbe
    hold p 1
    let req = readKey run inMem key (probeLoader p)
    (_, claimant) <- spawnK req
    waitUntil "the first loader to start" 5 ((== 1) <$> startedRuns p)
    early <- replicateM 3 (spawnK req)
    settle
    clearLocally inMem (Just key)
    late <- replicateM 3 (spawnK req)
    lateValues <- mapM (expectValue "a request that arrived after the clear" 3 . snd) late
    assertEqual "requests after the clear use a rebuild started after it" [2, 2, 2] lateValues
    stillRunning claimant >>= assertBool "the overtaken rebuild is still held"
    release p 1
    v <- expectValue "the claimant" 5 claimant
    assertEqual "the claimant gets its own loader's result" 1 v
    earlyValues <- mapM (expectValue "a request that joined before the clear" 5 . snd) early
    assertEqual "early waiters drop the overtaken result and use the newer one" [2, 2, 2] earlyValues
    startedRuns p >>= assertEqual "no third loader: the newer value was already cached" 2
    cachedState inMem key >>= assertEqual "the overtaken result was not stored" (Just (2, False))
    finishUp inMem p

testClaimFindsFreshValue :: Assertion
testClaimFindsFreshValue =
  withCache bgSettings {singleFlight = True} $ \inMem run -> do
    p <- newProbe
    forM_ ["bg:fresh;", "pl:fresh;"] $ \key -> do
      _ <- readKey run inMem key (pure 7)
      v1 <- run (IM.rebuildNow inMem key hour (probeLoader p))
      assertEqual ("rebuildNow on fresh " <> toString key) 7 v1
      v2 <- run (IM.serveStale inMem key hour (probeLoader p) 100)
      assertEqual ("serveStale on fresh " <> toString key) 7 v2
    startedRuns p >>= assertEqual "no loader ran: each claim found the fresh value" 0
    inFlightEmpty inMem >>= assertBool "the claims left no in-flight record"

testLoaderExceptionUnchanged :: Assertion
testLoaderExceptionUnchanged =
  forM_ cases $ \(name, settings, key) ->
    withCache settings $ \inMem run -> do
      let expected = Boom ("payload for " <> key)
      r <- CE.try (readKey run inMem key (liftIO (CE.throwIO expected)))
      case r of
        Left e -> assertEqual (name <> ": the loader's exception, unchanged") expected e
        Right v -> assertFailure (name <> ": expected Boom, got " <> show v)
      inFlightEmpty inMem >>= assertBool (name <> ": no in-flight record after the failure")
  where
    cases :: [(String, InMemSettings, Text)]
    cases =
      [ ("unshared", defaultInMemSettings, "pl:e;"),
        ("single-flight", sfSettings, "pl:e;"),
        ("listed key, missing", bgSettings, "bg:e;")
      ]

------------------------------------------------------------------------------------------------
-- B: cancellation

-- | The read that starts a background rebuild is killed, or times out, at a random point. Either
-- the forked rebuild runs the loader with its record in place, or the loader never runs and the
-- record is gone; never a loader without a record, never two loaders, never a record left behind.
testRandomStarterKills :: NominalDiffTime -> Assertion
testRandomStarterKills wait =
  withCache bgSettings {backgroundRefreshWait = wait} $ \inMem run ->
    forM_ [1 .. 150 :: Int] $ \i -> do
      let key = "bg:sk" <> show i <> ";"
          label = "iteration " <> show i <> ": "
      seedStale run inMem key 100
      sawRecord <- newIORef ([] :: [Bool])
      let loader = liftIO $ do
            recs <- recordsFor inMem key
            atomicModifyIORef' sawRecord (\xs -> (any (.inFlightBackground) recs : xs, ()))
            Random.randomRIO (0, 300) >>= threadDelay
            pure 1
          req = readKey run inMem key loader
      how <- Random.randomRIO (0, 2 :: Int)
      us <- Random.randomRIO (0, 3000)
      (tid, starter) <- spawnK (if how == 2 then void (Timeout.timeout us req) else void req)
      when (how /= 2) $ do
        yields <- Random.randomRIO (0, 20 :: Int)
        replicateM_ yields CC.yield
        when (how == 1) $ threadDelay us
        killThread tid
      _ <- awaitWithin (label <> "the cancelled starter") 3 starter
      waitUntil (label <> "the record to be dropped or its rebuild to finish") 2 (null <$> recordsFor inMem key)
      seen <- readIORef sawRecord
      assertBool (label <> "the loader ran " <> show (length seen) <> " times from one claim") (length seen <= 1)
      assertBool (label <> "a loader ran without its in-flight record") (and seen)
      st <- cachedState inMem key
      if null seen
        then assertEqual (label <> "no loader ran, so the old value stays stale") (Just (100, True)) st
        else assertEqual (label <> "the loader ran, so its value is stored") (Just (1, False)) st

testStarterCancelledAfterHandOff :: Assertion
testStarterCancelledAfterHandOff =
  withCache bgSettings {backgroundRefreshWait = 10} $ \inMem run -> do
    p <- newProbe
    seedStale run inMem "bg:h;" 100
    hold p 1
    let req = readKey run inMem "bg:h;" (probeLoader p)
    (tid, starter) <- spawnK req
    waitUntil "the background loader to start" 5 ((== 1) <$> startedRuns p)
    killThread tid
    _ <- awaitWithin "the killed starter" 2 starter
    backgroundCount inMem >>= assertEqual "the running rebuild keeps its record and slot" 1
    (v, secs) <- timed req
    assertEqual "another stale read gets the old value" 100 v
    assertBool ("another stale read returns at once, took " <> show secs) (secs < 0.5)
    startedRuns p >>= assertEqual "the other read did not start a second loader" 1
    release p 1
    waitUntil "the rebuild to finish" 5 (inFlightEmpty inMem)
    cachedState inMem "bg:h;" >>= assertEqual "the rebuild stored its value" (Just (1, False))
    finishUp inMem p

------------------------------------------------------------------------------------------------
-- C: background refresh

testCapAcrossKeys :: Assertion
testCapAcrossKeys =
  withCache bgSettings {maxBackgroundRebuilds = 2} $ \inMem run -> do
    p <- newProbe
    let ks = ["bg:c" <> show i <> ";" | i <- [1 .. 5 :: Int]]
    forM_ ks $ \k -> seedStale run inMem k 100
    mapM_ (hold p) [1 .. 10]
    firstReads <- forM ks $ \k -> timed (readKey run inMem k (probeLoader p))
    forM_ firstReads $ \(v, secs) -> do
      assertEqual "a stale read gets the old value" 100 v
      assertBool ("a stale read returns at once, took " <> show secs) (secs < 0.3)
    settle
    startedRuns p >>= assertEqual "only maxBackgroundRebuilds loaders started" 2
    backgroundCount inMem >>= assertEqual "two background slots taken" 2
    release p 1 >> release p 2
    waitUntil "the two rebuilds to end" 5 ((== 0) <$> backgroundCount inMem)
    secondReads <- forM ks $ \k -> readKey run inMem k (probeLoader p)
    -- The two forked loaders can start in either order, so the first two keys get runs 1 and 2
    -- in either order.
    assertEqual "two keys rebuilt" [1, 2] (DL.sort (take 2 secondReads))
    assertEqual "three still stale" [100, 100, 100] (drop 2 secondReads)
    settle
    startedRuns p >>= assertEqual "two more loaders for the still-stale keys, not three" 4
    readIORef p.pPeak >>= \pk -> assertBool ("peak running loaders " <> show pk <> " above the cap") (pk <= 2)
    finishUp inMem p

testAfterOvertakenEndsNextStarts :: Assertion
testAfterOvertakenEndsNextStarts =
  withCache bgSettings {backgroundRefreshWait = 2} $ \inMem run -> do
    p <- newProbe
    seedStale run inMem "bg:t;" 100
    hold p 1
    let req = readKey run inMem "bg:t;" (probeLoader p)
    (_, starter) <- spawnK req
    waitUntil "run 1 to start" 5 ((== 1) <$> startedRuns p)
    clearLocally inMem (Just "bg:t;")
    others <- replicateM 3 (timed req)
    forM_ others $ \(v, secs) -> do
      assertEqual "a stale read next to an overtaken rebuild gets the old value" 100 v
      assertBool ("and returns at once, took " <> show secs) (secs < 0.3)
    startedRuns p >>= assertEqual "no loader next to the overtaken one" 1
    release p 1
    vStarter <- expectValue "the starter" 5 starter
    assertEqual "the starter does not use its overtaken rebuild's value" 100 vStarter
    waitUntil "run 1 to end" 5 (inFlightEmpty inMem)
    cachedState inMem "bg:t;" >>= assertEqual "the overtaken value was not stored" (Just (100, True))
    vNext <- req
    assertEqual "the next stale read starts a new rebuild and gets its value within the wait" 2 vNext
    finishUp inMem p

------------------------------------------------------------------------------------------------
-- F / E: settings and cleanup

withEnvVars :: [(String, Maybe String)] -> IO a -> IO a
withEnvVars vars action = do
  old <- forM vars $ \(k, _) -> (k,) <$> Se.lookupEnv k
  let apply (k, Just v) = Se.setEnv k v
      apply (k, Nothing) = Se.unsetEnv k
  CE.bracket_ (mapM_ apply vars) (mapM_ apply old) action

testHugeWaitsStillWait :: Assertion
testHugeWaitsStillWait = do
  let huge = "99999999999999999999999999"
  settings <-
    withEnvVars
      [ ("INMEM_SINGLE_FLIGHT", Just "true"),
        ("INMEM_BACKGROUND_REFRESH_KEYS", Just "bg:"),
        ("INMEM_BACKGROUND_REFRESH_WAIT_MS", Just huge),
        ("INMEM_REBUILD_WAIT_SECONDS", Just huge),
        ("INMEM_MAX_STALE_SECONDS", Just "30"),
        ("INMEM_MAX_BACKGROUND_REBUILDS", Just huge),
        ("INMEM_TTL_JITTER_PERCENT", Just huge)
      ]
      IM.readInMemSettings
  assertEqual "INMEM_MAX_BACKGROUND_REBUILDS too big for an Int keeps the default" 4 settings.maxBackgroundRebuilds
  assertEqual "INMEM_TTL_JITTER_PERCENT is capped at 50" 50 settings.ttlJitterPercent
  assertBool "a huge INMEM_REBUILD_WAIT_SECONDS is kept" (settings.rebuildWaitLimit > 1e15)
  assertBool "a huge INMEM_BACKGROUND_REFRESH_WAIT_MS is kept" (settings.backgroundRefreshWait > 1e15)
  bad <-
    withEnvVars
      [ ("INMEM_MAX_STALE_SECONDS", Just "-5"),
        ("INMEM_REBUILD_WAIT_SECONDS", Just "five"),
        ("INMEM_MAX_BACKGROUND_REBUILDS", Just "-1"),
        ("INMEM_BACKGROUND_REFRESH_WAIT_MS", Just "1.5")
      ]
      IM.readInMemSettings
  assertEqual "negative INMEM_MAX_STALE_SECONDS keeps the default" defaultInMemSettings.maxStale bad.maxStale
  assertEqual "unparsable INMEM_REBUILD_WAIT_SECONDS keeps the default" defaultInMemSettings.rebuildWaitLimit bad.rebuildWaitLimit
  assertEqual "negative INMEM_MAX_BACKGROUND_REBUILDS keeps the default" defaultInMemSettings.maxBackgroundRebuilds bad.maxBackgroundRebuilds
  assertEqual "unparsable INMEM_BACKGROUND_REFRESH_WAIT_MS keeps the default" defaultInMemSettings.backgroundRefreshWait bad.backgroundRefreshWait
  withCache settings $ \inMem run -> do
    p <- newProbe
    hold p 1
    waiters <- replicateM 4 (spawnK (readKey run inMem "pl:huge;" (probeLoader p)))
    waitUntil "the first loader to start" 5 ((== 1) <$> startedRuns p)
    threadDelay 500000
    startedRuns p >>= assertEqual "with a huge rebuildWaitLimit no waiter gives up on the wait" 1
    release p 1
    vs <- mapM (expectValue "a waiter" 5 . snd) waiters
    assertEqual "everyone gets the one rebuild" [1, 1, 1, 1] vs
    seedStale run inMem "bg:huge;" 100
    hold p 2
    (_, starter) <- spawnK (readKey run inMem "bg:huge;" (probeLoader p))
    waitUntil "the background loader to start" 5 ((== 2) <$> startedRuns p)
    threadDelay 500000
    stillRunning starter >>= assertBool "with a huge backgroundRefreshWait the starter keeps waiting"
    release p 2
    v <- expectValue "the starter" 3 starter
    assertEqual "the starter gets the rebuilt value" 2 v
    finishUp inMem p

testJitterBounds :: Assertion
testJitterBounds =
  forM_ [1, 2, 3, 7, 60, 3600, maxBound :: Int] $ \ttl ->
    replicateM_ 200 $ do
      Seconds stored <- IM.jitteredTtl defaultInMemSettings {ttlJitterPercent = 50} (Seconds ttl)
      let lowest = toInteger ttl - (toInteger ttl * 50) `div` 100
      assertBool ("TTL " <> show ttl <> " stored as " <> show stored) (stored <= ttl && toInteger stored >= lowest && stored > 0)

-- | A record whose rebuild will never finish (its thread died where no handler saw it). Requests
-- wait on it at most rebuildWaitLimit from its start, then rebuild; the cleanup prunes it.
testDeadRecordBounded :: Assertion
testDeadRecordBounded =
  withCache sfSettings {rebuildWaitLimit = 0.5} $ \inMem run -> do
    p <- newProbe
    now <- getCurrentTime
    dead <- MVar.newEmptyMVar
    deadWake <- MVar.newEmptyMVar
    let record = InMemInFlight {inFlightStartedAt = now, inFlightClearCount = 0, inFlightResult = dead, inFlightWake = deadWake, inFlightBackground = False}
    atomicModifyIORef' inMem.inMemInFlight (\m -> (HM.insert "pl:dead;" record m, ()))
    results <- replicateM 3 (spawnK (readKey run inMem "pl:dead;" (probeLoader p)))
    vs <- mapM (expectValue "a request behind a dead record" 1.5 . snd) results
    -- The record's lease runs out rebuildWaitLimit after its start: one request takes the key over
    -- with a new rebuild and the others share it.
    startedRuns p >>= assertEqual "one takeover load" 1
    assertEqual "every request got the takeover's value" [1, 1, 1] vs
    length <$> recordsFor inMem "pl:dead;" >>= assertEqual "the dead record was replaced, and the takeover's dropped" 0
    finishUp inMem p

------------------------------------------------------------------------------------------------
-- Races and storms

-- | Many threads claim a key in a tight loop while one thread clears it and claims a rebuild
-- after the clear. A claim made after the clear, with no clear since, is live; any claim must
-- join it, never replace it. A claimer that read the cache's clear count just before the clear
-- and the in-flight map just after the new claim sees a record from a "future" clear count, and
-- 'clearedSince' answers True for it.
testPreClearSnapshotTakeover :: Assertion
testPreClearSnapshotTakeover =
  withCache sfSettings {rebuildWaitLimit = 30} $ \inMem run -> do
    let key = "pl:race;"
    violation <- newIORef (Nothing :: Maybe String)
    stop <- newIORef False
    rounds <- newIORef (0 :: Int)
    held <- newIORef (Nothing :: Maybe InMemInFlight)
    deadline <- addUTCTime 3 <$> getCurrentTime
    let claimer = do
          halt <- readIORef stop
          unless halt $ do
            -- Read before claiming: a holder rebuild registered after this claim began may have
            -- replaced this (pre-clear) claim, which is correct, so only a rebuild already
            -- registered before the claim counts. The holder checks its own record as well.
            heldBefore <- readIORef held
            c <- run (IM.claimRebuild inMem key 30 Nothing)
            case c of
              IM.Claimed mine -> do
                -- If the holder's live rebuild is still unfinished, this claim replaced it.
                whenJust heldBefore $ \h -> do
                  unfinished <- stillRunning h.inFlightResult
                  when (unfinished && mine.inFlightClearCount < h.inFlightClearCount) $
                    modifyIORef'
                      violation
                      ( <|>
                          Just
                            ( "a claim whose cache snapshot was taken at clear #" <> show mine.inFlightClearCount
                                <> " replaced the live rebuild registered after clear #"
                                <> show h.inFlightClearCount
                                <> " (young, no clear since) instead of joining it"
                            )
                      )
                IM.finishRebuild inMem key mine Nothing
              _ -> pure ()
            claimer
        holder = do
          now <- getCurrentTime
          found <- isJust <$> readIORef violation
          unless (now > deadline || found) $ do
            clearLocally inMem (Just "pl:")
            c <- run (IM.claimRebuild inMem key 30 Nothing)
            case c of
              IM.Claimed mine -> do
                writeIORef held (Just mine)
                modifyIORef' rounds (+ 1)
                replicateM_ 3 $ do
                  CC.yield
                  cur <- HM.lookup key <$> readIORef inMem.inMemInFlight
                  count <- (.clearCount) <$> readIORef inMem.inMemHashMap
                  let still = maybe False (\r -> r.inFlightResult == mine.inFlightResult) cur
                      msg =
                        "a live rebuild claimed after clear #" <> show mine.inFlightClearCount
                          <> " (cache clear count still "
                          <> show count
                          <> ", rebuildWaitLimit 30s) was replaced by "
                          <> maybe "nothing" (\r -> "a rebuild recorded at clear #" <> show r.inFlightClearCount) cur
                  unless still $ modifyIORef' violation (<|> Just msg)
                writeIORef held Nothing
                IM.finishRebuild inMem key mine Nothing
              _ -> CC.yield
            holder
    claimers <- replicateM 4 (spawnK claimer)
    (_, holderVar) <- spawnK holder
    _ <- awaitWithin "the holder" 20 holderVar
    writeIORef stop True
    forM_ claimers $ \(_, v) -> awaitWithin "a claimer" 20 v
    n <- readIORef rounds
    found <- readIORef violation
    whenJust found $ \msg -> assertFailure ("after " <> show n <> " rounds: " <> msg)

data StormCfg = StormCfg
  { scName :: String,
    scSettings :: InMemSettings,
    scMaxSize :: Integer,
    scKeys :: [Text],
    scInfixes :: [Maybe Text],
    scWorkers :: Int,
    scSeconds :: NominalDiffTime,
    scLoaderMicros :: (Int, Int),
    scFailPercent :: Int,
    scKillPercent :: Int,
    scTimeoutPercent :: Int,
    scClearMicros :: (Int, Int)
  }

stormMixed :: StormCfg
stormMixed =
  StormCfg
    { scName = "mixed storm",
      scSettings =
        defaultInMemSettings
          { singleFlight = True,
            backgroundRefreshKeys = ["bg:"],
            backgroundRefreshWait = 0.01,
            maxStale = 0.4,
            maxBackgroundRebuilds = 2,
            rebuildWaitLimit = 0.25,
            ttlJitterPercent = 30
          },
      scMaxSize = 8,
      scKeys = ["bg:a;", "bg:b;", "bg:c;", "pl:x;", "pl:y;", "pl:z;"],
      scInfixes = [Just "bg:a;", Just "bg:", Just "pl:x;", Just "pl:", Just "bg:b;", Just "pl:y;", Just "bg:c;", Nothing],
      scWorkers = 16,
      scSeconds = 2.5,
      scLoaderMicros = (0, 15000),
      scFailPercent = 10,
      scKillPercent = 15,
      scTimeoutPercent = 15,
      scClearMicros = (3000, 15000)
    }

-- | Loaders slower than rebuildWaitLimit and maxStale: sync takeovers, background claims that
-- replace old records, and records under the superseded key all the time.
stormSlow :: StormCfg
stormSlow =
  StormCfg
    { scName = "slow-loader storm",
      scSettings =
        defaultInMemSettings
          { singleFlight = True,
            backgroundRefreshKeys = ["bg:"],
            backgroundRefreshWait = 0.005,
            maxStale = 0.15,
            maxBackgroundRebuilds = 3,
            rebuildWaitLimit = 0.08
          },
      scMaxSize = 100000000,
      scKeys = ["bg:s" <> show i <> ";" | i <- [0 .. 5 :: Int]] <> ["pl:s0;", "pl:s1;"],
      scInfixes = [Just ("bg:s" <> show i <> ";") | i <- [0 .. 5 :: Int]] <> [Just "bg:", Just "pl:", Nothing],
      scWorkers = 16,
      scSeconds = 2.5,
      scLoaderMicros = (20000, 120000),
      scFailPercent = 10,
      scKillPercent = 15,
      scTimeoutPercent = 10,
      scClearMicros = (5000, 20000)
    }

-- | What the storm saw. Clears are counted per key twice: announced just before the clear is
-- applied and applied just after, so a loader that read "announced = a" started before clear
-- a + 1 was applied, and a request that read "applied = r" started after clear r was applied.
data Ledger = Ledger
  { lNextId :: IORef Int,
    lLoaders :: IORef (HM.HashMap Int (Text, Int)),
    lAnnounced :: IORef (HM.HashMap Text Int),
    lApplied :: IORef (HM.HashMap Text Int),
    lClearTimes :: IORef (HM.HashMap Text (HM.HashMap Int UTCTime)),
    lBgActive :: IORef Int,
    lBgRunning :: IORef (HM.HashMap Text [(Int, UTCTime, Int)]),
    lBgPeak :: IORef Int,
    lCompleted :: IORef Int,
    lSupersededSeen :: IORef Int,
    lProblems :: IORef (HM.HashMap String (Int, String))
  }

newLedger :: IO Ledger
newLedger =
  Ledger <$> newIORef 0 <*> newIORef HM.empty <*> newIORef HM.empty <*> newIORef HM.empty <*> newIORef HM.empty
    <*> newIORef 0
    <*> newIORef HM.empty
    <*> newIORef 0
    <*> newIORef 0
    <*> newIORef 0
    <*> newIORef HM.empty

-- | Count a problem of this kind, keeping the first example.
problem :: Ledger -> String -> String -> IO ()
problem led kind msg = atomicModifyIORef' led.lProblems (\ps -> (HM.insertWith (\_ (n, example) -> (n + 1, example)) kind (1, msg) ps, ()))

countFor :: Text -> HM.HashMap Text Int -> Int
countFor k = fromMaybe 0 . HM.lookup k

stormClear :: InMemEnv -> Ledger -> [Text] -> Maybe Text -> IO ()
stormClear inMem led allKeys mbInfix = do
  let matched = filter (inMemClearMatches mbInfix) allKeys
      bump m = foldl' (\acc k -> HM.insertWith (+) k 1 acc) m matched
  atomicModifyIORef' led.lAnnounced (\m -> (bump m, ()))
  clearLocally inMem mbInfix
  now <- getCurrentTime
  nums <- atomicModifyIORef' led.lApplied (\m -> let m' = bump m in (m', [(k, countFor k m') | k <- matched]))
  atomicModifyIORef' led.lClearTimes (\m -> (foldl' (\acc (k, n) -> HM.insertWith HM.union k (HM.singleton n now) acc) m nums, ()))

checkSize :: InMemEnv -> Ledger -> String -> IO ()
checkSize inMem led ctx = sizeProblem inMem >>= \mbP -> whenJust mbP (\msg -> problem led "cacheSize /= sum of entry sizes" (msg <> " " <> ctx))

-- | The loader a storm request passes. It runs on the request's own thread for a sync rebuild and
-- on a forked thread for a background one, which is how it tells them apart.
--
-- Background loaders are checked against the cap, and against spec C per key: a background
-- loader must not start while another background loader of the key, younger than
-- max rebuildWaitLimit maxStale (less a 50ms margin for scheduling), still runs.
stormLoader :: Ledger -> StormCfg -> Text -> ThreadId -> IO Int
stormLoader led cfg key reqTid = do
  tid <- CC.myThreadId
  now <- getCurrentTime
  let bg = tid /= reqTid
      cap = cfg.scSettings.maxBackgroundRebuilds
      aliveFor = max cfg.scSettings.rebuildWaitLimit cfg.scSettings.maxStale
  lid <- atomicModifyIORef' led.lNextId (\n -> (n + 1, n + 1))
  ann <- countFor key <$> readIORef led.lAnnounced
  atomicModifyIORef' led.lLoaders (\m -> (HM.insert lid (key, ann) m, ()))
  when bg $ do
    total <- atomicModifyIORef' led.lBgActive (\n -> (n + 1, n + 1))
    atomicModifyIORef' led.lBgPeak (\pk -> (max pk total, ()))
    others <- atomicModifyIORef' led.lBgRunning (\m -> let os = fromMaybe [] (HM.lookup key m) in (HM.insert key ((lid, now, ann) : os) m, os))
    when (total > cap) $
      problem led "background loaders above the cap" (show total <> " background loaders running at once, cap " <> show cap)
    whenJust (find (\(_, started, _) -> diffUTCTime now started < aliveFor - 0.05) others) $ \(otherId, started, otherAnn) ->
      problem
        led
        "second background loader for a key next to a young one"
        ( "background loader " <> show lid <> " for " <> toString key <> " started while background loader " <> show otherId
            <> ", started "
            <> show (diffUTCTime now started)
            <> " earlier (max rebuildWaitLimit maxStale = "
            <> show aliveFor
            <> "), still ran; that loader "
            <> (if ann > otherAnn then "was overtaken by clear #" <> show (otherAnn + 1) <> " of the key" else "was not overtaken by any clear")
        )
  let body = do
        Random.randomRIO cfg.scLoaderMicros >>= threadDelay
        roll <- Random.randomRIO (1, 100 :: Int)
        when (roll <= cfg.scFailPercent) $ CE.throwIO (LoaderFailed lid)
        pure lid
      leave =
        when bg $ do
          atomicModifyIORef' led.lBgActive (\n -> (n - 1, ()))
          atomicModifyIORef' led.lBgRunning (\m -> (HM.adjust (filter (\(otherId, _, _) -> otherId /= lid)) key m, ()))
  body `CE.finally` leave

checkReturned :: Ledger -> StormCfg -> Text -> Int -> UTCTime -> Int -> IO ()
checkReturned led cfg key applied0 t0 v = do
  loaders <- readIORef led.lLoaders
  case HM.lookup v loaders of
    Nothing -> problem led "value from no loader" ("a request for " <> toString key <> " got " <> show v <> ", which no loader produced")
    Just (lkey, ann)
      | lkey /= key -> problem led "value from another key" ("a request for " <> toString key <> " got a value loaded for " <> toString lkey)
      | isBackgroundRefreshKey cfg.scSettings key -> do
        times <- readIORef led.lClearTimes
        case HM.lookup key times >>= HM.lookup (ann + 1) of
          Just tClear
            | diffUTCTime t0 tClear > cfg.scSettings.maxStale + 0.01 ->
              problem
                led
                "stale value served past maxStale"
                ("a request for " <> toString key <> " started " <> show (diffUTCTime t0 tClear) <> " after clear #" <> show (ann + 1) <> " but got value " <> show v <> " from a loader that started before it (maxStale " <> show cfg.scSettings.maxStale <> ")")
          _ -> pure ()
      | ann < applied0 ->
        problem
          led
          "value from a loader older than a clear before the request"
          ("a request for " <> toString key <> " that started after clear #" <> show applied0 <> " got value " <> show v <> " from a loader that started before clear #" <> show (ann + 1))
      | otherwise -> pure ()

stormRequest :: Run -> InMemEnv -> Ledger -> StormCfg -> Text -> Maybe Int -> IO ()
stormRequest run inMem led cfg key mbTimeout = do
  reqTid <- CC.myThreadId
  applied0 <- countFor key <$> readIORef led.lApplied
  t0 <- getCurrentTime
  let call = run (IM.readThrough inMem key (1 :: Seconds) (liftIO (stormLoader led cfg key reqTid)))
  mbV <- maybe (Just <$> call) (`Timeout.timeout` call) mbTimeout
  whenJust mbV (checkReturned led cfg key applied0 t0)
  checkSize inMem led "after a request"

data Mode = Plain | Killed | OwnTimeout
  deriving (Eq, Show)

stormOne :: Run -> InMemEnv -> Ledger -> StormCfg -> Text -> IO ()
stormOne run inMem led cfg key = do
  roll <- Random.randomRIO (1, 100 :: Int)
  cancelUs <- Random.randomRIO (0, 20000)
  let mode
        | roll <= cfg.scKillPercent = Killed
        | roll <= cfg.scKillPercent + cfg.scTimeoutPercent = OwnTimeout
        | otherwise = Plain
  (tid, var) <- spawnK (stormRequest run inMem led cfg key (if mode == OwnTimeout then Just cancelUs else Nothing))
  when (mode == Killed) $ threadDelay cancelUs >> killThread tid
  let bound = if mode == Plain then 3 else 1.5 :: Double
  r <- Timeout.timeout (micros bound) (MVar.readMVar var)
  case r of
    Nothing -> problem led "request not finished within its bound" ("a request for " <> toString key <> " did not finish within " <> show bound <> "s" <> (if mode == Plain then "" else " of its cancellation"))
    Just (Right ()) -> atomicModifyIORef' led.lCompleted (\n -> (n + 1, ()))
    Just (Left e)
      | isJust (CE.fromException e :: Maybe LoaderFailed) -> pure ()
      | mode == Killed && isJust (CE.fromException e :: Maybe CE.AsyncException) -> pure ()
      | otherwise ->
        problem
          led
          ("unexpected exception in a " <> show mode <> " request")
          ("a " <> show mode <> " request for " <> toString key <> " failed with " <> show e <> " :: " <> (case e of SomeException inner -> show (typeOf inner)))

loopUntil :: UTCTime -> IO () -> IO ()
loopUntil deadline action = go
  where
    go = do
      now <- getCurrentTime
      when (now < deadline) (action >> go)

-- | Invariants checked: every request ends within its bound; background loaders stay under the
-- cap and follow the per-key rule; no request after a clear gets a value from a loader older than
-- it (unlisted keys), and no listed key serves a value past maxStale after its first clear;
-- cacheSize equals the sum after every request and every cleanup cycle; once the storm stops, the
-- in-flight map drains and no fresh entry comes from an overtaken loader.
runStorm :: StormCfg -> Assertion
runStorm cfg =
  withCacheSized cfg.scMaxSize cfg.scSettings $ \inMem run -> do
    led <- newLedger
    let allKeys = cfg.scKeys
        pick xs = (xs DL.!!) <$> Random.randomRIO (0, length xs - 1)
    forM_ allKeys $ \k -> stormRequest run inMem led cfg k Nothing `CE.catch` \(_ :: LoaderFailed) -> pure ()
    deadline <- addUTCTime cfg.scSeconds <$> getCurrentTime
    lastRef <- newIORef (Nothing :: Maybe ByteString)
    clearer <- spawnK $
      loopUntil deadline $ do
        mbInfix <- pick cfg.scInfixes
        stormClear inMem led allKeys mbInfix
        Random.randomRIO cfg.scClearMicros >>= threadDelay
    sampler <- spawnK $
      loopUntil deadline $ do
        inFlight <- readIORef inMem.inMemInFlight
        let superseded = length (filter ("superseded" `T.isInfixOf`) (HM.keys inFlight))
        atomicModifyIORef' led.lSupersededSeen (\n -> (max n superseded, ()))
        threadDelay 2000
    cleaner <- spawnK $
      loopUntil deadline $ do
        IM.inMemCleanupCycle Nothing inMem lastRef
        checkSize inMem led "after a cleanup cycle"
        threadDelay 40000
    workers <- replicateM cfg.scWorkers $ spawnK $ loopUntil deadline $ pick allKeys >>= stormOne run inMem led cfg
    forM_ (clearer : cleaner : sampler : workers) $ \(_, var) -> do
      r <- Timeout.timeout (micros 30) (MVar.readMVar var)
      case r of
        Nothing -> problem led "storm thread hung" "a storm thread hung"
        Just (Left e) -> problem led "storm thread died" ("a storm thread died: " <> show e)
        Just (Right ()) -> pure ()
    let quiet what cond = do
          r <- Timeout.timeout (micros 10) (let go = cond >>= \ok -> unless ok (threadDelay 10000 >> go) in go)
          when (isNothing r) $ problem led what what
    quiet "background loaders still running 10s after the storm" ((== 0) <$> readIORef led.lBgActive)
    quiet "in-flight records left 10s after the storm" (inFlightEmpty inMem)
    leftover <- readIORef inMem.inMemInFlight
    unless (HM.null leftover) $ problem led "left in flight" (show (HM.keys leftover))
    -- A non-stale entry must come from a loader that started after the key's last clear.
    info <- readIORef inMem.inMemHashMap
    announced <- readIORef led.lAnnounced
    loaders <- readIORef led.lLoaders
    forM_ (HM.toList info.cache) $ \(k, keyInfo) ->
      when (isNothing keyInfo.staleSince) $
        case keyInfo.cachedValue of
          InMemValue a -> whenJust (cast a) $ \(lid :: Int) ->
            case HM.lookup lid loaders of
              Just (_, ann)
                | ann < countFor k announced ->
                  problem led "fresh entry from an overtaken loader" ("stored " <> show lid <> " for " <> toString k <> " from a loader that started before clear #" <> show (ann + 1) <> " of the key")
              _ -> pure ()
    checkSize inMem led "after the storm"
    ps <- readIORef led.lProblems
    completed <- readIORef led.lCompleted
    peak <- readIORef led.lBgPeak
    nLoaders <- readIORef led.lNextId
    nClears <- sum . HM.elems <$> readIORef led.lApplied
    supersededSeen <- readIORef led.lSupersededSeen
    let summary =
          cfg.scName <> ": " <> show completed <> " requests completed, " <> show nLoaders <> " loader runs, "
            <> show nClears
            <> " key clears, peak background loaders "
            <> show peak
            <> ", most superseded records seen at once "
            <> show supersededSeen
        details = [kind <> " (x" <> show n <> "), e.g. " <> example | (kind, (n, example)) <- HM.toList ps]
    assertBool (summary <> "; problems:\n" <> DL.intercalate "\n" details) (HM.null ps)
    assertBool (summary <> ": too little work done") (completed > 50)
