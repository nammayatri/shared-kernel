{-
  Copyright 2022-23, Juspay India Pvt Ltd

  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program is

  distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS

  FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of the GNU Affero

  General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Tests for the in-memory cache ('Kernel.Storage.InMem'), one behaviour each, written from
-- the doc comments there and in 'Kernel.Types.InMemEnv'.
module InMemCache (inMemCacheTests) where

import qualified Control.Concurrent as CC
import qualified Control.Concurrent.MVar as MVar
import qualified Control.Exception as CE
import qualified Data.Aeson as Ae
import qualified Data.HashMap.Strict as HM
import qualified Data.Text as T
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime, getCurrentTime)
import EulerHS.Prelude
import qualified EulerHS.Runtime as R
import qualified Kernel.Storage.InMem as IM
import qualified Kernel.Streaming.Kafka.Producer.Types as Kafka
import qualified Kernel.Tools.Metrics.CoreMetrics.Types as Metrics
import Kernel.Types.Flow (FlowR, runFlowR)
import Kernel.Types.InMemEnv
import Kernel.Types.Logging (LogLevel (..), LoggerConfig (..))
import Kernel.Types.Time (Seconds)
import qualified Kernel.Utils.IOLogging as IOLogging
import qualified System.Environment as Se
import qualified System.Timeout as Timeout
import Test.Tasty
import Test.Tasty.HUnit

------------------------------------------------------------------------------------------------
-- Harness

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

type Run = forall a. FlowR TestEnv a -> IO a

newtype LoaderFailed = LoaderFailed Int
  deriving (Show)

instance Exception LoaderFailed

-- | A value whose JSON encoding throws.
newtype Unencodable = Unencodable Int

instance Ae.ToJSON Unencodable where
  toJSON _ = CE.throw (LoaderFailed 0)

silentLogger :: LoggerConfig
silentLogger =
  LoggerConfig
    { level = ERROR,
      logToFile = False,
      logFilePath = "/tmp/inmem-cache-test.log",
      logToConsole = False,
      logRawSql = False,
      prettyPrinting = False
    }

-- | A fresh cache with the given settings, and a way to run flows against it.
withCacheWith :: (InMemEnv -> InMemEnv) -> InMemSettings -> (InMemEnv -> Run -> IO b) -> IO b
withCacheWith adjust settings k =
  IOLogging.withLoggerEnv silentLogger Nothing $ \logger -> do
    metrics <- Metrics.registerCoreMetricsContainer
    R.withFlowRuntime Nothing $ \flowRt -> do
      IM.initInMemGlobals
      cacheRef <- newIORef . IM.defaultInMemCacheInfo =<< getCurrentTime
      let inMem =
            adjust
              InMemEnv
                { enableInMem = True,
                  maxInMemSize = 100000000,
                  inMemHashMap = cacheRef,
                  inMemSidecarEnv = Nothing,
                  inMemManagementToken = Nothing,
                  inMemServiceName = Nothing,
                  inMemSettings = settings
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

withCache :: InMemSettings -> (InMemEnv -> Run -> IO b) -> IO b
withCache = withCacheWith id

withCacheSized :: Bytes -> InMemSettings -> (InMemEnv -> Run -> IO b) -> IO b
withCacheSized size = withCacheWith (\e -> e {maxInMemSize = size})

sfOn :: InMemSettings
sfOn = defaultInMemSettings {singleFlight = True}

-- | Keys containing "svc:list" are background-refresh keys; single-flight stays off.
listed :: InMemSettings
listed = defaultInMemSettings {backgroundRefreshKeys = ["svc:list"]}

-- ** Loaders

-- | A loader that counts its runs: run n does @before n@, then returns n.
loader :: IORef Int -> (Int -> IO ()) -> FlowR TestEnv Int
loader runs before = liftIO $ do
  n <- atomicModifyIORef' runs (\c -> (c + 1, c + 1))
  before n
  pure n

-- | A request for ["svc", name], cached under "svc:" <> name <> "Int".
requestFor :: Text -> IORef Int -> (Int -> IO ()) -> FlowR TestEnv Int
requestFor name runs before = IM.withInMemCache ["svc", name] 3600 (loader runs before)

-- | A request for 'listKey'.
request :: IORef Int -> (Int -> IO ()) -> FlowR TestEnv Int
request = requestFor "list"

listKey :: Text
listKey = "svc:listInt"

type Gate = MVar.MVar ()

newGate :: IO Gate
newGate = MVar.newEmptyMVar

openGate :: Gate -> IO ()
openGate gate = void (MVar.tryPutMVar gate ())

waitGate :: Gate -> IO ()
waitGate = MVar.readMVar

instant :: Int -> IO ()
instant _ = pure ()

-- | Run @k@ waits for the gate.
holdRun :: Int -> Gate -> Int -> IO ()
holdRun k gate n = when (n == k) (waitGate gate)

-- | Run @k@ and every later run wait for the gate.
holdFrom :: Int -> Gate -> Int -> IO ()
holdFrom k gate n = when (n >= k) (waitGate gate)

-- | Wait for the gate, then fail.
failAfter :: Gate -> Int -> IO ()
failAfter gate n = waitGate gate >> CE.throwIO (LoaderFailed n)

-- ** Threads and waiting

type Result a = MVar.MVar (Either SomeException a)

spawn :: IO a -> IO (CC.ThreadId, Result a)
spawn action = do
  result <- MVar.newEmptyMVar
  tid <- CC.forkIO $ CE.try action >>= MVar.putMVar result
  pure (tid, result)

spawnAll :: Int -> IO a -> IO [Result a]
spawnAll n action = replicateM n (snd <$> spawn action)

awaitResult :: Result a -> IO (Either SomeException a)
awaitResult result = Timeout.timeout 10000000 (MVar.readMVar result) >>= maybe (assertFailure "a request never finished") pure

awaitValue :: Result a -> IO a
awaitValue result = awaitResult result >>= either (\e -> assertFailure ("request failed: " <> show e)) pure

-- | Run on its own thread, failing (not hanging) if it does not finish.
within :: IO a -> IO a
within action = spawn action >>= awaitValue . snd

stillRunning :: Result a -> IO Bool
stillRunning = fmap isNothing . MVar.tryReadMVar

waitFor :: String -> IO Bool -> IO ()
waitFor what condition = Timeout.timeout 5000000 loop >>= maybe (assertFailure ("timed out waiting for " <> what)) pure
  where
    loop = condition >>= \done -> unless done (CC.threadDelay 2000 >> loop)

runsReach :: IORef Int -> Int -> IO ()
runsReach runs n = waitFor ("loader run " <> show n) ((>= n) <$> readIORef runs)

-- | Let spawned requests reach their wait.
settle :: IO ()
settle = CC.threadDelay 100000

elapsedSince :: UTCTime -> IO NominalDiffTime
elapsedSince t0 = (`diffUTCTime` t0) <$> getCurrentTime

-- ** Cache state

entryOf :: InMemEnv -> Text -> IO (Maybe InMemKeyInfo)
entryOf inMem k = HM.lookup k . (.cache) <$> readIORef inMem.inMemHashMap

cachedInt :: InMemEnv -> Text -> IO (Maybe Int)
cachedInt inMem k = (>>= IM.valueOf . (.cachedValue)) <$> entryOf inMem k

cacheKeys :: InMemEnv -> IO [Text]
cacheKeys inMem = sort . HM.keys . (.cache) <$> readIORef inMem.inMemHashMap

cacheSizeOf :: InMemEnv -> IO Bytes
cacheSizeOf inMem = (.cacheSize) <$> readIORef inMem.inMemHashMap

-- | Keys with a registered load.
loadKeys :: InMemEnv -> IO [Text]
loadKeys inMem = sort . HM.keys . (.loading) <$> readIORef inMem.inMemHashMap

-- | Background loads counted as running.
backgroundLoadCount :: InMemEnv -> IO Int
backgroundLoadCount inMem = (.backgroundLoads) <$> readIORef inMem.inMemHashMap

clearKeys :: InMemEnv -> Maybe Text -> IO (Int, Int)
clearKeys inMem mbInfix = getCurrentTime >>= \now -> IM.clearInMem inMem now mbInfix

cleanup :: InMemEnv -> IO ()
cleanup inMem = newIORef Nothing >>= IM.inMemCleanupCycle Nothing inMem

-- | Move an entry's times back by @secs@, as if it had been stored that long ago.
ageEntry :: InMemEnv -> Text -> NominalDiffTime -> IO ()
ageEntry inMem k secs = atomicModifyIORef' inMem.inMemHashMap $ \st -> (st {cache = HM.adjust older k st.cache}, ())
  where
    older InMemKeyInfo {..} = InMemKeyInfo {createdAt = addUTCTime (negate secs) createdAt, lastUsed = addUTCTime (negate secs) lastUsed, ..}

-- | Store an entry directly: @size@ bytes, a TTL of @ttl@, stored and last used @ago@ seconds back.
putEntry :: InMemEnv -> Text -> Bytes -> Seconds -> NominalDiffTime -> IO ()
putEntry inMem k size ttl ago = do
  stored <- addUTCTime (negate ago) <$> getCurrentTime
  let keyInfo = InMemKeyInfo {lastUsed = stored, cachedValue = InMemValue (0 :: Int), cacheDataSize = size, createdAt = stored, ttlInSeconds = ttl, staleSince = Nothing}
  atomicModifyIORef' inMem.inMemHashMap $ \st -> (st {cache = HM.insert k keyInfo st.cache, cacheSize = st.cacheSize + size}, ())

-- | Register a load record directly, started @ago@ seconds back, that nothing will finish.
putLoad :: InMemEnv -> Text -> NominalDiffTime -> IO ()
putLoad inMem k ago = do
  started <- addUTCTime (negate ago) <$> getCurrentTime
  result <- MVar.newEmptyMVar
  let load = InMemLoad {loadStartedAt = started, loadResult = result, loadCleared = False, loadClearCount = 0}
  atomicModifyIORef' inMem.inMemHashMap $ \st -> (st {loading = HM.insert k load st.loading}, ())

------------------------------------------------------------------------------------------------
-- Tests

inMemCacheTests :: TestTree
inMemCacheTests =
  testGroup
    "In-memory cache"
    [ testGroup "read-through (flags off)" [freshValueIsServed, flagsOffMissesEachLoad, bypassCases, olderLoadNeverOverwritesNewer],
      testGroup
        "single-flight"
        [ concurrentMissesShareOneLoad,
          listedKeyIsSingleFlight,
          stuckLoadIsTakenOver,
          slowLoadOneLoadPerLease,
          waiterGivesUpAfterTwiceTheLimit,
          failedLoadSharesOneRetry,
          failedRetryThenLoadsAlone,
          zeroWaitLimitNeverWaits,
          killedOwnerReleasesWaiters,
          loneLoadIsStored,
          clearDuringLoneLoadIsNotStored
        ],
      testGroup "clear" [clearDropsByInfix, clearMarksListedKeyStale, clearDuringLoadIsNotStored, requestAfterClearLoadsFresh],
      testGroup
        "background refresh"
        [ staleValueServedWhileOneLoadRuns,
          maxStaleBoundary,
          backgroundLoadsAreCapped,
          failedBackgroundLoadKeepsOldValue,
          stuckBackgroundLoadIsCancelled,
          clearDuringBackgroundLoad,
          replacedBackgroundLoadStillCounts,
          backgroundCountBackToZero
        ],
      testGroup "value size" [sizeIsEncodedLength, oversizedValueStoredThenEvicted, unencodableValueNotCached, endlessValueEncodingStops],
      testGroup "cleanup cycle" [cleanupDropsExpired, cleanupKeepsListedUntilTooStale, cleanupEvictsLeastRecentlyUsed, cleanupPrunesOldLoadRecords],
      testGroup "settings" [settingsDefaults, settingsReadEachVariable, settingsBadNumbersKeepDefaults]
    ]

-- * Read-through (flags off)

freshValueIsServed :: TestTree
freshValueIsServed = testCase "a fresh value is served without loading; an expired one is loaded again" $
  withCache defaultInMemSettings $ \inMem run -> do
    runs <- newIORef 0
    let fetch = run (request runs instant)
    fetch >>= (@?= 1)
    fetch >>= (@?= 1)
    ageEntry inMem listKey 3601
    fetch >>= (@?= 2)
    cachedInt inMem listKey >>= (@?= Just 2)

flagsOffMissesEachLoad :: TestTree
flagsOffMissesEachLoad = testCase "flags off: concurrent misses each load, as plain read-through, and register no load" $
  withCache defaultInMemSettings $ \inMem run -> do
    runs <- newIORef 0
    gate <- newGate
    requests <- spawnAll 3 (run (request runs (holdFrom 1 gate)))
    runsReach runs 3
    loadKeys inMem >>= (@?= [])
    openGate gate
    sort <$> mapM awaitValue requests >>= (@?= [1, 2, 3])
    isJust <$> cachedInt inMem listKey >>= (@?= True)

bypassCases :: TestTree
bypassCases = testCase "ttl 0, a key under 2 characters, or a disabled cache: loaded every time, never stored" $ do
  let check adjust ks ttl = withCacheWith adjust defaultInMemSettings $ \inMem run -> do
        runs <- newIORef 0
        replicateM_ 2 (run (IM.withInMemCache ks ttl (loader runs instant)))
        readIORef runs >>= (@?= 2)
        cacheKeys inMem >>= (@?= [])
  check id ["svc", "list"] 0
  check id ["x"] 3600
  check (\e -> e {enableInMem = False}) ["svc", "list"] 3600

olderLoadNeverOverwritesNewer :: TestTree
olderLoadNeverOverwritesNewer = testCase "a load that started earlier never overwrites the value of one that started later" $
  withCache defaultInMemSettings $ \inMem run -> do
    runs <- newIORef 0
    gate <- newGate
    let fetch = run (request runs (holdRun 1 gate))
    (_, slow) <- spawn fetch
    runsReach runs 1
    within fetch >>= (@?= 2)
    openGate gate
    awaitValue slow >>= (@?= 1)
    cachedInt inMem listKey >>= (@?= Just 2)

-- * Single-flight

-- | 10 concurrent misses while the first load is held.
tenMissesShareOneLoad :: InMemSettings -> IO ()
tenMissesShareOneLoad settings =
  withCache settings $ \inMem run -> do
    runs <- newIORef 0
    gate <- newGate
    requests <- spawnAll 10 (run (request runs (holdRun 1 gate)))
    runsReach runs 1
    settle
    openGate gate
    mapM awaitValue requests >>= (@?= replicate 10 1)
    readIORef runs >>= (@?= 1)
    loadKeys inMem >>= (@?= [])

concurrentMissesShareOneLoad :: TestTree
concurrentMissesShareOneLoad = testCase "singleFlight on: 10 concurrent misses share one load" $ tenMissesShareOneLoad sfOn

listedKeyIsSingleFlight :: TestTree
listedKeyIsSingleFlight = testCase "a listed key shares one load among misses even with singleFlight off" $ tenMissesShareOneLoad listed

stuckLoadIsTakenOver :: TestTree
stuckLoadIsTakenOver = testCase "a stuck load's lease runs out: one waiter takes over, all share that load, and the stuck one stores nothing" $
  withCache sfOn {rebuildWaitLimit = 0.5} $ \inMem run -> do
    runs <- newIORef 0
    stuck <- newGate
    takeover <- newGate
    let fetch = run (request runs (\n -> holdRun 1 stuck n >> holdRun 2 takeover n))
    (_, leader) <- spawn fetch
    runsReach runs 1
    waiters <- spawnAll 5 fetch
    -- At the end of the lease (0.5 s), exactly one new load starts.
    runsReach runs 2
    settle
    readIORef runs >>= (@?= 2)
    openGate takeover
    mapM awaitValue waiters >>= (@?= replicate 5 2)
    openGate stuck
    awaitValue leader >>= (@?= 1)
    cachedInt inMem listKey >>= (@?= Just 2)
    readIORef runs >>= (@?= 2)
    loadKeys inMem >>= (@?= [])

-- Each load takes 0.3 s against a 0.2 s lease, so the burst spans about 2.5 leases.
slowLoadOneLoadPerLease :: TestTree
slowLoadOneLoadPerLease = testCase "a load slower than its lease: about one load per lease, not one per waiter" $
  withCache sfOn {rebuildWaitLimit = 0.2} $ \_ run -> do
    runs <- newIORef 0
    requests <- spawnAll 8 (run (request runs (const (CC.threadDelay 300000))))
    mapM_ awaitValue requests
    n <- readIORef runs
    assertBool ("8 concurrent requests made " <> show n <> " loads; expected at most 3") (n <= 3)

waiterGivesUpAfterTwiceTheLimit :: TestTree
waiterGivesUpAfterTwiceTheLimit = testCase "while loads keep getting stuck, waiters give up 2 x rebuildWaitLimit after arriving" $
  withCache sfOn {rebuildWaitLimit = 0.2} $ \_ run -> do
    runs <- newIORef 0
    stuck <- newGate
    let fetch = run (request runs (\n -> when (n <= 2) (waitGate stuck)))
    (_, leader) <- spawn fetch
    -- The leader must hold the first load before the waiters arrive.
    runsReach runs 1
    t0 <- getCurrentTime
    waiters <- spawnAll 4 fetch
    let finished = length <$> filterM (fmap not . stillRunning) waiters
    waitFor "3 waiters to return" ((>= 3) <$> finished)
    elapsed <- elapsedSince t0
    assertBool ("waiters returned after " <> show elapsed <> "; expected about 0.4 s") (elapsed >= 0.35 && elapsed < 0.8)
    settle
    -- The waiter that took the key over runs its own (stuck) load.
    finished >>= (@?= 3)
    openGate stuck
    mapM_ awaitValue (leader : waiters)

failedLoadSharesOneRetry :: TestTree
failedLoadSharesOneRetry = testCase "a failed load: its waiters share one retry" $
  withCache sfOn $ \inMem run -> do
    runs <- newIORef 0
    firstGate <- newGate
    retryGate <- newGate
    let fetch = run (request runs (\n -> when (n == 1) (failAfter firstGate n) >> holdRun 2 retryGate n))
    (_, leader) <- spawn fetch
    runsReach runs 1
    waiters <- spawnAll 4 fetch
    settle
    openGate firstGate
    runsReach runs 2
    settle
    openGate retryGate
    mapM awaitValue waiters >>= (@?= replicate 4 2)
    awaitResult leader >>= assertBool "the failed load's own request fails" . isLeft
    readIORef runs >>= (@?= 2)
    loadKeys inMem >>= (@?= [])

failedRetryThenLoadsAlone :: TestTree
failedRetryThenLoadsAlone = testCase "the shared retry fails too: each remaining waiter then loads alone" $
  withCache sfOn $ \inMem run -> do
    runs <- newIORef 0
    firstGate <- newGate
    retryGate <- newGate
    aloneGate <- newGate
    let behave n
          | n == 1 = failAfter firstGate n
          | n == 2 = failAfter retryGate n
          | otherwise = waitGate aloneGate
        fetch = run (request runs behave)
    (_, leader) <- spawn fetch
    runsReach runs 1
    waiters <- spawnAll 4 fetch
    settle
    openGate firstGate
    runsReach runs 2
    settle
    openGate retryGate
    -- The 3 waiters on the retry each load alone, all at once: runs 3 to 5.
    runsReach runs 5
    openGate aloneGate
    results <- mapM awaitResult (leader : waiters)
    length [() | Left _ <- results] @?= 2
    sort [v | Right v <- results] @?= [3, 4, 5]
    loadKeys inMem >>= (@?= [])

zeroWaitLimitNeverWaits :: TestTree
zeroWaitLimitNeverWaits = testCase "rebuildWaitLimit = 0: every request loads at once, none waits" $
  withCache sfOn {rebuildWaitLimit = 0} $ \inMem run -> do
    runs <- newIORef 0
    gate <- newGate
    requests <- spawnAll 3 (run (request runs (holdFrom 1 gate)))
    runsReach runs 3
    openGate gate
    sort <$> mapM awaitValue requests >>= (@?= [1, 2, 3])
    loadKeys inMem >>= (@?= [])
    isJust <$> cachedInt inMem listKey >>= (@?= True)

killedOwnerReleasesWaiters :: TestTree
killedOwnerReleasesWaiters = testCase "the owner killed mid-load releases its waiters at once and leaves no record" $
  withCache sfOn $ \inMem run -> do
    runs <- newIORef 0
    gate <- newGate
    let fetch = run (request runs (holdRun 1 gate))
    (owner, _) <- spawn fetch
    runsReach runs 1
    waiters <- spawnAll 3 fetch
    settle
    t0 <- getCurrentTime
    CC.killThread owner
    mapM awaitValue waiters >>= (@?= replicate 3 2)
    elapsed <- elapsedSince t0
    assertBool ("waiters released after " <> show elapsed <> ", not at the 5 s lease") (elapsed < 1)
    readIORef runs >>= (@?= 2)
    loadKeys inMem >>= (@?= [])

-- | A waiter that waits out 2 x rebuildWaitLimit (0.4 s) and loads alone, with or without a
-- clear during that lone load. Runs 1 to 3 are held on @stuck@, run 4 (the lone load) on @alone@.
-- The 3 waiters arrive 0.2 s into run 1's lease. At 0.4 s it ends and one takes over (run 2); at
-- 0.8 s run 2's ends and another takes over (run 3); the last one's 2 x limit ends at 1.0 s,
-- inside run 3's lease, so it then loads alone (run 4).
loneLoad :: Bool -> IO ()
loneLoad clearIt =
  withCache sfOn {rebuildWaitLimit = 0.4} $ \inMem run -> do
    runs <- newIORef 0
    stuck <- newGate
    alone <- newGate
    let fetch = run (request runs (\n -> waitGate (if n <= 3 then stuck else alone)))
        expected = if clearIt then Nothing else Just 4
    (_, leader) <- spawn fetch
    runsReach runs 1
    CC.threadDelay 200000
    waiters <- spawnAll 3 fetch
    runsReach runs 4
    settle
    readIORef runs >>= (@?= 4)
    -- Only run 3 is registered: the lone load is not.
    loadKeys inMem >>= (@?= [listKey])
    when clearIt $ void (clearKeys inMem (Just "svc:list"))
    openGate alone
    let finished = filterM (fmap not . stillRunning) waiters
    waitFor "the lone load's request to return" ((== 1) . length <$> finished)
    finished >>= mapM awaitValue >>= (@?= [4])
    cachedInt inMem listKey >>= (@?= expected)
    openGate stuck
    mapM_ awaitValue (leader : waiters)
    cachedInt inMem listKey >>= (@?= expected)
    loadKeys inMem >>= (@?= [])

loneLoadIsStored :: TestTree
loneLoadIsStored = testCase "a waiter that waited 2 x rebuildWaitLimit loads alone, and with no clear its value is stored" $ loneLoad False

clearDuringLoneLoadIsNotStored :: TestTree
clearDuringLoneLoadIsNotStored = testCase "a clear during a lone load (after 2 x rebuildWaitLimit): its request gets the value, but it is not stored" $ loneLoad True

-- * Clear

clearDropsByInfix :: TestTree
clearDropsByInfix = testCase "clearInMem drops the keys containing the infix (Nothing = all) and returns (dropped, remaining)" $
  withCache defaultInMemSettings $ \inMem run -> do
    forM_ ["a", "b", "c"] $ \name -> run (IM.withInMemCache ["svc", name] 3600 (pure (1 :: Int)))
    clearKeys inMem (Just "vc:b") >>= (@?= (1, 2))
    cacheKeys inMem >>= (@?= ["svc:aInt", "svc:cInt"])
    cacheSizeOf inMem >>= (@?= 2)
    clearKeys inMem Nothing >>= (@?= (2, 0))
    cacheSizeOf inMem >>= (@?= 0)

clearMarksListedKeyStale :: TestTree
clearMarksListedKeyStale = testCase "clearInMem keeps a listed key, marked stale since the first clear, and drops the rest" $
  withCache listed $ \inMem run -> do
    runs <- newIORef 0
    _ <- run (request runs instant)
    _ <- run (requestFor "other" runs instant)
    t1 <- getCurrentTime
    IM.clearInMem inMem t1 (Just "svc:") >>= (@?= (1, 1))
    IM.clearInMem inMem (addUTCTime 5 t1) (Just "svc:") >>= (@?= (0, 1))
    (>>= (.staleSince)) <$> entryOf inMem listKey >>= (@?= Just t1)
    cacheSizeOf inMem >>= (@?= 1)

clearDuringLoadIsNotStored :: TestTree
clearDuringLoadIsNotStored = testCase "a clear during a load: its requests get the value, but it is not stored" $
  withCache sfOn $ \inMem run -> do
    runs <- newIORef 0
    gate <- newGate
    requests <- spawnAll 2 (run (request runs (holdRun 1 gate)))
    runsReach runs 1
    settle
    _ <- clearKeys inMem (Just "svc:list")
    openGate gate
    mapM awaitValue requests >>= (@?= [1, 1])
    cachedInt inMem listKey >>= (@?= Nothing)
    loadKeys inMem >>= (@?= [])

requestAfterClearLoadsFresh :: TestTree
requestAfterClearLoadsFresh = testCase "a request after a clear starts a fresh load instead of waiting on the cleared one" $
  withCache sfOn $ \inMem run -> do
    runs <- newIORef 0
    gate <- newGate
    let fetch = run (request runs (holdRun 1 gate))
    (_, early) <- spawn fetch
    runsReach runs 1
    _ <- clearKeys inMem (Just "svc:list")
    within fetch >>= (@?= 2)
    openGate gate
    awaitValue early >>= (@?= 1)
    cachedInt inMem listKey >>= (@?= Just 2)

-- * Background refresh

staleValueServedWhileOneLoadRuns :: TestTree
staleValueServedWhileOneLoadRuns = testCase "after a clear, a listed key's old value is served at once while one background load runs" $
  withCache listed $ \inMem run -> do
    runs <- newIORef 0
    gate <- newGate
    let fetch = within (run (request runs (holdFrom 2 gate)))
    fetch >>= (@?= 1)
    _ <- clearKeys inMem (Just "svc:list")
    replicateM 10 fetch >>= (@?= replicate 10 1)
    runsReach runs 2
    settle
    readIORef runs >>= (@?= 2)
    loadKeys inMem >>= (@?= [listKey])
    openGate gate
    waitFor "the reload to be stored" ((== Just 2) <$> cachedInt inMem listKey)
    fetch >>= (@?= 2)
    readIORef runs >>= (@?= 2)
    loadKeys inMem >>= (@?= [])

maxStaleBoundary :: TestTree
maxStaleBoundary = testCase "a listed key stale for up to maxStale is served at once; staler, the request waits for the load" $
  withCache listed {maxStale = 30} $ \inMem run -> do
    runs <- newIORef 0
    gate <- newGate
    let fetch = run (request runs (holdFrom 2 gate))
    within fetch >>= (@?= 1)
    ageEntry inMem listKey (3600 + 29)
    within fetch >>= (@?= 1)
    runsReach runs 2
    ageEntry inMem listKey 2
    (_, late) <- spawn fetch
    settle
    stillRunning late >>= (@?= True)
    openGate gate
    -- It joined the running background load.
    awaitValue late >>= (@?= 2)
    readIORef runs >>= (@?= 2)

backgroundLoadsAreCapped :: TestTree
backgroundLoadsAreCapped = testCase "background loads are capped at maxBackgroundRebuilds; a capped key is served stale without loading" $
  withCache listed {maxBackgroundRebuilds = 1} $ \inMem run -> do
    runs <- newIORef 0
    gate <- newGate
    let fetch name = within (run (requestFor name runs (holdFrom 3 gate)))
    fetch "list:a" >>= (@?= 1)
    fetch "list:b" >>= (@?= 2)
    _ <- clearKeys inMem (Just "svc:list")
    fetch "list:a" >>= (@?= 1)
    fetch "list:b" >>= (@?= 2)
    runsReach runs 3
    settle
    readIORef runs >>= (@?= 3)
    loadKeys inMem >>= (@?= ["svc:list:aInt"])
    openGate gate
    waitFor "a's reload" ((== Just 3) <$> cachedInt inMem "svc:list:aInt")
    fetch "list:b" >>= (@?= 2)
    waitFor "b's reload, once the slot is free" ((== Just 4) <$> cachedInt inMem "svc:list:bInt")

failedBackgroundLoadKeepsOldValue :: TestTree
failedBackgroundLoadKeepsOldValue = testCase "a failed background load keeps the old value and frees its slot; the next stale read tries again" $
  withCache listed $ \inMem run -> do
    runs <- newIORef 0
    let fetch = within (run (request runs (\n -> when (n == 2) (CE.throwIO (LoaderFailed n)))))
    fetch >>= (@?= 1)
    _ <- clearKeys inMem (Just "svc:list")
    fetch >>= (@?= 1)
    waitFor "the failed load's record to go" (null <$> loadKeys inMem)
    cachedInt inMem listKey >>= (@?= Just 1)
    fetch >>= (@?= 1)
    waitFor "the retry to be stored" ((== Just 3) <$> cachedInt inMem listKey)

stuckBackgroundLoadIsCancelled :: TestTree
stuckBackgroundLoadIsCancelled = testCase "a stuck background load is cancelled after backgroundLoadLimit and leaves no record" $
  withCache listed {rebuildWaitLimit = 0.1, maxStale = 0.1, backgroundLoadLimit = 0.2} $ \inMem run -> do
    runs <- newIORef 0
    gate <- newGate
    cancelled <- newIORef False
    let hold n = when (n == 2) (waitGate gate `CE.onException` writeIORef cancelled True)
        fetch = within (run (request runs hold))
    fetch >>= (@?= 1)
    _ <- clearKeys inMem (Just "svc:list")
    t0 <- getCurrentTime
    fetch >>= (@?= 1)
    waitFor "the background load to be cancelled" (readIORef cancelled)
    elapsed <- elapsedSince t0
    assertBool ("cancelled after " <> show elapsed <> "; the limit is 0.2 s") (elapsed >= 0.2 && elapsed < 1)
    waitFor "its record to go" (null <$> loadKeys inMem)
    cachedInt inMem listKey >>= (@?= Just 1)
    -- Stale for longer than maxStale now: the request loads.
    fetch >>= (@?= 3)

clearDuringBackgroundLoad :: TestTree
clearDuringBackgroundLoad = testCase "a clear during a background load: its value is not stored, and no second one starts while it runs" $
  withCache listed $ \inMem run -> do
    runs <- newIORef 0
    gate <- newGate
    let fetch = within (run (request runs (holdFrom 2 gate)))
    fetch >>= (@?= 1)
    _ <- clearKeys inMem (Just "svc:list")
    fetch >>= (@?= 1)
    runsReach runs 2
    _ <- clearKeys inMem (Just "svc:list")
    fetch >>= (@?= 1)
    settle
    readIORef runs >>= (@?= 2)
    openGate gate
    waitFor "the cleared load to end" (null <$> loadKeys inMem)
    cachedInt inMem listKey >>= (@?= Just 1)
    fetch >>= (@?= 1)
    waitFor "a fresh reload" ((== Just 3) <$> cachedInt inMem listKey)

replacedBackgroundLoadStillCounts :: TestTree
replacedBackgroundLoadStillCounts = testCase "a background load whose record a request replaced after its lease still counts against maxBackgroundRebuilds" $
  withCache listed {maxBackgroundRebuilds = 1, rebuildWaitLimit = 0.2} $ \inMem run -> do
    runs <- newIORef 0
    gate <- newGate
    let fetch name = within (run (requestFor name runs (holdRun 3 gate)))
    fetch "list:a" >>= (@?= 1)
    fetch "list:b" >>= (@?= 2)
    _ <- clearKeys inMem (Just "svc:list")
    -- a's background load (run 3) is held past its lease.
    fetch "list:a" >>= (@?= 1)
    runsReach runs 3
    CC.threadDelay 300000
    -- Stale longer than maxStale: the request loads a itself (run 4), replacing run 3's record.
    ageEntry inMem "svc:list:aInt" (3600 + 31)
    fetch "list:a" >>= (@?= 4)
    loadKeys inMem >>= (@?= [])
    backgroundLoadCount inMem >>= (@?= 1)
    -- b is stale too, but run 3 still holds the one slot.
    fetch "list:b" >>= (@?= 2)
    settle
    readIORef runs >>= (@?= 4)
    loadKeys inMem >>= (@?= [])
    openGate gate
    waitFor "run 3 to free its slot" ((== 0) <$> backgroundLoadCount inMem)
    cachedInt inMem "svc:list:aInt" >>= (@?= Just 4)
    fetch "list:b" >>= (@?= 2)
    waitFor "b's background load, once the slot is free" ((== Just 5) <$> cachedInt inMem "svc:list:bInt")

backgroundCountBackToZero :: TestTree
backgroundCountBackToZero = testCase "the background-load count is back to 0 after a load succeeds, fails, or is cancelled at backgroundLoadLimit" $ do
  -- Run 2, the background load, waits for the gate, then does @thenDo@; @release@ opens the gate or not.
  let check :: String -> (Int -> IO ()) -> (Gate -> IO ()) -> IO ()
      check what thenDo release = withCache listed {backgroundLoadLimit = 0.3} $ \inMem run -> do
        runs <- newIORef 0
        gate <- newGate
        let fetch = within (run (request runs (\n -> when (n == 2) (waitGate gate >> thenDo n))))
        fetch >>= (@?= 1)
        _ <- clearKeys inMem (Just "svc:list")
        fetch >>= (@?= 1)
        runsReach runs 2
        backgroundLoadCount inMem >>= (@?= 1)
        release gate
        waitFor (what <> ": the count back to 0") ((== 0) <$> backgroundLoadCount inMem)
        waitFor (what <> ": its record to go") (null <$> loadKeys inMem)
  check "success" instant openGate
  check "failure" (CE.throwIO . LoaderFailed) openGate
  check "cancelled" instant (const pass)

-- * Value size

sizeIsEncodedLength :: TestTree
sizeIsEncodedLength = testCase "a stored value's size is the length of its JSON encoding" $
  withCache defaultInMemSettings $ \inMem run -> do
    _ <- run (IM.withInMemCache ["svc", "size"] 3600 (pure ("hello" :: Text)))
    fmap (.cacheDataSize) <$> entryOf inMem "svc:sizeText" >>= (@?= Just 7)
    cacheSizeOf inMem >>= (@?= 7)

oversizedValueStoredThenEvicted :: TestTree
oversizedValueStoredThenEvicted = testCase "an oversized value is returned and stored, then evicted by the cleanup cycle" $
  withCacheSized 50 defaultInMemSettings $ \inMem run -> do
    let big = T.replicate 100 "a"
    run (IM.withInMemCache ["svc", "big"] 3600 (pure big)) >>= (@?= big)
    fmap (.cacheDataSize) <$> entryOf inMem "svc:bigText" >>= (@?= Just 51)
    cleanup inMem
    cacheKeys inMem >>= (@?= [])
    cacheSizeOf inMem >>= (@?= 0)

unencodableValueNotCached :: TestTree
unencodableValueNotCached = testCase "a value that cannot be encoded fails its load and is not cached" $
  withCache sfOn $ \inMem run -> do
    result <- spawn (run (IM.withInMemCache ["svc", "bad"] 3600 (pure (Unencodable 1)))) >>= awaitResult . snd
    assertBool "the request fails" (isLeft result)
    cacheKeys inMem >>= (@?= [])
    loadKeys inMem >>= (@?= [])

endlessValueEncodingStops :: TestTree
endlessValueEncodingStops = testCase "an endless value: encoding stops at maxInMemSize + 1 bytes, and the value is returned" $
  withCacheSized 1000 defaultInMemSettings $ \inMem run -> do
    value <- within (run (IM.withInMemCache ["svc", "endless"] 3600 (pure [1 :: Int ..])))
    take 3 value @?= [1, 2, 3]
    fmap (.cacheDataSize) <$> entryOf inMem "svc:endless[Int]" >>= (@?= Just 1001)

-- * Cleanup cycle

cleanupDropsExpired :: TestTree
cleanupDropsExpired = testCase "cleanup drops expired unlisted keys and keeps fresh ones" $
  withCache defaultInMemSettings $ \inMem _ -> do
    putEntry inMem "expired" 10 60 61
    putEntry inMem "fresh" 10 60 59
    cleanup inMem
    cacheKeys inMem >>= (@?= ["fresh"])
    cacheSizeOf inMem >>= (@?= 10)

cleanupKeepsListedUntilTooStale :: TestTree
cleanupKeepsListedUntilTooStale = testCase "cleanup keeps a listed key until it has been stale (expired or cleared) longer than maxStale" $
  withCache listed {maxStale = 30} $ \inMem _ -> do
    putEntry inMem "svc:list:recent" 10 60 (60 + 29)
    putEntry inMem "svc:list:old" 10 60 (60 + 31)
    putEntry inMem "svc:list:cleared" 10 3600 0
    now <- getCurrentTime
    _ <- IM.clearInMem inMem (addUTCTime (-31) now) (Just "svc:list:cleared")
    cleanup inMem
    cacheKeys inMem >>= (@?= ["svc:list:recent"])

cleanupEvictsLeastRecentlyUsed :: TestTree
cleanupEvictsLeastRecentlyUsed = testCase "over maxInMemSize, cleanup evicts least recently used entries down to 75% of it" $
  withCacheSized 100 defaultInMemSettings $ \inMem _ -> do
    putEntry inMem "oldest" 40 3600 30
    putEntry inMem "middle" 40 3600 20
    cleanup inMem
    cacheKeys inMem >>= (@?= ["middle", "oldest"])
    putEntry inMem "newest" 40 3600 10
    cleanup inMem
    cacheKeys inMem >>= (@?= ["newest"])
    cacheSizeOf inMem >>= (@?= 40)

cleanupPrunesOldLoadRecords :: TestTree
cleanupPrunesOldLoadRecords = testCase "cleanup prunes load records older than 2 x backgroundLoadLimit (left by killed threads)" $
  -- With the defaults, backgroundLoadLimit = 60 s.
  withCache defaultInMemSettings $ \inMem _ -> do
    putLoad inMem "left-behind" 121
    putLoad inMem "running" 119
    cleanup inMem
    loadKeys inMem >>= (@?= ["running"])

-- * Settings

inMemVars :: [String]
inMemVars = ["INMEM_SINGLE_FLIGHT", "INMEM_BACKGROUND_REFRESH_KEYS", "INMEM_MAX_STALE_SECONDS", "INMEM_MAX_BACKGROUND_REBUILDS", "INMEM_REBUILD_WAIT_SECONDS", "INMEM_BACKGROUND_LOAD_LIMIT_SECONDS"]

summary :: InMemSettings -> (Bool, [Text], NominalDiffTime, Int, NominalDiffTime, NominalDiffTime)
summary s = (s.singleFlight, s.backgroundRefreshKeys, s.maxStale, s.maxBackgroundRebuilds, s.rebuildWaitLimit, s.backgroundLoadLimit)

-- | 'IM.readInMemSettings' with exactly these variables set.
settingsFrom :: [(String, String)] -> IO (Bool, [Text], NominalDiffTime, Int, NominalDiffTime, NominalDiffTime)
settingsFrom vars = do
  forM_ inMemVars Se.unsetEnv
  forM_ vars (uncurry Se.setEnv)
  summary <$> IM.readInMemSettings `CE.finally` forM_ inMemVars Se.unsetEnv

settingsDefaults :: TestTree
settingsDefaults = testCase "readInMemSettings: no variable set keeps the defaults, all off" $ do
  settingsFrom [] >>= (@?= summary defaultInMemSettings)
  summary defaultInMemSettings @?= (False, [], 30, 4, 5, 60)

settingsReadEachVariable :: TestTree
settingsReadEachVariable = testCase "readInMemSettings reads each variable" $ do
  settingsFrom
    [ ("INMEM_SINGLE_FLIGHT", " TRUE "),
      ("INMEM_BACKGROUND_REFRESH_KEYS", " a, b,,c "),
      ("INMEM_MAX_STALE_SECONDS", "12"),
      ("INMEM_MAX_BACKGROUND_REBUILDS", "5000"),
      ("INMEM_REBUILD_WAIT_SECONDS", "7"),
      ("INMEM_BACKGROUND_LOAD_LIMIT_SECONDS", "90")
    ]
    >>= (@?= (True, ["a", "b", "c"], 12, 1000, 7, 90))
  let singleFlightFrom v = (\(sf, _, _, _, _, _) -> sf) <$> settingsFrom [("INMEM_SINGLE_FLIGHT", v)]
  mapM singleFlightFrom ["1", "yes", "no", "off"] >>= (@?= [True, True, False, False])

settingsBadNumbersKeepDefaults :: TestTree
settingsBadNumbersKeepDefaults =
  testCase "readInMemSettings: an unreadable or negative number keeps its default, and so does 0 for the two limits" $ do
    settingsFrom [("INMEM_MAX_STALE_SECONDS", "abc"), ("INMEM_MAX_BACKGROUND_REBUILDS", "-1"), ("INMEM_REBUILD_WAIT_SECONDS", "2.5"), ("INMEM_BACKGROUND_LOAD_LIMIT_SECONDS", "x")]
      >>= (@?= summary defaultInMemSettings)
    settingsFrom [("INMEM_REBUILD_WAIT_SECONDS", "0"), ("INMEM_BACKGROUND_LOAD_LIMIT_SECONDS", "0")]
      >>= (@?= summary defaultInMemSettings)
