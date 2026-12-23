{-
  Copyright 2022-23, Juspay India Pvt Ltd

  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program is

  distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS

  FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of the GNU Affero

  General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Edge cases and invariants for the in-memory cache, written from its specification rather
-- than from its implementation: thread death at chosen points, clears racing rebuilds, the
-- cleanup cycle racing both, setting boundaries, and randomized storms checked against
-- invariants once they settle.
module InMemCacheEdgeCases (inMemCacheEdgeCaseTests) where

import qualified Control.Concurrent as CC
import qualified Control.Concurrent.MVar as MVar
import qualified Control.Exception as CE
import qualified Crypto.Hash as Hash
import qualified Data.Aeson as Ae
import qualified Data.ByteArray as BA
import qualified Data.HashMap.Strict as HM
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Lazy as TL
import Data.Time (NominalDiffTime, addUTCTime, diffUTCTime, getCurrentTime)
import Data.Typeable (cast)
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
import qualified System.Posix.Env as PosixEnv
import qualified System.Timeout as Timeout
import Test.Tasty
import Test.Tasty.HUnit
import Text.Hex (encodeHex)

------------------------------------------------------------------------------------------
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

newtype LoaderFailed = LoaderFailed Int
  deriving (Show, Eq)

instance Exception LoaderFailed

silentLoggerConfig :: LoggerConfig
silentLoggerConfig =
  LoggerConfig
    { level = ERROR,
      logToFile = False,
      logFilePath = "/tmp/inmem-cache-edge-test.log",
      logToConsole = False,
      logRawSql = False,
      prettyPrinting = False
    }

-- | A cache (enabled or not, with the given size limit and settings) and a way to run flows
-- against it.
withCacheCfg :: Bool -> Bytes -> InMemSettings -> (InMemEnv -> (forall a. FlowR TestEnv a -> IO a) -> IO b) -> IO b
withCacheCfg enabled sizeLimit settings k =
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
              { enableInMem = enabled,
                maxInMemSize = sizeLimit,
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

withCache :: InMemSettings -> (InMemEnv -> (forall a. FlowR TestEnv a -> IO a) -> IO b) -> IO b
withCache = withCacheCfg True 100000000

-- | One request through the cache.
cached :: (Ae.ToJSON b, Typeable b) => (forall a. FlowR TestEnv a -> IO a) -> [Text] -> Seconds -> FlowR TestEnv b -> IO b
cached run parts ttl loader = run (IM.withInMemCache parts ttl loader)

singleFlightOn :: InMemSettings
singleFlightOn = defaultInMemSettings {singleFlight = True}

-- | Keys containing "bg:" are refreshed in the background.
backgroundOn :: InMemSettings
backgroundOn = defaultInMemSettings {backgroundRefreshKeys = ["bg:"], backgroundRefreshWait = 0}

-- | A loader whose runs are numbered from 1. Runs registered with 'holdRuns' block until
-- 'releaseRun'; runs registered with 'failRuns' throw 'LoaderFailed' with their number.
data Loader = Loader
  { runCount :: IORef Int,
    holdGates :: IORef (HM.HashMap Int (MVar.MVar ())),
    failingRuns :: IORef [Int],
    runningNow :: IORef Int,
    runThreads :: IORef (HM.HashMap Int ThreadId)
  }

newLoader :: IO Loader
newLoader = Loader <$> newIORef 0 <*> newIORef HM.empty <*> newIORef [] <*> newIORef 0 <*> newIORef HM.empty

holdRuns :: Loader -> [Int] -> IO ()
holdRuns l ns = forM_ ns $ \n -> do
  gate <- MVar.newEmptyMVar
  atomicModifyIORef' l.holdGates (\m -> (HM.insert n gate m, ()))

releaseRun :: Loader -> Int -> IO ()
releaseRun l n = do
  mbGate <- HM.lookup n <$> readIORef l.holdGates
  whenJust mbGate $ \gate -> void (MVar.tryPutMVar gate ())

releaseAll :: Loader -> IO ()
releaseAll l = readIORef l.holdGates >>= mapM_ (\gate -> void (MVar.tryPutMVar gate ())) . HM.elems

failRuns :: Loader -> [Int] -> IO ()
failRuns l ns = atomicModifyIORef' l.failingRuns (\fs -> (ns <> fs, ()))

runsOf :: Loader -> IO Int
runsOf l = readIORef l.runCount

loadIO :: Loader -> IO Int
loadIO l = do
  n <- atomicModifyIORef' l.runCount (\c -> (c + 1, c + 1))
  tid <- CC.myThreadId
  atomicModifyIORef' l.runThreads (\m -> (HM.insert n tid m, ()))
  mbGate <- HM.lookup n <$> readIORef l.holdGates
  atomicModifyIORef' l.runningNow (\r -> (r + 1, ()))
  flip finally (atomicModifyIORef' l.runningNow (\r -> (r - 1, ()))) $ do
    whenJust mbGate MVar.readMVar
    failing <- readIORef l.failingRuns
    when (n `elem` failing) $ CE.throwIO (LoaderFailed n)
    pure n

loadInt :: Loader -> FlowR TestEnv Int
loadInt l = liftIO (loadIO l)

spawn :: IO a -> IO (ThreadId, MVar.MVar (Either SomeException a))
spawn action = do
  resultVar <- MVar.newEmptyMVar
  tid <- CE.mask_ $ CC.forkIOWithUnmask $ \unmask -> CE.try (unmask action) >>= MVar.putMVar resultVar
  pure (tid, resultVar)

toMicrosT :: NominalDiffTime -> Int
toMicrosT t = ceiling (t * 1000000)

awaitIn :: NominalDiffTime -> MVar.MVar (Either SomeException a) -> IO (Either SomeException a)
awaitIn secs resultVar =
  Timeout.timeout (toMicrosT secs) (MVar.takeMVar resultVar)
    >>= maybe (assertFailure ("a request did not finish within " <> show secs)) pure

awaitOk :: NominalDiffTime -> MVar.MVar (Either SomeException a) -> IO a
awaitOk secs resultVar = awaitIn secs resultVar >>= either (\e -> assertFailure ("request failed: " <> show e)) pure

stillRunning :: MVar.MVar a -> IO Bool
stillRunning = fmap isNothing . MVar.tryReadMVar

-- | Poll until the check holds; False if it still does not after the limit.
waitFor :: NominalDiffTime -> IO Bool -> IO Bool
waitFor limit check = do
  start <- getCurrentTime
  let go = do
        ok <- check
        if ok
          then pure True
          else do
            now <- getCurrentTime
            if diffUTCTime now start > limit
              then pure False
              else threadDelay 2000 >> go
  go

eventually :: String -> NominalDiffTime -> IO Bool -> IO ()
eventually what limit check = do
  ok <- waitFor limit check
  unless ok $ assertFailure ("timed out after " <> show limit <> " waiting for: " <> what)

awaitRuns :: Loader -> Int -> IO ()
awaitRuns l n = eventually ("loader run " <> show n <> " to start") 10 ((>= n) <$> runsOf l)

timed :: IO a -> IO (a, NominalDiffTime)
timed action = do
  t0 <- getCurrentTime
  a <- action
  t1 <- getCurrentTime
  pure (a, diffUTCTime t1 t0)

-- | Let spawned requests reach their wait.
settle :: IO ()
settle = threadDelay 150000

expectLoaderFailure :: Int -> Either SomeException a -> Assertion
expectLoaderFailure n r = case r of
  Left e -> fromException e @?= Just (LoaderFailed n)
  Right _ -> assertFailure ("expected LoaderFailed " <> show n <> ", but the request succeeded")

expectKilled :: Either SomeException a -> Assertion
expectKilled r = case r of
  Left e -> fromException e @?= Just CE.ThreadKilled
  Right _ -> assertFailure "expected the request to be killed, but it finished"

-- | Apply a clear the way 'refreshInMem', the sidecar handler and the cleanup cycle do;
-- returns the clear's number.
clearAt :: InMemEnv -> Maybe Text -> IO Int
clearAt inMem mbInfix = do
  now <- getCurrentTime
  atomicModifyIORef' inMem.inMemHashMap $ \old ->
    let new = applyInMemClear inMem.inMemSettings now mbInfix old in (new, new.clearCount)

entryOf :: InMemEnv -> Text -> IO (Maybe InMemKeyInfo)
entryOf inMem key = HM.lookup key . (.cache) <$> readIORef inMem.inMemHashMap

getEntry :: InMemEnv -> Text -> IO InMemKeyInfo
getEntry inMem key = entryOf inMem key >>= maybe (assertFailure ("no cache entry for " <> show key)) pure

intOfInfo :: InMemKeyInfo -> Maybe Int
intOfInfo ki = case ki.cachedValue of InMemValue a -> cast a

intOf :: Maybe InMemKeyInfo -> Maybe Int
intOf mbEntry = mbEntry >>= intOfInfo

cacheKeys :: InMemEnv -> IO [Text]
cacheKeys inMem = sort . HM.keys . (.cache) <$> readIORef inMem.inMemHashMap

inFlightCount :: InMemEnv -> IO Int
inFlightCount inMem = HM.size <$> readIORef inMem.inMemInFlight

registered :: InMemEnv -> Text -> IO Bool
registered inMem key = HM.member key <$> readIORef inMem.inMemInFlight

cycleOnce :: InMemEnv -> IO ()
cycleOnce inMem = newIORef Nothing >>= IM.inMemCleanupCycle Nothing inMem

assertSizeConsistent :: InMemEnv -> IO ()
assertSizeConsistent inMem = do
  info <- readIORef inMem.inMemHashMap
  let total = sum (map (.cacheDataSize) (HM.elems info.cache))
  assertEqual "cacheSize is the sum of cacheDataSize" total info.cacheSize

rewriteEntry :: InMemEnv -> Text -> (InMemKeyInfo -> InMemKeyInfo) -> IO ()
rewriteEntry inMem key f = atomicModifyIORef' inMem.inMemHashMap (\info -> (info {cache = HM.adjust f key info.cache}, ()))

-- | The entry as if it had been stored @secs@ earlier.
backdate :: NominalDiffTime -> InMemKeyInfo -> InMemKeyInfo
backdate secs ki =
  InMemKeyInfo
    { lastUsed = addUTCTime (negate secs) ki.lastUsed,
      cachedValue = ki.cachedValue,
      cacheDataSize = ki.cacheDataSize,
      createdAt = addUTCTime (negate secs) ki.createdAt,
      ttlInSeconds = ki.ttlInSeconds,
      staleSince = ki.staleSince
    }

-- | Run the request in its own thread and kill that thread as soon as a rebuild record for
-- the key appears in 'inMemInFlight'. Returns how the request ended.
killWhenRegistered :: InMemEnv -> Text -> IO a -> IO (Either SomeException a)
killWhenRegistered inMem key action = do
  go <- MVar.newEmptyMVar
  (tid, resultVar) <- spawn (MVar.takeMVar go >> action)
  killerDone <- MVar.newEmptyMVar
  _ <- forkIO $ do
    let spin (budget :: Int) = do
          seen <- registered inMem key
          if seen then killThread tid else when (budget > 0) (CC.yield >> spin (budget - 1))
    spin 2000000
    MVar.putMVar killerDone ()
  MVar.putMVar go ()
  r <- awaitIn 10 resultVar
  _ <- Timeout.timeout 10000000 (MVar.takeMVar killerDone)
  pure r

------------------------------------------------------------------------------------------
-- Tests

inMemCacheEdgeCaseTests :: TestTree
inMemCacheEdgeCaseTests =
  testGroup
    "InMem edge cases"
    [ testGroup
        "keys and bypass"
        [ bypassTest,
          longKeyTest,
          sameTypeNameTest
        ],
      testGroup
        "defaults"
        [ defaultsConcurrentTest,
          defaultsHugeTtlTest
        ],
      testGroup
        "single-flight"
        [ singleFlightBasicTest,
          listedKeySingleFlightTest,
          leaderFailsTest,
          leaderKilledTest,
          waiterKilledTest,
          killAtRegistrationTest,
          waitLimitFromStartTest,
          secondLeaderExceptionTest
        ],
      testGroup
        "background refresh"
        [ onlyStarterWaitsTest,
          zeroRefreshWaitTest,
          zeroCapTest,
          backgroundThreadKilledTest,
          starterKilledAtRegistrationTest,
          expiryAndMaxStaleTest
        ],
      testGroup
        "cleanup cycle"
        [ lruBoundaryTest,
          pruneTest,
          retentionTest
        ],
      testGroup "settings" [settingsParseTest]
    ]

------------------------------------------------------------------------------------------
-- Keys and bypass

bypassTest :: TestTree
bypassTest =
  testCase "bypass: short keys, ttl <= 0 and a disabled cache always run the loader, single-flight and listed or not" $ do
    let settings = defaultInMemSettings {singleFlight = True, backgroundRefreshKeys = ["a", "ab", ":"]}
    withCache settings $ \inMem run -> do
      l <- newLoader
      let call parts ttl = cached run parts ttl (loadInt l)
      rs <- mapM (uncurry call) [(["a"], 60), (["a"], 60), ([], 60), ([""], 60), (["", ""], 60), (["ab"], 0), (["ab"], 0), (["ab"], -5)]
      rs @?= [1 .. 8]
      cacheKeys inMem >>= (@?= [])
      -- Bypassed requests never wait on each other, even with single-flight on.
      holdRuns l [9, 10, 11]
      vars <- replicateM 3 (snd <$> spawn (call ["a"] 60))
      eventually "three bypassed loaders running at once" 5 ((== 3) <$> readIORef l.runningNow)
      inFlightCount inMem >>= (@?= 0)
      releaseAll l
      vals <- mapM (awaitOk 5) vars
      sort vals @?= [9, 10, 11]
      -- The boundary: two characters are cached.
      v1 <- call ["ab"] 60
      v2 <- call ["ab"] 60
      (v1, v2) @?= (12, 12)
      v3 <- call ["a", ""] 60
      v4 <- call ["a", ""] 60
      (v3, v4) @?= (13, 13)
    withCacheCfg False 100000000 singleFlightOn $ \inMem run -> do
      l <- newLoader
      rs <- replicateM 3 (cached run ["abc"] 60 (loadInt l))
      rs @?= [1, 2, 3]
      cacheKeys inMem >>= (@?= [])

longKeyTest :: TestTree
longKeyTest =
  testCase "keys: 200 chars are stored as is, 201 hashed (sha256 hex + type); near-identical long keys stay apart" $
    withCache singleFlightOn $ \inMem run -> do
      l <- newLoader
      let k200 = T.replicate 200 "x"
          k201a = T.replicate 200 "x" <> "a"
          k201b = T.replicate 200 "x" <> "b"
          kUnicode = T.replicate 201 "é"
          hashed k = encodeHex (BA.convert (Hash.hash (TE.encodeUtf8 k) :: Hash.Digest Hash.SHA256)) <> "Int"
          call k = cached run [k] 60 (loadInt l)
      first' <- mapM call [k200, k201a, k201b, kUnicode]
      again <- mapM call [k200, k201a, k201b, kUnicode]
      first' @?= [1, 2, 3, 4]
      again @?= first'
      cacheKeys inMem >>= (@?= sort [k200 <> "Int", hashed k201a, hashed k201b, hashed kUnicode])
      -- Single-flight works on a hashed key too.
      _ <- clearAt inMem Nothing
      holdRuns l [5]
      vars <- replicateM 4 (snd <$> spawn (call k201a))
      awaitRuns l 5
      settle
      releaseRun l 5
      vals <- mapM (awaitOk 5) vars
      vals @?= replicate 4 5

sameTypeNameTest :: TestTree
sameTypeNameTest =
  testCase "types: strict and lazy Text share a type name and so a key; neither ever gets the other's value" $ do
    let settings = defaultInMemSettings {singleFlight = True, backgroundRefreshKeys = ["tc:bg"], backgroundRefreshWait = 0}
    withCache settings $ \inMem run -> do
      ls <- newLoader
      ll <- newLoader
      let strictCall parts = cached run parts 60 (liftIO ((\n -> "s" <> show n :: Text) <$> loadIO ls))
          lazyCall parts = cached run parts 60 (liftIO ((\n -> TL.fromStrict ("l" <> show n)) <$> loadIO ll))
      strictCall ["tc", "k"] >>= (@?= "s1")
      lazyCall ["tc", "k"] >>= (@?= "l1")
      cacheKeys inMem >>= (@?= ["tc:kText"])
      strictCall ["tc", "k"] >>= (@?= "s2")
      -- Concurrent: a lazy request that joins a strict rebuild must build its own value.
      _ <- clearAt inMem (Just "tc:k")
      holdRuns ls [3]
      (_, s) <- spawn (strictCall ["tc", "k"])
      awaitRuns ls 3
      (_, lz) <- spawn (lazyCall ["tc", "k"])
      settle
      releaseRun ls 3
      awaitOk 5 s >>= (@?= "s3")
      awaitOk 5 lz >>= (@?= "l2")
      -- Background: a stale strict value is never served to a lazy read.
      strictCall ["tc", "bg"] >>= (@?= "s4")
      _ <- clearAt inMem (Just "tc:bg")
      lazyCall ["tc", "bg"] >>= (@?= "l3")
      strictCall ["tc", "bg"] >>= (@?= "s5")

------------------------------------------------------------------------------------------
-- Defaults

defaultsConcurrentTest :: TestTree
defaultsConcurrentTest =
  testCase "defaults: concurrent misses each run the loader; nothing waits, nothing is registered" $
    forM_ [defaultInMemSettings, defaultInMemSettings {backgroundRefreshKeys = ["unrelated"]}] $ \settings ->
      withCache settings $ \inMem run -> do
        l <- newLoader
        holdRuns l [1 .. 6]
        vars <- replicateM 6 (snd <$> spawn (cached run ["svc", "k"] 60 (loadInt l)))
        eventually "six loaders running at once" 5 ((== 6) <$> readIORef l.runningNow)
        inFlightCount inMem >>= (@?= 0)
        releaseAll l
        vals <- mapM (awaitOk 5) vars
        sort vals @?= [1 .. 6]
        e <- getEntry inMem "svc:kInt"
        assertBool "the stored value is one of the runs" (maybe False (`elem` [1 .. 6]) (intOfInfo e))
        inFlightCount inMem >>= (@?= 0)

defaultsHugeTtlTest :: TestTree
defaultsHugeTtlTest =
  testCase "defaults: a TTL too big for milliseconds in Int (e.g. maxBound) is still served from the cache, as before" $
    withCache defaultInMemSettings $ \_ run -> do
      l <- newLoader
      let ttls = [Seconds maxBound, Seconds (maxBound `div` 1000 + 1)]
      forM_ (zip [1 :: Int ..] ttls) $ \(i, ttl) -> do
        let call = cached run ["huge", show i] ttl (loadInt l)
        first' <- call
        again <- call
        assertEqual ("ttl " <> show ttl <> ": the second read ran the loader again") first' again

------------------------------------------------------------------------------------------
-- Single-flight

singleFlightBasicTest :: TestTree
singleFlightBasicTest =
  testCase "single-flight: concurrent misses run the loader once; another key never waits on it" $
    withCache singleFlightOn $ \inMem run -> do
      la <- newLoader
      lb <- newLoader
      holdRuns la [1]
      vars <- replicateM 8 (snd <$> spawn (cached run ["sf", "a"] 60 (loadInt la)))
      awaitRuns la 1
      settle
      runsOf la >>= (@?= 1)
      (vb, dt) <- timed (cached run ["sf", "b"] 60 (loadInt lb))
      vb @?= 1
      assertBool ("key b waited " <> show dt <> " on key a's rebuild") (dt < 1)
      releaseRun la 1
      vals <- mapM (awaitOk 5) vars
      vals @?= replicate 8 1
      runsOf la >>= (@?= 1)
      inFlightCount inMem >>= (@?= 0)

listedKeySingleFlightTest :: TestTree
listedKeySingleFlightTest =
  testCase "single-flight: a missing listed key is built once with singleFlight off; an unlisted key is not shared" $
    withCache defaultInMemSettings {backgroundRefreshKeys = ["sf:listed"]} $ \inMem run -> do
      ll <- newLoader
      lu <- newLoader
      holdRuns ll [1]
      listed <- replicateM 5 (snd <$> spawn (cached run ["sf", "listed"] 60 (loadInt ll)))
      awaitRuns ll 1
      settle
      runsOf ll >>= (@?= 1)
      releaseRun ll 1
      mapM (awaitOk 5) listed >>= (@?= replicate 5 1)
      holdRuns lu [1, 2, 3]
      unlisted <- replicateM 3 (snd <$> spawn (cached run ["sf", "unlisted"] 60 (loadInt lu)))
      eventually "three unshared loaders running at once" 5 ((== 3) <$> readIORef lu.runningNow)
      releaseAll lu
      sort <$> mapM (awaitOk 5) unlisted >>= (@?= [1, 2, 3])
      inFlightCount inMem >>= (@?= 0)

-- | The leader holds run 1; 'k' gets the leader's result and the waiters.
withLeaderAndWaiters ::
  InMemSettings ->
  Int ->
  (InMemEnv -> Loader -> IO Int -> (ThreadId, MVar.MVar (Either SomeException Int)) -> [MVar.MVar (Either SomeException Int)] -> IO ()) ->
  Assertion
withLeaderAndWaiters settings waiterCount k =
  withCache settings $ \inMem run -> do
    l <- newLoader
    holdRuns l [1]
    let call = cached run ["sf", "lw"] 60 (loadInt l)
    leader <- spawn call
    awaitRuns l 1
    waiters <- replicateM waiterCount (snd <$> spawn call)
    settle
    k inMem l call leader waiters

leaderFailsTest :: TestTree
leaderFailsTest =
  testCase "single-flight: a failed leader gets its own exception; waiters are released at once and exactly one reruns" $
    withLeaderAndWaiters singleFlightOn {rebuildWaitLimit = 30} 5 $ \inMem l _ (_, leader) waiters -> do
      holdRuns l [2]
      failRuns l [1]
      releaseRun l 1
      awaitIn 5 leader >>= expectLoaderFailure 1
      eventually "a waiter reruns well before the 30 s wait limit" 2 ((>= 2) <$> runsOf l)
      settle
      runsOf l >>= (@?= 2)
      releaseRun l 2
      vals <- mapM (awaitOk 2) waiters
      vals @?= replicate 5 2
      inFlightCount inMem >>= (@?= 0)
      entryOf inMem "sf:lwInt" >>= (@?= Just 2) . intOf

leaderKilledTest :: TestTree
leaderKilledTest =
  testCase "single-flight: a leader killed inside its loader releases the waiters at once; exactly one reruns" $
    withLeaderAndWaiters singleFlightOn {rebuildWaitLimit = 30} 5 $ \inMem l _ (leaderTid, leader) waiters -> do
      holdRuns l [2]
      killThread leaderTid
      awaitIn 5 leader >>= expectKilled
      eventually "a waiter reruns well before the 30 s wait limit" 2 ((>= 2) <$> runsOf l)
      settle
      runsOf l >>= (@?= 2)
      releaseRun l 2
      vals <- mapM (awaitOk 2) waiters
      vals @?= replicate 5 2
      inFlightCount inMem >>= (@?= 0)

waiterKilledTest :: TestTree
waiterKilledTest =
  testCase "single-flight: a waiter killed while it waits changes nothing for the leader or the other waiters" $
    withCache singleFlightOn {rebuildWaitLimit = 30} $ \inMem run -> do
      l <- newLoader
      holdRuns l [1]
      let call = cached run ["sf", "wk"] 60 (loadInt l)
      (_, leader) <- spawn call
      awaitRuns l 1
      (_, w1) <- spawn call
      (t2, w2) <- spawn call
      (_, w3) <- spawn call
      settle
      killThread t2
      awaitIn 5 w2 >>= expectKilled
      releaseRun l 1
      mapM (awaitOk 5) [leader, w1, w3] >>= (@?= [1, 1, 1])
      runsOf l >>= (@?= 1)
      inFlightCount inMem >>= (@?= 0)

killAtRegistrationTest :: TestTree
killAtRegistrationTest =
  testCase "single-flight: a leader killed the instant it registers leaves no record and holds nobody up (x40)" $
    withCache singleFlightOn {rebuildWaitLimit = 30} $ \inMem run -> do
      problems <- fmap catMaybes . forM [1 .. 40 :: Int] $ \i -> do
        l <- newLoader
        holdRuns l [1]
        let parts = ["kill", show i]
            key = "kill:" <> show i <> "Int"
            call = cached run parts 60 (loadInt l)
        _ <- killWhenRegistered inMem key call
        threadDelay 20000
        releaseAll l
        cleared <- waitFor 2 (not <$> registered inMem key)
        (_, next) <- spawn call
        r <- Timeout.timeout 3000000 (MVar.takeMVar next)
        pure $
          if cleared && isJust r
            then Nothing
            else Just (i, cleared, isJust r)
      assertBool ("iterations (n, record cleared, next request finished in 3 s) that went wrong: " <> show problems) (null problems)

waitLimitFromStartTest :: TestTree
waitLimitFromStartTest =
  testCase "single-flight: a rebuild's lease counts from its start; when it runs out one waiter takes over and the rest share it" $
    withCache singleFlightOn {rebuildWaitLimit = 1} $ \inMem run -> do
      l <- newLoader
      holdRuns l [1]
      let call = cached run ["sf", "wl"] 60 (loadInt l)
      t0 <- getCurrentTime
      (_, leader) <- spawn call
      awaitRuns l 1
      threadDelay 600000
      waiters <- replicateM 4 (snd <$> spawn call)
      threadDelay 200000
      runsOf l >>= assertEqual "0.8 s after the rebuild started, the waiters still wait" 1
      eventually "a waiter takes over" 3 ((>= 2) <$> runsOf l)
      t1 <- getCurrentTime
      let took = diffUTCTime t1 t0
      assertBool ("the takeover came " <> show took <> " after the rebuild started; its lease is 1 s") (took >= 0.95 && took < 1.5)
      vs <- mapM (awaitOk 3) waiters
      assertEqual "the waiters share the takeover's value" [2, 2, 2, 2] vs
      runsOf l >>= assertEqual "one takeover load" 2
      inFlightCount inMem >>= assertEqual "the leader's record was replaced, and the takeover's dropped" 0
      releaseRun l 1
      awaitOk 3 leader >>= (@?= 1)
      inFlightCount inMem >>= (@?= 0)

secondLeaderExceptionTest :: TestTree
secondLeaderExceptionTest =
  testCase "single-flight: a waiter that takes over and fails gets its own run's exception" $
    withLeaderAndWaiters singleFlightOn {rebuildWaitLimit = 30} 1 $ \inMem l _ (_, leader) waiters -> do
      failRuns l [1, 2]
      releaseRun l 1
      awaitIn 3 leader >>= expectLoaderFailure 1
      forM_ waiters $ \w -> awaitIn 3 w >>= expectLoaderFailure 2
      runsOf l >>= (@?= 2)
      inFlightCount inMem >>= (@?= 0)

------------------------------------------------------------------------------------------
-- Background refresh

-- | Prime the key with run 1, then hold the given runs and clear the key.
primeStale :: InMemEnv -> Loader -> IO Int -> Text -> [Int] -> IO ()
primeStale inMem l call infix_ held = do
  call >>= (@?= 1)
  holdRuns l held
  void (clearAt inMem (Just infix_))

onlyStarterWaitsTest :: TestTree
onlyStarterWaitsTest =
  testCase "background: only the read that starts the rebuild waits, and only up to the limit; others return at once" $
    withCache backgroundOn {backgroundRefreshWait = 0.3} $ \inMem run -> do
      l <- newLoader
      let call = cached run ["bg", "k"] 60 (loadInt l)
          key = "bg:kInt"
      primeStale inMem l call "bg:k" [2, 3]
      (_, starter) <- spawn (timed call)
      awaitRuns l 2
      others <- forM [1 .. 10 :: Int] (const (timed call))
      forM_ others $ \(v, dt) -> do
        v @?= 1
        assertBool ("another stale read blocked for " <> show dt) (dt < 0.1)
      (sv, sdt) <- awaitOk 3 starter
      sv @?= 1
      assertBool ("the starting read waited " <> show sdt <> ", the limit is 0.3 s") (sdt >= 0.25 && sdt < 1.5)
      runsOf l >>= (@?= 2)
      releaseRun l 2
      eventually "the background rebuild stored its value" 2 ((== Just 2) . intOf <$> entryOf inMem key)
      call >>= (@?= 2)
      -- The starting read gets the new value if it lands while it waits.
      _ <- clearAt inMem (Just "bg:k")
      (_, starter2) <- spawn (timed call)
      awaitRuns l 3
      threadDelay 50000
      releaseRun l 3
      (v2, _) <- awaitOk 3 starter2
      v2 @?= 3
      inFlightCount inMem >>= (@?= 0)

zeroRefreshWaitTest :: TestTree
zeroRefreshWaitTest =
  testCase "background: with backgroundRefreshWait 0 the starting read does not wait at all" $
    withCache backgroundOn $ \inMem run -> do
      l <- newLoader
      let call = cached run ["bg", "k"] 60 (loadInt l)
      primeStale inMem l call "bg:k" [2]
      (v, dt) <- timed call
      v @?= 1
      assertBool ("the starting read waited " <> show dt) (dt < 0.1)
      awaitRuns l 2
      releaseRun l 2
      eventually "the background rebuild stored its value" 2 ((== Just 2) . intOf <$> entryOf inMem "bg:kInt")
      call >>= (@?= 2)

zeroCapTest :: TestTree
zeroCapTest =
  testCase "background: maxBackgroundRebuilds 0 serves the old value without rebuilding until maxStale, then one sync rebuild" $
    withCache backgroundOn {maxBackgroundRebuilds = 0, maxStale = 0.4} $ \inMem run -> do
      l <- newLoader
      let call = cached run ["bg", "k"] 60 (loadInt l)
      primeStale inMem l call "bg:k" [2]
      replicateM 5 call >>= (@?= replicate 5 1)
      runsOf l >>= (@?= 1)
      inFlightCount inMem >>= (@?= 0)
      threadDelay 500000
      vars <- replicateM 4 (snd <$> spawn call)
      awaitRuns l 2
      settle
      runsOf l >>= (@?= 2)
      releaseRun l 2
      mapM (awaitOk 3) vars >>= (@?= replicate 4 2)

backgroundThreadKilledTest :: TestTree
backgroundThreadKilledTest =
  testCase "background: killing the rebuild's thread frees its slot at once; the old value stays; the next read starts anew" $
    withCache backgroundOn $ \inMem run -> do
      l <- newLoader
      let call = cached run ["bg", "k"] 60 (loadInt l)
          key = "bg:kInt"
      primeStale inMem l call "bg:k" [2]
      call >>= (@?= 1)
      awaitRuns l 2
      mbTid <- HM.lookup 2 <$> readIORef l.runThreads
      me <- CC.myThreadId
      tid <- maybe (assertFailure "no thread recorded for run 2") pure mbTid
      assertBool "the background rebuild runs on its own thread" (tid /= me)
      killThread tid
      eventually "the killed rebuild frees its slot" 2 ((== 0) <$> inFlightCount inMem)
      e <- getEntry inMem key
      (intOfInfo e, isJust e.staleSince) @?= (Just 1, True)
      call >>= (@?= 1)
      eventually "a new background rebuild stored its value" 2 ((== Just 3) . intOf <$> entryOf inMem key)
      inFlightCount inMem >>= (@?= 0)

starterKilledAtRegistrationTest :: TestTree
starterKilledAtRegistrationTest =
  testCase "background: a starting read killed just after it registers must not orphan the rebuild it forked (x40)" $
    withCache backgroundOn {maxBackgroundRebuilds = 1000} $ \inMem run -> do
      results <- forM [1 .. 40 :: Int] $ \i -> do
        l <- newLoader
        let key = "bg:" <> show i <> "Int"
            call = cached run ["bg", show i] 60 (loadInt l)
        primeStale inMem l call key [2, 3]
        _ <- killWhenRegistered inMem key call
        threadDelay 30000
        running <- readIORef l.runningNow
        isRegistered <- registered inMem key
        beforeRuns <- runsOf l
        _ <- call
        threadDelay 30000
        afterRuns <- runsOf l
        releaseAll l
        drained <- waitFor 2 (not <$> registered inMem key)
        pure (i, running, isRegistered, afterRuns - beforeRuns, drained)
      let orphaned = [i | (i, running, isReg, _, _) <- results, running > 0, not isReg]
          duplicated = [i | (i, running, _, extra, _) <- results, running > 0, extra > 0]
          leaked = [i | (i, running, isReg, _, drained) <- results, (running == 0 && isReg) || not drained]
      assertBool
        ( "of 40 iterations: rebuild running without its record (slot freed while it runs) "
            <> show orphaned
            <> "; a second stale read started a duplicate rebuild "
            <> show duplicated
            <> "; record left with no rebuild running "
            <> show leaked
        )
        (null orphaned && null duplicated && null leaked)

expiryAndMaxStaleTest :: TestTree
expiryAndMaxStaleTest =
  testCase "background: TTL 1 s expiry serves listed keys stale and rebuilds unlisted; stale time counts from expiry" $
    withCache backgroundOn {maxStale = 30} $ \inMem run -> do
      lL <- newLoader
      lU <- newLoader
      let callL = cached run ["bg", "t"] 1 (loadInt lL)
          callU = cached run ["u", "t"] 1 (loadInt lU)
          keyL = "bg:tInt"
      callL >>= (@?= 1)
      callU >>= (@?= 1)
      callL >>= (@?= 1)
      callU >>= (@?= 1)
      threadDelay 1100000
      callU >>= (@?= 2)
      holdRuns lL [2, 3, 4]
      callL >>= (@?= 1)
      awaitRuns lL 2
      releaseRun lL 2
      eventually "the background rebuild stored its value" 2 ((== Just 2) . intOf <$> entryOf inMem keyL)
      -- Expired 40 s ago, then cleared: stale for 40 s > maxStale, so not served stale.
      rewriteEntry inMem keyL (backdate 41)
      _ <- clearAt inMem (Just "bg:t")
      (_, v) <- spawn callL
      awaitRuns lL 3
      settle
      stillRunning v >>= assertBool "a key stale for longer than maxStale was served stale"
      releaseRun lL 3
      awaitOk 3 v >>= (@?= 3)
      -- Expired 10 s ago, then cleared: within maxStale, served stale.
      rewriteEntry inMem keyL (backdate 11)
      _ <- clearAt inMem (Just "bg:t")
      callL >>= (@?= 3)
      awaitRuns lL 4
      releaseRun lL 4
      eventually "the background rebuild stored its value" 2 ((== Just 4) . intOf <$> entryOf inMem keyL)
      inFlightCount inMem >>= (@?= 0)

------------------------------------------------------------------------------------------
-- Cleanup cycle

lruBoundaryTest :: TestTree
lruBoundaryTest =
  testCase "cleanup: no eviction at exactly maxInMemSize; one byte over evicts least recently used to 75%" $ do
    let fill :: InMemEnv -> (forall a. FlowR TestEnv a -> IO a) -> IO ()
        fill inMem run = do
          forM_ [1 .. 4 :: Int] $ \i -> void (cached run ["lru", show i] 60 (pure (T.replicate 98 "v")))
          now <- getCurrentTime
          forM_ [1 .. 4 :: Int] $ \i ->
            rewriteEntry inMem ("lru:" <> show i <> "Text") (\ki -> ki {lastUsed = addUTCTime (fromIntegral (negate (60 * i))) now})
    withCacheCfg True 400 defaultInMemSettings $ \inMem run -> do
      fill inMem run
      cycleOnce inMem
      length <$> cacheKeys inMem >>= (@?= 4)
      (.cacheSize) <$> readIORef inMem.inMemHashMap >>= (@?= 400)
    withCacheCfg True 399 defaultInMemSettings $ \inMem run -> do
      fill inMem run
      cycleOnce inMem
      cacheKeys inMem >>= (@?= ["lru:1Text", "lru:2Text"])
      (.cacheSize) <$> readIORef inMem.inMemHashMap >>= (@?= 200)
      assertSizeConsistent inMem

pruneTest :: TestTree
pruneTest =
  testCase "cleanup: prunes in-flight records older than inFlightPruneAge (2 * inFlightMaxAge) only; a pruned rebuild ending keeps its successor's record" $
    withCache singleFlightOn {rebuildWaitLimit = 0.1, maxStale = 0.15} $ \inMem run -> do
      now <- getCurrentTime
      oldVar <- MVar.newEmptyMVar
      youngVar <- MVar.newEmptyMVar
      oldWake <- MVar.newEmptyMVar
      youngWake <- MVar.newEmptyMVar
      let record startedAt var = InMemInFlight {inFlightStartedAt = startedAt, inFlightClearCount = 0, inFlightResult = var, inFlightWake = if var == oldVar then oldWake else youngWake, inFlightBackground = True}
      atomicModifyIORef' inMem.inMemInFlight $ \m ->
        -- inFlightPruneAge is 0.6 s here (it was 0.3 s before records were kept until their rebuild ends).
        (HM.insert "fake:oldInt" (record (addUTCTime (-1.0) now) oldVar) (HM.insert "fake:youngInt" (record (addUTCTime (-0.1) now) youngVar) m), ())
      cycleOnce inMem
      sort . HM.keys <$> readIORef inMem.inMemInFlight >>= (@?= ["fake:youngInt"])
      atomicModifyIORef' inMem.inMemInFlight (\_ -> (HM.empty, ()))
      l <- newLoader
      holdRuns l [1, 2]
      let call = cached run ["pr", "k"] 60 (loadInt l)
          key = "pr:kInt"
      (_, a) <- spawn call
      awaitRuns l 1
      -- Past inFlightPruneAge (0.6 s here; it was 0.3 s): a sync rebuild is never cancelled, so
      -- its record is taken for one left behind only after that.
      threadDelay 700000
      cycleOnce inMem
      registered inMem key >>= (@?= False)
      (_, b) <- spawn call
      awaitRuns l 2
      releaseRun l 1
      awaitOk 3 a >>= (@?= 1)
      registered inMem key >>= assertBool "the pruned rebuild, ending, removed its successor's record"
      releaseRun l 2
      awaitOk 3 b >>= (@?= 2)
      inFlightCount inMem >>= (@?= 0)

retentionTest :: TestTree
retentionTest =
  testCase "cleanup: unlisted keys go when expired; listed keys stay until stale longer than maxStale, however they went stale" $
    withCache backgroundOn {maxStale = 30} $ \inMem run -> do
      let store parts = void (cached run parts 60 (pure (1 :: Int)))
      mapM_ store [["u", "fresh"], ["u", "old"], ["bg", "exp20"], ["bg", "exp40"], ["bg", "clr20"], ["bg", "clr40"], ["bg", "fresh"]]
      rewriteEntry inMem "u:oldInt" (backdate 61)
      rewriteEntry inMem "bg:exp20Int" (backdate 80)
      rewriteEntry inMem "bg:exp40Int" (backdate 100)
      _ <- clearAt inMem (Just "bg:clr")
      let staleBy secs ki = ki {staleSince = addUTCTime (negate secs) <$> ki.staleSince}
      rewriteEntry inMem "bg:clr20Int" (staleBy 20)
      rewriteEntry inMem "bg:clr40Int" (staleBy 40)
      cycleOnce inMem
      cacheKeys inMem >>= (@?= ["bg:clr20Int", "bg:exp20Int", "bg:freshInt", "u:freshInt"])
      assertSizeConsistent inMem

------------------------------------------------------------------------------------------
-- Settings

settingVars :: [String]
settingVars =
  [ "INMEM_SINGLE_FLIGHT",
    "INMEM_BACKGROUND_REFRESH_KEYS",
    "INMEM_BACKGROUND_REFRESH_WAIT_MS",
    "INMEM_MAX_STALE_SECONDS",
    "INMEM_MAX_BACKGROUND_REBUILDS",
    "INMEM_REBUILD_WAIT_SECONDS",
    "INMEM_TTL_JITTER_PERCENT"
  ]

-- | Run with exactly these INMEM_* variables set (the others unset), then restore them.
withSettingVars :: [(String, String)] -> IO a -> IO a
withSettingVars vars action = do
  saved <- forM settingVars (\n -> (n,) <$> Se.lookupEnv n)
  let set' (n, v) = PosixEnv.setEnv n v True
      apply = mapM_ PosixEnv.unsetEnv settingVars >> mapM_ set' vars
      restore = forM_ saved (\(n, mv) -> maybe (PosixEnv.unsetEnv n) (\v -> set' (n, v)) mv)
  bracket_ apply restore action

type SettingsView = (Bool, [Text], NominalDiffTime, NominalDiffTime, Int, NominalDiffTime, Int)

settingsView :: InMemSettings -> SettingsView
settingsView s = (s.singleFlight, s.backgroundRefreshKeys, s.backgroundRefreshWait, s.maxStale, s.maxBackgroundRebuilds, s.rebuildWaitLimit, s.ttlJitterPercent)

settingsParseTest :: TestTree
settingsParseTest =
  testCase "settings: whitespace, case, empty items, zero, negative and unparsable values" $ do
    let d = defaultInMemSettings
        cases =
          [ ([], d),
            ([("INMEM_SINGLE_FLIGHT", " TRUE ")], d {singleFlight = True}),
            ([("INMEM_SINGLE_FLIGHT", "Yes")], d {singleFlight = True}),
            ([("INMEM_SINGLE_FLIGHT", "1")], d {singleFlight = True}),
            ([("INMEM_SINGLE_FLIGHT", "on")], d),
            ([("INMEM_SINGLE_FLIGHT", "false")], d),
            ([("INMEM_BACKGROUND_REFRESH_KEYS", " a , ,b,, c ")], d {backgroundRefreshKeys = ["a", "b", "c"]}),
            ([("INMEM_BACKGROUND_REFRESH_KEYS", "")], d {backgroundRefreshKeys = []}),
            ([("INMEM_BACKGROUND_REFRESH_KEYS", " , ,")], d {backgroundRefreshKeys = []}),
            ([("INMEM_BACKGROUND_REFRESH_WAIT_MS", "250")], d {backgroundRefreshWait = 0.25}),
            ([("INMEM_BACKGROUND_REFRESH_WAIT_MS", "0")], d {backgroundRefreshWait = 0}),
            ([("INMEM_BACKGROUND_REFRESH_WAIT_MS", "-1")], d),
            ([("INMEM_BACKGROUND_REFRESH_WAIT_MS", "abc")], d),
            ([("INMEM_BACKGROUND_REFRESH_WAIT_MS", "1.5")], d),
            ([("INMEM_BACKGROUND_REFRESH_WAIT_MS", "")], d),
            ([("INMEM_MAX_STALE_SECONDS", "0")], d {maxStale = 0}),
            ([("INMEM_MAX_STALE_SECONDS", " 45 ")], d {maxStale = 45}),
            ([("INMEM_MAX_STALE_SECONDS", "-3")], d),
            ([("INMEM_MAX_BACKGROUND_REBUILDS", "0")], d {maxBackgroundRebuilds = 0}),
            ([("INMEM_MAX_BACKGROUND_REBUILDS", "7")], d {maxBackgroundRebuilds = 7}),
            ([("INMEM_MAX_BACKGROUND_REBUILDS", "-2")], d),
            ([("INMEM_MAX_BACKGROUND_REBUILDS", "x")], d),
            ([("INMEM_REBUILD_WAIT_SECONDS", "0")], d {rebuildWaitLimit = 0}),
            ([("INMEM_REBUILD_WAIT_SECONDS", "12")], d {rebuildWaitLimit = 12}),
            ([("INMEM_REBUILD_WAIT_SECONDS", "-1")], d),
            ([("INMEM_TTL_JITTER_PERCENT", "80")], d {ttlJitterPercent = 50}),
            ([("INMEM_TTL_JITTER_PERCENT", "50")], d {ttlJitterPercent = 50}),
            ([("INMEM_TTL_JITTER_PERCENT", "0")], d {ttlJitterPercent = 0}),
            ([("INMEM_TTL_JITTER_PERCENT", "-1")], d),
            ([("INMEM_TTL_JITTER_PERCENT", "abc")], d),
            ([("INMEM_TTL_JITTER_PERCENT", "99999999999999999999999")], d {ttlJitterPercent = 50})
          ]
    forM_ cases $ \(vars, expected) -> do
      got <- withSettingVars vars IM.readInMemSettings
      assertEqual (show vars) (settingsView expected) (settingsView got)
