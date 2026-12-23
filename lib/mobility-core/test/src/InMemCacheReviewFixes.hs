{-
  Copyright 2022-23, Juspay India Pvt Ltd

  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program is

  distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS

  FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of the GNU Affero

  General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Independent edge-case tests for four in-memory cache fixes, written from their spec:
-- values measured in the rebuild, the per-pattern clear log, the single wait budget, and fresh
-- reads inside loaders.
module InMemCacheReviewFixes (inMemCacheReviewFixesTests) where

import Control.Concurrent (myThreadId)
import qualified Control.Concurrent.MVar as MVar
import qualified Control.Exception as CE
import qualified Data.Aeson as Ae
import qualified Data.ByteString.Lazy as BSL
import qualified Data.HashMap.Strict as HM
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime, getCurrentTime)
import Data.Typeable (cast)
import EulerHS.Prelude
import qualified EulerHS.Runtime as R
import GHC.Conc.Sync (fromThreadId)
import qualified Kernel.Storage.InMem as IM
import qualified Kernel.Streaming.Kafka.Producer.Types as Kafka
import qualified Kernel.Tools.Metrics.CoreMetrics.Types as Metrics
import Kernel.Types.Flow (FlowR, runFlowR)
import Kernel.Types.InMemEnv
import Kernel.Types.Logging (LogLevel (..), LoggerConfig (..))
import qualified Kernel.Utils.IOLogging as IOLogging
import qualified System.Directory as Dir
import System.IO.Unsafe (unsafePerformIO)
import qualified System.Random as Random
import qualified System.Timeout as Timeout
import Test.Tasty
import Test.Tasty.HUnit

------------------------------------------------------------------------------------------------
-- Harness (as in InMemCacheFinalRound.hs, with the size limit and log level as parameters)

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
  deriving (Show)

instance Exception LoaderFailed

type Run = forall a. FlowR TestEnv a -> IO a

loggerConfig :: LogLevel -> Bool -> FilePath -> LoggerConfig
loggerConfig lvl toFile path =
  LoggerConfig
    { level = lvl,
      logToFile = toFile,
      logFilePath = path,
      logToConsole = False,
      logRawSql = False,
      prettyPrinting = False
    }

withCacheFull :: LoggerConfig -> Bytes -> InMemSettings -> (InMemEnv -> Run -> IO b) -> IO b
withCacheFull lc maxSize settings k =
  IOLogging.withLoggerEnv lc Nothing $ \logger -> do
    metrics <- Metrics.registerCoreMetricsContainer
    R.withFlowRuntime Nothing $ \flowRt -> do
      now <- getCurrentTime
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

withCache :: InMemSettings -> (InMemEnv -> Run -> IO b) -> IO b
withCache = withCacheFull (loggerConfig ERROR False "/tmp/inmem-review-fixes.log") 100000000

withCacheSized :: Bytes -> InMemSettings -> (InMemEnv -> Run -> IO b) -> IO b
withCacheSized = withCacheFull (loggerConfig ERROR False "/tmp/inmem-review-fixes.log")

-- | As 'withCacheSized', with WARNING logs written to a file; returns them too.
withWarnLoggedCache :: Bytes -> InMemSettings -> (InMemEnv -> Run -> IO b) -> IO (b, Text)
withWarnLoggedCache maxSize settings k = do
  tmp <- Dir.getTemporaryDirectory
  n <- Random.randomRIO (0, 1000000000 :: Int)
  let path = tmp <> "/inmem-review-fixes-" <> show n <> ".log"
  r <- withCacheFull (loggerConfig WARNING True path) maxSize settings k
  logs <- TIO.readFile path
  Dir.removeFile path
  pure (r, logs)

singleFlightOn :: InMemSettings
singleFlightOn = defaultInMemSettings {singleFlight = True}

-- | Keys containing "svc:list" are refreshed in the background.
backgroundOn :: InMemSettings
backgroundOn = defaultInMemSettings {backgroundRefreshKeys = ["svc:list"], backgroundRefreshWait = 0.05, maxStale = 30}

-- | A loader whose runs are numbered from 1: run n waits for its gate, if it has one, and
-- fails if it is listed as failing.
data Script = Script
  { sCounter :: IORef Int,
    sGates :: Map.Map Int (MVar.MVar ()),
    sFails :: Set.Set Int
  }

newScript :: [Int] -> [Int] -> IO Script
newScript gated failing = do
  c <- newIORef 0
  gs <- forM gated (\n -> (n,) <$> MVar.newEmptyMVar)
  pure Script {sCounter = c, sGates = Map.fromList gs, sFails = Set.fromList failing}

scripted :: Script -> (Int -> a) -> FlowR TestEnv a
scripted s f = liftIO $ do
  n <- atomicModifyIORef' s.sCounter (\c -> (c + 1, c + 1))
  whenJust (Map.lookup n s.sGates) MVar.readMVar
  when (Set.member n s.sFails) $ CE.throwIO (LoaderFailed n)
  pure (f n)

scriptedInt :: Script -> FlowR TestEnv Int
scriptedInt s = scripted s id

openRun :: Script -> Int -> IO ()
openRun s n = whenJust (Map.lookup n s.sGates) (\g -> void (MVar.tryPutMVar g ()))

runsOf :: Script -> IO Int
runsOf s = readIORef s.sCounter

spawn :: IO a -> IO (ThreadId, MVar.MVar (Either SomeException a))
spawn action = do
  resultVar <- MVar.newEmptyMVar
  tid <- forkIO $ CE.try action >>= MVar.putMVar resultVar
  pure (tid, resultVar)

awaitWithin :: NominalDiffTime -> MVar.MVar (Either SomeException a) -> IO (Either SomeException a)
awaitWithin limit resultVar =
  Timeout.timeout (toMicrosT limit) (MVar.readMVar resultVar)
    >>= maybe (assertFailure ("a request did not finish within " <> show limit)) pure

awaitValue :: MVar.MVar (Either SomeException a) -> IO a
awaitValue resultVar = awaitWithin 20 resultVar >>= either (\e -> assertFailure ("request failed: " <> displayException e)) pure

toMicrosT :: NominalDiffTime -> Int
toMicrosT t = ceiling (t * 1000000)

sleepFor :: NominalDiffTime -> IO ()
sleepFor = threadDelay . toMicrosT

stillRunning :: MVar.MVar a -> IO Bool
stillRunning = fmap isNothing . MVar.tryReadMVar

settle :: IO ()
settle = threadDelay 300000

clearNow :: InMemEnv -> Maybe Text -> IO ()
clearNow inMem mbInfix = getCurrentTime >>= \now -> void (IM.clearInMem inMem now mbInfix)

clearAt :: InMemEnv -> UTCTime -> Maybe Text -> IO ()
clearAt inMem at mbInfix = void (IM.clearInMem inMem at mbInfix)

cachedEntry :: InMemEnv -> Text -> IO (Maybe InMemKeyInfo)
cachedEntry inMem key = HM.lookup key . (.cache) <$> readIORef inMem.inMemHashMap

cachedAs :: Typeable v => Maybe InMemKeyInfo -> Maybe v
cachedAs mbEntry = mbEntry >>= \keyInfo -> case keyInfo.cachedValue of InMemValue a -> cast a

cachedInt :: Maybe InMemKeyInfo -> Maybe Int
cachedInt = cachedAs

cacheInfo :: InMemEnv -> IO InMemCacheInfo
cacheInfo inMem = readIORef inMem.inMemHashMap

-- | The cache total and the sum of its entries' sizes.
sizeTotals :: InMemEnv -> IO (Bytes, Bytes)
sizeTotals inMem = do
  info <- cacheInfo inMem
  pure (info.cacheSize, sum (map (.cacheDataSize) (HM.elems info.cache)))

assertSizesConsistent :: String -> InMemEnv -> IO ()
assertSizesConsistent label inMem = do
  (total, summed) <- sizeTotals inMem
  assertEqual (label <> ": cacheSize equals the sum of entry sizes") summed total

jsonSize :: Ae.ToJSON v => v -> Bytes
jsonSize = fromIntegral . BSL.length . Ae.encode

backgroundRunning :: InMemEnv -> IO Int
backgroundRunning inMem = HM.size . HM.filter (.inFlightBackground) <$> readIORef inMem.inMemInFlight

inFlightFor :: InMemEnv -> Text -> IO (Maybe InMemInFlight)
inFlightFor inMem key = HM.lookup key <$> readIORef inMem.inMemInFlight

runCycle :: InMemEnv -> IO ()
runCycle inMem = newIORef Nothing >>= IM.inMemCleanupCycle Nothing inMem

isMarked :: ThreadId -> IO Bool
isMarked tid = Map.member (fromThreadId tid) <$> readIORef IM.freshReadThreads

markDepth :: ThreadId -> IO (Maybe Int)
markDepth tid = Map.lookup (fromThreadId tid) <$> readIORef IM.freshReadThreads

-- | Poll until the condition holds, up to the limit.
eventually :: NominalDiffTime -> IO Bool -> IO Bool
eventually limit cond = do
  start <- getCurrentTime
  let loop = do
        ok <- cond
        now <- getCurrentTime
        if ok
          then pure True
          else
            if diffUTCTime now start > limit
              then pure False
              else threadDelay 20000 >> loop
  loop

------------------------------------------------------------------------------------------------
-- Values with controlled encoding

-- | Encodes as its Int, but only once its gate is open.
data Slow = Slow (MVar.MVar ()) Int

instance Ae.ToJSON Slow where
  toJSON (Slow gate n) = unsafePerformIO (MVar.readMVar gate) `seq` Ae.toJSON n

-- | Encodes as its Int, except when the flag is set: then the encoding throws ThreadKilled
-- (an asynchronous-typed exception, thrown synchronously).
data Killer = Killer Bool Int

instance Ae.ToJSON Killer where
  toJSON (Killer kills n) = if kills then CE.throw CE.ThreadKilled else Ae.toJSON n

killerInt :: Killer -> Int
killerInt (Killer _ n) = n

slowInt :: Slow -> Int
slowInt (Slow _ n) = n

-- | An Int whose evaluation records the thread that evaluated it.
{-# NOINLINE traced #-}
traced :: IORef [(ThreadId, Int)] -> Int -> Int
traced ref n = unsafePerformIO $ do
  t <- myThreadId
  atomicModifyIORef' ref (\ts -> ((t, n) : ts, ()))
  pure n

------------------------------------------------------------------------------------------------

inMemCacheReviewFixesTests :: TestTree
inMemCacheReviewFixesTests =
  testGroup
    "ReviewFixes"
    [ testGroup
        "1 values measured in the rebuild"
        [ sizeIsEncodedSizeAndTotalsAdd,
          replacingAnEntryKeepsTotals,
          overTheLimitIsStoredUntilCleanup,
          deepEncodingErrorFailsRebuildForEveryone,
          infiniteValueIsStoredCutOff,
          killDuringEncodingReleasesWaiters,
          lazyWorkRunsOnTheBackgroundRebuildThread,
          encodingThrowingThreadKilledFailsOnlyThatRebuild,
          backgroundEncodingThrowingThreadKilledFreesSlot
        ],
      testGroup
        "2 clear log"
        [ manyUnrelatedClearsDoNotOvertake,
          overlappingInfixes,
          cyclePrunesOldPatterns,
          pruneOfClearsBeforeTheRebuildKeepsItsStore,
          pruneOfAClearAfterTheRebuildIsConservative
        ],
      testGroup
        "3 wait budget"
        [ budgetOutUsesAValueStoredMeanwhile,
          zeroBudgetLoadsAtOnce,
          oneBudgetAcrossFailureAndClear,
          oldBackgroundRebuildIsTakenOverOnce,
          youngBackgroundRebuildIsJoinedByAFreshRead
        ],
      testGroup
        "4 fresh reads in loaders"
        [ markNestsAndEnds,
          markEndsWhenTheLoaderThrows,
          markEndsWhenTheLoaderIsKilled,
          noMarkWithoutBackgroundKeys,
          markEndsWhenABackgroundRebuildIsCancelled,
          backgroundOuterFromInnerWithOneSlot,
          innerRebuildFailureFailsTheOuter
        ],
      testGroup
        "5 lease rule"
        [ leaseStuckLoadIsTakenOverOnce,
          leaseSlowLoadIsNotLoadedPerWaiter,
          leaseCapCountsFromArrival,
          leaseOverdueLoadEndingFirstWins,
          leaseFailureDoesNotRestartTheCap,
          leaseClearWakesAtOnceButKeepsTheCap,
          leaseZeroMeansNobodyWaits,
          leaseStaleReadJoinsOverdueSyncRebuildFreshReadTakesOver
        ],
      testGroup
        "6 stale limit"
        [starterWaitStopsAtMaxStale]
    ]

------------------------------------------------------------------------------------------------
-- 1. Values evaluated and measured in the rebuild

sizeIsEncodedSizeAndTotalsAdd :: TestTree
sizeIsEncodedSizeAndTotalsAdd = testCase "each stored entry is measured at its JSON size, and cacheSize is their sum" $
  withCache defaultInMemSettings $ \inMem run -> do
    let small = [1 :: Int]
        mid = [1 .. 200 :: Int]
        text = T.replicate 300 "é" -- multi-byte UTF-8
    _ <- run (IM.withInMemCache ["s", "small"] 3600 (pure small))
    _ <- run (IM.withInMemCache ["s", "mid"] 3600 (pure mid))
    _ <- run (IM.withInMemCache ["s", "text"] 3600 (pure text))
    info <- cacheInfo inMem
    let entry k = HM.lookup k info.cache
        check k expected = do
          assertEqual (toString k <> " size") (Just expected) ((.cacheDataSize) <$> entry k)
    check "s:small[Int]" (jsonSize small)
    check "s:mid[Int]" (jsonSize mid)
    check "s:textText" (jsonSize text)
    info.cacheSize @?= jsonSize small + jsonSize mid + jsonSize text

replacingAnEntryKeepsTotals :: TestTree
replacingAnEntryKeepsTotals = testCase "replacing an expired entry with a value of another size keeps cacheSize equal to the sum" $
  withCache defaultInMemSettings $ \inMem run -> do
    phase <- newIORef (0 :: Int)
    let load = liftIO $ do
          p <- atomicModifyIORef' phase (\c -> (c + 1, c))
          pure (replicate (if p == 0 then 500 else 3) (7 :: Int))
    _ <- run (IM.withInMemCache ["r", "k"] 1 load)
    _ <- run (IM.withInMemCache ["r", "other"] 3600 (pure ([1 .. 50] :: [Int])))
    assertSizesConsistent "after the first stores" inMem
    sleepFor 1.3
    v <- run (IM.withInMemCache ["r", "k"] 1 load)
    length v @?= 3
    assertSizesConsistent "after the replace" inMem
    fmap (.cacheDataSize) <$> cachedEntry inMem "r:k[Int]" >>= (@?= Just (jsonSize (replicate 3 (7 :: Int))))
    -- And after a clear of one key and a reload.
    clearNow inMem (Just "r:other")
    assertSizesConsistent "after a clear" inMem
    _ <- run (IM.withInMemCache ["r", "other"] 3600 (pure ([1 .. 5] :: [Int])))
    assertSizesConsistent "after the reload" inMem

overTheLimitIsStoredUntilCleanup :: TestTree
overTheLimitIsStoredUntilCleanup = testCase "a value exactly maxInMemSize bytes is stored; one byte over is stored too, a warning logged, and the next cleanup evicts it" $ do
  let value = [1 .. 100 :: Int]
      size = jsonSize value
  -- At the limit.
  withCacheSized size defaultInMemSettings $ \inMem run -> do
    run (IM.withInMemCache ["lim", "k"] 3600 (pure value)) >>= (@?= value)
    fmap (.cacheDataSize) <$> cachedEntry inMem "lim:k[Int]" >>= (@?= Just size)
    (.cacheSize) <$> cacheInfo inMem >>= (@?= size)
  -- One byte under the value's size.
  ((), logs) <- withWarnLoggedCache (size - 1) defaultInMemSettings $ \inMem run -> do
    counter <- newIORef (0 :: Int)
    let load = liftIO (modifyIORef' counter (+ 1)) >> pure value
    run (IM.withInMemCache ["lim", "k"] 3600 load) >>= (@?= value)
    -- Encoded up to the limit + 1 bytes, which here is the whole value.
    fmap (.cacheDataSize) <$> cachedEntry inMem "lim:k[Int]" >>= (@?= Just size)
    (.cacheSize) <$> cacheInfo inMem >>= (@?= size)
    run (IM.withInMemCache ["lim", "k"] 3600 load) >>= (@?= value)
    readIORef counter >>= (@?= 1)
    runCycle inMem
    isNothing <$> cachedEntry inMem "lim:k[Int]" >>= assertBool "evicted by the cleanup cycle"
    (.cacheSize) <$> cacheInfo inMem >>= (@?= 0)
    HM.null <$> readIORef inMem.inMemInFlight >>= assertBool "no record left"
  assertBool ("a warning naming the key was logged: " <> toString (T.take 500 logs)) ("lim:k[Int]" `T.isInfixOf` logs)

deepEncodingErrorFailsRebuildForEveryone :: TestTree
deepEncodingErrorFailsRebuildForEveryone = testCase "an encoding error deep in the value fails the rebuild for its owner and waiters; nothing cached; next read loads again" $
  withCache singleFlightOn {rebuildWaitLimit = 10} $ \inMem run -> do
    s <- newScript [1] []
    let broken n = ([1 .. 99] <> [n] <> [error "boom at the end"]) :: [Int]
        load = run (IM.withInMemCache ["enc", "bad"] 3600 (scripted s broken))
    (_, a) <- spawn load
    settle
    waiters <- replicateM 2 (snd <$> spawn load)
    settle
    openRun s 1
    results <- mapM (awaitWithin 20) (a : waiters)
    assertBool "every request got the exception" (all isLeft results)
    isNothing <$> cachedEntry inMem "enc:bad[Int]" >>= assertBool "nothing cached"
    (.cacheSize) <$> cacheInfo inMem >>= (@?= 0)
    HM.null <$> readIORef inMem.inMemInFlight >>= assertBool "no record left"
    -- The two waiters shared one new rebuild after the first failed, then the last one alone.
    runsOf s >>= (@?= 3)
    r <- CE.try load
    assertBool "a later read loads again (and fails again)" (isLeft (r :: Either SomeException [Int]))
    runsOf s >>= (@?= 4)

infiniteValueIsStoredCutOff :: TestTree
infiniteValueIsStoredCutOff = testCase "an infinite value is returned and stored, its size cut off at the limit + 1 (encoding stops there); the next cleanup evicts it" $
  withCacheSized 10000 defaultInMemSettings $ \inMem run -> do
    r <- Timeout.timeout 5000000 (run (IM.withInMemCache ["inf", "k"] 3600 (pure ([1 ..] :: [Int]))))
    case r of
      Nothing -> assertFailure "the rebuild of an infinite value did not end"
      Just v -> take 3 v @?= [1, 2, 3]
    fmap (.cacheDataSize) <$> cachedEntry inMem "inf:k[Int]" >>= (@?= Just 10001)
    (.cacheSize) <$> cacheInfo inMem >>= (@?= 10001)
    runCycle inMem
    isNothing <$> cachedEntry inMem "inf:k[Int]" >>= assertBool "evicted by the cleanup cycle"
    (.cacheSize) <$> cacheInfo inMem >>= (@?= 0)

killDuringEncodingReleasesWaiters :: TestTree
killDuringEncodingReleasesWaiters = testCase "killing the owner while its value is being encoded releases the waiters; they share one new rebuild" $
  withCache singleFlightOn {rebuildWaitLimit = 10} $ \inMem run -> do
    s <- newScript [] []
    held <- MVar.newEmptyMVar
    opened <- MVar.newMVar ()
    let mk n = Slow (if n == 1 then held else opened) n
        load = run (IM.withInMemCache ["kill", "enc"] 3600 (scripted s mk))
    (ownerTid, owner) <- spawn load
    settle
    waiters <- replicateM 3 (snd <$> spawn load)
    settle
    runsOf s >>= (@?= 1)
    killThread ownerTid
    values <- mapM (fmap slowInt . awaitValue) waiters
    values @?= [2, 2, 2]
    runsOf s >>= (@?= 2)
    r <- awaitWithin 5 owner
    assertBool "the killed owner ended with an exception" (isLeft r)
    (fmap slowInt . cachedAs) <$> cachedEntry inMem "kill:encSlow" >>= (@?= Just 2)
    HM.null <$> readIORef inMem.inMemInFlight >>= assertBool "no record left"
    assertSizesConsistent "after the kill" inMem
    void (MVar.tryPutMVar held ())

lazyWorkRunsOnTheBackgroundRebuildThread :: TestTree
lazyWorkRunsOnTheBackgroundRebuildThread = testCase "the lazy work of a background rebuild's value runs on the rebuild's thread, not on the readers" $
  withCache backgroundOn {backgroundRefreshWait = 0} $ \inMem run -> do
    evals <- newIORef []
    counter <- newIORef (0 :: Int)
    let load = run . IM.withInMemCache ["svc", "listLazy"] 3600 $
          liftIO $ do
            n <- atomicModifyIORef' counter (\c -> (c + 1, c + 1))
            pure [traced evals n]
    firstValue <- load
    firstValue @?= [1]
    clearNow inMem (Just "svc:listLazy")
    me <- myThreadId
    stale <- load
    -- The read returned the old value at once; the rebuild ran on another thread.
    ok <- eventually 5 (HM.null <$> readIORef inMem.inMemInFlight)
    assertBool "the background rebuild ended" ok
    stale @?= [1]
    recorded <- readIORef evals
    let secondEvals = [t | (t, 2) <- recorded]
    assertEqual "value 2 was evaluated once, by the rebuild" 1 (length secondEvals)
    assertBool "value 2 was not evaluated on the reading thread" (all (/= me) secondEvals)
    fresh <- load
    fresh @?= [2]
    length . filter ((== 2) . snd) <$> readIORef evals >>= (@?= 1)

encodingThrowingThreadKilledFailsOnlyThatRebuild :: TestTree
encodingThrowingThreadKilledFailsOnlyThatRebuild = testCase "a value whose encoding throws ThreadKilled fails its owner only; waiters share one new rebuild" $
  withCache singleFlightOn {rebuildWaitLimit = 10} $ \inMem run -> do
    s <- newScript [1] []
    let load = run (IM.withInMemCache ["tk", "k"] 3600 (scripted s (\n -> Killer (n == 1) n)))
    (_, a) <- spawn load
    settle
    ws <- replicateM 3 (snd <$> spawn load)
    settle
    openRun s 1
    ra <- awaitWithin 10 a
    assertBool "the owner got the exception" (isLeft ra)
    vs <- mapM (fmap killerInt . awaitValue) ws
    vs @?= [2, 2, 2]
    runsOf s >>= (@?= 2)
    (fmap killerInt . cachedAs) <$> cachedEntry inMem "tk:kKiller" >>= (@?= Just 2)
    HM.null <$> readIORef inMem.inMemInFlight >>= assertBool "no record left"

backgroundEncodingThrowingThreadKilledFreesSlot :: TestTree
backgroundEncodingThrowingThreadKilledFreesSlot = testCase "a background value whose encoding throws ThreadKilled keeps the stale value and frees the slot" $
  withCache backgroundOn {backgroundRefreshWait = 0, maxBackgroundRebuilds = 1} $ \inMem run -> do
    s <- newScript [] []
    let load = killerInt <$> run (IM.withInMemCache ["svc", "listTk"] 3600 (scripted s (\n -> Killer (n == 2) n)))
    load >>= (@?= 1)
    clearNow inMem (Just "svc:listTk")
    load >>= (@?= 1)
    ok <- eventually 5 ((== 0) <$> backgroundRunning inMem)
    assertBool "the slot was freed" ok
    runsOf s >>= (@?= 2)
    (fmap killerInt . cachedAs) <$> cachedEntry inMem "svc:listTkKiller" >>= (@?= Just 1)
    load >>= (@?= 1)
    ok2 <- eventually 5 ((== Just 3) . fmap killerInt . cachedAs <$> cachedEntry inMem "svc:listTkKiller")
    assertBool "the next stale read rebuilt it" ok2

------------------------------------------------------------------------------------------------
-- 2. Clear log

manyUnrelatedClearsDoNotOvertake :: TestTree
manyUnrelatedClearsDoNotOvertake = testCase "hundreds of clears of other patterns during a rebuild neither wake its waiters nor stop its store" $
  withCache singleFlightOn {rebuildWaitLimit = 10} $ \inMem run -> do
    s <- newScript [1] []
    let load = run (IM.withInMemCache ["cl", "a"] 3600 (scriptedInt s))
    (_, owner) <- spawn load
    settle
    waiters <- replicateM 3 (snd <$> spawn load)
    settle
    forM_ [1 .. 300 :: Int] $ \i -> clearNow inMem (Just ("other:" <> show i))
    -- Near misses too: superstrings of the key, a different case, a different type suffix.
    forM_ ["cl:ab", "cl:aInt:", "xcl:a", "CL:A", "cl:a[Int]"] (clearNow inMem . Just)
    settle
    and <$> mapM stillRunning waiters >>= assertBool "the waiters still wait"
    runsOf s >>= (@?= 1)
    openRun s 1
    mapM awaitValue (owner : waiters) >>= (@?= [1, 1, 1, 1])
    cachedInt <$> cachedEntry inMem "cl:aInt" >>= (@?= Just 1)
    info <- cacheInfo inMem
    HM.size info.latestClears @?= 305

overlappingInfixes :: TestTree
overlappingInfixes = testCase "a clear whose pattern is an infix of the key stops the store; the request still gets its value" $
  withCache defaultInMemSettings $ \inMem run -> do
    forM_ [("b:ab", True), ("bc", True), ("cInt", True), ("ab:abcd", False), ("ab:abcInt2", False)] $ \(pat, matches) -> do
      s <- newScript [1] []
      let key = "ab:abcInt"
          load = run (IM.withInMemCache ["ab", "abc"] 3600 (scriptedInt s))
      clearNow inMem (Just "ab:") -- start from an empty cache
      (_, req) <- spawn load
      settle
      clearNow inMem (Just pat)
      openRun s 1
      awaitValue req >>= (@?= 1)
      stored <- isJust <$> cachedEntry inMem key
      assertEqual ("pattern " <> toString pat <> " stopped the store") matches (not stored)

cyclePrunesOldPatterns :: TestTree
cyclePrunesOldPatterns = testCase "the cleanup cycle drops patterns not cleared for inFlightPruneAge and answers conservatively for older counts" $
  withCache defaultInMemSettings $ \inMem _ -> do
    now <- getCurrentTime
    let old = addUTCTime (-1000) now
    forM_ ["p1", "p2", "p3"] (clearAt inMem old . Just)
    clearNow inMem (Just "p4")
    runCycle inMem
    info <- cacheInfo inMem
    HM.keys info.latestClears @?= [Just "p4"]
    info.clearsForgottenThrough @?= 3
    clearedSince info 0 "zzz" @?= True
    clearedSince info 2 "zzz" @?= True
    clearedSince info 3 "zzz" @?= False
    clearedSince info 3 "p4:x" @?= True
    clearedSince info 4 "p4:x" @?= False
    clearedSince info 4 "p1:x" @?= False

pruneOfClearsBeforeTheRebuildKeepsItsStore :: TestTree
pruneOfClearsBeforeTheRebuildKeepsItsStore = testCase "pruning, while a rebuild runs, clears older than its start does not stop its store" $
  withCache defaultInMemSettings $ \inMem run -> do
    now <- getCurrentTime
    forM_ ["p1", "p2", "p3"] (clearAt inMem (addUTCTime (-1000) now) . Just)
    s <- newScript [1] []
    let load = run (IM.withInMemCache ["pr", "k"] 3600 (scriptedInt s))
    (_, req) <- spawn load
    settle
    clearNow inMem (Just "unrelated")
    runCycle inMem
    (.clearsForgottenThrough) <$> cacheInfo inMem >>= (@?= 3)
    openRun s 1
    awaitValue req >>= (@?= 1)
    cachedInt <$> cachedEntry inMem "pr:kInt" >>= (@?= Just 1)

pruneOfAClearAfterTheRebuildIsConservative :: TestTree
pruneOfAClearAfterTheRebuildIsConservative = testCase "a forgotten clear newer than a rebuild's start makes it look overtaken: returned, not stored" $
  withCache defaultInMemSettings $ \inMem run -> do
    s <- newScript [1] []
    let load = run (IM.withInMemCache ["pc", "k"] 3600 (scriptedInt s))
    (_, req) <- spawn load
    settle
    now <- getCurrentTime
    clearAt inMem (addUTCTime (-1000) now) (Just "unrelated")
    runCycle inMem
    (.clearsForgottenThrough) <$> cacheInfo inMem >>= (@?= 1)
    openRun s 1
    awaitValue req >>= (@?= 1)
    isNothing <$> cachedEntry inMem "pc:kInt" >>= assertBool "not stored"
    load >>= (@?= 2)
    cachedInt <$> cachedEntry inMem "pc:kInt" >>= (@?= Just 2)

------------------------------------------------------------------------------------------------
-- 3. Wait budget

itemLoad :: Run -> Script -> IO Int
itemLoad run s = run (IM.withInMemCache ["svc", "item"] 3600 (scriptedInt s))

itemKey :: Text
itemKey = "svc:itemInt"

budgetOutUsesAValueStoredMeanwhile :: TestTree
budgetOutUsesAValueStoredMeanwhile = testCase "a waiter whose rebuild's lease runs out uses a value stored meanwhile instead of loading" $
  withCache singleFlightOn {rebuildWaitLimit = 1.5} $ \inMem run -> do
    s <- newScript [1] []
    (_, a) <- spawn (itemLoad run s)
    settle
    (_, b) <- spawn (itemLoad run s)
    sleepFor 0.5
    now <- getCurrentTime
    let entry = InMemKeyInfo {lastUsed = now, cachedValue = InMemValue (42 :: Int), cacheDataSize = 2, createdAt = now, ttlInSeconds = 3600, staleSince = Nothing}
    atomicModifyIORef' inMem.inMemHashMap (\old -> (old {cache = HM.insert itemKey entry old.cache, cacheSize = old.cacheSize + 2}, ()))
    v <- awaitWithin 5 b >>= either (\e -> assertFailure (displayException e)) pure
    v @?= 42
    runsOf s >>= (@?= 1)
    openRun s 1
    awaitValue a >>= (@?= 1)

zeroBudgetLoadsAtOnce :: TestTree
zeroBudgetLoadsAtOnce = testCase "with rebuildWaitLimit 0 a second request takes the key over at once" $
  withCache singleFlightOn {rebuildWaitLimit = 0} $ \inMem run -> do
    s <- newScript [1] []
    (_, a) <- spawn (itemLoad run s)
    settle
    Just running <- inFlightFor inMem itemKey
    started <- getCurrentTime
    v <- Timeout.timeout 3000000 (itemLoad run s)
    elapsed <- (`diffUTCTime` started) <$> getCurrentTime
    v @?= Just 2
    assertBool ("took " <> show elapsed) (elapsed < 1.0)
    registered <- inFlightFor inMem itemKey
    assertBool "the overdue rebuild is still registered" (maybe True (\r -> r.inFlightResult /= running.inFlightResult) registered)
    assertBool "a record was left for the key" (isNothing registered)
    openRun s 1
    awaitValue a >>= (@?= 1)

-- Waiters arrive at 0.3 s. Run 1 fails at 1.3 s; run 2 is cleared at 2.3 s; the waiters wait on
-- run 3, started then. Run 3's lease (4 s from its start) ends at about 6.3 s, before the waiters'
-- cap (8 s from arrival, 8.3 s): one takes the key over with run 4 and the others share it.
oneBudgetAcrossFailureAndClear :: TestTree
oneBudgetAcrossFailureAndClear = testCase "after a failure and a clear, the waiters wait on the last rebuild for its lease, then take over" $
  withCache singleFlightOn {rebuildWaitLimit = 4} $ \inMem run -> do
    s <- newScript [1, 2, 3] [1]
    firstDone <- MVar.newEmptyMVar
    (_, a) <- spawn (itemLoad run s)
    settle
    arrived <- getCurrentTime
    ws <- replicateM 3 . fmap snd . spawn $ do
      v <- itemLoad run s
      now <- getCurrentTime
      void (MVar.tryPutMVar firstDone (now, v))
      pure v
    sleepFor 1.0
    openRun s 1
    settle
    runsOf s >>= (@?= 2)
    sleepFor 0.7
    clearNow inMem (Just "svc:item")
    settle
    runsOf s >>= (@?= 3)
    done <- Timeout.timeout 10000000 (MVar.readMVar firstDone)
    case done of
      Nothing -> assertFailure "no waiter gave up"
      Just (at, v) -> do
        let waited = diffUTCTime at arrived
        v @?= 4
        assertBool ("the takeover returned " <> show waited <> " after the waiters arrived; run 3's lease ends about 6 s after it") (waited >= 5.5 && waited <= 7.0)
    openRun s 2
    openRun s 3
    _ <- awaitWithin 10 a
    vs <- mapM awaitValue ws
    sort vs @?= [2, 3, 4]

oldBackgroundRebuildIsTakenOverOnce :: TestTree
oldBackgroundRebuildIsTakenOverOnce = testCase "a background rebuild older than rebuildWaitLimit is taken over by one sync rebuild; the old one keeps its slot" $
  withCache backgroundOn {rebuildWaitLimit = 1, backgroundRefreshWait = 0, maxBackgroundRebuilds = 1} $ \inMem run -> do
    s <- newScript [2, 3] []
    otherCounter <- newIORef (0 :: Int)
    let load = run (IM.withInMemCache ["svc", "list"] 3600 (scriptedInt s))
        fresh = run (IM.withFreshReads (IM.withInMemCache ["svc", "list"] 3600 (scriptedInt s)))
        other = run (IM.withInMemCache ["svc", "listTwo"] 3600 (liftIO (atomicModifyIORef' otherCounter (\c -> (c + 1, c + 1)))))
    load >>= (@?= 1)
    other >>= (@?= 1)
    clearNow inMem (Just "svc:list")
    load >>= (@?= 1) -- stale; starts background run 2
    settle
    runsOf s >>= (@?= 2)
    backgroundRunning inMem >>= (@?= 1)
    sleepFor 1.0
    readers <- replicateM 3 (snd <$> spawn fresh)
    settle
    runsOf s >>= (@?= 3)
    inFlight <- readIORef inMem.inMemInFlight
    assertEqual "a sync record under the key" (Just False) ((.inFlightBackground) <$> HM.lookup "svc:listInt" inFlight)
    assertEqual "the background one under the superseded key" (Just True) ((.inFlightBackground) <$> HM.lookup (IM.supersededKey "svc:listInt") inFlight)
    backgroundRunning inMem >>= (@?= 1)
    -- The only slot is still held: another stale listed key is served stale, not rebuilt.
    other >>= (@?= 1)
    settle
    readIORef otherCounter >>= (@?= 1)
    openRun s 3
    mapM awaitValue readers >>= (@?= [3, 3, 3])
    backgroundRunning inMem >>= (@?= 1)
    openRun s 2
    ok <- eventually 5 (HM.null <$> readIORef inMem.inMemInFlight)
    assertBool "both records gone once both ended" ok
    cachedInt <$> cachedEntry inMem "svc:listInt" >>= (@?= Just 3)

youngBackgroundRebuildIsJoinedByAFreshRead :: TestTree
youngBackgroundRebuildIsJoinedByAFreshRead = testCase "reads inside loaders join a young background rebuild instead of loading again" $
  withCache backgroundOn {backgroundRefreshWait = 0} $ \inMem run -> do
    s <- newScript [2] []
    let load = run (IM.withInMemCache ["svc", "list"] 3600 (scriptedInt s))
        fresh = run (IM.withFreshReads (IM.withInMemCache ["svc", "list"] 3600 (scriptedInt s)))
    load >>= (@?= 1)
    clearNow inMem (Just "svc:list")
    load >>= (@?= 1)
    settle
    readers <- replicateM 3 (snd <$> spawn fresh)
    settle
    and <$> mapM stillRunning readers >>= assertBool "the fresh reads wait (no stale value)"
    runsOf s >>= (@?= 2)
    openRun s 2
    mapM awaitValue readers >>= (@?= [2, 2, 2])
    runsOf s >>= (@?= 2)

------------------------------------------------------------------------------------------------
-- 4. Fresh reads in loaders

markNestsAndEnds :: TestTree
markNestsAndEnds = testCase "a loader's thread is marked, nested loaders deepen the mark, and it ends with each loader" $
  withCache defaultInMemSettings {backgroundRefreshKeys = ["svc:list"]} $ \_ run -> do
    me <- myThreadId
    isMarked me >>= assertBool "not marked before" . not
    seen <- newIORef []
    otherThreadSaw <- MVar.newEmptyMVar
    let record label = liftIO $ do
          d <- markDepth me
          m <- IM.freshReadsRequired
          modifyIORef' seen (<> [(label :: Text, d, m)])
        inner = IM.withInMemCache ["mk", "inner"] 3600 (record "inner" >> pure (1 :: Int))
        outer = IM.withInMemCache ["mk", "outer"] 3600 $ do
          record "outer before"
          _ <- liftIO $ forkIO (IM.freshReadsRequired >>= MVar.putMVar otherThreadSaw)
          v <- inner
          record "outer after"
          pure (v + 1)
    run outer >>= (@?= 2)
    readIORef seen >>= (@?= [("outer before", Just 1, True), ("inner", Just 2, True), ("outer after", Just 1, True)])
    isMarked me >>= assertBool "not marked after" . not
    IM.freshReadsRequired >>= assertBool "freshReadsRequired False after" . not
    Timeout.timeout 2000000 (MVar.readMVar otherThreadSaw) >>= (@?= Just False)
    -- Directly nested scopes, the inner one throwing.
    r <- IM.withFreshReads $ do
      _ <- CE.try (IM.withFreshReads (CE.throwIO (LoaderFailed 0) :: IO ())) :: IO (Either LoaderFailed ())
      markDepth me
    r @?= Just 1
    isMarked me >>= assertBool "not marked after the direct scopes" . not

markEndsWhenTheLoaderThrows :: TestTree
markEndsWhenTheLoaderThrows = testCase "after a loader throws, its thread is unmarked and serves stale listed keys again" $
  withCache backgroundOn $ \inMem run -> do
    s <- newScript [2] []
    let listed = run (IM.withInMemCache ["svc", "list"] 3600 (scriptedInt s))
    listed >>= (@?= 1)
    me <- myThreadId
    r <- CE.try (run (IM.withInMemCache ["svc", "boom"] 3600 (liftIO (CE.throwIO (LoaderFailed 9)) :: FlowR TestEnv Int)))
    assertBool "the loader's exception reached the request" (isLeft (r :: Either SomeException Int))
    isMarked me >>= assertBool "unmarked" . not
    clearNow inMem (Just "svc:list")
    Timeout.timeout 2000000 listed >>= (@?= Just 1)
    openRun s 2

markEndsWhenTheLoaderIsKilled :: TestTree
markEndsWhenTheLoaderIsKilled = testCase "a loader thread killed mid-load is unmarked" $
  withCache singleFlightOn {backgroundRefreshKeys = ["svc:list"]} $ \inMem run -> do
    loaderTid <- MVar.newEmptyMVar
    gate <- MVar.newEmptyMVar
    let load = run . IM.withInMemCache ["kl", "k"] 3600 $
          liftIO $ do
            myThreadId >>= MVar.putMVar loaderTid
            MVar.readMVar gate
            pure (1 :: Int)
    (tid, res) <- spawn load
    t <- Timeout.timeout 3000000 (MVar.readMVar loaderTid) >>= maybe (assertFailure "the loader did not start") pure
    t @?= tid
    isMarked t >>= assertBool "marked while loading"
    killThread tid
    _ <- awaitWithin 5 res
    isMarked t >>= assertBool "unmarked after the kill" . not
    HM.null <$> readIORef inMem.inMemInFlight >>= assertBool "no record left"
    void (MVar.tryPutMVar gate ())

-- Only a background-refresh key can be served stale, so with none listed a loader runs unmarked.
noMarkWithoutBackgroundKeys :: TestTree
noMarkWithoutBackgroundKeys = testCase "with no background-refresh keys listed, a loader's thread is not marked" $
  forM_ [defaultInMemSettings, singleFlightOn] $ \settings ->
    withCache settings $ \_ run -> do
      marked <- run . IM.withInMemCache ["nm", "k"] 3600 $ liftIO (myThreadId >>= isMarked)
      assertBool "the loader's thread was marked" (not marked)

markEndsWhenABackgroundRebuildIsCancelled :: TestTree
markEndsWhenABackgroundRebuildIsCancelled = testCase "a background loader cancelled by its deadline leaves no mark on its thread" $
  withCache backgroundOn {rebuildWaitLimit = 0.3, maxStale = 0.3, backgroundRefreshWait = 0} $ \inMem run -> do
    loaderTid <- MVar.newEmptyMVar
    gate <- MVar.newEmptyMVar
    counter <- newIORef (0 :: Int)
    let load = run . IM.withInMemCache ["svc", "listCancel"] 3600 $
          liftIO $ do
            n <- atomicModifyIORef' counter (\c -> (c + 1, c + 1))
            when (n == 2) $ do
              myThreadId >>= MVar.putMVar loaderTid
              MVar.readMVar gate
            pure n
    load >>= (@?= 1)
    clearNow inMem (Just "svc:listCancel")
    load >>= (@?= 1)
    t <- Timeout.timeout 3000000 (MVar.readMVar loaderTid) >>= maybe (assertFailure "the background loader did not start") pure
    isMarked t >>= assertBool "marked while loading"
    ok <- eventually 5 (not <$> isMarked t)
    assertBool "unmarked once cancelled" ok
    ok2 <- eventually 5 ((== 0) <$> backgroundRunning inMem)
    assertBool "slot freed" ok2
    void (MVar.tryPutMVar gate ())

backgroundOuterFromInnerWithOneSlot :: TestTree
backgroundOuterFromInnerWithOneSlot = testCase "a listed key built in the background from another listed key uses its new value, with one background slot" $
  withCache backgroundOn {backgroundRefreshWait = 3, maxBackgroundRebuilds = 1} $ \inMem run -> do
    s <- newScript [] []
    let inner = IM.withInMemCache ["svc", "listInner"] 3600 (scriptedInt s)
        outer = IM.withInMemCache ["svc", "listOuter"] 3600 ((+ 100) <$> inner)
    run outer >>= (@?= 101)
    clearNow inMem (Just "svc:list")
    r <- Timeout.timeout 6000000 (run outer)
    r @?= Just 102
    cachedInt <$> cachedEntry inMem "svc:listOuterInt" >>= (@?= Just 102)
    cachedInt <$> cachedEntry inMem "svc:listInnerInt" >>= (@?= Just 2)

innerRebuildFailureFailsTheOuter :: TestTree
innerRebuildFailureFailsTheOuter = testCase "when the inner key's rebuild fails, the outer rebuild fails rather than use the stale inner value" $
  withCache backgroundOn $ \inMem run -> do
    s <- newScript [] [2]
    let inner = IM.withInMemCache ["svc", "list"] 3600 (scriptedInt s)
        outer = IM.withInMemCache ["svc", "outerF"] 3600 ((+ 100) <$> inner)
    run outer >>= (@?= 101)
    clearNow inMem (Just "svc:")
    r <- CE.try (run outer)
    case r of
      Right v -> assertFailure ("the outer read returned " <> show (v :: Int) <> " built from the stale inner value")
      Left (_ :: SomeException) -> pure ()
    isNothing <$> cachedEntry inMem "svc:outerFInt" >>= assertBool "outer not cached"
    -- The inner key still holds its old, stale value; outside a loader it is served stale.
    cachedInt <$> cachedEntry inMem "svc:listInt" >>= (@?= Just 1)
    run outer >>= (@?= 103)

------------------------------------------------------------------------------------------------
-- 5. The lease rule ('IM.rebuildNow', 'IM.claimRebuild', 'IM.WaitEnd', 'rebuildWaitLimit'),
-- tested from the spec: a rebuild is joined only while its lease (rebuildWaitLimit from its
-- start) lasts; when it runs out one waiter takes the key over and the rest share that; a request
-- waits at most 2 x rebuildWaitLimit from its own arrival, then uses a value stored meanwhile or
-- loads alone.

-- | As 'scriptedInt', also recording when each run started.
stampedInt :: Script -> IORef (Map.Map Int UTCTime) -> FlowR TestEnv Int
stampedInt s starts = liftIO $ do
  n <- atomicModifyIORef' s.sCounter (\c -> (c + 1, c + 1))
  now <- getCurrentTime
  atomicModifyIORef' starts (\m -> (Map.insert n now m, ()))
  whenJust (Map.lookup n s.sGates) MVar.readMVar
  when (Set.member n s.sFails) $ CE.throwIO (LoaderFailed n)
  pure n

openAll :: Script -> IO ()
openAll s = forM_ (Map.keys s.sGates) (openRun s)

-- | Sleep until @offset@ after @t0@ (at once if that has passed).
sleepUntilT :: UTCTime -> NominalDiffTime -> IO ()
sleepUntilT t0 offset = getCurrentTime >>= \now -> sleepFor (diffUTCTime (addUTCTime offset t0) now)

-- | Spawn a read of 'itemKey' that returns its value and when it returned.
spawnTimedItem :: Run -> FlowR TestEnv Int -> IO (MVar.MVar (Either SomeException (Int, UTCTime)))
spawnTimedItem run loader = snd <$> spawn (run (IM.withInMemCache ["svc", "item"] 3600 loader) >>= \v -> (v,) <$> getCurrentTime)

-- | Register, under 'itemKey', a rebuild that never ends, as another request's would be.
registerStuck :: InMemEnv -> IO InMemInFlight
registerStuck inMem = do
  now <- getCurrentTime
  count <- (.clearCount) <$> cacheInfo inMem
  resultVar <- MVar.newEmptyMVar
  wakeVar <- MVar.newEmptyMVar
  let r = InMemInFlight {inFlightStartedAt = now, inFlightClearCount = count, inFlightResult = resultVar, inFlightWake = wakeVar, inFlightBackground = False}
  atomicModifyIORef' inMem.inMemInFlight (\m -> (HM.insert itemKey r m, ()))
  pure r

leaseStuckLoadIsTakenOverOnce :: TestTree
leaseStuckLoadIsTakenOverOnce = testCase "a load that never ends is taken over once, when its lease runs out, and every waiter shares the takeover" $
  withCache singleFlightOn {rebuildWaitLimit = 0.5} $ \inMem run -> do
    s <- newScript [1] []
    starts <- newIORef Map.empty
    let load = run (IM.withInMemCache ["svc", "item"] 3600 (stampedInt s starts))
    t0 <- getCurrentTime
    (_, owner) <- spawn load
    sleepUntilT t0 0.05
    waiters <- replicateM 6 (snd <$> spawn load)
    sleepUntilT t0 0.4
    runsOf s >>= assertEqual "within the lease every request waits on run 1" 1
    vs <- mapM awaitValue waiters
    served <- getCurrentTime
    assertEqual "every waiter got the one takeover's value" (replicate 6 2) vs
    runsOf s >>= assertEqual "exactly one takeover load" 2
    tookOver <- maybe (assertFailure "run 2 never started") (pure . (`diffUTCTime` t0)) . Map.lookup 2 =<< readIORef starts
    assertBool ("the takeover started " <> show tookOver <> " after run 1; the lease is 0.5 s") (tookOver >= 0.45 && tookOver < 0.8)
    assertBool ("the waiters were served " <> show (diffUTCTime served t0) <> " after run 1 started") (diffUTCTime served t0 < 1.0)
    -- A later request is a hit on the takeover's value, while run 1 is still stuck.
    load >>= (@?= 2)
    runsOf s >>= assertEqual "no load after the takeover stored" 2
    stillRunning owner >>= assertBool "run 1 is still running"
    openRun s 1
    awaitValue owner >>= (@?= 1)
    cachedInt <$> cachedEntry inMem itemKey >>= assertEqual "the overdue load, ending last, does not replace the newer value" (Just 2)
    HM.null <$> readIORef inMem.inMemInFlight >>= assertBool "no record left"

-- Every load takes 1.5 x rebuildWaitLimit. Run 1 (0 s) is taken over at 0.4 s by run 2; run 1
-- stores at 0.6 s; the waiters on run 2 reach their cap (0.8 s) and use that value.
leaseSlowLoadIsNotLoadedPerWaiter :: TestTree
leaseSlowLoadIsNotLoadedPerWaiter = testCase "20 requests for a load 1.5 x slower than the lease: two loads (one per lease), not one per waiter" $
  withCache singleFlightOn {rebuildWaitLimit = 0.4} $ \inMem run -> do
    counter <- newIORef (0 :: Int)
    let load = run . IM.withInMemCache ["svc", "item"] 3600 . liftIO $ do
          n <- atomicModifyIORef' counter (\c -> (c + 1, c + 1))
          threadDelay 600000
          pure n
    t0 <- getCurrentTime
    reqs <- replicateM 20 (snd <$> spawn load)
    vs <- mapM awaitValue reqs
    done <- getCurrentTime
    loads <- readIORef counter
    assertEqual "loads: the first and one takeover when its lease ran out" 2 loads
    assertBool ("values " <> show vs) (all (`elem` [1, 2]) vs)
    assertBool ("all served within " <> show (diffUTCTime done t0)) (diffUTCTime done t0 < 1.4)
    HM.null <$> readIORef inMem.inMemInFlight >>= assertBool "no record left"

-- Rebuilds that never end are registered at 0 s (R1), 0.9 s (R2) and 1.8 s (R3), each just before
-- the previous lease (1 s) runs out, so the request always finds a live one to join. It arrives at
-- 0.6 s, so its cap ends at 2.6 s: before R3's lease (2.8 s), and long after R1's start + 2 s.
leaseCapCountsFromArrival :: TestTree
leaseCapCountsFromArrival = testCase "a waiter that keeps meeting fresh leases stops at 2 x rebuildWaitLimit from its own arrival, then loads alone" $
  withCache singleFlightOn {rebuildWaitLimit = 1} $ \inMem run -> do
    t0 <- getCurrentTime
    _ <- registerStuck inMem
    sleepUntilT t0 0.6
    ownLoads <- newIORef (0 :: Int)
    arrived <- getCurrentTime
    w <- spawnTimedItem run (liftIO (atomicModifyIORef' ownLoads (\c -> (c + 1, ()))) >> pure 7)
    sleepUntilT t0 0.9
    _ <- registerStuck inMem
    sleepUntilT t0 1.8
    r3 <- registerStuck inMem
    readIORef ownLoads >>= assertEqual "the request has not loaded while leases were live" 0
    (v, back) <- awaitWithin 5 w >>= either (\e -> assertFailure (displayException e)) pure
    let waited = diffUTCTime back arrived
    v @?= 7
    readIORef ownLoads >>= assertEqual "it loaded alone once" 1
    assertBool ("returned " <> show waited <> " after it arrived; 2 x rebuildWaitLimit is 2 s") (waited >= 1.95 && waited < 2.15)
    registered <- inFlightFor inMem itemKey
    assertBool "its lone load was registered over R3" (fmap (.inFlightResult) registered == Just r3.inFlightResult)

-- Run 1 (0 s) takes 0.7 s; run 2, the takeover at 0.5 s, is held. Run 1 stores first. The waiters
-- on run 2 claim again when its lease runs out (1.0 s) and must take run 1's stored value.
leaseOverdueLoadEndingFirstWins :: TestTree
leaseOverdueLoadEndingFirstWins = testCase "after a takeover, the overdue load ends first: its stored value is used, not loaded again" $
  withCache singleFlightOn {rebuildWaitLimit = 0.5} $ \inMem run -> do
    s <- newScript [1, 2] []
    let load = itemLoad run s
    t0 <- getCurrentTime
    (_, owner) <- spawn load
    sleepUntilT t0 0.05
    waiters <- replicateM 4 (snd <$> spawn load)
    sleepUntilT t0 0.7
    runsOf s >>= assertEqual "one takeover when run 1's lease ran out" 2
    openRun s 1
    awaitValue owner >>= (@?= 1)
    load >>= assertEqual "a new request is a hit on run 1's value" 1
    threeBack <- eventually 1 ((== 3) . length . catMaybes <$> mapM MVar.tryReadMVar waiters)
    back <- getCurrentTime
    assertBool "the three waiters on run 2 did not return" threeBack
    assertBool ("they returned " <> show (diffUTCTime back t0) <> " after run 1 started; run 2's lease ends at 1.0 s") (diffUTCTime back t0 < 1.3)
    finished <- catMaybes <$> mapM MVar.tryReadMVar waiters
    assertEqual "the waiters on run 2 took run 1's stored value" [Right 1, Right 1, Right 1] (either (Left . displayException) Right <$> finished)
    runsOf s >>= assertEqual "no third load" 2
    openRun s 2
    sort <$> mapM awaitValue waiters >>= (@?= [1, 1, 1, 2])
    cachedInt <$> cachedEntry inMem itemKey >>= assertEqual "run 2 started later, so its value replaces run 1's" (Just 2)

-- Runs 2 and 3 never end (until the test ends). Waiters arrive at 0.05 s; run 1 fails at 0.3 s, so
-- one waiter runs 2 and the others wait on it until its lease ends (1.3 s); one runs 3 and the last
-- waits on it until its cap, 2.05 s from the start, then loads run 4 alone. Were the cap counted
-- again from the failure, it would wait until 2.3 s.
leaseFailureDoesNotRestartTheCap :: TestTree
leaseFailureDoesNotRestartTheCap = testCase "a failed rebuild does not restart a waiter's 2 x rebuildWaitLimit cap" $
  withCache singleFlightOn {rebuildWaitLimit = 1} $ \inMem run -> do
    s <- newScript [1, 2, 3] [1]
    starts <- newIORef Map.empty
    let loader = stampedInt s starts
    t0 <- getCurrentTime
    (_, a) <- spawn (itemLoad run s)
    sleepUntilT t0 0.05
    arrived <- getCurrentTime
    ws <- replicateM 3 (spawnTimedItem run loader)
    sleepUntilT t0 0.3
    openRun s 1
    awaitWithin 2 a >>= assertBool "the first request gets run 1's failure" . isLeft
    lastBack <- eventually 3 ((== 1) . length . catMaybes <$> mapM MVar.tryReadMVar ws)
    assertBool "no waiter returned while runs 2 and 3 were held" lastBack
    [(v, back)] <- (\rs -> [x | Just (Right x) <- rs]) <$> mapM MVar.tryReadMVar ws
    let waited = diffUTCTime back arrived
    v @?= 4
    runsOf s >>= assertEqual "loads: 1 (failed), 2 and 3 (held), 4 (alone)" 4
    run3 <- maybe (assertFailure "run 3 never started") pure . Map.lookup 3 =<< readIORef starts
    assertBool ("run 3, the takeover of run 2, started " <> show (diffUTCTime run3 t0) <> " in") (diffUTCTime run3 t0 >= 1.2 && diffUTCTime run3 t0 < 1.5)
    assertBool ("the last waiter returned " <> show waited <> " after it arrived; its cap is 2 s") (waited >= 1.95 && waited < 2.15)
    openAll s
    mapM_ (awaitWithin 3) ws
    HM.null <$> readIORef inMem.inMemInFlight >>= assertBool "no record left"

-- As above, with a clear at 0.3 s instead of a failure: the waiters claim again at once (run 2
-- starts at 0.3 s, not at run 1's lease end, 1.0 s), and the cap still counts from arrival.
leaseClearWakesAtOnceButKeepsTheCap :: TestTree
leaseClearWakesAtOnceButKeepsTheCap = testCase "a clear sends the waiters to claim again at once, and does not restart their 2 x rebuildWaitLimit cap" $
  withCache singleFlightOn {rebuildWaitLimit = 1} $ \inMem run -> do
    s <- newScript [1, 2, 3] []
    starts <- newIORef Map.empty
    let loader = stampedInt s starts
    t0 <- getCurrentTime
    (_, a) <- spawn (itemLoad run s)
    sleepUntilT t0 0.05
    arrived <- getCurrentTime
    ws <- replicateM 3 (spawnTimedItem run loader)
    sleepUntilT t0 0.3
    clearNow inMem (Just "svc:item")
    lastBack <- eventually 3 ((== 1) . length . catMaybes <$> mapM MVar.tryReadMVar ws)
    assertBool "no waiter returned while runs 1 to 3 were held" lastBack
    [(v, back)] <- (\rs -> [x | Just (Right x) <- rs]) <$> mapM MVar.tryReadMVar ws
    let waited = diffUTCTime back arrived
    v @?= 4
    runsOf s >>= assertEqual "loads: 1 (overtaken), 2 (after the clear), 3 (takeover), 4 (alone)" 4
    run2 <- maybe (assertFailure "run 2 never started") pure . Map.lookup 2 =<< readIORef starts
    assertBool ("run 2 started " <> show (diffUTCTime run2 t0) <> " in; the clear was at 0.3 s") (diffUTCTime run2 t0 < 0.45)
    assertBool ("the last waiter returned " <> show waited <> " after it arrived; its cap is 2 s") (waited >= 1.95 && waited < 2.15)
    openAll s
    awaitWithin 3 a >>= either (\e -> assertFailure (displayException e)) (@?= 1)
    mapM_ (awaitWithin 3) ws
    HM.null <$> readIORef inMem.inMemInFlight >>= assertBool "no record left"

leaseZeroMeansNobodyWaits :: TestTree
leaseZeroMeansNobodyWaits = testCase "with rebuildWaitLimit 0 no request waits: each loads, and no record is left" $
  withCache singleFlightOn {rebuildWaitLimit = 0} $ \inMem run -> do
    s <- newScript [1 .. 5] []
    reqs <- replicateM 5 (snd <$> spawn (itemLoad run s))
    allLoading <- eventually 2 ((== 5) <$> runsOf s)
    assertBool "the five requests did not all load at once" allLoading
    openAll s
    sort <$> mapM awaitValue reqs >>= (@?= [1 .. 5])
    HM.null <$> readIORef inMem.inMemInFlight >>= assertBool "no record left"

-- A read inside a loader ('IM.withFreshReads') of a stale listed key rebuilds it as a sync claim,
-- whose lease is rebuildWaitLimit (0.3 s); a stale read claims with max rebuildWaitLimit maxStale
-- (5 s). Past 0.3 s the record is overdue for the one and live for the other.
leaseStaleReadJoinsOverdueSyncRebuildFreshReadTakesOver :: TestTree
leaseStaleReadJoinsOverdueSyncRebuildFreshReadTakesOver = testCase "an overdue sync rebuild of a stale listed key: a stale read joins it (old value at once), a fresh read takes it over" $
  withCache backgroundOn {rebuildWaitLimit = 0.3, maxStale = 5, backgroundRefreshWait = 0} $ \inMem run -> do
    s <- newScript [2] []
    let plain = run (IM.withInMemCache ["svc", "list"] 3600 (scriptedInt s))
        fresh = run (IM.withFreshReads (IM.withInMemCache ["svc", "list"] 3600 (scriptedInt s)))
        key = "svc:listInt"
    plain >>= (@?= 1)
    clearNow inMem (Just "svc:list")
    (_, stuck) <- spawn fresh
    started <- eventually 2 ((== 2) <$> runsOf s)
    assertBool "the fresh read's rebuild did not start" started
    fmap (.inFlightBackground) <$> inFlightFor inMem key >>= assertEqual "a sync record" (Just False)
    sleepFor 0.5
    before <- getCurrentTime
    v <- plain
    took <- (`diffUTCTime` before) <$> getCurrentTime
    v @?= 1
    assertBool ("the stale read took " <> show took) (took < 0.1)
    runsOf s >>= assertEqual "the stale read started no load" 2
    backgroundRunning inMem >>= assertEqual "and took no background slot" 0
    fresh >>= assertEqual "the fresh read took the overdue rebuild over" 3
    runsOf s >>= (@?= 3)
    entry <- cachedEntry inMem key
    (cachedInt entry, (.staleSince) =<< entry) @?= (Just 3, Nothing)
    openRun s 2
    awaitValue stuck >>= (@?= 2)
    cachedInt <$> cachedEntry inMem key >>= assertEqual "the overdue rebuild, ending last, does not replace the newer value" (Just 3)
    HM.null <$> readIORef inMem.inMemInFlight >>= assertBool "no record left"

------------------------------------------------------------------------------------------------
-- 6. Stale limit

-- The read that starts a background rebuild waits up to backgroundRefreshWait, but never past
-- maxStale: here 0.1 s of stale time is left and the wait is 2 s.
starterWaitStopsAtMaxStale :: TestTree
starterWaitStopsAtMaxStale = testCase "the read starting a background rebuild stops waiting at maxStale, not at backgroundRefreshWait" $
  withCache backgroundOn {backgroundRefreshWait = 2, maxStale = 30} $ \inMem run -> do
    s <- newScript [2] []
    let load = run (IM.withInMemCache ["svc", "list"] 3600 (scriptedInt s))
    load >>= (@?= 1)
    now <- getCurrentTime
    clearAt inMem (addUTCTime (-29.9) now) (Just "svc:list")
    started <- getCurrentTime
    v <- load
    took <- (`diffUTCTime` started) <$> getCurrentTime
    v @?= 1
    assertBool ("the starter waited " <> show took <> "; 0.1 s of stale time was left") (took < 0.6)
    runsOf s >>= (@?= 2)
    openRun s 2
    ok <- eventually 5 ((== Just 2) . cachedInt <$> cachedEntry inMem "svc:listInt")
    assertBool "the background rebuild stored its value" ok
