{-
  Copyright 2022-23, Juspay India Pvt Ltd

  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program is

  distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS

  FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of the GNU Affero

  General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Adversarial tests against the newest in-memory cache behaviour: the wake signal, the lenient
-- try, the background cancel's timing, the sweeper's stoppability, and the startup globals.
module InMemCacheFinalRound (inMemCacheFinalRoundTests) where

import qualified Control.Concurrent as CC
import qualified Control.Concurrent.MVar as MVar
import qualified Control.Exception as CE
import qualified Data.HashMap.Strict as HM
import qualified Data.List as DL
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime, getCurrentTime)
import Data.Typeable (cast)
import EulerHS.Prelude
import qualified EulerHS.Runtime as R
import Foreign.C.Types (CInt (..), CUInt (..))
import qualified GHC.Conc as Conc
import qualified GHC.Conc.Sync as ConcSync
import qualified GHC.IO.Handle.Types as HT
import qualified Kernel.Storage.InMem as IM
import qualified Kernel.Streaming.Kafka.Producer.Types as Kafka
import qualified Kernel.Tools.Metrics.CoreMetrics.Types as Metrics
import Kernel.Types.Flow (FlowR, runFlowR)
import Kernel.Types.InMemEnv
import Kernel.Types.Logging (LogLevel (..), LoggerConfig (..))
import Kernel.Types.Time (Seconds)
import qualified Kernel.Utils.IOLogging as IOLogging
import qualified System.Directory as Dir
import qualified System.Exit as Exit
import qualified System.IO as SIO
import System.IO.Unsafe (unsafePerformIO)
import qualified System.Random as Random
import qualified System.Timeout as Timeout
import Test.Tasty
import Test.Tasty.HUnit

-- An unsafe call blocks the whole (non-threaded) runtime: no Haskell thread runs while it
-- sleeps, as in a long GC pause.
foreign import ccall unsafe "usleep" c_usleep :: CUInt -> IO CInt

------------------------------------------------------------------------------------------------
-- Harness (from InMemCache.hs, lines 1-177)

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

loggerConfigTo :: Bool -> FilePath -> LoggerConfig
loggerConfigTo toFile path =
  LoggerConfig
    { level = ERROR,
      logToFile = toFile,
      logFilePath = path,
      logToConsole = False,
      logRawSql = False,
      prettyPrinting = False
    }

-- | A cache with the given settings, and a way to run flows against it.
withCacheLogging :: LoggerConfig -> InMemSettings -> (InMemEnv -> Run -> IO b) -> IO b
withCacheLogging loggerConfig settings k =
  IOLogging.withLoggerEnv loggerConfig Nothing $ \logger -> do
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
                maxInMemSize = 100000000,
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
withCache = withCacheLogging (loggerConfigTo False "/tmp/inmem-cache-test.log")

-- | As 'withCache', with ERROR logs written to a file; returns them once the logger is released.
withLoggedCache :: InMemSettings -> (InMemEnv -> Run -> IO b) -> IO (b, Text)
withLoggedCache settings k = do
  tmp <- Dir.getTemporaryDirectory
  n <- Random.randomRIO (0, 1000000000 :: Int)
  let path = tmp <> "/inmem-final-round-" <> show n <> ".log"
  r <- withCacheLogging (loggerConfigTo True path) settings k
  logs <- TIO.readFile path
  Dir.removeFile path
  pure (r, logs)

singleFlightOn :: InMemSettings
singleFlightOn = defaultInMemSettings {singleFlight = True}

-- | "svc:list" refreshed in the background.
backgroundOn :: InMemSettings
backgroundOn = defaultInMemSettings {backgroundRefreshKeys = ["svc:list"], backgroundRefreshWait = 0.05, maxStale = 30}

-- | A loader that counts its runs, waits for the gate open at the time it starts, and fails on
-- the given run.
gatedLoader :: IORef Int -> IORef (MVar.MVar ()) -> Maybe Int -> FlowR TestEnv Int
gatedLoader counter gateRef failOnRun = liftIO $ do
  n <- atomicModifyIORef' counter (\c -> (c + 1, c + 1))
  gate <- readIORef gateRef
  MVar.readMVar gate
  when (Just n == failOnRun) $ CE.throwIO (LoaderFailed n)
  pure n

newLoaderState :: IO (IORef Int, IORef (MVar.MVar ()), MVar.MVar ())
newLoaderState = do
  counter <- newIORef 0
  gate <- MVar.newEmptyMVar
  gateRef <- newIORef gate
  pure (counter, gateRef, gate)

-- | Run in a new thread; the result, or the exception it ended with (asynchronous ones too).
spawnIO :: IO a -> IO (ThreadId, MVar.MVar (Either SomeException a))
spawnIO action = do
  resultVar <- MVar.newEmptyMVar
  -- Started masked and unmasked only around the action, so a kill always ends in a result.
  tid <- CE.mask_ $ CC.forkIOWithUnmask $ \unmask -> CE.try (unmask action) >>= MVar.putMVar resultVar
  pure (tid, resultVar)

awaitWithin :: NominalDiffTime -> MVar.MVar (Either SomeException a) -> IO (Either SomeException a)
awaitWithin limit resultVar =
  Timeout.timeout (toMicrosT limit) (MVar.readMVar resultVar)
    >>= maybe (assertFailure ("a request did not finish within " <> show limit)) pure

stillRunning :: MVar.MVar a -> IO Bool
stillRunning = fmap isNothing . MVar.tryReadMVar

clearLocally :: InMemEnv -> Maybe Text -> IO ()
clearLocally inMem mbInfix = do
  now <- getCurrentTime
  atomicModifyIORef' inMem.inMemHashMap (\old -> (applyInMemClear inMem.inMemSettings now mbInfix old, ()))

cachedEntry :: InMemEnv -> Text -> IO (Maybe InMemKeyInfo)
cachedEntry inMem key = HM.lookup key . (.cache) <$> readIORef inMem.inMemHashMap

-- | Background rebuilds holding a slot: the in-flight records marked background.
backgroundRunning :: InMemEnv -> IO Int
backgroundRunning inMem = HM.size . HM.filter (.inFlightBackground) <$> readIORef inMem.inMemInFlight

cachedInt :: Maybe InMemKeyInfo -> Maybe Int
cachedInt mbEntry = mbEntry >>= \keyInfo -> case keyInfo.cachedValue of InMemValue a -> cast a

-- | The cache key 'withInMemCache' builds for ["svc", "list"] and an Int result.
listKey :: Text
listKey = "svc:listInt"

------------------------------------------------------------------------------------------------
-- Helpers of this module

-- | The cache key for ["svc", "item"] and an Int result: not a background-refresh key.
itemKey :: Text
itemKey = "svc:itemInt"

readItem :: Run -> FlowR TestEnv Int -> IO Int
readItem run loader = run (IM.withInMemCache ["svc", "item"] 60 loader)

readList :: Run -> FlowR TestEnv Int -> IO Int
readList run loader = run (IM.withInMemCache ["svc", "list"] 60 loader)

readPath :: Run -> [Text] -> Seconds -> FlowR TestEnv Int -> IO Int
readPath run path ttl loader = run (IM.withInMemCache path ttl loader)

-- | The key 'withInMemCache' builds for a path and an Int result.
keyOf :: [Text] -> Text
keyOf path = T.intercalate ":" path <> "Int"

clearNow :: InMemEnv -> Maybe Text -> IO ()
clearNow inMem mbInfix = getCurrentTime >>= \now -> void (IM.clearInMem inMem now mbInfix)

-- | Register a sync rebuild of the key from the test thread, as a request that claims it would.
claimSync :: InMemEnv -> Run -> Text -> IO InMemInFlight
claimSync inMem run key =
  run (IM.claimRebuild inMem key inMem.inMemSettings.rebuildWaitLimit Nothing) >>= \case
    IM.Claimed r -> pure r
    other -> assertFailure ("the test could not register a rebuild of " <> toString key <> ": " <> claimName other)

claimName :: IM.Claim -> String
claimName = \case
  IM.Claimed _ -> "Claimed"
  IM.Joined _ -> "Joined"
  IM.NoSlot -> "NoSlot"
  IM.Busy -> "Busy"

newRecord :: UTCTime -> Int -> Bool -> IO InMemInFlight
newRecord startedAt clearNo bg = do
  resultVar <- MVar.newEmptyMVar
  wakeVar <- MVar.newEmptyMVar
  pure InMemInFlight {inFlightStartedAt = startedAt, inFlightClearCount = clearNo, inFlightResult = resultVar, inFlightWake = wakeVar, inFlightBackground = bg}

isWoken :: InMemInFlight -> IO Bool
isWoken r = isJust <$> MVar.tryReadMVar r.inFlightWake

hasResult :: InMemInFlight -> IO Bool
hasResult r = isJust <$> MVar.tryReadMVar r.inFlightResult

currentClearCount :: InMemEnv -> IO Int
currentClearCount inMem = (.clearCount) <$> readIORef inMem.inMemHashMap

entryAt :: (Typeable v, ToJSON v) => UTCTime -> Maybe UTCTime -> v -> InMemKeyInfo
entryAt now mbStale v =
  InMemKeyInfo {lastUsed = now, cachedValue = InMemValue v, cacheDataSize = 0, createdAt = now, ttlInSeconds = 60, staleSince = mbStale}

putEntry :: InMemEnv -> Text -> InMemKeyInfo -> IO ()
putEntry inMem k info =
  atomicModifyIORef' inMem.inMemHashMap $ \old ->
    let replaced = maybe 0 (.cacheDataSize) (HM.lookup k old.cache)
     in (old {cache = HM.insert k info old.cache, cacheSize = old.cacheSize - replaced + info.cacheDataSize}, ())

dropEntry :: InMemEnv -> Text -> IO ()
dropEntry inMem k =
  atomicModifyIORef' inMem.inMemHashMap $ \old ->
    let removed = maybe 0 (.cacheDataSize) (HM.lookup k old.cache)
     in (old {cache = HM.delete k old.cache, cacheSize = old.cacheSize - removed}, ())

-- | A value for the key, stale since now: the next read refreshes it in the background.
seedStale :: InMemEnv -> Text -> Int -> IO ()
seedStale inMem k v = getCurrentTime >>= \now -> putEntry inMem k (entryAt now (Just now) v)

inFlightEmpty :: InMemEnv -> IO Bool
inFlightEmpty inMem = HM.null <$> readIORef inMem.inMemInFlight

waitUntil :: NominalDiffTime -> IO Bool -> IO Bool
waitUntil limit cond = go (ceiling (limit * 200) :: Int)
  where
    go n = do
      ok <- cond
      if ok || n <= 0 then pure ok else threadDelay 5000 >> go (n - 1)

toMicrosT :: NominalDiffTime -> Int
toMicrosT d = max 0 (round (d * 1000000))

-- | Block the whole runtime for this long, like a long GC pause.
freezeRuntime :: NominalDiffTime -> IO ()
freezeRuntime d = do
  let chunk = 400000 :: Int
      go left = when (left > 0) $ do
        void (c_usleep (fromIntegral (min chunk left)))
        go (left - chunk)
  go (toMicrosT d)

sleepUntil :: UTCTime -> IO ()
sleepUntil t = getCurrentTime >>= \now -> threadDelay (toMicrosT (diffUTCTime t now))

isAlive :: ThreadId -> IO Bool
isAlive tid =
  Conc.threadStatus tid <&> \case
    Conc.ThreadFinished -> False
    Conc.ThreadDied -> False
    _ -> True

aliveAmong :: [ThreadId] -> IO [ThreadId]
aliveAmong tids = fmap catMaybes . forM tids $ \tid -> isAlive tid <&> \alive -> if alive then Just tid else Nothing

backgroundThreadLabel :: String
backgroundThreadLabel = "euler-Fork:inmem-background-rebuild"

liveBackgroundThreads :: IO Int
liveBackgroundThreads = do
  tids <- ConcSync.listThreads
  flags <- forM tids $ \tid -> do
    lbl <- ConcSync.threadLabel tid
    alive <- isAlive tid
    pure (alive && lbl == Just backgroundThreadLabel)
  pure (DL.length (filter (== True) flags))

-- | Record what reaches GHC's uncaught-exception handler while the action runs.
withUncaughtCapture :: (IORef [String] -> IO a) -> IO a
withUncaughtCapture k = do
  ref <- newIORef []
  old <- Conc.getUncaughtExceptionHandler
  Conc.setUncaughtExceptionHandler (\e -> atomicModifyIORef' ref (\xs -> (displayException e : xs, ())))
  k ref `CE.finally` Conc.setUncaughtExceptionHandler old

-- | A loader that sleeps 30 s after @pre@, and records when and how it was ended.
sleepingLoaderAfter :: IO () -> MVar.MVar (UTCTime, Maybe CE.AsyncException) -> IO Int
sleepingLoaderAfter pre killedVar =
  (pre >> threadDelay 30000000 >> pure 0) `CE.catch` \(e :: SomeException) -> do
    t <- getCurrentTime
    void (MVar.tryPutMVar killedVar (t, fromException e))
    CE.throwIO e

bump :: IORef Int -> IO ()
bump ref = atomicModifyIORef' ref (\c -> (c + 1, ()))

-- | An asynchronous-typed exception a loader can throw by itself: e.g. async's 'AsyncCancelled',
-- which 'wait' rethrows when the awaited thread was cancelled.
data LoaderAsync = LoaderAsync
  deriving (Show)

instance Exception LoaderAsync where
  toException = CE.asyncExceptionToException
  fromException = CE.asyncExceptionFromException

-- | An exception whose message is built from a lazy field: forcing it runs that field.
newtype LazyMessage = LazyMessage Int
  deriving (Show)

instance Exception LazyMessage

-- | An exception whose message, when shown, signals @entered@ and then blocks until @gate@ opens.
slowShowing :: MVar.MVar () -> MVar.MVar () -> LazyMessage
slowShowing entered gate = LazyMessage (unsafePerformIO (MVar.tryPutMVar entered () >> MVar.readMVar gate >> pure 0))
{-# NOINLINE slowShowing #-}

-- | An exception whose 'show' throws.
showThrows :: LazyMessage
showThrows = LazyMessage (CE.throw (CE.ErrorCall "this message cannot be shown"))

-- | Run the action while holding stdout's lock, as another thread in the middle of a long write
-- would: any other thread's write to stdout waits meanwhile.
withStdoutHeld :: IO a -> IO a
withStdoutHeld act = case SIO.stdout of
  HT.FileHandle _ m -> CE.bracket (MVar.takeMVar m) (MVar.putMVar m) (const act)
  HT.DuplexHandle _ _ m -> CE.bracket (MVar.takeMVar m) (MVar.putMVar m) (const act)

-- | A cache env for sweeper tests, with no flow runtime around it.
sweeperEnv :: Bytes -> IO InMemEnv
sweeperEnv maxSize = do
  now <- getCurrentTime
  IM.initInMemGlobals
  cacheRef <- newIORef (IM.defaultInMemCacheInfo now)
  inFlightRef <- newIORef HM.empty
  pure
    InMemEnv
      { enableInMem = True,
        maxInMemSize = maxSize,
        inMemHashMap = cacheRef,
        inMemSidecarEnv = Nothing,
        inMemManagementToken = Nothing,
        inMemServiceName = Nothing,
        inMemSettings = defaultInMemSettings,
        inMemInFlight = inFlightRef
      }

-- | An entry that expired long ago: the next cleanup cycle drops it.
putExpired :: InMemEnv -> Text -> IO ()
putExpired inMem k = do
  now <- getCurrentTime
  let old = addUTCTime (-600) now
  putEntry inMem k InMemKeyInfo {lastUsed = old, cachedValue = InMemValue (0 :: Int), cacheDataSize = 0, createdAt = old, ttlInSeconds = 1, staleSince = Nothing}

-- | An entry the cleanup cycle cannot even look at: reading its TTL throws @e@.
putPoisoned :: Exception e => InMemEnv -> Text -> e -> IO ()
putPoisoned inMem k e = do
  now <- getCurrentTime
  putEntry inMem k InMemKeyInfo {lastUsed = now, cachedValue = InMemValue (0 :: Int), cacheDataSize = 0, createdAt = now, ttlInSeconds = CE.throw e, staleSince = Nothing}

hasKey :: InMemEnv -> Text -> IO Bool
hasKey inMem k = HM.member k . (.cache) <$> readIORef inMem.inMemHashMap

describeThread :: ThreadId -> IO String
describeThread tid = do
  lbl <- ConcSync.threadLabel tid
  st <- Conc.threadStatus tid
  pure (show tid <> " " <> fromMaybe "(no label)" lbl <> " " <> show st)

isBlocked :: ThreadId -> IO Bool
isBlocked tid =
  Conc.threadStatus tid <&> \case
    Conc.ThreadBlocked _ -> True
    _ -> False

-- | Start the sweeper and wait until it blocks in its first sleep.
startSweeper :: InMemEnv -> IO ThreadId
startSweeper inMem = do
  lastApplied <- newIORef Nothing
  tid <- forkIO (IM.inMemCleanupLoop Nothing inMem lastApplied)
  _ <- waitUntil 2 (isBlocked tid)
  pure tid

-- | Throw to the sweeper once it is blocked (between cycles, that is in its sleep).
throwWhenBlocked :: Exception e => ThreadId -> e -> IO ()
throwWhenBlocked sweeper e = waitUntil 2 (isBlocked sweeper) >> CE.throwTo sweeper e

-- | Wake a sleeping sweeper (its sleep's handler swallows this) so it runs a cycle now.
poke :: ThreadId -> IO ()
poke sweeper = throwWhenBlocked sweeper (CE.ErrorCall "poke")

-- | Whether the sweeper is alive and still cycling: an expired entry put now is dropped.
cyclesAgain :: InMemEnv -> ThreadId -> Text -> IO Bool
cyclesAgain inMem sweeper k = do
  putExpired inMem k
  poke sweeper
  dropped <- waitUntil 2 (not <$> hasKey inMem k)
  alive <- isAlive sweeper
  pure (dropped && alive)

stopsSoon :: ThreadId -> IO Bool
stopsSoon tid = waitUntil 1 (not <$> isAlive tid)

survivableExceptions :: [SomeException]
survivableExceptions =
  [ toException (CE.ErrorCall "boom"),
    toException (LoaderFailed 1),
    toException LoaderAsync,
    toException CE.StackOverflow,
    toException CE.HeapOverflow,
    toException CE.UserInterrupt,
    toException CE.BlockedIndefinitelyOnMVar,
    toException CE.BlockedIndefinitelyOnSTM,
    toException CE.AllocationLimitExceeded,
    toException CE.Deadlock,
    toException (CE.AssertionFailed "assertion"),
    toException showThrows,
    toException (Exit.ExitFailure 3)
  ]

------------------------------------------------------------------------------------------------

inMemCacheFinalRoundTests :: TestTree
inMemCacheFinalRoundTests =
  testGroup
    "InMem cache final round"
    [ testGroup
        "A. wake signal"
        [ testClearWakeScope,
          testClearRacingFinish,
          testClearWakesBackgroundStarter
        ],
      testGroup
        "B. waiting"
        [ testLenient "B2a lenient try after 8 clear wakes takes the overtaken rebuild's own value, unstored" EndsWithValue,
          testLenient "B2b lenient waiter whose rebuild fails claims again at once" EndsWithFailure,
          testLenient "B2d lenient waiter whose rebuild never ends takes the key over when the rebuild's lease runs out" NeverEnds,
          testStormLatency
        ],
      testGroup
        "C. background cancel"
        [ testCancelFromClaim,
          testCancelAfterFreeze,
          testSelfFailureNoCancelLog,
          testCancelBeforeFinally,
          testAsyncLoaderException
        ],
      testGroup
        "D. records and the cap"
        [testBusyAndPrune],
      testGroup
        "E. sweeper"
        [ testSweeperSurvives,
          testStopDuringReport,
          testStopDuringReportLog
        ]
    ]

------------------------------------------------------------------------------------------------
-- A. wake signal

testClearWakeScope :: TestTree
testClearWakeScope =
  testCase "A1 a clear wakes only earlier records of matching keys (superseded too) and never fills a result" $
    withCache singleFlightOn $ \inMem _ -> do
      clearNow inMem (Just "warm-up")
      now <- getCurrentTime
      c <- currentClearCount inMem
      itemOld <- newRecord now c False
      itemSup <- newRecord now c True
      otherOld <- newRecord now c False
      -- Registered between the clear being applied and its scan of the records.
      itemAfter <- newRecord now (c + 1) False
      suffixOnly <- newRecord now c True
      writeIORef inMem.inMemInFlight $
        HM.fromList
          [ (itemKey, itemOld),
            (IM.supersededKey itemKey, itemSup),
            ("other:keyInt", otherOld),
            ("svc:item:twoInt", itemAfter),
            (IM.supersededKey "abcInt", suffixOnly)
          ]
      let records :: [(String, InMemInFlight)]
          records = [("itemOld", itemOld), ("itemSup", itemSup), ("otherOld", otherOld), ("itemAfter", itemAfter), ("suffixOnly", suffixOnly)]
          wokenNames = fmap (map fst) . filterM' (isWoken . snd) $ records
      clearNow inMem (Just "svc:item")
      afterItem <- wokenNames
      afterItem @?= ["itemOld", "itemSup"]
      -- The superseded suffix is stripped before matching: a clear for its text matches nothing.
      clearNow inMem (Just "superseded")
      clearNow inMem (Just "\0")
      afterSuffix <- wokenNames
      afterSuffix @?= ["itemOld", "itemSup"]
      clearNow inMem Nothing
      afterAll <- wokenNames
      afterAll @?= map fst records
      results <- mapM (hasResult . snd) records
      assertEqual "a clear filled an inFlightResult" (map (const False) records) results
  where
    filterM' p = fmap catMaybes . mapM (\x -> p x <&> \keep -> if keep then Just x else Nothing)

testClearRacingFinish :: TestTree
testClearRacingFinish =
  testCase "A2 a clear racing finishRebuild strands no waiter and starts at most one extra rebuild (100 rounds)" $
    withCache singleFlightOn {rebuildWaitLimit = 3} $ \inMem run -> do
      problems <- newIORef ([] :: [String])
      forM_ [1 .. 100 :: Int] $ \i -> do
        let path = ["svc", "race", show i]
        (counter, gateRef, gate) <- newLoaderState
        (_, claimer) <- spawnIO (readPath run path 60 (gatedLoader counter gateRef Nothing))
        threadDelay 2000
        waiters <- replicateM 3 (snd <$> spawnIO (readPath run path 60 (gatedLoader counter gateRef Nothing)))
        threadDelay 2000
        openGate <- MVar.newMVar ()
        writeIORef gateRef openGate
        spins <- Random.randomRIO (0, 4 :: Int)
        clearFirst <- Random.randomRIO (False, True)
        let spin = replicateM_ spins Conc.yield
            clearIt = clearNow inMem (Just ("svc:race:" <> show i))
        raceAt <- getCurrentTime
        if clearFirst then clearIt >> spin >> MVar.putMVar gate () else MVar.putMVar gate () >> spin >> clearIt
        outcomes <- forM (claimer : waiters) $ \var -> Timeout.timeout 2000000 (MVar.readMVar var)
        doneAt <- getCurrentTime
        loads <- readIORef counter
        left <- HM.member (keyOf path) <$> readIORef inMem.inMemInFlight
        let stranded = DL.length (filter isNothing outcomes)
            failed = DL.length [() | Just (Left _) <- outcomes]
            took = diffUTCTime doneAt raceAt
        when (stranded > 0 || failed > 0 || loads > 2 || left || took > 1) $
          atomicModifyIORef' problems $ \ps ->
            (("round " <> show i <> ": stranded " <> show stranded <> ", failed " <> show failed <> ", loads " <> show loads <> ", record left " <> show left <> ", took " <> show took) : ps, ())
      ps <- readIORef problems
      assertEqual "rounds with a stranded or slow waiter, a failure, a second extra rebuild, or a record left" [] (reverse ps)

-- | The read that started a background rebuild waits up to backgroundRefreshWait (2 s here); a
-- clear wakes it at once, and the overtaken rebuild's result is not stored.
testClearWakesBackgroundStarter :: TestTree
testClearWakesBackgroundStarter =
  testCase "A3 a clear wakes the read waiting on the background rebuild it started; the overtaken result is not stored" $
    withCache backgroundOn {backgroundRefreshWait = 2} $ \inMem run -> do
      seedStale inMem listKey 5
      gate <- MVar.newEmptyMVar
      started <- MVar.newEmptyMVar
      (_, starter) <- spawnIO (readList run (liftIO (MVar.tryPutMVar started () >> MVar.readMVar gate >> pure 9)))
      _ <- Timeout.timeout 2000000 (MVar.readMVar started)
      threadDelay 200000
      waitingBeforeClear <- stillRunning starter
      clearedAt <- getCurrentTime
      clearNow inMem (Just "svc:list")
      result <- awaitWithin 3 starter
      backAt <- getCurrentTime
      MVar.putMVar gate ()
      released <- waitUntil 1 (inFlightEmpty inMem)
      entry <- cachedEntry inMem listKey
      assertBool "the starting read was not waiting before the clear" waitingBeforeClear
      either (\e -> assertFailure ("the starting read failed: " <> displayException e)) (@?= 5) result
      let took = diffUTCTime backAt clearedAt
      assertBool ("the starting read returned " <> show took <> " after the clear; it should be woken at once") (took < 0.3)
      assertBool "the overtaken rebuild's record was not released" released
      (cachedInt entry, isJust (entry >>= (.staleSince))) @?= (Just 5, True)

------------------------------------------------------------------------------------------------
-- B. waiting

data LenientEnd = EndsWithValue | EndsWithFailure | NeverEnds
  deriving (Eq)

-- | Drive one request through 'IM.maxClearWakes' clear wakes and the clear that sends it to its
-- lenient try, then clear once more so it waits for the last rebuild's own value. The test
-- thread registers every rebuild the request waits on, right after each clear and before the
-- request runs again, so the request never claims one itself.
testLenient :: String -> LenientEnd -> TestTree
testLenient name ending =
  testCase name $
    withCache singleFlightOn {rebuildWaitLimit = if ending == NeverEnds then 1 else 5} $ \inMem run -> do
      ownLoads <- newIORef (0 :: Int)
      gate <- MVar.newEmptyMVar
      r0 <- claimSync inMem run itemKey
      arrivedAt <- getCurrentTime
      (_, waiter) <- spawnIO (readItem run (liftIO (bump ownLoads) >> pure 7))
      threadDelay 30000
      lastRef <- newIORef r0
      rebuildRef <- newIORef Nothing
      forM_ [1 .. IM.maxClearWakes + 1] $ \i -> do
        previous <- readIORef lastRef
        -- What 'IM.clearInMem' does (apply the clear, then wake the records it overtook), with
        -- the next rebuild registered in between, so the woken request cannot claim it first.
        clearLocally inMem (Just "svc:item")
        r <- claimSync inMem run itemKey
        writeIORef lastRef r
        when (i == IM.maxClearWakes + 1 && ending /= NeverEnds) $ do
          let loader = liftIO $ do
                MVar.readMVar gate
                when (ending == EndsWithFailure) $ CE.throwIO (LoaderFailed 99)
                pure (99 :: Int)
          spawned <- spawnIO (run (IM.runRebuild inMem itemKey 60 loader r "sync"))
          writeIORef rebuildRef (Just spawned)
        void (MVar.tryPutMVar previous.inFlightWake ())
        threadDelay 30000
      loadsBeforeLenient <- readIORef ownLoads
      -- On its lenient try: a clear now must not send it to claim again.
      clearNow inMem (Just "svc:item")
      threadDelay 50000
      waitingAfterClear <- stillRunning waiter
      loadsAfterClear <- readIORef ownLoads
      endedAt <- getCurrentTime
      mbRebuild <- readIORef rebuildRef
      case (ending, mbRebuild) of
        (NeverEnds, _) -> pure ()
        _ -> MVar.putMVar gate ()
      result <- awaitWithin 5 waiter
      returnedAt <- getCurrentTime
      stored <- cachedInt <$> cachedEntry inMem itemKey
      loadsAtEnd <- readIORef ownLoads
      left <- HM.lookup itemKey <$> readIORef inMem.inMemInFlight
      assertEqual "the request built its own value during its clear wakes" 0 loadsBeforeLenient
      assertBool "the request stopped waiting at the clear on its lenient try" waitingAfterClear
      assertEqual "the request claimed again at the clear on its lenient try" 0 loadsAfterClear
      let took = diffUTCTime returnedAt endedAt
          sinceArrival = diffUTCTime returnedAt arrivedAt
      case ending of
        EndsWithValue -> do
          either (\e -> assertFailure ("request failed: " <> displayException e)) (@?= 99) result
          assertEqual "the request ran its loader" 0 loadsAtEnd
          assertEqual "the overtaken value was stored" Nothing stored
          assertBool ("took " <> show took <> " after the value landed") (took < 0.5)
        NeverEnds -> do
          either (\e -> assertFailure ("request failed: " <> displayException e)) (@?= 7) result
          assertEqual "loads of its own" 1 loadsAtEnd
          -- The rebuild's lease (1 s from its start, just after the request arrived) ran out: the
          -- request took the key over with its own load.
          assertBool ("returned " <> show sinceArrival <> " after it arrived; lease 1 s") (sinceArrival >= 0.9 && sinceArrival < 1.6)
        _ -> do
          either (\e -> assertFailure ("request failed: " <> displayException e)) (@?= 7) result
          assertEqual "loads of its own" 1 loadsAtEnd
          assertBool ("took " <> show took <> " after the rebuild ended") (took < 0.5)
      -- A takeover replaces the never-ending rebuild's record and drops its own when done.
      assertBool "a rebuild record was left for the key" (isNothing left)

-- | Single-flight key under a storm: a clear every tick (10 ms in the non-threaded RTS), a request
-- arriving every tick, 150 requests, each load taking 200 ms.
data Storm = Storm
  { stormLatencies :: [NominalDiffTime],
    stormOutcomes :: [(ThreadId, Either SomeException Int)],
    stormFailedRunsBy :: HM.HashMap Int ThreadId,
    stormKilled :: Int,
    stormRecordsLeft :: Bool
  }

runStorm :: Int -> Int -> IO Storm
runStorm failPercent killPercent =
  withCache singleFlightOn {rebuildWaitLimit = 0.5} $ \inMem run -> do
    tickets <- newIORef (0 :: Int)
    failedBy <- newIORef HM.empty
    let loader = liftIO $ do
          n <- atomicModifyIORef' tickets (\c -> (c + 1, c + 1))
          roll <- Random.randomRIO (0, 99 :: Int)
          me <- Conc.myThreadId
          threadDelay 200000
          when (roll < failPercent) $ do
            atomicModifyIORef' failedBy (\m -> (HM.insert n me m, ()))
            CE.throwIO (LoaderFailed n)
          pure n
    stop <- newIORef False
    _ <-
      forkIO $
        let go = do
              done <- readIORef stop
              unless done $ clearNow inMem (Just "svc:storm") >> threadDelay 4000 >> go
         in go
    killedCount <- newIORef (0 :: Int)
    requests <- forM [1 .. 150 :: Int] $ \_ -> do
      latency <- MVar.newEmptyMVar
      (tid, var) <- spawnIO $ do
        t0 <- getCurrentTime
        v <- readPath run ["svc", "storm"] 60 loader
        t1 <- getCurrentTime
        void (MVar.tryPutMVar latency (diffUTCTime t1 t0))
        pure v
      roll <- Random.randomRIO (0, 99 :: Int)
      when (roll < killPercent) $
        void . forkIO $ do
          d <- Random.randomRIO (0, 50000)
          threadDelay d
          killThread tid
          bump killedCount
      threadDelay 3000
      pure (tid, var, latency)
    writeIORef stop True
    outcomes <- forM requests $ \(tid, var, _) -> (tid,) <$> awaitWithin 20 var
    latencies <- catMaybes <$> mapM (\(_, _, l) -> MVar.tryReadMVar l) requests
    _ <- waitUntil 2 (inFlightEmpty inMem)
    left <- not <$> inFlightEmpty inMem
    Storm latencies outcomes <$> readIORef failedBy <*> readIORef killedCount <*> pure left

testStormLatency :: TestTree
testStormLatency =
  testCase "B5a storm of clears, failures and kills: every request ends in bounded time, failures reach only their loader's request, no record left" $ do
    storm <- runStorm 15 10
    let bound = 3 * 0.5 + 0.2 + 1.0 :: NominalDiffTime
        worst = if null storm.stormLatencies then 0 else DL.maximum storm.stormLatencies
        misrouted =
          [ (n, tid)
            | (tid, Left e) <- storm.stormOutcomes,
              Just (LoaderFailed n) <- [fromException e],
              HM.lookup n storm.stormFailedRunsBy /= Just tid
          ]
        strange =
          [ displayException e
            | (_, Left e) <- storm.stormOutcomes,
              isNothing (fromException e :: Maybe LoaderFailed),
              (fromException e :: Maybe CE.AsyncException) /= Just CE.ThreadKilled
          ]
    assertBool ("slowest request " <> show worst <> " > " <> show bound <> " (" <> show storm.stormKilled <> " requests killed)") (worst <= bound)
    assertEqual "requests that got another request's loader failure" [] (map fst misrouted)
    assertEqual "requests that ended with an unexpected exception" [] strange
    assertBool "records left after the storm" (not storm.stormRecordsLeft)

------------------------------------------------------------------------------------------------
-- C. background cancel

-- | maxAge 0.6 s, pruneAge 1.2 s.
cancelSettings :: InMemSettings
cancelSettings = backgroundOn {rebuildWaitLimit = 0.1, maxStale = 0.3, backgroundRefreshWait = 0}

cancelLineFor :: InMemSettings -> Text
cancelLineFor settings = "in-mem background rebuild of " <> listKey <> " cancelled after " <> show (inFlightMaxAge settings) <> ", counted from its claim"

testCancelFromClaim :: TestTree
testCancelFromClaim =
  testCase "C1 cancel at claim + inFlightMaxAge: logged once; record, slot and timer released; nothing uncaught" $ do
    let maxAge = inFlightMaxAge cancelSettings
    (outcome, logs) <- withLoggedCache cancelSettings $ \inMem run -> withUncaughtCapture $ \uncaught -> do
      seedStale inMem listKey 1
      killedVar <- MVar.newEmptyMVar
      threadsBefore <- ConcSync.listThreads
      claimedAt <- getCurrentTime
      served <- readList run (liftIO (sleepingLoaderAfter (pure ()) killedVar))
      killed <- Timeout.timeout 3000000 (MVar.readMVar killedVar)
      released <- waitUntil 1 (inFlightEmpty inMem)
      threadDelay 50000
      slots <- backgroundRunning inMem
      threadsAfter <- ConcSync.listThreads
      -- fast-logger starts its flusher thread at the first write to the log file: the test's logger.
      leftover <- aliveAmong (threadsAfter DL.\\ threadsBefore) >>= mapM describeThread <&> filter (not . ("FastLogger" `DL.isInfixOf`))
      errs <- readIORef uncaught
      pure (served, claimedAt, killed, released, slots, leftover, errs)
    let (served, claimedAt, killed, released, slots, leftover, errs) = outcome
    served @?= 1
    case killed of
      Nothing -> assertFailure "the background loader was never cancelled"
      Just (killedAt, how) -> do
        how @?= Just CE.ThreadKilled
        let elapsed = diffUTCTime killedAt claimedAt
        assertBool ("cancelled " <> show elapsed <> " after the claim; expected " <> show maxAge) (elapsed >= maxAge - 0.01 && elapsed <= maxAge + 0.25)
    assertBool "record released" released
    assertEqual "slots held" 0 slots
    assertEqual "threads started by the read still alive (rebuild or timer)" [] leftover
    assertEqual "reached GHC's uncaught-exception handler" [] errs
    assertEqual "cancel log lines" 1 (T.count (cancelLineFor cancelSettings) logs)

-- | maxAge 0.2 s.
lateSettings :: InMemSettings
lateSettings = backgroundOn {rebuildWaitLimit = 0.05, maxStale = 0.1, backgroundRefreshWait = 0}

testCancelAfterFreeze :: TestTree
testCancelAfterFreeze =
  testCase "C2 runtime frozen past claim + inFlightMaxAge (late thread start or GC pause): cancelled as soon as it resumes" $
    withCache lateSettings $ \inMem run -> do
      let maxAge = inFlightMaxAge lateSettings
          freezeFor = 0.35
      rows <- forM [1 .. 8 :: Int] $ \i -> do
        seedStale inMem listKey i
        killedVar <- MVar.newEmptyMVar
        resumedVar <- MVar.newEmptyMVar
        startedVar <- MVar.newEmptyMVar
        let freezeInLoader = even i
            markResumed = getCurrentTime >>= void . MVar.tryPutMVar resumedVar
            pre = void (MVar.tryPutMVar startedVar ()) >> when freezeInLoader (freezeRuntime freezeFor >> markResumed)
        claimedAt <- getCurrentTime
        _ <- readList run (liftIO (sleepingLoaderAfter pre killedVar))
        unless freezeInLoader (freezeRuntime freezeFor >> markResumed)
        released <- waitUntil 3 (inFlightEmpty inMem)
        started <- isJust <$> MVar.tryReadMVar startedVar
        killed <- if started then Timeout.timeout 3000000 (MVar.readMVar killedVar) else pure Nothing
        mbResumed <- MVar.tryReadMVar resumedVar
        pure (i, freezeInLoader, claimedAt, mbResumed, started, killed, released)
      let problems :: [String]
          problems =
            [ "round " <> show i <> (if inLoader then " (frozen in the loader)" else " (frozen after the read)") <> ": " <> what
              | (i, inLoader, claimedAt, mbResumed, started, killed, released) <- rows,
                what <- case killed of
                  -- Spec after this round: a rebuild whose deadline passed before its loader
                  -- began is cancelled before the loader runs. That is on time too, as long as
                  -- its record is released.
                  Nothing -> ["never cancelled" | started] <> ["record left" | not released]
                  Just (killedAt, _) ->
                    let resumedAt = fromMaybe killedAt mbResumed
                        late = diffUTCTime killedAt resumedAt
                        early = diffUTCTime killedAt claimedAt
                     in ["cancelled " <> show late <> " after the runtime resumed (claim + maxAge had passed)" | late > 0.12]
                          <> ["cancelled " <> show early <> " after the claim, before maxAge " <> show maxAge | early < maxAge - 0.01]
                          <> ["record left" | not released]
            ]
      assertEqual "late cancels" [] problems

-- | maxAge 0.1 s.
selfFailSettings :: InMemSettings
selfFailSettings = backgroundOn {rebuildWaitLimit = 0.02, maxStale = 0.05, backgroundRefreshWait = 0}

testSelfFailureNoCancelLog :: TestTree
testSelfFailureNoCancelLog =
  testCase "C3 a loader failing by itself as the timer fires logs no cancel; one held past the deadline then failing logs only its failure" $ do
    let maxAge = inFlightMaxAge selfFailSettings
        rounds = 16 :: Int
    ((timerKills, released), logs) <- withLoggedCache selfFailSettings $ \inMem run -> do
      killedCount <- newIORef (0 :: Int)
      let failAt deadline =
            (sleepUntil deadline >> CE.throwIO (LoaderFailed 0)) `CE.catch` \(e :: SomeException) -> do
              when (fromException e == Just CE.ThreadKilled) $ bump killedCount
              CE.throwIO e
      forM_ [1 .. rounds] $ \i -> do
        seedStale inMem listKey i
        offsetMs <- Random.randomRIO (-3, 3 :: Int)
        claimedAt <- getCurrentTime
        let deadline = addUTCTime (maxAge + fromIntegral offsetMs / 1000) claimedAt
        _ <- readList run (liftIO (failAt deadline))
        ok <- waitUntil 1 (inFlightEmpty inMem)
        unless ok $ assertFailure ("round " <> show i <> ": record left")
      seedStale inMem listKey 100
      claimedAt <- getCurrentTime
      let deadline = addUTCTime (maxAge + 0.03) claimedAt
      _ <- readList run (liftIO (CE.uninterruptibleMask_ (sleepUntil deadline >> CE.throwIO (LoaderFailed 100))))
      ok <- waitUntil 1 (inFlightEmpty inMem)
      threadDelay 50000
      (,ok) <$> readIORef killedCount
    let cancelLine = "in-mem background rebuild of " <> listKey <> " cancelled after"
        failLine = "in-mem background rebuild failed for " <> listKey <> ": LoaderFailed"
    assertBool "record left by the held loader" released
    assertEqual "cancel log lines vs loaders the timer's ThreadKilled ended" timerKills (T.count cancelLine logs)
    assertEqual "failure log lines (each self-failure, and the held loader's)" (rounds - timerKills + 1) (T.count failLine logs)

-- | Under @-threaded@, a background thread that starts with no time left (limit 0) gets a timer
-- whose 'threadDelay' 0 returns at once on another capability, so its ThreadKilled can arrive
-- before the rebuild thread has gone on from where it yielded after forking the timer. The
-- non-threaded RTS rounds 'threadDelay' 0 up to the next tick, so here a hunter thread plays
-- that timer: it throws the same ThreadKilled the moment it sees the timer thread exist.
testCancelBeforeFinally :: TestTree
testCancelBeforeFinally =
  testCase "C5 a timer that fires as soon as it exists (a late start under -threaded) leaves no record or slot behind (40 rounds)" $
    withCache lateSettings $ \inMem run -> do
      leaks <- newIORef ([] :: [Int])
      strikes <- newIORef (0 :: Int)
      earlyStrikes <- newIORef (0 :: Int)
      forM_ [1 .. 40 :: Int] $ \i -> do
        seedStale inMem listKey i
        loaderStarted <- newIORef False
        threadsBefore <- ConcSync.listThreads
        hunterDone <- MVar.newEmptyMVar
        let onStrike = do
              bump strikes
              started <- readIORef loaderStarted
              unless started $ bump earlyStrikes
        _ <- forkIO $ hunt threadsBefore onStrike (2000 :: Int) >> MVar.putMVar hunterDone ()
        _ <- readList run (liftIO (writeIORef loaderStarted True >> threadDelay 30000000 >> pure 0))
        -- No 'Timeout.timeout' here: it forks a thread the hunter could take for the timer.
        MVar.takeMVar hunterDone
        _ <- waitUntil 1 ((== 0) <$> liveBackgroundThreads)
        clean <- waitUntil 0.3 (inFlightEmpty inMem)
        unless clean $ do
          atomicModifyIORef' leaks (\ls -> (i : ls, ()))
          writeIORef inMem.inMemInFlight HM.empty
      leaked <- reverse <$> readIORef leaks
      struck <- readIORef strikes
      early <- readIORef earlyStrikes
      SIO.hPutStrLn SIO.stderr ("C5: timer struck " <> show struck <> " times, " <> show early <> " before the loader started; " <> show (DL.length leaked) <> " records left")
      assertEqual ("rounds whose record (and slot) outlived the rebuild thread; struck " <> show struck <> ", " <> show early <> " before the loader started") [] leaked
  where
    hunt :: [ThreadId] -> IO () -> Int -> IO ()
    hunt before onStrike tries
      | tries <= 0 = pure ()
      | otherwise = do
        Conc.yield
        now <- ConcSync.listThreads
        let fresh = now DL.\\ before
        labelled <- forM fresh $ \tid -> (tid,) <$> ConcSync.threadLabel tid
        alive <- aliveAmong fresh
        case [tid | (tid, Just lbl) <- labelled, lbl == backgroundThreadLabel, tid `elem` alive] of
          bg : _
            | any (\(tid, lbl) -> isNothing lbl && tid > bg && tid `elem` alive) labelled -> do
              onStrike
              CE.throwTo bg CE.ThreadKilled
          _ -> hunt before onStrike (tries - 1)

testAsyncLoaderException :: TestTree
testAsyncLoaderException =
  testCase "C4 a background loader that throws an asynchronous-typed exception: nothing reaches GHC's uncaught-exception handler" $
    withCache backgroundOn {backgroundRefreshWait = 0} $ \inMem run -> withUncaughtCapture $ \uncaught -> do
      seedStale inMem listKey 1
      served <- readList run (liftIO (CE.throwIO LoaderAsync))
      released <- waitUntil 1 (inFlightEmpty inMem)
      threadDelay 100000
      errs <- readIORef uncaught
      served @?= 1
      assertBool "record released" released
      assertEqual "reached GHC's uncaught-exception handler" [] errs

------------------------------------------------------------------------------------------------
-- D. records and the cap

-- | aliveFor (background) 0.2 s, maxAge 0.4 s, pruneAge 0.8 s.
pruneSettings :: InMemSettings
pruneSettings = backgroundOn {rebuildWaitLimit = 0.1, maxStale = 0.2, maxBackgroundRebuilds = 4}

testBusyAndPrune :: TestTree
testBusyAndPrune =
  testCase "D1 a background claim is Busy until the record or its superseded one reaches inFlightPruneAge; the sweeper prunes at the same age" $
    withCache pruneSettings $ \inMem run -> do
      clearNow inMem (Just "svc:list")
      let s = pruneSettings
          aliveBg = max s.rebuildWaitLimit s.maxStale
          claimBg = run (IM.claimRebuild inMem listKey aliveBg (Just s.maxBackgroundRebuilds))
          claimSyncNow = run (IM.claimRebuild inMem listKey s.rebuildWaitLimit Nothing)
          prune = inFlightPruneAge s
      c <- currentClearCount inMem
      let caseWith label place age cleared isSync expected = do
            now <- getCurrentTime
            r <- newRecord (addUTCTime (negate age) now) (if cleared then c - 1 else c) True
            writeIORef inMem.inMemInFlight (HM.singleton (place listKey) r)
            got <- if isSync then claimSyncNow else claimBg
            slots <- backgroundRunning inMem
            pure (label, claimName got, expected, slots)
      rows <-
        sequence
          [ caseWith "young live record" identity' 0.1 False False ("Joined", 1),
            caseWith "record past aliveFor" identity' 0.3 False False ("Busy", 1),
            caseWith "record just under pruneAge" identity' (prune - 0.05) False False ("Busy", 1),
            caseWith "young record a clear overtook" identity' 0.1 True False ("Busy", 1),
            caseWith "record just over pruneAge" identity' (prune + 0.05) False False ("Claimed", 2),
            caseWith "superseded record just under pruneAge" IM.supersededKey (prune - 0.05) False False ("Busy", 1),
            caseWith "superseded record just over pruneAge" IM.supersededKey (prune + 0.05) False False ("Claimed", 2),
            caseWith "sync takeover of a background record" identity' 0.15 False True ("Claimed", 1)
          ]
      forM_ rows $ \(label, got, (expected, expectedSlots), slots) -> do
        assertEqual (label <> ": claim") expected got
        assertEqual (label <> ": background slots held after") expectedSlots slots
      -- The sync takeover left the background record under supersededKey.
      superseded <- HM.member (IM.supersededKey listKey) <$> readIORef inMem.inMemInFlight
      assertBool "the sync takeover dropped the background record instead of keeping it superseded" superseded
      now <- getCurrentTime
      underRec <- newRecord (addUTCTime (negate (prune - 0.05)) now) c True
      overRec <- newRecord (addUTCTime (negate (prune + 0.05)) now) c True
      writeIORef inMem.inMemInFlight (HM.fromList [("svc:list:underInt", underRec), ("svc:list:overInt", overRec)])
      lastApplied <- newIORef Nothing
      IM.inMemCleanupCycle Nothing inMem lastApplied
      kept <- HM.keys <$> readIORef inMem.inMemInFlight
      kept @?= ["svc:list:underInt"]
  where
    identity' :: Text -> Text
    identity' k = k

------------------------------------------------------------------------------------------------
-- E. sweeper

testSweeperSurvives :: TestTree
testSweeperSurvives =
  testCase "E3 inMemCleanupLoop survives every non-stop exception in the sleep and the error report, and a storm of them; one ThreadKilled stops it" $ do
    inMem <- sweeperEnv 1000000
    sweeper <- startSweeper inMem
    problems <- newIORef ([] :: [String])
    let noteProblem msg = atomicModifyIORef' problems (\ps -> (msg : ps, ()))
        check label = do
          ok <- cyclesAgain inMem sweeper ("check-" <> toText label)
          unless ok $ noteProblem label
    check "start"
    forM_ (zip [1 :: Int ..] survivableExceptions) $ \(i, e) -> do
      described <- toString <$> IM.describeException e
      let label phase = phase <> " #" <> show i <> " " <> described
      -- In the sleep.
      putExpired inMem "sleep-probe"
      throwWhenBlocked sweeper e
      okSleep <- waitUntil 2 (not <$> hasKey inMem "sleep-probe")
      aliveSleep <- isAlive sweeper
      unless (okSleep && aliveSleep) $ noteProblem (label "sleep")
      -- In the error report.
      reportEntered <- MVar.newEmptyMVar
      reportGate <- MVar.newEmptyMVar
      putPoisoned inMem "poisoned" (slowShowing reportEntered reportGate)
      poke sweeper
      inReport <- Timeout.timeout 2000000 (MVar.takeMVar reportEntered)
      when (isJust inReport) $ CE.throwTo sweeper e
      void (MVar.tryPutMVar reportGate ())
      dropEntry inMem "poisoned"
      unless (isJust inReport) $ noteProblem (label "report not reached")
      check (label "after report")
    -- A storm at random moments.
    stormDone <- newIORef False
    _ <-
      forkIO $
        let go = readIORef stormDone >>= \done -> unless done (putExpired inMem "churn" >> threadDelay 1000 >> go)
         in go
    forM_ [1 .. 300 :: Int] $ \_ -> do
      i <- Random.randomRIO (0, DL.length survivableExceptions - 1)
      CE.throwTo sweeper (survivableExceptions DL.!! i)
      Random.randomRIO (0, 2000) >>= threadDelay
    writeIORef stormDone True
    check "after the storm"
    ps <- readIORef problems
    assertEqual "phases after which the sweeper was dead or not cycling" [] (reverse ps)
    killThread sweeper
    stopped <- stopsSoon sweeper
    assertBool "ThreadKilled in the sleep did not stop it" stopped

testStopDuringReport :: TestTree
testStopDuringReport =
  testCase "E6 a ThreadKilled during the cycle's error report stops the loop" $ do
    inMem <- sweeperEnv 1000000
    entered <- MVar.newEmptyMVar
    gate <- MVar.newEmptyMVar
    putPoisoned inMem "poisoned" (slowShowing entered gate)
    lastApplied <- newIORef Nothing
    (sweeper, ended) <- spawnIO (IM.inMemCleanupLoop Nothing inMem lastApplied)
    reached <- Timeout.timeout 3000000 (MVar.takeMVar entered)
    assertBool "the report was never reached" (isJust reached)
    killThread sweeper
    void (MVar.tryPutMVar gate ())
    outcome <- Timeout.timeout 1000000 (MVar.readMVar ended)
    when (isNothing outcome) $ killThread sweeper
    case outcome of
      Just (Left e) | (fromException e :: Maybe CE.AsyncException) == Just CE.ThreadKilled -> pure ()
      Just other -> assertFailure ("the loop ended with " <> either displayException (const "()") other)
      Nothing -> assertFailure "the stop request was swallowed: the sweeper is still alive (sleeping 60 s)"

testStopDuringReportLog :: TestTree
testStopDuringReportLog =
  testCase "E6b a ThreadKilled while the sweeper waits on a busy stdout to report a failed cycle stops the loop" $ do
    inMem <- sweeperEnv 1000000
    putPoisoned inMem "poisoned" (CE.ErrorCall "cycle fails")
    lastApplied <- newIORef Nothing
    (sweeper, ended, blockedOnStdout) <- withStdoutHeld $ do
      (tid, var) <- spawnIO (IM.inMemCleanupLoop Nothing inMem lastApplied)
      blocked <- waitUntil 2 (isBlocked tid)
      killThread tid
      pure (tid, var, blocked)
    assertBool "the sweeper never waited on stdout" blockedOnStdout
    outcome <- Timeout.timeout 1000000 (MVar.readMVar ended)
    when (isNothing outcome) $ killThread sweeper
    case outcome of
      Just (Left e) | (fromException e :: Maybe CE.AsyncException) == Just CE.ThreadKilled -> pure ()
      Just other -> assertFailure ("the loop ended with " <> either displayException (const "()") other)
      Nothing -> assertFailure "the stop request was swallowed: the sweeper is still alive (sleeping 60 s)"
