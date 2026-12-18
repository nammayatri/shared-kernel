{-
  Copyright 2022-23, Juspay India Pvt Ltd

  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program is

  distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS

  FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of the GNU Affero

  General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module InMemCache (inMemCacheTests) where

import qualified Control.Concurrent.MVar as MVar
import qualified Data.HashMap.Strict as HM
import Data.List ((!!))
import qualified Data.List as DL
import Data.Time (UTCTime (..), addUTCTime, diffUTCTime, fromGregorian, getCurrentTime)
import Data.Typeable (cast)
import EulerHS.Prelude
import qualified EulerHS.Runtime as R
import qualified Kernel.Storage.InMem as IM
import qualified Kernel.Streaming.Kafka.Producer.Types as Kafka
import qualified Kernel.Tools.Metrics.CoreMetrics.Types as Metrics
import Kernel.Types.Flow (FlowR, runFlowR)
import Kernel.Types.InMemEnv
import Kernel.Types.Logging (LogLevel (..), LoggerConfig (..))
import qualified Kernel.Utils.IOLogging as IOLogging
import qualified System.Timeout as Timeout
import Test.Tasty
import Test.Tasty.HUnit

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

-- | A cache with the given settings, and a way to run flows against it.
withCache :: InMemSettings -> (InMemEnv -> (forall a. FlowR TestEnv a -> IO a) -> IO b) -> IO b
withCache settings k =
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

singleFlightOn :: InMemSettings
singleFlightOn = defaultInMemSettings {singleFlight = True}

-- | "svc:list" refreshed in the background. Single-flight stays off, to show listed keys get it anyway.
backgroundOn :: InMemSettings
backgroundOn = defaultInMemSettings {backgroundRefreshKeys = ["svc:list"], backgroundRefreshWait = 0.05, maxStale = 30}

-- | A loader that counts its runs, waits for the gate open at the time it starts, and fails on
-- the given run. Swap the gate to hold back later runs.
gatedLoader :: IORef Int -> IORef (MVar.MVar ()) -> Maybe Int -> FlowR TestEnv Int
gatedLoader counter gateRef failOnRun = liftIO $ do
  n <- atomicModifyIORef' counter (\c -> (c + 1, c + 1))
  gate <- readIORef gateRef
  MVar.readMVar gate
  when (Just n == failOnRun) $ throwM (LoaderFailed n)
  pure n

openGate :: IO (MVar.MVar ())
openGate = MVar.newMVar ()

closedGate :: IO (MVar.MVar ())
closedGate = MVar.newEmptyMVar

-- | A counter and a closed gate.
newLoaderState :: IO (IORef Int, IORef (MVar.MVar ()), MVar.MVar ())
newLoaderState = do
  counter <- newIORef 0
  gate <- closedGate
  gateRef <- newIORef gate
  pure (counter, gateRef, gate)

spawn :: IO a -> IO (ThreadId, MVar.MVar (Either SomeException a))
spawn action = do
  resultVar <- MVar.newEmptyMVar
  tid <- forkIO $ try action >>= MVar.putMVar resultVar
  pure (tid, resultVar)

awaitResult :: MVar.MVar (Either SomeException a) -> IO (Either SomeException a)
awaitResult resultVar =
  Timeout.timeout (20 * 1000000) (MVar.takeMVar resultVar)
    >>= maybe (assertFailure "a request never finished") pure

awaitValue :: MVar.MVar (Either SomeException Int) -> IO Int
awaitValue resultVar = awaitResult resultVar >>= either (\e -> assertFailure ("request failed: " <> show e)) pure

stillRunning :: MVar.MVar a -> IO Bool
stillRunning = fmap isNothing . MVar.tryReadMVar

-- | Let spawned requests reach their wait.
settle :: IO ()
settle = threadDelay 300000

clearLocally :: InMemEnv -> Maybe Text -> IO ()
clearLocally inMem mbInfix = do
  now <- getCurrentTime
  atomicModifyIORef' inMem.inMemHashMap (\old -> (applyInMemClear inMem.inMemSettings now mbInfix old, ()))

cachedEntry :: InMemEnv -> Text -> IO (Maybe InMemKeyInfo)
cachedEntry inMem key = HM.lookup key . (.cache) <$> readIORef inMem.inMemHashMap

isStale :: Maybe InMemKeyInfo -> Bool
isStale = maybe False (isJust . (.staleSince))

-- | Background rebuilds holding a slot: the in-flight records marked background.
backgroundRunning :: InMemEnv -> IO Int
backgroundRunning inMem = HM.size . HM.filter (.inFlightBackground) <$> readIORef inMem.inMemInFlight

cachedInt :: Maybe InMemKeyInfo -> Maybe Int
cachedInt mbEntry = mbEntry >>= \keyInfo -> case keyInfo.cachedValue of InMemValue a -> cast a

-- | The cache key 'withInMemCache' builds for ["svc", "list"] and an Int result.
listKey :: Text
listKey = "svc:listInt"

inMemCacheTests :: TestTree
inMemCacheTests =
  testGroup
    "InMem cache"
    [ testGroup
        "applyInMemClear / clearedSince"
        [clearDropsMatchingKeys, clearMarksListedKeysStale, fullClearDropsEverything, clearedSinceRules],
      testGroup "defaults (all settings off)" [defaultTtlIsExact],
      testGroup
        "single-flight"
        [ clearDuringRebuildIsNotStored,
          waiterTakesOverAnOverdueRebuild,
          lateRequestsShareOneTakeover
        ],
      testGroup
        "background refresh"
        [ staleKeyIsServedWhileOneRebuildRuns,
          failedBackgroundRebuildKeepsTheOldValue,
          tooStaleKeyWaitsForItsRebuild,
          leakedBackgroundSlotHealsOnCleanup
        ],
      testGroup "keys built from other keys" [nestedKeyIsBuiltFromTheFreshInnerValue],
      testGroup "TTL jitter" [ttlIsJitteredButNeverLonger]
    ]

-- * applyInMemClear / clearedSince

someTime :: UTCTime
someTime = UTCTime (fromGregorian 2026 12 16) 0

entry :: Integer -> InMemKeyInfo
entry size =
  InMemKeyInfo
    { lastUsed = someTime,
      cachedValue = InMemValue (0 :: Int),
      cacheDataSize = size,
      createdAt = someTime,
      ttlInSeconds = 3600,
      staleSince = Nothing
    }

infoWith :: [Text] -> InMemCacheInfo
infoWith cacheKeys =
  (IM.defaultInMemCacheInfo someTime)
    { cache = HM.fromList [(k, entry 10) | k <- cacheKeys],
      cacheSize = 10 * fromIntegral (length cacheKeys)
    }

clearDropsMatchingKeys :: TestTree
clearDropsMatchingKeys = testCase "a clear drops exactly the keys containing its infix" $ do
  let before = infoWith ["GateInfo:SpecialLocation:z1[GateInfo]", "GateInfo:All[GateInfo]", "SpecialLocation:AllEnabledWithGeom[SL]", "FarePolicy:fp1Int"]
      cleared = applyInMemClear defaultInMemSettings someTime (Just "GateInfo:") before
  sort (HM.keys cleared.cache) @?= ["FarePolicy:fp1Int", "SpecialLocation:AllEnabledWithGeom[SL]"]
  cleared.cacheSize @?= 20
  cleared.clearCount @?= 1
  HM.toList cleared.latestClears @?= [(Just "GateInfo:", (1, someTime))]
  -- The infix may sit anywhere in the key, as before.
  let byInnerInfix = applyInMemClear defaultInMemSettings someTime (Just "AllEnabledWith") before
  assertBool "matched mid-key" ("SpecialLocation:AllEnabledWithGeom[SL]" `notElem` HM.keys byInnerInfix.cache)

clearMarksListedKeysStale :: TestTree
clearMarksListedKeysStale = testCase "a clear keeps a listed key, marked stale since the first clear, and drops the rest" $ do
  let settings = defaultInMemSettings {backgroundRefreshKeys = ["AllEnabledWithGeom"]}
      before = infoWith ["SpecialLocation:AllEnabledWithGeom[SL]", "SpecialLocation:Full:c1[SL]"]
      later = addUTCTime 5 someTime
      once = applyInMemClear settings someTime (Just "SpecialLocation:") before
      twice = applyInMemClear settings later (Just "SpecialLocation:") once
  HM.keys once.cache @?= ["SpecialLocation:AllEnabledWithGeom[SL]"]
  (.staleSince) <$> HM.lookup "SpecialLocation:AllEnabledWithGeom[SL]" once.cache @?= Just (Just someTime)
  -- Still counted: the value is kept.
  once.cacheSize @?= 10
  -- A second clear does not move staleSince on, so 'maxStale' counts from the first.
  (.staleSince) <$> HM.lookup "SpecialLocation:AllEnabledWithGeom[SL]" twice.cache @?= Just (Just someTime)
  twice.clearCount @?= 2

fullClearDropsEverything :: TestTree
fullClearDropsEverything = testCase "a full clear drops every unlisted key" $ do
  let cleared = applyInMemClear defaultInMemSettings someTime Nothing (infoWith ["a:1Int", "b:2Int"])
  HM.size cleared.cache @?= 0
  cleared.cacheSize @?= 0
  cleared.clearCount @?= 1

clearedSinceRules :: TestTree
clearedSinceRules = testCase "clearedSince: matching clears, full clears, bursts of clears, and a pruned log" $ do
  let start = infoWith ["a:1Int"]
      n0 = start.clearCount
      clearWith = applyInMemClear defaultInMemSettings someTime
  clearedSince start n0 "a:1Int" @?= False
  clearedSince (clearWith (Just "b:") start) n0 "a:1Int" @?= False
  clearedSince (clearWith (Just "a:") start) n0 "a:1Int" @?= True
  clearedSince (clearWith Nothing start) n0 "a:1Int" @?= True
  -- A clear from before the rebuild started does not count.
  let clearedEarlier = clearWith (Just "a:") start
  clearedSince clearedEarlier clearedEarlier.clearCount "a:1Int" @?= False
  -- A burst of clears of other keys (the log used to keep 256): each infix keeps only its latest
  -- clear, so the log stays one entry long and the answer stays exact.
  let manyClears = iterate (clearWith (Just "b:")) start !! 1000
  HM.size manyClears.latestClears @?= 1
  clearedSince manyClears n0 "a:1Int" @?= False
  -- Once a clear made after the rebuild started is pruned from the log, it cannot be ruled out.
  let pruned = pruneClearLog 120 (addUTCTime 121 someTime) manyClears
  HM.size pruned.latestClears @?= 0
  clearedSince pruned n0 "a:1Int" @?= True
  -- A rebuild that started after the pruned clears is not affected.
  clearedSince pruned pruned.clearCount "a:1Int" @?= False
  -- A clear younger than the prune age is kept.
  HM.size (pruneClearLog 120 (addUTCTime 119 someTime) manyClears).latestClears @?= 1

-- * Defaults

defaultTtlIsExact :: TestTree
defaultTtlIsExact = testCase "with jitter off, every entry keeps the requested TTL" $
  withCache defaultInMemSettings $ \inMem run -> do
    forM_ [1 .. 20 :: Int] $ \i -> run (IM.withInMemCache ["svc", show i] 3600 (pure i))
    ttls <- map (.ttlInSeconds) . HM.elems . (.cache) <$> readIORef inMem.inMemHashMap
    ttls @?= replicate 20 3600

-- * Single-flight

clearDuringRebuildIsNotStored :: TestTree
clearDuringRebuildIsNotStored = testCase "a rebuild that a matching clear overlapped returns its value but does not store it" $
  withCache singleFlightOn $ \inMem run -> do
    (counter, gateRef, gate) <- newLoaderState
    let load = IM.withInMemCache ["svc", "list"] 3600 (gatedLoader counter gateRef Nothing)
    (_, leader) <- spawn (run load)
    settle
    clearLocally inMem (Just "svc:list")
    MVar.putMVar gate ()
    awaitValue leader >>= (@?= 1)
    cachedEntry inMem listKey >>= (@?= False) . isJust
    -- The next request rebuilds from fresh data, and that one is stored.
    run load >>= (@?= 2)
    run load >>= (@?= 2)
    readIORef counter >>= (@?= 2)

-- A rebuild holds a lease of rebuildWaitLimit. When it runs out, a waiter takes the key over with
-- one new rebuild that the others share (each loading alone made one load per waiter). The slow
-- rebuild keeps running, unregistered, and its older value does not overwrite the newer one.
waiterTakesOverAnOverdueRebuild :: TestTree
waiterTakesOverAnOverdueRebuild = testCase "a waiter whose rebuild's lease runs out takes the key over with a new rebuild; the slow one does not overwrite the newer value" $
  withCache singleFlightOn {rebuildWaitLimit = 0.5} $ \inMem run -> do
    (counter, gateRef, slowGate) <- newLoaderState
    let load = IM.withInMemCache ["svc", "list"] 3600 (gatedLoader counter gateRef Nothing)
    (_, leader) <- spawn (run load)
    settle
    openGate >>= writeIORef gateRef
    run load >>= (@?= 2)
    -- The waiter's rebuild replaced the leader's record, then dropped its own.
    inFlight <- HM.keys <$> readIORef inMem.inMemInFlight
    inFlight @?= []
    MVar.putMVar slowGate ()
    awaitValue leader >>= (@?= 1)
    -- The waiter's load started later, so its value stays.
    cachedInt <$> cachedEntry inMem listKey >>= (@?= Just 2)
    readIORef counter >>= (@?= 2)

lateRequestsShareOneTakeover :: TestTree
lateRequestsShareOneTakeover = testCase "requests arriving after a rebuild's lease ran out share one new rebuild" $
  withCache singleFlightOn {rebuildWaitLimit = 0.5} $ \inMem run -> do
    (counter, gateRef, slowGate) <- newLoaderState
    let load = IM.withInMemCache ["svc", "list"] 3600 (gatedLoader counter gateRef Nothing)
    (_, leader) <- spawn (run load)
    -- Past the lease, counted from the leader's start.
    threadDelay 700000
    lates <- replicateM 3 (snd <$> spawn (run load))
    threadDelay 200000
    readIORef counter >>= (@?= 2)
    MVar.putMVar slowGate ()
    mapM awaitValue lates >>= (@?= [2, 2, 2])
    awaitValue leader >>= (@?= 1)
    readIORef counter >>= (@?= 2)
    cachedInt <$> cachedEntry inMem listKey >>= (@?= Just 2)

-- * Background refresh

-- | Store value 1 for "svc:list" with the given TTL, then hold later loader runs at a closed gate.
primed :: (forall a. FlowR TestEnv a -> IO a) -> Maybe Int -> Int -> IO (IORef Int, IORef (MVar.MVar ()), MVar.MVar (), IO Int)
primed run failOnRun ttl = do
  counter <- newIORef 0
  firstGate <- openGate
  gateRef <- newIORef firstGate
  let load = run (IM.withInMemCache ["svc", "list"] (fromIntegral ttl) (gatedLoader counter gateRef failOnRun))
  load >>= (@?= 1)
  held <- closedGate
  writeIORef gateRef held
  pure (counter, gateRef, held, load)

staleKeyIsServedWhileOneRebuildRuns :: TestTree
staleKeyIsServedWhileOneRebuildRuns = testCase "after a clear, 20 reads get the old value at once while one background rebuild runs" $
  withCache backgroundOn $ \inMem run -> do
    (counter, _, held, load) <- primed run Nothing 3600
    clearLocally inMem (Just "svc:list")
    isStale <$> cachedEntry inMem listKey >>= (@?= True)
    startedAt <- getCurrentTime
    requests <- replicateM 20 (snd <$> spawn load)
    values <- mapM awaitValue requests
    finishedAt <- getCurrentTime
    values @?= replicate 20 1
    assertBool "served without waiting for the rebuild" (diffUTCTime finishedAt startedAt < 2)
    settle
    readIORef counter >>= (@?= 2)
    backgroundRunning inMem >>= (@?= 1)
    -- The rebuild finishes in the background and is stored fresh.
    MVar.putMVar held ()
    settle
    isStale <$> cachedEntry inMem listKey >>= (@?= False)
    load >>= (@?= 2)
    readIORef counter >>= (@?= 2)
    backgroundRunning inMem >>= (@?= 0)
    readIORef inMem.inMemInFlight >>= (@?= 0) . HM.size

failedBackgroundRebuildKeepsTheOldValue :: TestTree
failedBackgroundRebuildKeepsTheOldValue = testCase "a failed background rebuild keeps the old value and frees its slot; the next read tries again" $
  withCache backgroundOn $ \inMem run -> do
    (counter, gateRef, held, load) <- primed run (Just 2) 3600
    clearLocally inMem (Just "svc:list")
    load >>= (@?= 1)
    MVar.putMVar held ()
    settle
    cachedInt <$> cachedEntry inMem listKey >>= (@?= Just 1)
    backgroundRunning inMem >>= (@?= 0)
    readIORef inMem.inMemInFlight >>= (@?= 0) . HM.size
    -- The next stale read starts a new rebuild, which may or may not end within the wait.
    openGate >>= writeIORef gateRef
    _ <- load
    settle
    load >>= (@?= 3)
    readIORef counter >>= (@?= 3)

tooStaleKeyWaitsForItsRebuild :: TestTree
tooStaleKeyWaitsForItsRebuild = testCase "a key stale for longer than maxStale is not served; reads wait for one rebuild" $
  withCache backgroundOn {maxStale = 0.2} $ \inMem run -> do
    (counter, _, held, load) <- primed run Nothing 3600
    clearLocally inMem (Just "svc:list")
    threadDelay 400000
    requests <- replicateM 5 (snd <$> spawn load)
    settle
    stillWaiting <- mapM stillRunning requests
    stillWaiting @?= replicate 5 True
    MVar.putMVar held ()
    values <- mapM awaitValue requests
    values @?= replicate 5 2
    readIORef counter >>= (@?= 2)

leakedBackgroundSlotHealsOnCleanup :: TestTree
leakedBackgroundSlotHealsOnCleanup = testCase "a background slot left behind by a lost rebuild frees when the cleanup cycle prunes its record" $
  withCache backgroundOn {maxBackgroundRebuilds = 1, backgroundRefreshWait = 1} $ \inMem run -> do
    (counter, gateRef, _, load) <- primed run Nothing 3600
    openGate >>= writeIORef gateRef
    -- A record nothing will ever finish, as if its thread died unseen, from long ago.
    now <- getCurrentTime
    lost <- MVar.newEmptyMVar
    lostWake <- MVar.newEmptyMVar
    let leaked = InMemInFlight {inFlightStartedAt = addUTCTime (-3600) now, inFlightClearCount = 0, inFlightResult = lost, inFlightWake = lostWake, inFlightBackground = True}
    atomicModifyIORef' inMem.inMemInFlight (\inFlight -> (HM.insert "svc:otherInt" leaked inFlight, ()))
    clearLocally inMem (Just "svc:list")
    -- The only slot is taken: the old value, and no rebuild.
    load >>= (@?= 1)
    readIORef counter >>= (@?= 1)
    lastApplied <- newIORef Nothing
    IM.inMemCleanupCycle Nothing inMem lastApplied
    backgroundRunning inMem >>= (@?= 0)
    load >>= (@?= 2)

-- * TTL jitter

-- * Keys built from other keys

-- | The outer key ("svc:outer", unlisted) is built from the inner one ("svc:list", listed).
nestedKeyIsBuiltFromTheFreshInnerValue :: TestTree
nestedKeyIsBuiltFromTheFreshInnerValue = testCase "a key built from a stale listed key is built from its new value, not the old one it serves meanwhile" $
  withCache backgroundOn $ \inMem run -> do
    innerCounter <- newIORef 0
    innerGateRef <- openGate >>= newIORef
    let inner = IM.withInMemCache ["svc", "list"] 3600 (gatedLoader innerCounter innerGateRef Nothing)
        outer = IM.withInMemCache ["svc", "outer"] 3600 ((+ 100) <$> inner)
    run outer >>= (@?= 101)
    -- A save: the inner key is kept but stale, the outer one dropped. The inner reload is held.
    slow <- closedGate
    writeIORef innerGateRef slow
    clearLocally inMem (Just "svc:")
    (_, outerRead) <- spawn (run outer)
    settle
    assertBool "the outer rebuild waits for the inner reload" =<< stillRunning outerRead
    MVar.putMVar slow ()
    awaitValue outerRead >>= (@?= 102)
    cachedInt <$> cachedEntry inMem "svc:outerInt" >>= (@?= Just 102)
    readIORef innerCounter >>= (@?= 2)

ttlIsJitteredButNeverLonger :: TestTree
ttlIsJitteredButNeverLonger = testCase "with 15% jitter, each entry lives up to 15% (whole seconds) less than the requested TTL, never longer" $
  withCache defaultInMemSettings {ttlJitterPercent = 15} $ \inMem run -> do
    forM_ [1 .. 100 :: Int] $ \i -> run (IM.withInMemCache ["svc", show i] 3600 (pure i))
    ttls <- map (.ttlInSeconds) . HM.elems . (.cache) <$> readIORef inMem.inMemHashMap
    length ttls @?= 100
    assertBool ("all within 3060..3600: " <> show (DL.minimum ttls, DL.maximum ttls)) (all (\t -> t >= 3060 && t <= 3600) ttls)
    assertBool "not all the same" (DL.minimum ttls < DL.maximum ttls)
    -- Short TTLs (under 7s) are not shortened at all.
    run (IM.withInMemCache ["svc", "six"] 6 (pure (0 :: Int))) >>= (@?= 0)
    cachedEntry inMem "svc:sixInt" >>= (@?= Just 6) . fmap (.ttlInSeconds)
