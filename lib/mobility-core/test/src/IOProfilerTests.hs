module IOProfilerTests (ioProfilerTests) where

import Control.Concurrent.STM (atomically, isEmptyTBQueue, newTBQueueIO, readTBQueue, writeTBQueue)
import qualified Control.Exception as E
import qualified Data.Aeson as A
import Data.Bits ((.&.))
import qualified Data.ByteString as BS
import Data.IORef (IORef, mkWeakIORef, newIORef, readIORef, writeIORef)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.UUID as UUID
import qualified Data.UUID.V4 as UUID
import qualified EulerHS.Extra.IOProfile as EIOP
import Kernel.Prelude
import Kernel.Tools.IOProfiler
import System.Directory (createDirectory, doesDirectoryExist, getTemporaryDirectory, listDirectory, removeDirectoryRecursive)
import System.Mem (performGC)
import System.Mem.Weak (Weak, deRefWeak)
import qualified System.Posix.Files as PF
import System.Timeout (timeout)
import Test.Tasty
import Test.Tasty.HUnit

ioProfilerTests :: TestTree
ioProfilerTests =
  testGroup
    "IOProfiler"
    [ redactKeyTests,
      redactPathTests,
      redactWhereTests,
      stripSqlLiteralsTests,
      chooseProfileDirTests,
      chooseProfileTests,
      memoryTests,
      eventTests,
      writerTests,
      prepareProfileDirTests
    ]

-- Redaction ------------------------------------------------------------------------------------------

redactKeyTests :: TestTree
redactKeyTests =
  testGroup
    "redactKey"
    [ testCase "an auth token segment becomes a hash, the constants stay" $ do
        let r = redactKey "rider-platform:authTokenCacheKey:3f2c1a9e-1111-2222-3333-444455556666"
        assertBool ("token leaked: " <> T.unpack r) (not ("3f2c1a9e" `T.isInfixOf` r) && not ("444455556666" `T.isInfixOf` r))
        assertBool ("prefix lost: " <> T.unpack r) ("rider-platform:authTokenCacheKey:#" `T.isPrefixOf` r),
      testCase "a phone number in the second segment becomes a hash" $ do
        let r = redactKey "otp:+919876543210"
        assertBool ("phone leaked: " <> T.unpack r) (not ("9876543210" `T.isInfixOf` r))
        assertBool ("prefix lost: " <> T.unpack r) ("otp:#" `T.isPrefixOf` r),
      testCase "a letters-only token after the second segment is hashed too" $ do
        let r = redactKey "driver-platform:authTokenCacheKey:abcdefghijklmnop"
        assertBool ("token leaked: " <> T.unpack r) (not ("abcdefghijklmnop" `T.isInfixOf` r)),
      testCase "the last segment of a two-segment key is hashed, even with dashes and digits" $ do
        let r = redactKey "authTokenCacheKey:abcd-ef12-gh34"
        assertBool ("token leaked: " <> T.unpack r) (not ("abcd" `T.isInfixOf` r) && not ("ef12" `T.isInfixOf` r))
        assertBool ("prefix lost: " <> T.unpack r) ("authTokenCacheKey:#" `T.isPrefixOf` r),
      testCase "a letters-only last segment is hashed" $ do
        let r = redactKey "authTokenCacheKey:abcdefghijklmnop"
        assertBool ("token leaked: " <> T.unpack r) (not ("abcdefgh" `T.isInfixOf` r)),
      testCase "a key without colons keeps its letter prefix up to the last dash" $ do
        let r = redactKey "driver-location-3f2c1a9e"
        assertBool ("id leaked: " <> T.unpack r) (not ("3f2c1a9e" `T.isInfixOf` r))
        assertBool ("prefix lost: " <> T.unpack r) ("driver-location-#" `T.isPrefixOf` r),
      testCase "the same value gives the same hash, different values differ" $ do
        redactKey "a-b:c-d:one" @?= redactKey "a-b:c-d:one"
        assertBool "equal hashes for different values" (redactKey "a-b:c-d:one" /= redactKey "a-b:c-d:two"),
      testCase "only keys of the rediskey and inmem hooks are redacted" $ do
        redactTarget "rediskey" "otp:+919876543210" /= "otp:+919876543210" @? "rediskey not redacted"
        redactTarget "inmem" "x:42" /= "x:42" @? "inmem not redacted"
        redactTarget "kafka" "some-topic" @?= "some-topic"
    ]

redactPathTests :: TestTree
redactPathTests =
  testGroup
    "redactPath"
    [ testCase "a route template is unchanged" $
        redactPath "/ui/driver/:driverId/location"
          @?= "/ui/driver/:driverId/location",
      testCase "route words and version segments stay" $
        redactPath "/v2/rideSearch/search-request"
          @?= "/v2/rideSearch/search-request",
      testCase "ids, tokens and numbers become :id" $ do
        redactPath "/ui/driver/3f2c1a9e/token/abc123def456/42" @?= "/ui/driver/:id/token/:id/:id"
        redactPath "/ui/reset/s3cr3t-t0ken" @?= "/ui/reset/:id"
    ]

redactWhereTests :: TestTree
redactWhereTests =
  testGroup
    "redactWhere"
    [ testCase "values are hashed, columns stay" $ do
        let r = redactWhere [[("token", "abc-secret"), ("id", "42")], [("name", "Asha")]]
        assertBool ("value leaked: " <> T.unpack r) (not (any (`T.isInfixOf` r) ["abc-secret", "42", "Asha"]))
        assertBool ("column lost: " <> T.unpack r) (all (`T.isInfixOf` r) ["token=#", "id=#", "name=#"]),
      testCase "only the first 20 groups are kept" $ do
        let r = redactWhere [[("c", show i)] | i <- [1 .. 30 :: Int]]
        T.count " | " r @?= 19
    ]

stripSqlLiteralsTests :: TestTree
stripSqlLiteralsTests =
  testGroup "stripSqlLiterals" $
    [ testCase (T.unpack input) $ stripSqlLiterals input @?= expected
      | (input, expected) <-
          [ ("SELECT * FROM t WHERE token = 'abc'", "SELECT * FROM t WHERE token = ?"),
            ("WHERE s = 'it''s a secret' AND y=1", "WHERE s = ? AND y=?"),
            ("WHERE s = ''", "WHERE s = ?"),
            ("WHERE s = E'a\\'SECRET' AND y=1", "WHERE s = ? AND y=?"),
            ("WHERE s = $$secret$$ AND y=1", "WHERE s = ? AND y=?"),
            ("WHERE s = $tag$sec$ret$tag$ AND y=1", "WHERE s = ? AND y=?"),
            ("WHERE price > 12.5", "WHERE price > ?"),
            ("WHERE id = $1 AND j = $22", "WHERE id = $1 AND j = $22"),
            ("SELECT table1.col2 FROM table1 WHERE phone=9876543210", "SELECT table1.col2 FROM table1 WHERE phone=?"),
            ("WHERE \"My \"\"Col\"\" 1\" = 5", "WHERE \"My \"\"Col\"\" 1\" = ?"),
            ("a = 1 -- secret 'x'\nAND b = 2", "a = ? \nAND b = ?"),
            ("a = /* 'x */ 2", "a =  ?"),
            ("x = 'never closed", "x = ?")
          ]
    ]

chooseProfileDirTests :: TestTree
chooseProfileDirTests =
  testCase "chooseProfileDir: unset, empty and blank mean off" $ do
    chooseProfileDir Nothing @?= Nothing
    chooseProfileDir (Just "") @?= Nothing
    chooseProfileDir (Just "  \t") @?= Nothing
    chooseProfileDir (Just " /tmp/prof ") @?= Just "/tmp/prof"

chooseProfileTests :: TestTree
chooseProfileTests =
  testCase "chooseProfile: IO_MEMPROFILE_DIR wins, blank values count as unset" $ do
    chooseProfile (Just "/m") (Just "/a") @?= Just ("/m", IOAndMemory)
    chooseProfile Nothing (Just "/a") @?= Just ("/a", IOOnly)
    chooseProfile (Just "") (Just "/a") @?= Just ("/a", IOOnly)
    chooseProfile (Just "  ") (Just " ") @?= Nothing
    chooseProfile Nothing Nothing @?= Nothing

memoryTests :: TestTree
memoryTests =
  testGroup
    "memory profile"
    [ testCase "allocBetween: counter before minus counter after; Nothing when not measured" $ do
        allocBetween (Just (-100)) (Just (-1100)) @?= Just 1000
        allocBetween Nothing (Just 1) @?= Nothing
        allocBetween (Just 1) Nothing @?= Nothing,
      testCase "IO_PROFILE_DIR profiles never read an allocation counter" $
        withProfilerMode IOOnly $ \p queue dir _ -> do
          allocCounter p >>= \c -> c @?= Nothing
          recordForkEnd p "tag"
          markResponded p
          runNextJob queue
          content <- readProfile dir
          assertBool ("alloc line in an IO-only profile: " <> T.unpack content) (not ("\"alloc\"" `T.isInfixOf` content)),
      testCase "IO_MEMPROFILE_DIR profiles get a request-end and a fork-end line with bytes" $
        withProfilerMode IOAndMemory $ \p queue dir _ -> do
          recordForkEnd p "my-fork"
          markResponded p
          runNextJob queue
          content <- readProfile dir
          assertBool ("request-end missing: " <> T.unpack content) ("\"op\":\"request-end\"" `T.isInfixOf` content)
          assertBool ("fork-end missing: " <> T.unpack content) ("\"op\":\"fork-end\"" `T.isInfixOf` content && "\"target\":\"my-fork\"" `T.isInfixOf` content)
          assertBool ("alloc bytes missing: " <> T.unpack content) ("\"alloc\":" `T.isInfixOf` content)
    ]

-- Events and the writer ------------------------------------------------------------------------------

eventTests :: TestTree
eventTests =
  testGroup
    "events"
    [ testCase "an event does not keep the call result alive" $ do
        (ev, weakResult) <- eventFromResult
        performGC
        stillAlive <- deRefWeak weakResult
        -- reading 'ev' after the GC keeps the event itself alive during it
        ev.ok @?= True
        isJust stillAlive @?= False,
      -- Control: the same setup with a lazy field must leak. If this fails, the test above cannot
      -- detect a lazy 'IOProfEvent' either (GHC folded the result away).
      testCase "a lazy event field does keep the call result alive (test harness check)" $ do
        (ok', weakResult) <- lazyOkFromResult
        performGC
        stillAlive <- deRefWeak weakResult
        ok'.lazyOk @?= True
        isJust stillAlive @?= True
    ]

-- | Stands in for the hook's call: the outcome depends on a runtime read, so GHC cannot decide
-- @isRight@ at compile time and drop the result.
runCall :: IORef String -> IO (Either () (IORef String))
runCall ref = do
  s <- readIORef ref
  pure (if null s then Left () else Right ref)
{-# NOINLINE runCall #-}

newCallResult :: IO (Weak (IORef String), Either () (IORef String))
newCallResult = do
  result <- newIORef (replicate 100000 'x')
  weakResult <- mkWeakIORef result (pure ())
  res <- runCall result
  pure (weakResult, res)
{-# NOINLINE newCallResult #-}

-- | The result is only referred to by the unevaluated @isRight res@ ('mkEvent' has strict fields).
eventFromResult :: IO (IOProfEvent, Weak (IORef String))
eventFromResult = do
  (weakResult, res) <- newCallResult
  ev <- E.evaluate (mkEvent "test" "x" "" "t" 0 1 "th" Nothing (either (const False) (const True) res))
  pure (ev, weakResult)
{-# NOINLINE eventFromResult #-}

data LazyOk = LazyOk {lazyOk :: Bool}

lazyOkFromResult :: IO (LazyOk, Weak (IORef String))
lazyOkFromResult = do
  (weakResult, res) <- newCallResult
  v <- E.evaluate (LazyOk (either (const False) (const True) res))
  pure (v, weakResult)
{-# NOINLINE lazyOkFromResult #-}

-- | A profiler that writes through a queue we drain by hand, into a fresh temporary directory.
withProfiler :: (IOProfiler -> ProfileQueue -> FilePath -> IORef Text -> IO a) -> IO a
withProfiler = withProfilerMode IOOnly

withProfilerMode :: ProfileMode -> (IOProfiler -> ProfileQueue -> FilePath -> IORef Text -> IO a) -> IO a
withProfilerMode mode act = withTempDir $ \dir -> do
  queue <- newProfileQueue
  summary <- newIORef ""
  p <- newIOProfiler mode queue dir "req/1" "/some/url" (writeIORef summary)
  act p queue dir summary

-- | The text of the one profile file in the directory.
readProfile :: FilePath -> IO Text
readProfile dir = do
  files <- listDirectory dir
  TE.decodeUtf8 <$> BS.readFile (dir <> "/" <> fromMaybe "" (listToMaybe files))

withTempDir :: (FilePath -> IO a) -> IO a
withTempDir act = do
  tmp <- getTemporaryDirectory
  u <- UUID.toString <$> UUID.nextRandom
  let dir = tmp <> "/ioprof-test-" <> u
  createDirectory dir
  act dir `E.finally` removeDirectoryRecursive dir

runNextJob :: ProfileQueue -> IO ()
runNextJob queue = join (atomically (readTBQueue queue))

event :: Text -> IOProfEvent
event t = mkEvent "test" "x" "" t 0 2 "th" Nothing True

writerTests :: TestTree
writerTests =
  testGroup
    "writer"
    [ testCase "writes one 0600 file: header, events, write line; summary says written" $
        withProfiler $
          \p queue dir summary -> do
            recordIOEvent p (event "one")
            recordIOEvent p (event "two")
            markResponded p
            runNextJob queue
            files <- listDirectory dir
            assertEqual "one file" 1 (length files)
            let path = dir <> "/" <> fromMaybe "" (listToMaybe files)
            mode <- PF.fileMode <$> PF.getFileStatus path
            assertBool "file readable by group or others" (mode .&. 0o077 == 0)
            ls <- T.lines . TE.decodeUtf8 <$> BS.readFile path
            assertEqual "header + 2 events + write line" 4 (length ls)
            s <- readIORef summary
            assertBool ("summary: " <> T.unpack s) ("\"written\":true" `T.isInfixOf` s && "\"events\":2" `T.isInfixOf` s),
      testCase "events over the cap are counted, not kept; totals stay numbers" $
        withProfiler $
          \p queue _ summary -> do
            mapM_ (\i -> recordIOEvent p (event (show i))) [1 .. 5010 :: Int]
            markResponded p
            runNextJob queue
            s <- readIORef summary
            assertBool ("summary: " <> T.unpack s) (all (`T.isInfixOf` s) ["\"events\":5000", "\"dropped\":10", "\"count\":5010"]),
      testCase "a finished profile is handed to the writer only once" $
        withProfiler $
          \p queue dir summary -> do
            markResponded p
            runNextJob queue
            markResponded p
            emptyAfter <- atomically (isEmptyTBQueue queue)
            assertBool "handed over a second time" emptyAfter
            files <- listDirectory dir
            assertEqual "still one file" 1 (length files)
            s <- readIORef summary
            assertBool ("summary: " <> T.unpack s) ("\"written\":true" `T.isInfixOf` s),
      testCase "a full queue drops the profile and markResponded does not wait" $ do
        _ <- takeDroppedProfiles
        queue <- newTBQueueIO 1
        summary <- newIORef ""
        atomically (writeTBQueue queue (threadDelay (10 * 1000 * 1000))) -- a stalled writer's job
        p <- newIOProfiler IOOnly queue "/nonexistent-dir-never-created" "r" "/u" (writeIORef summary)
        r <- timeout (2 * 1000 * 1000) (markResponded p)
        assertEqual "markResponded returned" (Just ()) r
        s <- readIORef summary
        assertEqual "nothing logged on the request thread" "" s
        dropped <- takeDroppedProfiles
        assertEqual "the drop is counted" 1 dropped
        again <- takeDroppedProfiles
        assertEqual "taking the count resets it" 0 again,
      testCase "events recorded after the profile was handed to the writer are ignored" $
        withProfiler $
          \p queue _ summary -> do
            recordIOEvent p (event "one")
            markResponded p
            recordIOEvent p (event "late") -- the profile is in the queue, not written yet
            runNextJob queue
            s <- readIORef summary
            assertBool ("summary: " <> T.unpack s) (all (`T.isInfixOf` s) ["\"events\":1", "\"count\":1"]),
      testCase "a running fork keeps the profile open until it finishes" $
        withProfiler $
          \p queue _ _ -> do
            forkStarted p
            markResponded p
            earlyEmpty <- atomically (isEmptyTBQueue queue)
            assertBool "handed over while a fork was still running" earlyEmpty
            forkFinished p
            lateEmpty <- atomically (isEmptyTBQueue queue)
            assertBool "not handed over after the last fork finished" (not lateEmpty),
      testCase "the euler sink records the caller as op and strips SQL literals" $
        withProfiler $
          \p queue dir _ -> do
            EIOP.reportIOEvent (profilerSink p) $
              EIOP.IOEvent
                { EIOP.ioKind = EIOP.SqlCall,
                  EIOP.ioTarget = "SELECT 1 FROM t WHERE token = 'abc'",
                  EIOP.ioStartMs = 0,
                  EIOP.ioEndMs = 1,
                  EIOP.ioThread = "ThreadId 7",
                  EIOP.ioOk = True,
                  EIOP.ioCaller = "App.Module:12"
                }
            markResponded p
            runNextJob queue
            files <- listDirectory dir
            content <- TE.decodeUtf8 <$> BS.readFile (dir <> "/" <> fromMaybe "" (listToMaybe files))
            assertBool ("literal leaked: " <> T.unpack content) (not ("abc" `T.isInfixOf` content))
            assertBool ("caller missing: " <> T.unpack content) ("\"op\":\"App.Module:12\"" `T.isInfixOf` content)
            assertBool ("not valid json lines: " <> T.unpack content) (all (isJust . (A.decodeStrict @A.Value . TE.encodeUtf8)) (T.lines content)),
      testCase "the euler sink cuts a huge statement before stripping, and never writes its literal" $
        withProfiler $
          \p queue dir _ -> do
            EIOP.reportIOEvent (profilerSink p) $
              EIOP.IOEvent
                { EIOP.ioKind = EIOP.SqlCall,
                  EIOP.ioTarget = "INSERT INTO t VALUES ('" <> T.replicate 1000000 "s" <> "')",
                  EIOP.ioStartMs = 0,
                  EIOP.ioEndMs = 1,
                  EIOP.ioThread = "ThreadId 7",
                  EIOP.ioOk = True,
                  EIOP.ioCaller = ""
                }
            markResponded p
            runNextJob queue
            files <- listDirectory dir
            content <- TE.decodeUtf8 <$> BS.readFile (dir <> "/" <> fromMaybe "" (listToMaybe files))
            assertBool "literal leaked" (not ("ssss" `T.isInfixOf` content))
            assertBool ("statement shape lost: " <> T.unpack content) ("INSERT INTO t VALUES (?" `T.isInfixOf` content)
    ]

-- The directory ----------------------------------------------------------------------------------------

prepareProfileDirTests :: TestTree
prepareProfileDirTests =
  testGroup
    "prepareProfileDir"
    [ testCase "creates a missing directory with mode 0700" $
        withTempDir $
          \base -> do
            let dir = base <> "/new"
            prepareProfileDir dir
            exists <- doesDirectoryExist dir
            assertBool "not created" exists
            mode <- PF.fileMode <$> PF.getFileStatus dir
            assertBool "group or others have access" (mode .&. 0o077 == 0),
      testCase "refuses an existing group- or world-writable directory, accepts 0755" $
        withTempDir $
          \base -> do
            PF.setFileMode base 0o777
            bad <- try (prepareProfileDir base) :: IO (Either SomeException ())
            either (const (pure ())) (const (assertFailure "a world-writable directory was accepted")) bad
            PF.setFileMode base 0o755
            good <- try (prepareProfileDir base) :: IO (Either SomeException ())
            either (const (assertFailure "a 0755 directory was refused")) (const (pure ())) good
    ]
