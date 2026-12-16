{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE StrictData #-}

-- | Optional per-request IO profiler.
--
-- When the environment variable @IO_PROFILE_DIR@ is set (read once, on first use; an empty or blank
-- value counts as unset), a request gets an 'IOProfiler' that collects one JSON line per recorded
-- event and writes them to @<dir>/<requestId>-<random>.jsonl@ at the end, so the request never waits
-- on the disk. @IO_MEMPROFILE_DIR@ instead gives the same file plus the bytes the Haskell code
-- allocated in every step (see 'allocBytes'). Both are off when unset; if both are set,
-- @IO_MEMPROFILE_DIR@ wins. Events come from two places:
--
--   * shared-kernel's own hooks (Redis, DB, HTTP, Kafka, in-mem cache, timed steps, forks), recorded
--     through 'Kernel.Types.Logging.withIOProfile';
--   * euler-hs, which reports every physical SQL / KV-Redis call to the
--     'EulerHS.Extra.IOProfile.IOProfileSink' built by 'profilerSink'.
--
-- Safety rules (the profiler must never hurt the service it observes):
--
--   * Redis keys, DB where-values, SQL literals and URL path segments are never written as they are
--     (they carry auth tokens, ids, phone numbers): see 'redactKey', 'redactWhere', 'stripSqlLiterals',
--     'redactPath'.
--   * Files are created with mode 0600 and never overwritten; the directory is created with mode 0700
--     and an existing group- or world-writable directory is refused.
--   * Optional sampling (@IO_PROFILE_SAMPLE_EVERY@=N: one request in N, default 1 = all) and a cap on
--     the files one process writes (@IO_PROFILE_MAX_FILES@, default 'defaultMaxFiles').
--   * At most 'maxEventsPerRequest' events are kept per request (an event is about 1 KB with its six
--     text fields, so about 5 MB per request at the cap); the rest are only counted, in the totals and
--     in a @meta/dropped@ line.
--   * No disk access on the request thread: one background writer thread drains a bounded queue of
--     'queueSize' profiles (about 80 MB at the cap, worst case). A full queue drops the profile: the
--     request thread only bumps a counter (it neither writes nor logs, and the dropped events are not
--     kept), and the writer thread reports the count on stderr after its next job.
--   * The events are taken at the moment the profile is handed to the writer (or dropped because the queue
--     is full); later events are ignored, so no memory is kept for them while the profile waits.
--
-- The profile is handed to the writer, and one @IO_PROFILE@ summary line is logged (by the writer, after
-- the write), once the response
-- has been sent and every forked thread of the request has finished, or 'forkWaitMicros' after the
-- response if some fork is still running then. Events still in memory when the process dies are lost.
module Kernel.Tools.IOProfiler
  ( IOProfiler,
    IOProfEvent (..),
    ProfileQueue,
    ProfileMode (..),
    newIOProfilerFromEnv,
    newIOProfiler,
    newProfileQueue,
    takeDroppedProfiles,
    chooseProfileDir,
    chooseProfile,
    prepareProfileDir,
    profilerSink,
    recordIOEvent,
    recordIOEventWith,
    mkEvent,
    threadLabel,
    nowMs,
    allocCounter,
    allocBetween,
    forkStarted,
    forkFinished,
    recordForkEnd,
    markResponded,
    redactKey,
    redactPath,
    redactTarget,
    redactWhere,
    stripSqlLiterals,
  )
where

import Control.Concurrent (ThreadId, forkIOWithUnmask, myThreadId)
import Control.Concurrent.STM (atomically, isFullTBQueue, newTBQueueIO, readTBQueue, writeTBQueue)
import Control.Concurrent.STM.TBQueue (TBQueue)
import Control.Exception (evaluate)
import Crypto.Hash.Algorithms (SHA256)
import qualified Crypto.MAC.HMAC as HMAC
import Crypto.Random (getRandomBytes)
import qualified Data.Aeson as A
import Data.Bits ((.&.))
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy.Char8 as BL
import Data.Char (isAlpha, isAlphaNum, isDigit)
import qualified Data.IORef as IR
import Data.List (stripPrefix)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock.POSIX (getPOSIXTime)
import qualified Data.UUID as UUID
import qualified Data.UUID.V4 as UUID
import qualified EulerHS.Extra.IOProfile as EIOP
import GHC.Conc (getAllocationCounter)
import Kernel.Prelude
import System.Directory (createDirectoryIfMissing, doesDirectoryExist)
import System.Environment (lookupEnv)
import qualified System.IO as IO
import System.IO.Unsafe (unsafePerformIO)
import qualified System.Posix.Files as PF
import qualified System.Posix.IO as PIO

data ProfState = ProfState
  { psActiveForks :: Int,
    psResponded :: Bool,
    psFinished :: Bool
  }

-- | The events of one request. 'Closed' once the profile has been handed to the writer: later events
-- are ignored.
data Events
  = -- | kept events (newest first), how many are kept, how many were dropped over the cap
    Open [IOProfEvent] Int Int
  | Closed

-- | Running total of one "layer/kind": call count and summed ms. The fields are strict ('StrictData'),
-- so an update stores two numbers, not a chain of unevaluated additions.
data Tot = Tot Int Double

-- | Jobs for the writer thread. Bounded: see 'queueSize'.
type ProfileQueue = TBQueue (IO ())

data IOProfiler = IOProfiler
  { ipRequestId :: Text,
    ipUrl :: Text,
    ipFilePath :: FilePath,
    ipStartedAt :: Double,
    ipQueue :: ProfileQueue,
    ipEvents :: IR.IORef Events,
    -- | "layer/kind" -> totals
    ipTotals :: IR.IORef (M.Map Text Tot),
    ipState :: IR.IORef ProfState,
    ipLogSummary :: Text -> IO (),
    -- | Allocation counter of the creating thread at creation. 'Just' only for profiles asked for with
    -- @IO_MEMPROFILE_DIR@; when 'Nothing' no allocation counter is ever read.
    ipAllocStart :: Maybe Int64
  }

-- | What a profile records: IO calls and times only (@IO_PROFILE_DIR@), or also the bytes allocated
-- (@IO_MEMPROFILE_DIR@).
data ProfileMode = IOOnly | IOAndMemory
  deriving stock (Eq, Show)

-- | All fields are strict ('StrictData'), so building an event evaluates its fields: it holds no
-- unevaluated thunk over a query result, a 'ThreadId' or a where clause.
data IOProfEvent = IOProfEvent
  { layer :: Text,
    kind :: Text,
    op :: Text,
    target :: Text,
    startMs :: Double,
    endMs :: Double,
    thread :: Text,
    parentThread :: Maybe Text,
    ok :: Bool,
    -- | Bytes allocated by THIS Haskell thread between the start and end of the event (GHC's per-thread
    -- allocation counter, 'GHC.Conc.getAllocationCounter'). Inclusive: a step contains the steps nested in
    -- it, so do not add nested steps up. Only the thread that ran the event is measured: threads the step
    -- forks or waits for (euler-hs KV+DB reads, forkPeer, raw forkIO) are NOT included. GHC documents the
    -- counter as accurate to about 4 KB, so a value of a few KB (one Redis GET) is noise. Not memory
    -- retained, not Redis/Postgres memory. 'Nothing' = not measured.
    allocBytes :: Maybe Int64
  }

-- | Builds an event with no allocation measurement (set 'allocBytes' with a record update). Use this (or
-- record syntax), not positional 'IOProfEvent', so that adding a field later is a one-place change. The
-- target is cut to 'maxTargetChars' and copied, so the event does not keep the (possibly huge) text it
-- was cut from alive; the parent thread text is evaluated too (a strict field only evaluates the 'Just',
-- not what is inside it).
mkEvent :: Text -> Text -> Text -> Text -> Double -> Double -> Text -> Maybe Text -> Bool -> IOProfEvent
mkEvent l k o t s e th pth isOk =
  IOProfEvent l k o (T.copy (T.take maxTargetChars t)) s e th (forceMaybe pth) isOk Nothing
  where
    forceMaybe (Just x) = x `seq` Just x
    forceMaybe Nothing = Nothing

-- | A thread id as text. Call it where the event is built: the 'Text' is evaluated by the strict field,
-- so the 'ThreadId' (which keeps its thread from being garbage collected) is not retained.
threadLabel :: ThreadId -> Text
threadLabel = show

instance A.ToJSON IOProfEvent where
  toJSON e =
    A.object $
      [ "layer" A..= e.layer,
        "kind" A..= e.kind,
        "op" A..= e.op,
        "target" A..= e.target,
        "start" A..= e.startMs,
        "end" A..= e.endMs,
        "ms" A..= max 0 (e.endMs - e.startMs),
        "thread" A..= e.thread,
        "ok" A..= e.ok
      ]
        <> maybe [] (\p -> ["parent" A..= p]) e.parentThread
        <> maybe [] (\b -> ["alloc" A..= b]) e.allocBytes

-- | Wall-clock milliseconds, the same clock euler-hs uses for its events, so events from both line up on
-- one timeline. A clock step can make a duration negative; durations are clamped at 0 when written.
nowMs :: IO Double
nowMs = (\t -> realToFrac t * 1000) <$> getPOSIXTime

-- Limits ---------------------------------------------------------------------------------------------

-- | Events kept per request; more are only counted. Each event holds six 'Text' fields, about 1 KB.
maxEventsPerRequest :: Int
maxEventsPerRequest = 5000

-- | Finished profiles waiting for the writer. 'maxEventsPerRequest' x ~1 KB x 'queueSize' is the most
-- the queue can hold (about 80 MB); profiles of requests still running come on top of that.
queueSize :: Int
queueSize = 16

maxTargetChars :: Int
maxTargetChars = 512

-- | How much of a SQL statement is scanned for literals. A bulk insert can be megabytes; scanning all of
-- it on the request thread would cost more than the query it describes. The event keeps only
-- 'maxTargetChars' of the result anyway.
maxSqlScanChars :: Int
maxSqlScanChars = 4096

-- | A where clause is cut to this many @(column, value)@ groups.
maxWhereGroups :: Int
maxWhereGroups = 20

-- | Files one process writes before it stops profiling, unless @IO_PROFILE_MAX_FILES@ says otherwise.
-- It stops a forgotten @IO_PROFILE_DIR@ from filling a disk; a perf run that needs more raises it or
-- samples with @IO_PROFILE_SAMPLE_EVERY@. Reaching it is logged once on stderr.
defaultMaxFiles :: Int
defaultMaxFiles = 50000

-- | How long to wait, after the response, for forks that are still running. A fork that never ends
-- (a long-lived loop) would otherwise keep the profile open and the summary unlogged for ever.
forkWaitMicros :: Int
forkWaitMicros = 30 * 1000 * 1000

-- Process-wide configuration, read once --------------------------------------------------------------

data ProfileConfig = ProfileConfig
  { pcDir :: FilePath,
    pcMode :: ProfileMode,
    pcSampleEvery :: Int,
    pcMaxFiles :: Int,
    -- | requests seen (for sampling)
    pcSeen :: IR.IORef Int,
    -- | profiles started (for the file cap)
    pcStarted :: IR.IORef Int,
    pcQueue :: ProfileQueue
  }

-- | The directory the profile files go to, from the value of @IO_PROFILE_DIR@. Unset, empty or only
-- blanks means profiling is off (an empty value must not mean "write into /"). Pure, so it can be tested
-- without touching the process environment.
chooseProfileDir :: Maybe String -> Maybe FilePath
chooseProfileDir mbRaw = case fmap (T.unpack . T.strip . T.pack) mbRaw of
  Just dir@(_ : _) -> Just dir
  _ -> Nothing

-- | What the environment asks for, from the values of @IO_MEMPROFILE_DIR@ and @IO_PROFILE_DIR@: the
-- directory and the 'ProfileMode'. @IO_MEMPROFILE_DIR@ wins when both are set; a blank value counts as
-- unset, so a blank @IO_MEMPROFILE_DIR@ neither overrides @IO_PROFILE_DIR@ nor points the files at @/@.
chooseProfile :: Maybe String -> Maybe String -> Maybe (FilePath, ProfileMode)
chooseProfile memRaw ioRaw = case (chooseProfileDir memRaw, chooseProfileDir ioRaw) of
  (Just dir, _) -> Just (dir, IOAndMemory)
  (_, Just dir) -> Just (dir, IOOnly)
  _ -> Nothing

-- | Makes sure the profile directory exists and only its owner can write to it: a missing directory is
-- created with mode 0700; an existing one that group or others can write to is refused (another user
-- could plant files or links in it).
prepareProfileDir :: FilePath -> IO ()
prepareProfileDir dir = do
  existed <- doesDirectoryExist dir
  if existed
    then do
      mode <- PF.fileMode <$> PF.getFileStatus dir
      when (mode .&. 0o022 /= 0) . ioError $ userError "the directory is writable by group or others"
    else do
      createDirectoryIfMissing True dir
      PF.setFileMode dir 0o700

-- | A queue for 'newIOProfiler'.
newProfileQueue :: IO ProfileQueue
newProfileQueue = newTBQueueIO (fromIntegral queueSize)

-- | Read once, on first use (the first request), not per request; later changes to the environment are
-- ignored. 'Nothing' (profiling off) also when the directory cannot be prepared; that is said once on
-- stderr. Starts the writer thread.
{-# NOINLINE profileConfig #-}
profileConfig :: Maybe ProfileConfig
profileConfig = unsafePerformIO $ do
  choice <- chooseProfile <$> lookupEnv "IO_MEMPROFILE_DIR" <*> lookupEnv "IO_PROFILE_DIR"
  case choice of
    Nothing -> pure Nothing
    Just (dir, mode) ->
      (Just <$> start dir mode) `catchAny` \e -> do
        IO.hPutStrLn IO.stderr ("the profile directory " <> dir <> " is ignored, profiling is off: " <> show e)
        pure Nothing
  where
    start dir mode = do
      prepareProfileDir dir
      sampleEvery <- max 1 . fromMaybe 1 . (>>= readMaybe) <$> lookupEnv "IO_PROFILE_SAMPLE_EVERY"
      maxFiles <- max 0 . fromMaybe defaultMaxFiles . (>>= readMaybe) <$> lookupEnv "IO_PROFILE_MAX_FILES"
      seen <- IR.newIORef 0
      started <- IR.newIORef 0
      queue <- newProfileQueue
      -- the writer must not inherit a mask from whichever thread happens to evaluate this first
      _ <- forkIOWithUnmask $ \unmask -> unmask . forever $ do
        job <- atomically (readTBQueue queue)
        job `catchAny` \_ -> pure ()
        reportDroppedProfiles `catchAny` \_ -> pure ()
      pure ProfileConfig {pcDir = dir, pcMode = mode, pcSampleEvery = sampleEvery, pcMaxFiles = maxFiles, pcSeen = seen, pcStarted = started, pcQueue = queue}

-- | A secret that lives only in this process: hashes in the profile cannot be reversed by someone who
-- only has the files.
{-# NOINLINE profileSalt #-}
profileSalt :: BS.ByteString
profileSalt = unsafePerformIO (getRandomBytes 32)

-- | Profiles dropped because the writer queue was full, not yet reported. Only a count: a dropped
-- profile is not kept.
{-# NOINLINE droppedProfiles #-}
droppedProfiles :: IR.IORef Int
droppedProfiles = unsafePerformIO (IR.newIORef 0)

-- | The number of profiles dropped since the last call (and resets it).
takeDroppedProfiles :: IO Int
takeDroppedProfiles = IR.atomicModifyIORef' droppedProfiles (0,)

-- | Run by the writer thread after each job: says on stderr how many profiles the full queue dropped.
reportDroppedProfiles :: IO ()
reportDroppedProfiles = do
  n <- takeDroppedProfiles
  when (n > 0) $ IO.hPutStrLn IO.stderr ("IO_PROFILE: " <> show n <> " profiles dropped, the writer queue was full")

-- Creating a profiler --------------------------------------------------------------------------------

data Admission = Admit | RefuseFirst | Refuse

-- | The profiler for one request/job, or 'Nothing' when @IO_PROFILE_DIR@ is not set, the request is not
-- sampled, or the file cap is reached. Does no disk access and never throws.
newIOProfilerFromEnv :: Text -> Text -> (Text -> IO ()) -> IO (Maybe IOProfiler)
newIOProfilerFromEnv reqId reqUrl logSummary = case profileConfig of
  Nothing -> pure Nothing
  Just cfg -> do
    n <- IR.atomicModifyIORef' cfg.pcSeen (\c -> (c + 1, c))
    if n `mod` cfg.pcSampleEvery /= 0
      then pure Nothing
      else do
        admission <- IR.atomicModifyIORef' cfg.pcStarted $ \c ->
          if c < cfg.pcMaxFiles then (c + 1, Admit) else if c == cfg.pcMaxFiles then (c + 1, RefuseFirst) else (c, Refuse)
        case admission of
          Admit -> (Just <$> newIOProfiler cfg.pcMode cfg.pcQueue cfg.pcDir reqId reqUrl logSummary) `catchAny` \_ -> pure Nothing
          RefuseFirst -> do
            IO.hPutStrLn IO.stderr ("IO_PROFILE_MAX_FILES=" <> show cfg.pcMaxFiles <> " reached, no more requests are profiled in this process")
            pure Nothing
          Refuse -> pure Nothing

-- | A profiler that will write @<dir>/<requestId>-<random>.jsonl@ through the given queue. No disk access.
-- Must be called on the thread that serves the request: its allocation counter is the baseline of the
-- @request-end@ line.
newIOProfiler :: ProfileMode -> ProfileQueue -> FilePath -> Text -> Text -> (Text -> IO ()) -> IO IOProfiler
newIOProfiler mode queue dir reqId reqUrl logSummary = do
  -- The request id comes from a client header: keep only safe file-name characters. Those are not
  -- unique ("a/b" and "ab" collide, and so do repeated ids), so every profiler also gets a random
  -- suffix; the original id stays in the header line.
  let safeName = T.unpack . T.take 64 $ T.filter (\c -> isAlphaNum c || c == '-' || c == '_') reqId
  suffix <- T.unpack . T.take 8 . UUID.toText <$> UUID.nextRandom
  startedAt <- nowMs
  eventsRef <- IR.newIORef (Open [] 0 0)
  totalsRef <- IR.newIORef M.empty
  stateRef <- IR.newIORef (ProfState 0 False False)
  allocStart <- case mode of
    IOAndMemory -> Just <$> getAllocationCounter
    IOOnly -> pure Nothing
  pure
    IOProfiler
      { ipRequestId = reqId,
        ipUrl = redactPath reqUrl,
        ipFilePath = dir <> "/" <> (if null safeName then "unknown" else safeName) <> "-" <> suffix <> ".jsonl",
        ipStartedAt = startedAt,
        ipQueue = queue,
        ipEvents = eventsRef,
        ipTotals = totalsRef,
        ipState = stateRef,
        ipLogSummary = logSummary,
        ipAllocStart = allocStart
      }

-- Recording ------------------------------------------------------------------------------------------

-- | 'recordIOEventWith' for an event that is already built.
recordIOEvent :: IOProfiler -> IOProfEvent -> IO ()
recordIOEvent p e = recordIOEventWith p e.layer e.kind e.startMs e.endMs e

-- | Keeps the event in memory (no disk access on the request path) and adds the call to the totals.
-- The event is an unevaluated argument: it is only built (redaction, hashing) when there is room for
-- it, and building it evaluates its strict fields. An event that cannot be built (an exception while
-- redacting) is counted as dropped. Once the profile is closed, nothing is kept or counted.
recordIOEventWith :: IOProfiler -> Text -> Text -> Double -> Double -> IOProfEvent -> IO ()
recordIOEventWith p lay k start end ev = do
  room <- hasRoom <$> IR.readIORef p.ipEvents
  built <- if room then (Just <$> evaluate ev) `catchAny` \_ -> pure Nothing else pure Nothing
  counted <- IR.atomicModifyIORef' p.ipEvents $ \case
    Closed -> (Closed, False)
    Open evs n d -> case built of
      Just e | n < maxEventsPerRequest -> (Open (e : evs) (n + 1) d, True)
      _ -> (Open evs n (d + 1), True)
  when counted . IR.atomicModifyIORef' p.ipTotals $ \m ->
    (M.insertWith addTot (lay <> "/" <> k) (Tot 1 (max 0 (end - start))) m, ())
  where
    hasRoom (Open _ n _) = n < maxEventsPerRequest
    hasRoom Closed = False
    addTot (Tot c1 t1) (Tot c2 t2) = Tot (c1 + c2) (t1 + t2)

-- | Reads the current thread's allocation counter, or 'Nothing' when this profiler does not measure
-- memory (the usual case: no counter is touched, and nothing runs in the monad @m@). The counter starts
-- at 0 for a new thread and goes DOWN by every byte the thread allocates, so bytes allocated = reading
-- before - reading after.
allocCounter :: MonadIO m => IOProfiler -> m (Maybe Int64)
allocCounter p = case p.ipAllocStart of
  Just _ -> liftIO (Just <$> getAllocationCounter)
  Nothing -> pure Nothing

-- | Bytes allocated between two 'allocCounter' readings taken on the same thread. Evaluated, so the
-- event does not hold on to the two readings.
allocBetween :: Maybe Int64 -> Maybe Int64 -> Maybe Int64
allocBetween (Just before) (Just after) = let !bytes = before - after in Just bytes
allocBetween _ _ = Nothing

-- | The sink handed to euler-hs: turns its physical-call events into profile lines. The caller's
-- code location (@Module:line@) is the event's @op@; SQL text has its literals removed (they carry the
-- values of the query). The text is cut first ('maxSqlScanChars'), then stripped: the cost on the
-- request thread does not grow with the size of the statement. A literal cut in the middle is never
-- closed, so it is dropped with the rest of the text.
profilerSink :: IOProfiler -> EIOP.IOProfileSink
profilerSink p = EIOP.IOProfileSink $ \e ->
  let (kindText, targetText) = case e.ioKind of
        EIOP.SqlCall -> ("sql", stripSqlLiterals (T.take maxSqlScanChars e.ioTarget))
        EIOP.KvRedisCall -> ("kvredis", e.ioTarget)
   in recordIOEventWith p "physical" kindText e.ioStartMs e.ioEndMs $
        mkEvent "physical" kindText e.ioCaller targetText e.ioStartMs e.ioEndMs e.ioThread Nothing e.ioOk

-- Redaction ------------------------------------------------------------------------------------------

-- | A short keyed hash: the same value gives the same text within this process (so repeated identical
-- calls can still be spotted), but it cannot be turned back into the value.
redactValue :: Text -> Text
redactValue v =
  "#" <> T.take 10 (TE.decodeUtf8 (convertToBase Base16 (HMAC.hmacGetDigest (HMAC.hmac profileSalt (TE.encodeUtf8 v) :: HMAC.HMAC SHA256))))

-- | A Redis or in-memory cache key without its dynamic parts. A segment stays only when it looks like a
-- code constant: letters, @_@ and @-@, at most 40 characters (@rider-platform@, @authTokenCacheKey@),
-- and only in the first two positions. Everything else becomes a keyed hash: every segment from the
-- third on, and the last segment of any key that has a @:@ (it is the dynamic part: an id, a token, a
-- phone, even when it happens to be all letters). A first segment that mixes in other characters keeps
-- only the part of its letters that ends in @-@ or @_@ (@driver-location-3f2c@ keeps @driver-location-@)
-- and hashes the rest; a mixed second segment is hashed whole (a token such as @abcd-ef12-...@ must not
-- leave its first characters in the file).
redactKey :: Text -> Text
redactKey k = T.intercalate ":" (zipWith seg [0 :: Int ..] segs)
  where
    segs = T.splitOn ":" k
    lastIx = length segs - 1
    seg i s
      | T.null s = s
      | i >= 2 || (i == lastIx && lastIx > 0) = redactValue s
      | isConstant s = s
      | i == 0 =
        let kept = T.take maxConstantChars . T.dropWhileEnd (\c -> c /= '-' && c /= '_') $ T.takeWhile isConstantChar s
         in kept <> redactValue (T.drop (T.length kept) s)
      | otherwise = redactValue s
    isConstant s = T.length s <= maxConstantChars && T.all isConstantChar s
    isConstantChar c = isAlpha c || c == '_' || c == '-'
    maxConstantChars = 40

-- | A URL path where only route words stay. The application normally passes the route template
-- (@/ui/driver/:driverId/location@), whose captures are @:name@ and stay; for a request no route matches,
-- the path is the raw one, and a segment that is not a route word (letters, @_@, @-@, at most two
-- trailing digits as in @v2@; at most 40 characters) is replaced by @:id@. This hides ids, tokens and
-- any secret written in the path.
redactPath :: Text -> Text
redactPath = T.intercalate "/" . map seg . T.splitOn "/"
  where
    seg s
      | T.null s || ":" `T.isPrefixOf` s || isRouteWord s = s
      | otherwise = ":id"
    isRouteWord s =
      let (word, digits) = T.span (\c -> isAlpha c || c == '_' || c == '-') s
       in not (T.null word) && T.length s <= 40 && T.length digits <= 2 && T.all isDigit digits

-- | The text recorded for a hook's target: keys are redacted, anything else is passed on as it is.
redactTarget :: Text -> Text -> Text
redactTarget k t
  | k == "rediskey" || k == "inmem" = redactKey t
  | otherwise = t

-- | A DB where clause (groups of @(column, value)@ pairs) with every value replaced by a keyed hash;
-- only the first 'maxWhereGroups' groups are kept.
redactWhere :: [[(Text, Text)]] -> Text
redactWhere groups =
  T.intercalate " | " [T.intercalate "," [c <> "=" <> redactValue v | (c, v) <- g] | g <- take maxWhereGroups groups]

-- | SQL text with every literal replaced by @?@, so that only its shape is left: table and column names
-- stay, values do not. Handled: @'...'@ strings (@''@ is a quote inside), @E'...'@ strings (where a
-- backslash escapes the next character, so @E'a\\'SECRET'@ is one string), dollar-quoted strings
-- (@$$...$$@, @$tag$...$tag$@), numbers (@12.5@, @1e10@, @0x1F@), and @--@ and @/* */@ comments (dropped).
-- Parameters (@$1@) and @"quoted identifiers"@ stay. A literal that is never closed swallows the rest
-- of the text. Postgres rules are assumed (@standard_conforming_strings@ on: a backslash is an escape
-- only in @E'...'@).
stripSqlLiterals :: Text -> Text
stripSqlLiterals = T.pack . go . T.unpack
  where
    go :: String -> String
    go [] = []
    go ('\'' : cs) = '?' : go (skipQuoted False cs)
    go ('"' : cs) = let (ident, rest) = quotedIdent cs in '"' : ident <> go rest
    go ('-' : '-' : cs) = go (dropWhile (/= '\n') cs)
    go ('/' : '*' : cs) = go (skipComment cs)
    go ('$' : cs@(d : _))
      | isDigit d = let (ds, rest) = span isDigit cs in '$' : ds <> go rest
    go ('$' : cs) = case span isIdentChar cs of
      (tag, '$' : rest) | validTag tag -> '?' : go (skipDollar tag rest)
      _ -> '$' : go cs
    go cs@(c : _)
      | isIdentStart c =
        let (word, rest) = span isIdentChar cs
         in case rest of
              ('\'' : rest') | word == "E" || word == "e" -> '?' : go (skipQuoted True rest')
              _ -> word <> go rest
      | isDigit c = '?' : go (dropWhile (\x -> isAlphaNum x || x == '.' || x == '_') cs)
    go (c : cs) = c : go cs

    isIdentStart c = isAlpha c || c == '_'
    isIdentChar c = isAlphaNum c || c == '_'
    validTag [] = True
    validTag (t : _) = isIdentStart t

    -- the text after the opening quote; a doubled quote is a quote inside the string
    skipQuoted :: Bool -> String -> String
    skipQuoted _ [] = []
    skipQuoted e ('\'' : '\'' : r) = skipQuoted e r
    skipQuoted _ ('\'' : r) = r
    skipQuoted True ('\\' : _ : r) = skipQuoted True r
    skipQuoted e (_ : r) = skipQuoted e r

    -- the text after the opening @$tag$@
    skipDollar :: String -> String -> String
    skipDollar _ [] = []
    skipDollar tag ('$' : r) = case stripPrefix (tag <> "$") r of
      Just rest -> rest
      Nothing -> skipDollar tag r
    skipDollar tag (_ : r) = skipDollar tag r

    skipComment :: String -> String
    skipComment [] = []
    skipComment ('*' : '/' : r) = r
    skipComment (_ : r) = skipComment r

    -- the text after the opening double quote, up to and including the closing one
    quotedIdent :: String -> (String, String)
    quotedIdent [] = ([], [])
    quotedIdent ('"' : '"' : r) = let (a, b) = quotedIdent r in ('"' : '"' : a, b)
    quotedIdent ('"' : r) = ("\"", r)
    quotedIdent (c : r) = let (a, b) = quotedIdent r in (c : a, b)

-- Fork counting and finishing ---------------------------------------------------------------------------

-- | Profiling must never break the code it watches: a failure inside it is dropped.
safely :: IO () -> IO ()
safely action = action `catchAny` \_ -> pure ()

forkStarted :: IOProfiler -> IO ()
forkStarted p = IR.atomicModifyIORef' p.ipState $ \s -> (s {psActiveForks = s.psActiveForks + 1}, ())

forkFinished :: IOProfiler -> IO ()
forkFinished p = safely $ do
  IR.atomicModifyIORef' p.ipState $ \s -> (s {psActiveForks = s.psActiveForks - 1}, ())
  finishIfDone p

-- | Call as the last thing a forked thread does, on that thread and BEFORE 'forkFinished' (which may
-- hand the profile to the writer, after which later lines are ignored). Records ONE line for the forked
-- thread: everything that thread allocated from the moment it started (its counter starts at 0),
-- including the fork bookkeeping. Does not include threads it forked itself: a thread started with
-- 'forkPeer' is not in this number but writes its own line ('profileFork' wraps it), while forks started
-- straight with euler-hs 'L.fork' / 'L.awaitableFork' (the KV connector does this for every KV+DB read)
-- write no such line. Does nothing unless this profiler measures memory.
recordForkEnd :: IOProfiler -> Text -> IO ()
recordForkEnd p tag = recordAllocLine p "fork-end" tag (\_ counter -> negate counter)

-- | Call once the response is out (from a cleanup that runs even if the request failed), on the thread
-- that created the profiler. Only atomic updates and a queue write: it never blocks and never throws. The
-- timer thread is started outside the caller's mask, so it can be killed.
-- When measuring memory it first records the @request-end@ line: the allocation of the request thread
-- only, from profiler creation until now. The whole request is NOT this number: add the @fork-end@ lines,
-- and remember that the euler-hs KV connector threads and raw 'forkIO' threads are in neither. The line
-- must come before 'finishIfDone', which can hand the profile to the writer.
markResponded :: IOProfiler -> IO ()
markResponded p = safely $ do
  recordAllocLine p "request-end" "" (-)
  IR.atomicModifyIORef' p.ipState $ \s -> (s {psResponded = True}, ())
  finishIfDone p
  -- Forks still running: finish anyway after 'forkWaitMicros'. Does nothing if they finish first.
  forksLeft <- psActiveForks <$> IR.readIORef p.ipState
  when (forksLeft > 0) $
    void $
      forkIOWithUnmask $ \unmask ->
        unmask (threadDelay forkWaitMicros >> finishAfterWait p) `catchAny` \_ -> pure ()

-- | Records one @meta/alloc/<op>@ line on the current thread, its bytes computed from 'ipAllocStart'
-- and the thread's allocation counter read now. Does nothing unless this profiler measures memory.
recordAllocLine :: IOProfiler -> Text -> Text -> (Int64 -> Int64 -> Int64) -> IO ()
recordAllocLine p alloc tag bytes = whenJust p.ipAllocStart $ \allocStart -> do
  counter <- getAllocationCounter
  tid <- myThreadId
  now <- nowMs
  recordIOEvent p (mkEvent "meta" "alloc" alloc tag now now (threadLabel tid) Nothing True) {allocBytes = Just $! bytes allocStart counter}

-- | Closes the profile exactly once (one atomic state change), when the response has been sent and no
-- forked thread is still running.
finishIfDone :: IOProfiler -> IO ()
finishIfDone p = do
  shouldFinish <- IR.atomicModifyIORef' p.ipState $ \s ->
    if s.psResponded && s.psActiveForks <= 0 && not s.psFinished
      then (s {psFinished = True}, True)
      else (s, False)
  when shouldFinish $ hand p

-- | Called 'forkWaitMicros' after the response: if forks are still running, records one @meta/timeout@
-- event naming how many, then closes the profile. Events those forks record later are ignored.
finishAfterWait :: IOProfiler -> IO ()
finishAfterWait p = do
  mbForksLeft <- IR.atomicModifyIORef' p.ipState $ \s ->
    if s.psFinished
      then (s, Nothing)
      else (s {psFinished = True}, Just s.psActiveForks)
  whenJust mbForksLeft $ \forksLeft -> do
    now <- nowMs
    recordIOEvent p $ mkEvent "meta" "timeout" "close" (show forksLeft <> " forks still running") now now "" Nothing False
    hand p

-- | Takes the events (later ones are ignored from now on) and hands them to the writer thread. One STM
-- transaction checks the queue and writes to it, so it never blocks. If the queue is full the profile is
-- dropped: only a counter is bumped on this thread (no disk access, no logging), and the writer thread
-- reports the count ('reportDroppedProfiles').
hand :: IOProfiler -> IO ()
hand p = do
  evs <- IR.atomicModifyIORef' p.ipEvents (Closed,)
  queued <- atomically $ do
    full <- isFullTBQueue p.ipQueue
    if full then pure False else writeTBQueue p.ipQueue (writeEventsAndSummary p evs) >> pure True
  unless queued $ IR.atomicModifyIORef' droppedProfiles (\n -> (n + 1, ()))

-- | Writes the events to a new 0600 file and logs the summary. Runs on the writer thread. A failing write
-- (full disk, ...) must not reach the application: the events are dropped and the summary says so. Only synchronous exceptions are caught ('catchAny' rethrows
-- asynchronous ones).
writeEventsAndSummary :: IOProfiler -> Events -> IO ()
writeEventsAndSummary p evs = do
  let (events, dropped) = case evs of
        Open es _ d -> (reverse es, d)
        Closed -> ([], 0)
  t0 <- nowMs
  written <- writeOnce events dropped t0 `catchAny` \_ -> pure Nothing
  ts <- IR.readIORef p.ipTotals
  let summary =
        A.object
          [ "requestId" A..= p.ipRequestId,
            "url" A..= p.ipUrl,
            "file" A..= p.ipFilePath,
            "events" A..= length events,
            "dropped" A..= dropped,
            "written" A..= isJust written,
            "writeMs" A..= written,
            "totals" A..= M.map (\(Tot c ms) -> A.object ["count" A..= c, "ms" A..= ms]) ts
          ]
  p.ipLogSummary (decodeUtf8 . BL.toStrict $ A.encode summary) `catchAny` \_ -> pure ()
  where
    writeOnce events dropped t0 =
      bracket (openNew p.ipFilePath) IO.hClose $ \h -> do
        BL.hPutStrLn h $ A.encode (A.object ["kind" A..= ("request" :: Text), "requestId" A..= p.ipRequestId, "url" A..= p.ipUrl, "start" A..= p.ipStartedAt])
        mapM_ (BL.hPutStrLn h . A.encode) events
        when (dropped > 0) $ do
          now <- nowMs
          BL.hPutStrLn h . A.encode $ mkEvent "meta" "dropped" "cap" (show dropped <> " events over the cap of " <> show maxEventsPerRequest) now now "" Nothing True
        t1 <- nowMs
        BL.hPutStrLn h . A.encode $ mkEvent "meta" "write" "events" (show (length events) <> " events") t0 t1 "" Nothing True
        pure (Just (t1 - t0))
    -- mode 0600 (owner only), and O_EXCL so an existing file (or a planted symlink) is never opened
    openNew path = do
      fd <- PIO.openFd path PIO.WriteOnly PIO.defaultFileFlags {PIO.creat = Just 0o600, PIO.exclusive = True}
      PIO.fdToHandle fd
