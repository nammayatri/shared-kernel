{-# LANGUAGE DerivingStrategies #-}

-- | Optional per-request IO profiler.
--
-- When the environment variable @IO_PROFILE_DIR@ is set, every request gets an
-- 'IOProfiler' that collects one JSON line per recorded event and writes them
-- all to @<dir>/<requestId>.jsonl@ at the end (see below), so the request never
-- waits on the disk. Setting @IO_MEMPROFILE_DIR@ instead gives the same file plus
-- the bytes the Haskell code allocated in every step (see 'newIOProfilerFromEnv').
-- Both are off when unset. Events come from two places:
--
--   * shared-kernel's own hooks (Redis, DB, HTTP, Kafka, in-mem cache, timed
--     steps, forks), recorded through 'Kernel.Types.Logging.withIOProfile';
--   * euler-hs, which reports every physical SQL / KV-Redis call to the
--     'EulerHS.Extra.IOProfile.IOProfileSink' built by 'profilerSink'.
--
-- The events are written, followed by one @meta/write@ line with the time the
-- write took, and one @IO_PROFILE@ summary line is logged, once the response has
-- been sent and every forked thread of the request has finished, or
-- 'forkWaitMicros' after the response if some fork is still running then.
-- Events still in memory when the process dies are lost.
module Kernel.Tools.IOProfiler
  ( IOProfiler,
    IOProfEvent (..),
    newIOProfilerFromEnv,
    profilerSink,
    recordIOEvent,
    nowMs,
    allocCounter,
    allocBetween,
    forkStarted,
    forkFinished,
    recordForkEnd,
    markResponded,
  )
where

import Control.Concurrent (forkIO, myThreadId)
import qualified Data.Aeson as A
import qualified Data.ByteString.Lazy.Char8 as BL
import Data.Char (isAlphaNum)
import qualified Data.IORef as IR
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import Data.Time.Clock.POSIX (getPOSIXTime)
import qualified Data.UUID as UUID
import qualified Data.UUID.V4 as UUID
import qualified EulerHS.Extra.IOProfile as EIOP
import GHC.Conc (getAllocationCounter)
import Kernel.Prelude
import System.Directory (createDirectoryIfMissing)
import System.Environment (lookupEnv)
import qualified System.IO as IO
import System.IO.Unsafe (unsafePerformIO)

data ProfState = ProfState
  { psActiveForks :: !Int,
    psResponded :: !Bool,
    psFinished :: !Bool
  }

data IOProfiler = IOProfiler
  { ipRequestId :: Text,
    ipUrl :: Text,
    ipFilePath :: FilePath,
    -- | Events recorded so far, newest first. 'Nothing' once they have been written: later events
    -- are dropped.
    ipEvents :: IR.IORef (Maybe [IOProfEvent]),
    -- | "layer/kind" -> (call count, summed ms)
    ipTotals :: IR.IORef (M.Map Text (Int, Double)),
    ipState :: IR.IORef ProfState,
    ipLogSummary :: Text -> IO (),
    -- | Allocation counter of the creating thread at creation. 'Just' only for profiles asked for with
    -- @IO_MEMPROFILE_DIR@; when 'Nothing' no allocation counter is ever read.
    ipAllocStart :: Maybe Int64
  }

-- | What a profile records: IO calls and times only (@IO_PROFILE_DIR@), or also the bytes allocated
-- (@IO_MEMPROFILE_DIR@).
data ProfileMode = IOOnly | IOAndMemory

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
    -- | Bytes the thread allocated while the event ran. 'Nothing' = not measured.
    allocBytes :: Maybe Int64
  }

instance A.ToJSON IOProfEvent where
  toJSON e =
    A.object $
      [ "layer" A..= e.layer,
        "kind" A..= e.kind,
        "op" A..= e.op,
        "target" A..= e.target,
        "start" A..= e.startMs,
        "end" A..= e.endMs,
        "ms" A..= (e.endMs - e.startMs),
        "thread" A..= e.thread,
        "ok" A..= e.ok
      ]
        <> maybe [] (\p -> ["parent" A..= p]) e.parentThread
        <> maybe [] (\b -> ["alloc" A..= b]) e.allocBytes

-- | Wall-clock milliseconds, the same clock euler-hs uses for its events.
nowMs :: IO Double
nowMs = (\t -> realToFrac t * 1000) <$> getPOSIXTime

-- | What the environment asks for: the directory and the 'ProfileMode'.
-- @IO_MEMPROFILE_DIR@ wins when both variables are set. A variable set to the empty string counts as
-- unset, so an empty @IO_MEMPROFILE_DIR@ neither overrides @IO_PROFILE_DIR@ nor points the files at @/@.
-- The environment is read once, on first use, so a request with both variables unset costs one
-- pattern match and nothing else.
{-# NOINLINE profileSwitch #-}
profileSwitch :: Maybe (FilePath, ProfileMode)
profileSwitch = unsafePerformIO $ do
  memDir <- lookupEnv "IO_MEMPROFILE_DIR"
  ioDir <- lookupEnv "IO_PROFILE_DIR"
  pure $ case (memDir, ioDir) of
    (Just dir@(_ : _), _) -> Just (dir, IOAndMemory)
    (_, Just dir@(_ : _)) -> Just (dir, IOOnly)
    _ -> Nothing

-- | The profiler the environment asks for, for one request/job: 'Nothing' when neither
-- @IO_PROFILE_DIR@ (IO calls and times) nor @IO_MEMPROFILE_DIR@ (the same plus bytes allocated per
-- step, per fork and per request) is set, or when the file cannot be set up (see 'newIOProfiler').
newIOProfilerFromEnv :: Text -> Text -> (Text -> IO ()) -> IO (Maybe IOProfiler)
newIOProfilerFromEnv reqId reqUrl logSummary = case profileSwitch of
  Nothing -> pure Nothing
  Just (dir, mode) -> newIOProfiler mode dir reqId reqUrl logSummary

-- | Reads the current thread's allocation counter, or 'Nothing' when this profiler does not measure
-- memory (the usual case: no counter is touched). The counter starts at 0 for a new thread and goes
-- DOWN by every byte the thread allocates, so bytes allocated = reading before - reading after.
allocCounter :: IOProfiler -> IO (Maybe Int64)
allocCounter p = case p.ipAllocStart of
  Just _ -> Just <$> getAllocationCounter
  Nothing -> pure Nothing

-- | Bytes allocated between two 'allocCounter' readings taken on the same thread.
allocBetween :: Maybe Int64 -> Maybe Int64 -> Maybe Int64
allocBetween before after = (-) <$> before <*> after

-- | Creates the profiler for one request/job, or 'Nothing' if its file cannot be set up (unwritable
-- directory, ...): profiling must never stop the request it observes, so the caller just carries on
-- without one. Any handle opened before a failure is closed again.
newIOProfiler :: ProfileMode -> FilePath -> Text -> Text -> (Text -> IO ()) -> IO (Maybe IOProfiler)
newIOProfiler mode dir reqId reqUrl logSummary = (Just <$> acquire) `catchAny` \_ -> pure Nothing
  where
    acquire = do
      createDirectoryIfMissing True dir
      -- The request id comes from a client header: keep only safe file-name characters. Those are not
      -- unique ("a/b" and "ab" collide, and so do repeated ids), so every profiler also gets a random
      -- suffix; the original id stays in the header line.
      let safeName = T.unpack . T.take 64 $ T.filter (\c -> isAlphaNum c || c == '-' || c == '_') reqId
      suffix <- T.unpack . T.take 8 . UUID.toText <$> UUID.nextRandom
      let path = dir <> "/" <> (if null safeName then "unknown" else safeName) <> "-" <> suffix <> ".jsonl"
      startedAt <- nowMs
      -- The header is written now, before the request does any work, so an unwritable file is found
      -- here; the events are appended at the end.
      IO.withFile path IO.WriteMode $ \h -> do
        IO.hSetEncoding h IO.utf8
        BL.hPutStrLn h $ A.encode (A.object ["kind" A..= ("request" :: Text), "requestId" A..= reqId, "url" A..= reqUrl, "start" A..= startedAt])
      eventsRef <- IR.newIORef (Just [])
      totalsRef <- IR.newIORef M.empty
      stateRef <- IR.newIORef (ProfState 0 False False)
      allocStart <- case mode of
        IOAndMemory -> Just <$> getAllocationCounter
        IOOnly -> pure Nothing
      pure
        IOProfiler
          { ipRequestId = reqId,
            ipUrl = reqUrl,
            ipFilePath = path,
            ipEvents = eventsRef,
            ipTotals = totalsRef,
            ipState = stateRef,
            ipLogSummary = logSummary,
            ipAllocStart = allocStart
          }

-- | Keeps the event in memory (no disk access on the request path) and adds it to the totals.
recordIOEvent :: IOProfiler -> IOProfEvent -> IO ()
recordIOEvent p e = do
  IR.atomicModifyIORef' p.ipTotals $ \m ->
    (M.insertWith add (e.layer <> "/" <> e.kind) (1, e.endMs - e.startMs) m, ())
  IR.atomicModifyIORef' p.ipEvents $ \evs -> ((e :) <$> evs, ())
  where
    add (c1, t1) (c2, t2) = (c1 + c2, t1 + t2)

-- | The sink handed to euler-hs: turns its physical-call events into profile lines.
profilerSink :: IOProfiler -> EIOP.IOProfileSink
profilerSink p = EIOP.IOProfileSink $ \e ->
  recordIOEvent p $
    IOProfEvent
      "physical"
      ( case e.ioKind of
          EIOP.SqlCall -> "sql"
          EIOP.KvRedisCall -> "kvredis"
      )
      ""
      e.ioTarget
      e.ioStartMs
      e.ioEndMs
      e.ioThread
      Nothing
      e.ioOk
      Nothing

forkStarted :: IOProfiler -> IO ()
forkStarted p = IR.atomicModifyIORef' p.ipState $ \s -> (s {psActiveForks = s.psActiveForks + 1}, ())

forkFinished :: IOProfiler -> IO ()
forkFinished p = do
  IR.atomicModifyIORef' p.ipState $ \s -> (s {psActiveForks = s.psActiveForks - 1}, ())
  finishIfDone p

-- | Call as the last thing a forked thread does, on that thread and BEFORE 'forkFinished' (which may
-- write the events out, after which later lines are dropped). Records the bytes the whole thread
-- allocated: its counter started at 0, so minus the counter is the total. Does nothing unless this
-- profiler measures memory.
recordForkEnd :: IOProfiler -> Text -> IO ()
recordForkEnd p tag = recordAllocLine p "fork-end" tag (\_ counter -> negate counter)

-- | How long to wait, after the response, for forks that are still running. A fork that never ends
-- (a long-lived loop) would otherwise keep the file open and the summary unlogged for ever.
forkWaitMicros :: Int
forkWaitMicros = 30 * 1000 * 1000

-- | Call on the thread that created the profiler, once the response is out. When measuring memory it
-- first records the bytes that thread allocated since the profiler was made; that line must come
-- before 'finishIfDone', which can write the events out.
markResponded :: IOProfiler -> IO ()
markResponded p = do
  recordAllocLine p "request-end" "" (-)
  IR.atomicModifyIORef' p.ipState $ \s -> (s {psResponded = True}, ())
  finishIfDone p
  -- Forks still running: finish anyway after 'forkWaitMicros'. Does nothing if they finish first.
  forksLeft <- psActiveForks <$> IR.readIORef p.ipState
  when (forksLeft > 0) . void . forkIO $ (threadDelay forkWaitMicros >> finishAfterWait p) `catchAny` \_ -> pure ()

-- | Records one @meta/alloc/<op>@ line on the current thread, its bytes computed from 'ipAllocStart'
-- and the thread's allocation counter read now. Does nothing unless this profiler measures memory.
recordAllocLine :: IOProfiler -> Text -> Text -> (Int64 -> Int64 -> Int64) -> IO ()
recordAllocLine p op target bytes = whenJust p.ipAllocStart $ \allocStart -> do
  counter <- getAllocationCounter
  tid <- myThreadId
  now <- nowMs
  recordIOEvent p $ IOProfEvent "meta" "alloc" op target now now (show tid) Nothing True (Just (bytes allocStart counter))

-- | Writes the events and logs the summary exactly once, when the response has
-- been sent and no forked thread is still running.
finishIfDone :: IOProfiler -> IO ()
finishIfDone p = do
  shouldFinish <- IR.atomicModifyIORef' p.ipState $ \s ->
    if s.psResponded && s.psActiveForks <= 0 && not s.psFinished
      then (s {psFinished = True}, True)
      else (s, False)
  when shouldFinish $ writeEventsAndSummary p

-- | Called 'forkWaitMicros' after the response: if forks are still running, writes one
-- @meta/timeout@ line naming how many, then writes the events and logs the summary. Events those forks
-- record later are dropped (the events have been written by then).
finishAfterWait :: IOProfiler -> IO ()
finishAfterWait p = do
  mbForksLeft <- IR.atomicModifyIORef' p.ipState $ \s ->
    if s.psFinished
      then (s, Nothing)
      else (s {psFinished = True}, Just s.psActiveForks)
  whenJust mbForksLeft $ \forksLeft -> do
    now <- nowMs
    recordIOEvent p $
      IOProfEvent "meta" "timeout" "close" (show forksLeft <> " forks still running") now now "" Nothing False Nothing
    writeEventsAndSummary p

-- | Writes every event kept in memory, then one @meta/write@ line with the time that write took (not
-- added to the totals: it is the profiler's own cost, after the response), then logs the summary.
-- A failing write (full disk, ...) must not reach the application: the events are dropped and the
-- summary says so. Only synchronous exceptions are caught ('catchAny' rethrows asynchronous ones).
writeEventsAndSummary :: IOProfiler -> IO ()
writeEventsAndSummary p = do
  mbEvents <- IR.atomicModifyIORef' p.ipEvents (Nothing,)
  let events = reverse (fromMaybe [] mbEvents)
  t0 <- nowMs
  written <-
    ( IO.withFile p.ipFilePath IO.AppendMode $ \h -> do
        IO.hSetEncoding h IO.utf8
        mapM_ (BL.hPutStrLn h . A.encode) events
        t1 <- nowMs
        BL.hPutStrLn h . A.encode $ IOProfEvent "meta" "write" "events" (show (length events) <> " events") t0 t1 "" Nothing True Nothing
        pure (Just (t1 - t0))
      )
      `catchAny` \_ -> pure Nothing
  ts <- IR.readIORef p.ipTotals
  let summary =
        A.object
          [ "requestId" A..= p.ipRequestId,
            "url" A..= p.ipUrl,
            "file" A..= p.ipFilePath,
            "events" A..= length events,
            "writeMs" A..= written,
            "totals" A..= M.map (\(c, ms) -> A.object ["count" A..= c, "ms" A..= ms]) ts
          ]
  p.ipLogSummary . decodeUtf8 . BL.toStrict $ A.encode summary
