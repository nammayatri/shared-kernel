{-# LANGUAGE DerivingStrategies #-}

-- | Optional per-request IO profiler.
--
-- When the environment variable @IO_PROFILE_DIR@ is set, every request gets an
-- 'IOProfiler' that appends one JSON line per recorded event to
-- @<dir>/<requestId>.jsonl@. Setting @IO_MEMPROFILE_DIR@ instead gives the same
-- file plus the bytes the Haskell code allocated in every step (see
-- 'newIOProfilerFromEnv'). Both are off when unset. Events come from two places:
--
--   * shared-kernel's own hooks (Redis, DB, HTTP, Kafka, in-mem cache, timed
--     steps, forks), recorded through 'Kernel.Types.Logging.withIOProfile';
--   * euler-hs, which reports every physical SQL / KV-Redis call to the
--     'EulerHS.Extra.IOProfile.IOProfileSink' built by 'profilerSink'.
--
-- The file is closed, and one @IO_PROFILE@ summary line is logged, once the
-- response has been sent and every forked thread of the request has finished.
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

import Control.Concurrent (myThreadId)
import qualified Control.Concurrent.MVar as MV
import qualified Control.Exception as E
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
    -- | 'Nothing' once the file has been closed.
    ipHandle :: MV.MVar (Maybe IO.Handle),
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
      h <- IO.openFile path IO.WriteMode
      ( do
          IO.hSetEncoding h IO.utf8
          hVar <- MV.newMVar (Just h)
          totalsRef <- IR.newIORef M.empty
          stateRef <- IR.newIORef (ProfState 0 False False)
          startedAt <- nowMs
          allocStart <- case mode of
            IOAndMemory -> Just <$> getAllocationCounter
            IOOnly -> pure Nothing
          let p =
                IOProfiler
                  { ipRequestId = reqId,
                    ipUrl = reqUrl,
                    ipFilePath = path,
                    ipHandle = hVar,
                    ipTotals = totalsRef,
                    ipState = stateRef,
                    ipLogSummary = logSummary,
                    ipAllocStart = allocStart
                  }
          writeLine p (A.object ["kind" A..= ("request" :: Text), "requestId" A..= reqId, "url" A..= reqUrl, "start" A..= startedAt])
          pure p
        )
        `E.onException` IO.hClose h

-- | Appends one line. A failing write (full disk, ...) must not reach the application: the profile
-- of this request is dropped from then on (handle closed, later writes are no-ops). Only synchronous
-- exceptions are caught ('catchAny' rethrows asynchronous ones such as cancellation).
writeLine :: A.ToJSON a => IOProfiler -> a -> IO ()
writeLine p v = MV.modifyMVar_ p.ipHandle $ \case
  Nothing -> pure Nothing
  Just h ->
    (BL.hPutStrLn h (A.encode v) >> IO.hFlush h >> pure (Just h))
      `catchAny` \_ -> (IO.hClose h `catchAny` \_ -> pure ()) >> pure Nothing

recordIOEvent :: IOProfiler -> IOProfEvent -> IO ()
recordIOEvent p e = do
  IR.atomicModifyIORef' p.ipTotals $ \m ->
    (M.insertWith add (e.layer <> "/" <> e.kind) (1, e.endMs - e.startMs) m, ())
  writeLine p e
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
-- close the file). Writes the bytes the whole thread allocated: its counter started at 0, so minus the
-- counter is the total. Does nothing unless this profiler measures memory.
recordForkEnd :: IOProfiler -> Text -> IO ()
recordForkEnd p tag = recordAllocLine p "fork-end" tag (\_ counter -> negate counter)

-- | Call on the thread that created the profiler, once the response is out. When measuring memory it
-- first writes the bytes that thread allocated since the profiler was made; that line must come
-- before 'finishIfDone', which can close the file.
markResponded :: IOProfiler -> IO ()
markResponded p = do
  recordAllocLine p "request-end" "" (-)
  IR.atomicModifyIORef' p.ipState $ \s -> (s {psResponded = True}, ())
  finishIfDone p

-- | Writes one @meta/alloc/<op>@ line on the current thread, its bytes computed from 'ipAllocStart'
-- and the thread's allocation counter read now. Does nothing unless this profiler measures memory.
recordAllocLine :: IOProfiler -> Text -> Text -> (Int64 -> Int64 -> Int64) -> IO ()
recordAllocLine p op target bytes = whenJust p.ipAllocStart $ \allocStart -> do
  counter <- getAllocationCounter
  tid <- myThreadId
  now <- nowMs
  recordIOEvent p $ IOProfEvent "meta" "alloc" op target now now (show tid) Nothing True (Just (bytes allocStart counter))

-- | Logs the summary and closes the file exactly once, when the response has
-- been sent and no forked thread is still running.
finishIfDone :: IOProfiler -> IO ()
finishIfDone p = do
  shouldFinish <- IR.atomicModifyIORef' p.ipState $ \s ->
    if s.psResponded && s.psActiveForks <= 0 && not s.psFinished
      then (s {psFinished = True}, True)
      else (s, False)
  when shouldFinish $ do
    ts <- IR.readIORef p.ipTotals
    let summary =
          A.object
            [ "requestId" A..= p.ipRequestId,
              "url" A..= p.ipUrl,
              "file" A..= p.ipFilePath,
              "totals" A..= M.map (\(c, ms) -> A.object ["count" A..= c, "ms" A..= ms]) ts
            ]
    p.ipLogSummary . decodeUtf8 . BL.toStrict $ A.encode summary
    MV.modifyMVar_ p.ipHandle $ \case
      Nothing -> pure Nothing
      Just h -> IO.hClose h >> pure Nothing
