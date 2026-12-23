{-
  Copyright 2022-23, Juspay India Pvt Ltd

  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program is

  distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS

  FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of the GNU Affero

  General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
module Kernel.Storage.InMem where

import qualified Control.Concurrent as CC
import qualified Control.Concurrent.MVar as MVar
import qualified Control.Exception as CE
import qualified Control.Monad.Catch as Catch
import qualified Crypto.Hash as Hash
import qualified Data.Aeson as Ae
import qualified Data.ByteArray as BA
import qualified Data.ByteString.Lazy as BSL
import qualified Data.HashMap.Strict as HM
import qualified Data.List as DL
import qualified Data.Map.Strict as Map
import Data.String.Conversions
import qualified Data.Text as T
import Data.Time (NominalDiffTime, diffUTCTime, timeToTimeOfDay, utctDayTime)
import Data.Typeable
import Database.Redis as Hedis
import qualified EulerHS.KVConnector.Utils as EulerKV
import EulerHS.Prelude
import GHC.Conc.Sync (fromThreadId)
import Kernel.Storage.Hedis.Config
import Kernel.Storage.Hedis.Queries (runInMultiCloudRedisWrite, setExp)
import Kernel.Storage.InMem.Management.SidecarClient (callRefresh, callRegisterKey)
import Kernel.Storage.InMem.Management.Types (RegisterKeyRequest (..), SidecarRefreshRequest (..))
import Kernel.Types.App (MonadFlow)
import Kernel.Types.CacheFlow
import Kernel.Types.Forkable (fork)
import Kernel.Types.TryException (TryException)
import Kernel.Types.Version (masterCloudType)
import Kernel.Utils.Logging (logError, logWarning)
import Kernel.Utils.Time (Seconds, UTCTime, addUTCTime, getCurrentTime, threadDelaySec)
import qualified Network.HTTP.Client as HTTP
import qualified Prometheus as Prom
import Servant.Client (parseBaseUrl)
import qualified System.Environment as Se
import System.IO.Unsafe (unsafePerformIO)
import qualified System.Random as Random
import qualified System.Timeout as Timeout
import Text.Hex (encodeHex)

defaultInMemCacheInfo :: UTCTime -> InMemCacheInfo
defaultInMemCacheInfo now = InMemCacheInfo {cache = mempty, cacheSize = 0, createdAt = now, clearCount = 0, latestClears = mempty, clearsForgottenThrough = 0}

headMay :: [x] -> Maybe x
headMay [] = Nothing
headMay (x : _xs) = Just x

-- No per-fetch Prometheus timing here: it was redundant with the datastore/handler
-- metrics and, keyed by cache key, was an unbounded-cardinality registry leak. The rebuild
-- metrics below are labelled by 'keyFamily', which is bounded.
withInMemCache :: forall b r m. (Ae.ToJSON b, MonadFlow m, MonadReader r m, HasInMemEnv r, Typeable b) => [Text] -> Seconds -> m b -> m b
withInMemCache cacheKeys ttlInSeconds fn = do
  inMemEnv <- asks (.inMemEnv)
  if inMemEnv.enableInMem && ttlInSeconds > 0
    then do
      let key = cs . T.intercalate (":" :: Text) $ cacheKeys
      let keyType = show $ typeRep (Proxy :: Proxy b)
      -- Adding response type to the key to help reduce chances of collisions.
      let mbCacheKey
            | length key > 200 = do
              let hashedKey = BA.convert @(Hash.Digest Hash.SHA256) $ Hash.hashlazy (encodeUtf8 key)
              Just $ encodeHex hashedKey <> keyType
            | length key < 2 = Nothing
            | otherwise = Just $ key <> keyType
      case mbCacheKey of
        Nothing -> fn
        Just cacheKey -> readThrough inMemEnv cacheKey ttlInSeconds fn
    else fn

-- | Serve a key from the cache, rebuilding it as the key's state requires:
--
-- * fresh: return it;
-- * stale, and listed in 'backgroundRefreshKeys', for at most 'maxStale': return the old
--   value while one background rebuild runs. Only the read that starts the rebuild waits for
--   it, up to 'backgroundRefreshWait'. Not inside a loader ('withFreshReads'): there the key
--   is rebuilt now instead;
-- * missing, expired, or stale for too long: rebuild now, once per pod when 'singleFlight'
--   is on or the key is listed.
readThrough :: forall b m. (Ae.ToJSON b, MonadFlow m, Typeable b) => InMemEnv -> Text -> Seconds -> m b -> m b
readThrough env cacheKey ttlInSeconds fn = do
  let settings = env.inMemSettings
  now <- getCurrentTime
  mbEntry <- HM.lookup cacheKey . (.cache) <$> liftIO (readIORef env.inMemHashMap)
  -- The key carries the type name, so the cast only fails on a genuine collision; treat
  -- that as a miss rather than returning a value of the wrong type.
  let usable = mbEntry >>= \keyInfo -> case cachedValue keyInfo of InMemValue a -> fmap (\v -> (keyInfo, v)) (cast a)
  case usable of
    Just (keyInfo, value)
      | isFresh now keyInfo -> do
        touch now keyInfo
        pure value
      | isBackgroundRefreshKey settings cacheKey && staleFor now keyInfo <= settings.maxStale -> do
        -- A loader building another key must not build it from this key's old value: the other
        -- key would be stored as fresh, with its own TTL, long after this one is refreshed. It
        -- waits for this key's rebuild instead (joining the one running, if any).
        freshOnly <- freshReadsRequired
        if freshOnly
          then rebuildNow env cacheKey ttlInSeconds fn
          else serveStale env cacheKey ttlInSeconds fn value
    _ -> rebuildNow env cacheKey ttlInSeconds fn
  where
    -- Touch lastUsed at most once per 10s per key: LRU eviction needs real usage info, but
    -- a write per read would make every hit contend on the shared IORef.
    touch now keyInfo =
      when (addUTCTime 10 keyInfo.lastUsed < now) $
        liftIO $
          atomicModifyIORef' env.inMemHashMap $ \cur ->
            (cur {cache = HM.adjust (\(i :: InMemKeyInfo) -> i {lastUsed = now}) cacheKey (cache cur)}, ())

expiresAt :: InMemKeyInfo -> UTCTime
expiresAt keyInfo = addUTCTime (fromIntegral keyInfo.ttlInSeconds) keyInfo.createdAt

isFresh :: UTCTime -> InMemKeyInfo -> Bool
isFresh now keyInfo = isNothing keyInfo.staleSince && expiresAt keyInfo > now

-- | How long the entry has been stale: since its expiry or since a clear marked it,
-- whichever came first. Zero or less for a fresh entry.
staleFor :: UTCTime -> InMemKeyInfo -> NominalDiffTime
staleFor now keyInfo = diffUTCTime now (maybe (expiresAt keyInfo) (min (expiresAt keyInfo)) keyInfo.staleSince)

-- | A stale background-refresh key. The read that starts the background rebuild waits up to
-- 'backgroundRefreshWait' for it (less if the value is closer than that to 'maxStale'); any
-- other read takes the rebuild's result only if it is already there. Otherwise the old value is
-- returned.
serveStale :: forall b m. (Ae.ToJSON b, MonadFlow m, Typeable b) => InMemEnv -> Text -> Seconds -> m b -> b -> m b
serveStale env cacheKey ttlInSeconds fn oldValue = do
  let settings = env.inMemSettings
  fresh <-
    withClaim env cacheKey (max settings.rebuildWaitLimit settings.maxStale) (Just settings.maxBackgroundRebuilds) onClaimed $ \case
      -- No timer and no blocking here: during a long rebuild of a hot key this is most reads.
      Joined running -> liftIO (MVar.tryReadMVar running.inFlightResult) >>= usableResult env cacheKey running
      _ -> pure Nothing
  case fresh of
    Just value -> pure value
    Nothing -> do
      liftIO $ Prom.incCounter inMemStaleServed
      pure oldValue
  where
    onClaimed mine owner = do
      cached <- freshCached env cacheKey
      case cached of
        -- Rebuilt between this request's lookup and its claim: nothing to start.
        Just value -> do
          finishRebuild env cacheKey mine (Just (InMemValue value))
          pure (Just value)
        Nothing -> do
          let settings = env.inMemSettings
          startBackgroundRebuild env cacheKey ttlInSeconds fn mine owner
          -- Not past 'maxStale': with less stale time left than 'backgroundRefreshWait', wait
          -- only that long. An entry gone meanwhile leaves no time to wait.
          now <- getCurrentTime
          staleLeft <- maybe 0 (\keyInfo -> settings.maxStale - staleFor now keyInfo) . HM.lookup cacheKey . (.cache) <$> liftIO (readIORef env.inMemHashMap)
          let waitFor = min settings.backgroundRefreshWait staleLeft
          result <-
            if waitFor <= 0
              then pure Nothing
              else liftIO $ awaitRebuild waitFor mine
          usableResult env cacheKey mine result

-- | Run the claimed rebuild in a forked thread. The forked thread runs the loader only if it
-- takes @owner@ first; if this request ended first (it was cancelled, or 'fork' threw), the
-- request has already dropped the record, and the forked thread does nothing. So the rebuild
-- is never left running without its record, and never runs twice.
startBackgroundRebuild :: forall b m. (Ae.ToJSON b, MonadFlow m, Typeable b) => InMemEnv -> Text -> Seconds -> m b -> InMemInFlight -> MVar () -> m ()
startBackgroundRebuild env cacheKey ttlInSeconds fn mine owner =
  fork "inmem-background-rebuild" $ do
    mineToRun <- liftIO $ MVar.tryPutMVar owner ()
    when mineToRun $
      -- The record is released here too, not only by 'runRebuild': the timer can fire before
      -- 'runRebuild' has installed its own release, and the record must not outlive this thread.
      flip Catch.finally (finishRebuild env cacheKey mine Nothing) $
        -- Timed from the claim, the clock the record is counted on, not from when this thread
        -- got to run: a thread that starts late must not outlive its record.
        void (asSynchronous (withRebuildDeadline (addUTCTime maxAge mine.inFlightStartedAt) logCancel (runRebuild env cacheKey ttlInSeconds fn mine "background")))
          -- The timer's cancel ('CE.ThreadKilled', already logged) is asynchronous, so it passes
          -- this handler and ends the thread quietly.
          `catch` logFailure
  where
    maxAge = inFlightMaxAge env.inMemSettings
    logCancel = logError ("in-mem background rebuild of " <> cacheKey <> " cancelled after " <> show maxAge <> ", counted from its claim")
    logFailure (e :: SomeException) = do
      let failure = maybe e (\(BackgroundRebuildFailure inner) -> inner) (fromException e)
      description <- liftIO (describeException failure)
      logError ("in-mem background rebuild failed for " <> cacheKey <> ": " <> description)

-- | An asynchronous-typed exception that a background loader threw itself (a rethrown
-- 'AsyncCancelled', a 'HeapOverflow'), carried as an ordinary exception: see 'asSynchronous'.
newtype BackgroundRebuildFailure = BackgroundRebuildFailure SomeException
  deriving (Show)

instance Exception BackgroundRebuildFailure

-- | Rethrow an asynchronous-typed exception that ends the action, other than a stop request
-- ('isStopRequest'), as a 'BackgroundRebuildFailure'. A flow's 'catch' never sees
-- asynchronous-typed exceptions, so without this one would end the forked thread and reach the
-- runtime's uncaught-exception handler instead of being logged as the rebuild's failure. Its
-- 'Catch.generalBracket' does see them, and an exception thrown by the release replaces the one
-- that ended the action.
asSynchronous :: Catch.MonadMask m => m a -> m a
asSynchronous action = fst <$> Catch.generalBracket (pure ()) carry (const action)
  where
    carry _ (Catch.ExitCaseException e)
      | isJust (fromException e :: Maybe CE.SomeAsyncException) && not (isStopRequest e) = Catch.throwM (BackgroundRebuildFailure e)
    carry _ _ = pure ()

-- | Run the action on this thread, cancelling it if it is still running after @limit@: a timer
-- thread throws it 'CE.ThreadKilled'. That is an asynchronous exception, so a loader's
-- catch-all (safe-exceptions style) cannot swallow it, and the forked thread's top-level
-- handler drops it without printing. @onCancel@ runs when it was the timer that ended the
-- action. It is observed through 'Catch.generalBracket', not a handler: a flow's 'catch' never
-- sees asynchronous exceptions, while its 'Catch.generalBracket' does.
--
-- The timer is killed as soon as the action ends, uninterruptibly, as base's 'Timeout.timeout'
-- does: an interruptible kill would let a timer that is already throwing reach this thread
-- after the action has finished. A cancel is reported only when the action ended with the
-- timer's own 'CE.ThreadKilled'; one that failed by itself as the timer fired is not.
withRebuildTimeout :: (MonadIO m, Catch.MonadMask m) => NominalDiffTime -> m () -> m a -> m a
withRebuildTimeout limit onCancel action = do
  now <- liftIO getCurrentTime
  withRebuildDeadline (addUTCTime limit now) onCancel action

-- | 'withRebuildTimeout' with an absolute deadline. The timer sleeps in steps of at most
-- 'timerStep' and checks the clock after each, rather than sleeping the whole limit at once: a
-- timer that only gets to run late (a GC pause, a busy run queue), or a sleep the runtime could
-- not wake on time, delays the cancel by one step at most, not by the whole limit.
withRebuildDeadline :: (MonadIO m, Catch.MonadMask m) => UTCTime -> m () -> m a -> m a
withRebuildDeadline deadline onCancel action = do
  me <- liftIO CC.myThreadId
  fired <- liftIO $ newIORef False
  let untilDeadline = do
        now <- getCurrentTime
        let left = diffUTCTime deadline now
        when (left > 0) $ CC.threadDelay (toMicros (min timerStep left)) >> untilDeadline
      startTimer = liftIO $
        CC.forkIOWithUnmask $ \unmask -> unmask $ do
          untilDeadline
          writeIORef fired True
          CE.throwTo me CE.ThreadKilled
      stopTimer timer exitCase = do
        liftIO $ CE.uninterruptibleMask_ (CC.killThread timer)
        case exitCase of
          Catch.ExitCaseException e
            | Just CE.ThreadKilled <- fromException e -> whenM (liftIO (readIORef fired)) onCancel
          _ -> pure ()
  fst <$> Catch.generalBracket startTimer stopTimer (const action)

-- | The longest a rebuild timer sleeps before checking the clock again ('withRebuildDeadline').
timerStep :: NominalDiffTime
timerStep = 0.05

-- | Rebuild the key on this request. With 'singleFlight' on, or for a background-refresh
-- key, a request that finds another request's rebuild of the key running waits for it instead
-- of loading the value next to it.
--
-- A rebuild holds a lease of 'rebuildWaitLimit' from its start: requests join it and wait on it
-- only while the lease lasts. When it runs out (the load is stuck, or slower than the limit),
-- its waiters claim again: the first one registers one new shared rebuild and the rest wait on
-- that, rather than each loading alone. The overdue rebuild is left to run, unregistered. So
-- does a failed rebuild, or one a clear overtook: the waiters claim again and share one new one.
--
-- A request waits at most 2 x 'rebuildWaitLimit' from its arrival in all (or until
-- 'maxClaimAttempts' rebuilds failed). Then it uses a value stored meanwhile if there is one,
-- and otherwise builds the value alone.
rebuildNow :: forall b m. (Ae.ToJSON b, MonadFlow m, Typeable b) => InMemEnv -> Text -> Seconds -> m b -> m b
rebuildNow env cacheKey ttlInSeconds fn
  | settings.singleFlight || isBackgroundRefreshKey settings cacheKey = do
    arrived <- getCurrentTime
    attempt arrived (addUTCTime (2 * settings.rebuildWaitLimit) arrived) False (1 :: Int) (0 :: Int)
  | otherwise = unshared "unshared"
  where
    settings = env.inMemSettings
    -- @failures@: waits that ended in a failed rebuild; @clearWakes@: waits ended because a
    -- clear overtook the rebuild. A clear says nothing about the data source, so it does not use
    -- up an attempt: the waiters claim again and share one new rebuild. Past 'maxClearWakes' (a
    -- burst of clears), waiters stop asking for a value newer than every clear (@lenient@): they
    -- take a rebuild's result even if a clear overtook it, as long as its load started after the
    -- request arrived. That value is no staler than the one the request would have loaded
    -- itself, and they still share one rebuild instead of all loading at once. It is returned,
    -- never stored.
    attempt arrived deadline lenient failures clearWakes = do
      outcome <- withClaim env cacheKey settings.rebuildWaitLimit Nothing (\mine _ -> Right <$> buildClaimed mine) $ \case
        Joined running -> do
          -- Until the rebuild's lease runs out, and never past this request's own deadline.
          let waitUntil = min deadline (addUTCTime settings.rebuildWaitLimit running.inFlightStartedAt)
              leftOfWait = (\now -> diffUTCTime waitUntil now) <$> getCurrentTime
          woken <- leftOfWait >>= \remaining -> liftIO (awaitRebuild remaining running)
          result <- case woken of
            -- Woken by a clear with no value yet: on its lenient try a waiter keeps waiting for
            -- the rebuild's own value, since it will take an overtaken one.
            Just Nothing
              | lenient && running.inFlightStartedAt >= arrived ->
                leftOfWait >>= \remaining -> liftIO (Timeout.timeout (toMicros remaining) (MVar.readMVar running.inFlightResult))
            _ -> pure woken
          when (isNothing result) $ incCounter inMemWaitTimeouts (keyFamily settings cacheKey)
          mbValue <- usableResult env cacheKey running result
          -- Read after 'usableResult': a clear that lands between the two reads then counts as a
          -- clear (no attempt used), not as a failed rebuild.
          cacheInfo <- liftIO $ readIORef env.inMemHashMap
          let recentEnough = case result of
                Just (Just (InMemValue a)) | lenient && running.inFlightStartedAt >= arrived -> cast a
                _ -> Nothing
          pure $ case mbValue <|> recentEnough of
            Just value -> Right value
            Nothing
              | isNothing result -> Left WaitOutOfTime
              | clearedSince cacheInfo running.inFlightClearCount cacheKey -> Left WaitOvertaken
              | otherwise -> Left WaitFailed
        -- Only a claim with a background cap gets anything else.
        _ -> Right <$> unshared "fallback"
      case outcome of
        Right value -> pure value
        Left WaitOutOfTime -> do
          now <- getCurrentTime
          -- The rebuild's lease ran out first: claim again. The first request here takes the key
          -- over with one new shared rebuild; the others join that one.
          if now < deadline then attempt arrived deadline lenient failures clearWakes else afterWaiting
        Left WaitOvertaken
          | clearWakes < maxClearWakes -> attempt arrived deadline False failures (clearWakes + 1)
          | not lenient -> attempt arrived deadline True failures clearWakes
        Left _
          | failures < maxClaimAttempts -> attempt arrived deadline lenient (failures + 1) clearWakes
          | otherwise -> afterWaiting
    -- Out of time or attempts: a value stored meanwhile (the rebuild this request waited on may
    -- have finished just after it stopped waiting) beats loading it again.
    afterWaiting = freshCached env cacheKey >>= maybe (unshared "fallback") pure
    buildClaimed mine = do
      cached <- freshCached env cacheKey
      case cached of
        -- Stored between this request's lookup (or its last wait) and its claim, by a
        -- rebuild that has already ended: use it rather than rebuilding again.
        Just value -> do
          finishRebuild env cacheKey mine (Just (InMemValue value))
          pure value
        Nothing -> runRebuild env cacheKey ttlInSeconds fn mine "sync"
    -- A rebuild other requests do not wait on: it is not registered as in flight.
    unshared mode = do
      mine <- newRebuild env
      runRebuild env cacheKey ttlInSeconds fn mine mode

-- | Run the action so that its cache reads never get a stale value: a stale background-refresh
-- key read inside it is rebuilt, or waited for, instead ('readThrough'). 'runRebuild' runs every
-- loader this way, so a key built from another cached key is built from that key's current
-- value, never from the old one it serves while refreshing.
--
-- Marked per thread, not with a flow-local option: a flow's local options can be shared by
-- concurrent flows, and a thread is what runs the loader. A loader that forks does not carry
-- the mark into the forked thread.
withFreshReads :: (MonadIO m, Catch.MonadMask m) => m a -> m a
withFreshReads action = do
  me <- liftIO (fromThreadId <$> CC.myThreadId)
  Catch.bracket_ (liftIO (enter me)) (liftIO (leave me)) action
  where
    -- A count per thread, so a loader running inside another one's scope leaves it as it was.
    enter me = atomicModifyIORef' freshReadThreads (\threads -> (Map.insertWith (+) me (1 :: Int) threads, ()))
    leave me = atomicModifyIORef' freshReadThreads (\threads -> (Map.update (\n -> if n <= 1 then Nothing else Just (n - 1)) me threads, ()))

-- | Whether this thread is inside 'withFreshReads'.
freshReadsRequired :: MonadIO m => m Bool
freshReadsRequired = liftIO $ do
  me <- fromThreadId <$> CC.myThreadId
  Map.member me <$> readIORef freshReadThreads

-- | The threads inside 'withFreshReads', by thread number, with how many scopes deep each is. An
-- entry lasts only while its scope runs. Numbers, not 'CC.ThreadId's: holding a ThreadId keeps
-- its thread reachable, so a thread blocked forever would never get 'BlockedIndefinitelyOnMVar'.
{-# NOINLINE freshReadThreads #-}
freshReadThreads :: IORef (Map.Map Word64 Int)
freshReadThreads = unsafePerformIO (newIORef Map.empty)

-- | The key's cached value, if it is fresh and of the expected type.
freshCached :: forall b m. (MonadIO m, Typeable b) => InMemEnv -> Text -> m (Maybe b)
freshCached env cacheKey = do
  now <- liftIO getCurrentTime
  mbEntry <- HM.lookup cacheKey . (.cache) <$> liftIO (readIORef env.inMemHashMap)
  pure $ case mbEntry of
    Just keyInfo | isFresh now keyInfo -> case cachedValue keyInfo of InMemValue a -> cast a
    _ -> Nothing

-- | Why a request stopped waiting on another request's rebuild without a value it could use.
data WaitEnd
  = -- | The rebuild's lease ('rebuildWaitLimit' from its start), or the request's own deadline,
    -- ran out while the rebuild ran.
    WaitOutOfTime
  | -- | A clear covering the key came after the rebuild started.
    WaitOvertaken
  | -- | The rebuild failed.
    WaitFailed

-- | How many times a request claims again after a rebuild it waited on failed, before building
-- the value alone. A lease running out is not an attempt: the waiters claim again.
maxClaimAttempts :: Int
maxClaimAttempts = 2

-- | How many times a request claims again because a clear overtook the rebuild it waited on.
maxClearWakes :: Int
maxClearWakes = 8

-- | The value a rebuild handed over, if it succeeded, has the expected type, and no clear
-- covering the key came after it started.
usableResult :: forall b m. (MonadIO m, Typeable b) => InMemEnv -> Text -> InMemInFlight -> Maybe (Maybe InMemValue) -> m (Maybe b)
usableResult env cacheKey rebuild result = do
  cacheInfo <- liftIO $ readIORef env.inMemHashMap
  pure $ case result of
    Just (Just (InMemValue a)) | not (clearedSince cacheInfo rebuild.inFlightClearCount cacheKey) -> cast a
    _ -> Nothing

-- | Wait up to @limit@ for the rebuild to end or be overtaken by a clear ('inFlightWake'), then
-- take its result if it has one. 'Nothing': still running at the limit; 'Just Nothing': it
-- failed, or a clear overtook it before it had a value; 'Just (Just v)': its value.
awaitRebuild :: NominalDiffTime -> InMemInFlight -> IO (Maybe (Maybe InMemValue))
awaitRebuild limit rebuild = do
  woken <- Timeout.timeout (toMicros limit) (MVar.readMVar rebuild.inFlightWake)
  case woken of
    Nothing -> pure Nothing
    Just () -> Just . join <$> MVar.tryReadMVar rebuild.inFlightResult

data Claim
  = -- | This request registered the rebuild and must run it.
    Claimed InMemInFlight
  | -- | Another request's rebuild of the key is live: wait on it, or use its result.
    Joined InMemInFlight
  | -- | A background claim: no rebuild is live and every background slot is taken.
    NoSlot
  | -- | A background claim: a rebuild of this key it cannot join (a clear overtook it, or it is
    -- past its lease) is still running. A second one is not started next to it; the next read
    -- after it ends starts one.
    Busy

-- | Claim the key's rebuild ('claimRebuild'). If this request registered it, run @onClaimed@
-- with the record and an "owner" flag, and drop the record if @onClaimed@ ends in an
-- exception, unless a forked rebuild took the flag first and so owns the record. The claim
-- and the handler are set up with async exceptions masked, so a request cancelled right after
-- its claim cannot leave the record behind.
withClaim :: MonadFlow m => InMemEnv -> Text -> NominalDiffTime -> Maybe Int -> (InMemInFlight -> MVar () -> m a) -> (Claim -> m a) -> m a
withClaim env cacheKey aliveFor backgroundCap onClaimed onOther =
  Catch.mask $ \unmask -> do
    claim <- claimRebuild env cacheKey aliveFor backgroundCap
    case claim of
      Claimed mine -> do
        owner <- liftIO MVar.newEmptyMVar
        let giveUp = do
              ours <- liftIO $ MVar.tryPutMVar owner ()
              when ours $ finishRebuild env cacheKey mine Nothing
        unmask (onClaimed mine owner) `onException` giveUp
      other -> unmask (onOther other)

-- | Join the live rebuild of this key, or register a new one. A rebuild is live if it is younger
-- than @aliveFor@ (its lease: 'rebuildWaitLimit' for a sync claim) and no clear covering the key
-- came after it started (its result would be thrown away). A rebuild that old may be stuck: the
-- claim takes the key over with a new rebuild that later readers share. The old one keeps
-- running, unregistered, or under 'supersededKey' if it is a background rebuild.
--
-- A background claim ('Just' cap) gets 'Busy' while another rebuild of the key that it cannot
-- join may still be running (its record is younger than 'inFlightPruneAge'): one a clear
-- overtook, one past @aliveFor@, or one a newer claim replaced (kept under 'supersededKey'). It gets 'NoSlot' when @cap@ background rebuilds are
-- running. Running background rebuilds are counted from the in-flight records, the superseded
-- ones included, so a replaced background rebuild holds its slot until it ends; and a record a
-- killed thread left behind frees its slot when the cleanup cycle prunes it.
claimRebuild :: MonadFlow m => InMemEnv -> Text -> NominalDiffTime -> Maybe Int -> m Claim
claimRebuild env cacheKey aliveFor backgroundCap = do
  now <- getCurrentTime
  cacheInfo <- liftIO $ readIORef env.inMemHashMap
  let background = isJust backgroundCap
      young running = diffUTCTime now running.inFlightStartedAt < aliveFor
      -- Still running, as far as anyone can tell: a rebuild drops its own record when it ends,
      -- and only a record older than 'inFlightPruneAge' is taken for one left behind.
      stillRunning running = diffUTCTime now running.inFlightStartedAt < inFlightPruneAge env.inMemSettings
      isLive running =
        young running
          && stillRunning running
          && not (clearedSince cacheInfo running.inFlightClearCount cacheKey)
      decide inFlight = case HM.lookup cacheKey inFlight of
        Just running | isLive running -> Just (Joined running)
        Just running | background && stillRunning running -> Just Busy
        _
          | background,
            Just superseded <- HM.lookup (supersededKey cacheKey) inFlight,
            stillRunning superseded ->
            Just Busy
        _ -> Nothing
  -- A plain read first: joining, or finding the key busy, needs no write to the shared map.
  inFlightNow <- liftIO $ readIORef env.inMemInFlight
  case decide inFlightNow of
    Just claim -> pure claim
    Nothing -> do
      resultVar <- liftIO MVar.newEmptyMVar
      wakeVar <- liftIO MVar.newEmptyMVar
      -- The clear count is the one read before the loader runs, so a clear that lands while
      -- it runs is always seen as coming after it.
      let mine =
            InMemInFlight
              { inFlightStartedAt = now,
                inFlightClearCount = cacheInfo.clearCount,
                inFlightResult = resultVar,
                inFlightWake = wakeVar,
                inFlightBackground = background
              }
          backgroundRunning = HM.foldl' (\n running -> if running.inFlightBackground then n + 1 else n) (0 :: Int)
      claim <-
        liftIO $
          atomicModifyIORef' env.inMemInFlight $ \inFlight ->
            case decide inFlight of
              Just found -> (inFlight, found)
              Nothing ->
                let -- A replaced background rebuild may still be running: keep it counted.
                    withoutReplaced = case HM.lookup cacheKey inFlight of
                      Just running | running.inFlightBackground -> HM.insert (supersededKey cacheKey) running (HM.delete cacheKey inFlight)
                      _ -> HM.delete cacheKey inFlight
                 in case backgroundCap of
                      Just cap | backgroundRunning withoutReplaced >= cap -> (inFlight, NoSlot)
                      _ -> (HM.insert cacheKey mine withoutReplaced, Claimed mine)
      case claim of
        Claimed registered -> do
          -- A matching clear that ran between reading the clear count above and registering this
          -- record found no record to wake. Its result will not be stored: wake its waiters now,
          -- so they claim again at once instead of waiting for it to end.
          cacheAfter <- liftIO $ readIORef env.inMemHashMap
          when (clearedSince cacheAfter registered.inFlightClearCount cacheKey) $
            void $ liftIO $ MVar.tryPutMVar registered.inFlightWake ()
        _ -> pure ()
      pure claim

-- | Where a background rebuild's record is kept once a newer claim of its key replaced it: one
-- slot per key. A background claim finds the key 'Busy' while any record of the key is younger
-- than 'inFlightPruneAge' (a background loader is cancelled earlier, at 'inFlightMaxAge'), so no
-- second background record exists to land here while the first one's loader runs.
supersededKey :: Text -> Text
supersededKey cacheKey = cacheKey <> supersededSuffix

supersededSuffix :: Text
supersededSuffix = "\0superseded"

-- | A rebuild record for a rebuild nobody else waits on.
newRebuild :: MonadFlow m => InMemEnv -> m InMemInFlight
newRebuild env = do
  now <- getCurrentTime
  count <- (.clearCount) <$> liftIO (readIORef env.inMemHashMap)
  resultVar <- liftIO MVar.newEmptyMVar
  wakeVar <- liftIO MVar.newEmptyMVar
  pure InMemInFlight {inFlightStartedAt = now, inFlightClearCount = count, inFlightResult = resultVar, inFlightWake = wakeVar, inFlightBackground = False}

-- | Run the loader and store its result, unless a clear covering the key was applied after
-- the rebuild started: then the result is still returned to this caller, but not stored.
-- However it ends (success, failure, or this thread being killed at any point), the waiting
-- requests are released and the in-flight record is dropped.
--
-- The loader runs under 'withFreshReads' (when any key is listed for background refresh), so a
-- key it reads is never handed to it stale. The
-- result is encoded here, up to 'maxInMemSize' + 1 bytes: that evaluates it in the rebuild (a
-- loader's result is usually lazy, and stored as it is its work would run on the requests
-- that read it), gives its size, and fails the rebuild, rather than every reader, if it
-- cannot be encoded. A result larger than 'maxInMemSize' is stored all the same, as before this
-- change, with that cut-off size: the cleanup cycle evicts it when the cache is over its size.
runRebuild :: forall b m. (Ae.ToJSON b, MonadFlow m, Typeable b) => InMemEnv -> Text -> Seconds -> m b -> InMemInFlight -> Text -> m b
runRebuild env cacheKey ttlInSeconds fn mine mode =
  -- On success the value was already handed over, so this second call changes nothing.
  flip finally (finishRebuild env cacheKey mine Nothing) $ do
    let family = keyFamily env.inMemSettings cacheKey
    incCounter2 inMemRebuilds family mode
    started <- getCurrentTime
    (res, entrySize) <-
      ( do
          -- Only a background-refresh key can be served stale, so with none listed there is
          -- nothing to guard against.
          loaded <- if null env.inMemSettings.backgroundRefreshKeys then fn else withFreshReads fn
          encodedSize <- liftIO $ CE.evaluate (encodedSizeUpTo env.maxInMemSize loaded)
          pure (loaded, encodedSize)
        )
        `onException` incCounter2 inMemRebuildFailures family mode
    when (entrySize > env.maxInMemSize) $ logWarning ("in-mem value for " <> cacheKey <> " is larger than maxInMemSize; the cleanup cycle will evict it")
    storedTtl <- jitteredTtl env.inMemSettings ttlInSeconds
    now <- getCurrentTime
    -- The TTL counts from when the load started, as before this change: the value is only
    -- as recent as the data it read.
    let keyInfo = InMemKeyInfo {lastUsed = now, cachedValue = InMemValue res, cacheDataSize = entrySize, createdAt = mine.inFlightStartedAt, ttlInSeconds = storedTtl, staleSince = Nothing}
    stored <-
      liftIO $
        atomicModifyIORef' env.inMemHashMap $ \old ->
          let existing = HM.lookup cacheKey old.cache
           in if clearedSince old mine.inFlightClearCount cacheKey
                then (old, False)
                else case existing of
                  -- A load that started after this one already stored its value: keep the newer data.
                  Just newer | newer.createdAt > mine.inFlightStartedAt -> (old, False)
                  _ ->
                    let replacedSize = maybe 0 (.cacheDataSize) existing
                        newCache = HM.insert cacheKey keyInfo old.cache
                        newSize = old.cacheSize - replacedSize + entrySize
                     in -- seq: the records are lazy, so without it the insert stays an unevaluated
                        -- thunk that some later reader forces on the request path.
                        newCache `seq` newSize `seq` (old {cache = newCache, cacheSize = newSize}, True)
    finishRebuild env cacheKey mine (Just (InMemValue res))
    observeRebuild family mode (realToFrac (diffUTCTime now started))
    if stored
      then registerKeyWithSidecar env cacheKey storedTtl
      else incCounter inMemRebuildsDiscarded family
    pure res

-- | The length of the value's JSON encoding, encoding at most @maxSize@ + 1 bytes: enough to
-- tell whether it fits, without building all of a value far too large to keep.
encodedSizeUpTo :: Ae.ToJSON a => Bytes -> a -> Bytes
encodedSizeUpTo maxSize a = fromIntegral (BSL.length (BSL.take (fromIntegral maxSize + 1) (Ae.encode a)))

-- | Drop the rebuild's in-flight record (under the key, or under 'supersededKey' if a newer
-- claim replaced it), then hand the result to the waiting requests. In that order: a waiter
-- that wakes and claims again must not find this finished rebuild still registered and join
-- it. Safe to call more than once.
finishRebuild :: MonadIO m => InMemEnv -> Text -> InMemInFlight -> Maybe InMemValue -> m ()
finishRebuild env cacheKey rebuild result =
  liftIO $ do
    let ours k inFlight = case HM.lookup k inFlight of
          Just running | running.inFlightResult == rebuild.inFlightResult -> HM.delete k inFlight
          _ -> inFlight
    atomicModifyIORef' env.inMemInFlight $ \inFlight ->
      (ours (supersededKey cacheKey) (ours cacheKey inFlight), ())
    void $ MVar.tryPutMVar rebuild.inFlightResult result
    void $ MVar.tryPutMVar rebuild.inFlightWake ()

-- | The TTL shortened by up to 'ttlJitterPercent', in whole seconds; never longer.
jitteredTtl :: MonadIO m => InMemSettings -> Seconds -> m Seconds
jitteredTtl settings ttlInSeconds
  | settings.ttlJitterPercent <= 0 = pure ttlInSeconds
  | otherwise = do
    -- In Integer: a huge TTL times the percentage would overflow Int.
    let requested = toInteger ttlInSeconds
        maxJitter = max 0 ((requested * toInteger settings.ttlJitterPercent) `div` 100)
    jitter <- liftIO $ Random.randomRIO (0, maxJitter)
    pure (fromInteger (requested - jitter))

-- | Microseconds for 'Timeout.timeout', clamped to [0, maxBound]: a huge setting must not wrap
-- to a negative number, which 'Timeout.timeout' takes as "no limit".
toMicros :: NominalDiffTime -> Int
toMicros t = fromInteger (max 0 (min (toInteger (maxBound :: Int)) (ceiling (t * 1000000))))

registerKeyWithSidecar :: MonadIO m => InMemEnv -> Text -> Seconds -> m ()
registerKeyWithSidecar env cacheKey cacheTtl =
  case inMemSidecarEnv env of
    Nothing -> pure ()
    Just sidecar -> liftIO $
      void $
        forkIO $ do
          let req = RegisterKeyRequest {keyName = cacheKey, keySchema = Nothing, ttlInSeconds = Just cacheTtl}
          void (callRegisterKey (sidecarManager sidecar) (sidecarBaseUrl sidecar) (inMemManagementToken env) req)
            `catch` (\(_ :: SomeException) -> pure ())

-- | Apply a clear to this pod's cache ('applyInMemClear'), then wake the requests waiting on a
-- rebuild the clear overtook ('inFlightWake'): they claim again at once instead of waiting for a
-- result they cannot use. Returns how many keys were dropped and how many are left.
clearInMem :: InMemEnv -> UTCTime -> Maybe Text -> IO (Int, Int)
clearInMem env now mbInfix = do
  (clearNo, counts) <-
    atomicModifyIORef' env.inMemHashMap $ \old ->
      let new = applyInMemClear env.inMemSettings now mbInfix old
          remaining = HM.size new.cache
          deleted = HM.size old.cache - remaining
       in -- Forced here, so the counts do not keep the pre-clear map alive.
          deleted `seq` remaining `seq` (new, (new.clearCount, (deleted, remaining)))
  inFlight <- readIORef env.inMemInFlight
  forM_ (HM.toList inFlight) $ \(k, running) ->
    when (running.inFlightClearCount < clearNo && inMemClearMatches mbInfix (fromMaybe k (T.stripSuffix supersededSuffix k))) $
      void $ MVar.tryPutMVar running.inFlightWake ()
  pure counts

refreshInMem :: (MonadFlow m, MonadReader r m, HasInMemEnv r, HedisFlow m r, TryException m) => Text -> m ()
refreshInMem keyInfix = do
  inMemEnv <- asks (.inMemEnv)
  now <- getCurrentTime
  void $ liftIO $ clearInMem inMemEnv now (Just keyInfix)
  -- Write to Redis forceCleanup key so other pods also clean up
  let cleanupTimeOfDay = timeToTimeOfDay (utctDayTime now)
      val =
        ForceCleanupExpiryValue
          { forceCleanupTimestamp = cleanupTimeOfDay,
            forceCleanupKeyPrefix = Just keyInfix
          }
  runInMultiCloudRedisWrite $ setExp "inmem:force:cleanup:timeofday" val 600
  -- Call sidecar to propagate refresh to all pods
  case (inMemSidecarEnv inMemEnv, inMemServiceName inMemEnv) of
    (Just sidecar, Just svcName) -> liftIO $ do
      let req = SidecarRefreshRequest {serviceName = svcName, keyInfix = keyInfix}
      void (callRefresh (sidecarManager sidecar) (sidecarBaseUrl sidecar) (inMemManagementToken inMemEnv) req)
        `catch` (\(_ :: SomeException) -> pure ())
    _ -> pure ()

inMemCleanupThread :: Maybe HedisEnv -> InMemEnv -> IORef (Maybe ByteString) -> IO ()
inMemCleanupThread mbHedisEnv inMemEnv lastAppliedForceCleanup =
  -- Nothing may kill the sweeper by accident for the rest of the pod's life: without it, TTL
  -- cleanup stops and the cache grows without any brake. So every exception, asynchronous-typed
  -- ones included (base 'CE.catch', not the safe-exceptions one, which lets those through), is
  -- caught around the cycle, the report and the wait; the rest runs masked, so an exception can
  -- only land inside one of those. The one exception let through is a deliberate 'killThread'
  -- ('isStopRequest'), so a sweeper can still be stopped.
  CE.mask $ \unmask -> do
    unmask (inMemCleanupCycle mbHedisEnv inMemEnv lastAppliedForceCleanup) `CE.catch` report
    unmask (threadDelaySec 60) `CE.catch` \(e :: SomeException) -> when (isStopRequest e) (CE.throwIO e)
  where
    report (e :: SomeException)
      | isStopRequest e = CE.throwIO e
      | otherwise =
        (describeException e >>= \d -> putStrLn ("inMemCleanupThread: cycle failed: " <> d :: Text))
          `CE.catch` rethrowStop

-- | A deliberate stop: 'killThread' (nothing else sends a sweeper 'CE.ThreadKilled'; the RTS
-- does not, and its ThreadId is not kept).
isStopRequest :: SomeException -> Bool
isStopRequest e = case fromException e of
  Just CE.ThreadKilled -> True
  _ -> False

-- | For a catch-all around logging: drop the exception, unless it is a stop request
-- ('isStopRequest'). A sweeper waiting on a busy stdout, or on an exception's 'show', must
-- still stop when it is killed.
rethrowStop :: SomeException -> IO ()
rethrowStop e = when (isStopRequest e) (CE.throwIO e)

-- | The sweeper: 'inMemCleanupThread' for the life of the process, or until a deliberate
-- 'killThread'. Each iteration runs with the caller's masking state (unmasked, from
-- 'setupInMemEnv'), so the cycle itself stays interruptible;
-- the moments between iterations are masked and covered by a catch, so no exception can land
-- outside one.
inMemCleanupLoop :: Maybe HedisEnv -> InMemEnv -> IORef (Maybe ByteString) -> IO ()
inMemCleanupLoop mbHedisEnv inMemEnv lastAppliedForceCleanup =
  CE.mask $ \unmask ->
    forever $
      unmask (inMemCleanupThread mbHedisEnv inMemEnv lastAppliedForceCleanup)
        `CE.catch` \(e :: SomeException) -> when (isStopRequest e) (CE.throwIO e)

-- | A description of the exception that cannot itself throw. An exception's 'show' is user
-- code: it may throw, or produce a message that does. The one exception let through is a stop
-- request ('isStopRequest') that lands while the message is worked out.
describeException :: SomeException -> IO Text
describeException e@(SomeException inner) = do
  shown <- CE.try (CE.evaluate (show e :: Text))
  case shown of
    Right description -> pure description
    Left err
      | isStopRequest err -> CE.throwIO err
      | otherwise -> pure ("an exception of type " <> show (typeOf inner) <> " whose message cannot be shown")

-- | One cleanup cycle. Decisions that need the whole map (LRU ordering) are
-- computed on a snapshot, but removal is applied with an atomic modify of the
-- LIVE map — the previous read-compute-writeIORef sequence silently deleted
-- every insert that landed during the sweep window (which grew with cache
-- size, making pods age faster the bigger their cache got).
inMemCleanupCycle :: Maybe HedisEnv -> InMemEnv -> IORef (Maybe ByteString) -> IO ()
inMemCleanupCycle mbHedisEnv inMemEnv lastAppliedForceCleanup = do
  let inMemCache = inMemEnv.inMemHashMap
      maxInMemSize = inMemEnv.maxInMemSize
      settings = inMemEnv.inMemSettings
  -- Network I/O first, before any cache reads, so the snapshot->apply window
  -- stays as small as possible.
  mbForceCleanup <- readForceCleanupFlag
  now <- getCurrentTime
  -- The forced cleanup from the Redis flag is a clear like any other: same keys dropped or
  -- marked stale, and recorded so a rebuild running across it does not store its result.
  whenJust mbForceCleanup $ \mbInfix -> void $ clearInMem inMemEnv now mbInfix
  snapshot <- readIORef inMemCache
  let -- A background-refresh key stays while it may still be served stale; any other key
      -- goes when it expires. Stale entries past 'maxStale' go too.
      isDroppable k keyInfo
        | isBackgroundRefreshKey settings k = staleFor now keyInfo > settings.maxStale
        | otherwise = not (isFresh now keyInfo)
      liveEntries = HM.filterWithKey (\k v -> not (isDroppable k v)) (cache snapshot)
      liveSize = foldl' (\acc keyInfo -> acc + keyInfo.cacheDataSize) 0 (HM.elems liveEntries)
      anyDroppable = HM.size liveEntries < HM.size (cache snapshot)
      -- LRU eviction set, decided on the snapshot (needs a full sort — too
      -- heavy to run inside the atomic section).
      lruDropSet =
        if liveSize > maxInMemSize
          then
            let targetSize = floor (fromIntegral maxInMemSize * 0.75 :: Double) :: Bytes
                newestFirst = reverse $ sortOn (\(_, InMemKeyInfo {lastUsed}) -> lastUsed) $ HM.toList liveEntries
                (_, dropped) =
                  foldl'
                    ( \(acc, drops) (k, keyInfo) ->
                        if keyInfo.cacheDataSize + acc <= targetSize
                          then (acc + keyInfo.cacheDataSize, drops)
                          else (acc, HM.insert k keyInfo.createdAt drops)
                    )
                    (0, HM.empty)
                    newestFirst
             in dropped
          else HM.empty
      -- Droppability is re-checked against the entry actually in the live map, so a key
      -- recached during the sweep is kept: an LRU drop applies only to the entry the snapshot
      -- saw (same 'createdAt'), not to a value a rebuild stored since.
      shouldDrop k v = isDroppable k v || HM.lookup k lruDropSet == Just v.createdAt
  when (anyDroppable || not (HM.null lruDropSet)) $
    atomicModifyIORef' inMemCache $ \cur ->
      let newCache = HM.filterWithKey (\k v -> not (shouldDrop k v)) (cache cur)
          newSize = foldl' (\acc keyInfo -> acc + keyInfo.cacheDataSize) 0 (HM.elems newCache)
       in (newCache `seq` newSize `seq` cur {cache = newCache, cacheSize = newSize}, ())
  -- A rebuild record is removed when its rebuild ends; one left behind (its thread was
  -- killed in a way no handler saw) only delays others until it is too old to wait on.
  let oldestAlive = inFlightPruneAge settings
  atomicModifyIORef' inMemEnv.inMemInFlight $ \inFlight ->
    (HM.filter (\running -> diffUTCTime now running.inFlightStartedAt < oldestAlive) inFlight, ())
  -- The clear log only has to reach back as far as a rebuild can still be running.
  atomicModifyIORef' inMemCache $ \cur -> (pruneClearLog oldestAlive now cur, ())
  where
    -- Just (Just prefix) = clean keys matching prefix; Just Nothing = full
    -- wipe; Nothing = no (new) flag. Each flag value is applied once — its
    -- write time makes every refresh a new value; reading never extends TTL.
    readForceCleanupFlag :: IO (Maybe (Maybe Text))
    readForceCleanupFlag = case mbHedisEnv of
      Nothing -> pure Nothing
      Just hedisEnv -> do
        let key = cs $ hedisEnv.keyModifier "inmem:force:cleanup:timeofday"
        forceCleanupValue <- Hedis.runRedis hedisEnv.hedisConnection (Hedis.get key)
        case forceCleanupValue of
          Left err -> do
            print err
            pure Nothing
          Right forceCleanupVal -> do
            let forceCleanupExpiryValue :: Maybe ForceCleanupExpiryValue = Ae.decode . BSL.fromStrict =<< forceCleanupVal
            case forceCleanupExpiryValue of
              Nothing -> pure Nothing
              Just cacheExpiryValue -> do
                lastApplied <- readIORef lastAppliedForceCleanup
                if forceCleanupVal /= lastApplied
                  then do
                    writeIORef lastAppliedForceCleanup forceCleanupVal
                    pure (Just (forceCleanupKeyPrefix cacheExpiryValue))
                  else pure Nothing

-- | Cache settings from env vars; any that is unset or unreadable keeps its default.
--
-- * @INMEM_SINGLE_FLIGHT@ (true/false)
-- * @INMEM_BACKGROUND_REFRESH_KEYS@ (comma-separated key infixes)
-- * @INMEM_BACKGROUND_REFRESH_WAIT_MS@, @INMEM_MAX_STALE_SECONDS@,
--   @INMEM_MAX_BACKGROUND_REBUILDS@, @INMEM_REBUILD_WAIT_SECONDS@, @INMEM_TTL_JITTER_PERCENT@
readInMemSettings :: IO InMemSettings
readInMemSettings = do
  let d = defaultInMemSettings
  singleFlightOn <- maybe d.singleFlight (\v -> T.toLower (T.strip (T.pack v)) `elem` ["true", "1", "yes"]) <$> Se.lookupEnv "INMEM_SINGLE_FLIGHT"
  refreshKeys <- maybe d.backgroundRefreshKeys (filter (not . T.null) . map T.strip . T.splitOn "," . T.pack) <$> Se.lookupEnv "INMEM_BACKGROUND_REFRESH_KEYS"
  waitMs <- readNum "INMEM_BACKGROUND_REFRESH_WAIT_MS"
  maxStaleSeconds <- readNum "INMEM_MAX_STALE_SECONDS"
  -- Too big for an Int counts as unreadable: narrowing it would wrap to a negative cap.
  rebuildCap <- maybe d.maxBackgroundRebuilds (\n -> if n <= toInteger (maxBound :: Int) then fromInteger n else d.maxBackgroundRebuilds) <$> readNum "INMEM_MAX_BACKGROUND_REBUILDS"
  waitLimitSeconds <- readNum "INMEM_REBUILD_WAIT_SECONDS"
  jitterPercent <- maybe d.ttlJitterPercent (fromIntegral . min 50) <$> readNum "INMEM_TTL_JITTER_PERCENT"
  pure
    InMemSettings
      { singleFlight = singleFlightOn,
        backgroundRefreshKeys = refreshKeys,
        backgroundRefreshWait = maybe d.backgroundRefreshWait (\ms -> fromIntegral ms / 1000) waitMs,
        maxStale = maybe d.maxStale fromIntegral maxStaleSeconds,
        maxBackgroundRebuilds = rebuildCap,
        rebuildWaitLimit = maybe d.rebuildWaitLimit fromIntegral waitLimitSeconds,
        ttlJitterPercent = jitterPercent
      }
  where
    readNum :: String -> IO (Maybe Integer)
    readNum name = (>>= \v -> readMaybe v >>= \n -> if n >= 0 then Just n else Nothing) <$> Se.lookupEnv name

setupInMemEnv :: InMemConfig -> Maybe HedisEnv -> IO InMemEnv
setupInMemEnv inMemConfig mbHedisEnv = do
  initInMemGlobals
  now <- getCurrentTime
  mbSidecarEnv <- initSidecarEnv
  mgmtToken <- fmap T.pack <$> Se.lookupEnv "INMEM_MANAGEMENT_TOKEN"
  svcName <- fmap T.pack <$> Se.lookupEnv "INMEM_SERVICE_NAME"
  settings <- readInMemSettings
  inMemHashMap <- newIORef $ defaultInMemCacheInfo now
  inFlight <- newIORef HM.empty
  let inMemEnv =
        InMemEnv
          { enableInMem = inMemConfig.enableInMem,
            maxInMemSize = if inMemConfig.enableInMem then inMemConfig.maxInMemSize else 0,
            inMemHashMap = inMemHashMap,
            inMemSidecarEnv = mbSidecarEnv,
            inMemManagementToken = mgmtToken,
            inMemServiceName = svcName,
            inMemSettings = settings,
            inMemInFlight = inFlight
          }
  when inMemConfig.enableInMem $ do
    lastAppliedForceCleanup <- newIORef Nothing
    void $ forkIO $ inMemCleanupLoop mbHedisEnv inMemEnv lastAppliedForceCleanup
  pure inMemEnv

initSidecarEnv :: IO (Maybe InMemSidecarEnv)
initSidecarEnv = do
  mbUrl <- Se.lookupEnv "INMEM_SIDECAR_URL"
  case mbUrl of
    Nothing -> pure Nothing
    Just urlStr -> do
      baseUrl <- parseBaseUrl urlStr
      manager <- HTTP.newManager HTTP.defaultManagerSettings
      pure $ Just InMemSidecarEnv {sidecarBaseUrl = baseUrl, sidecarManager = manager}

-- Rebuild metrics. Labelled by 'keyFamily': the matching background-refresh infix, or
-- "other", so the label set stays bounded whatever keys the cache holds.

-- | Create, on the calling thread, the process-wide globals the cache's request path uses. Called
-- from 'setupInMemEnv', at startup. Each is a lazily created global; if the first thread to use
-- one were a request cancelled while creating it, the global would be left re-throwing that
-- cancellation to every later use, for the life of the process.
--
-- * The cache's metrics, and the threads inside 'withFreshReads'.
-- * The environment map EulerHS's logger reads on every log call (juspay-extra's
--   'environmentVars', read once through its 'lookupEnvT'). A background refresh logs through
--   it when it forks; if a cancelled request were the first to touch it, every later EulerHS
--   log, and so every fork, would fail. The logger's own lookup is not exported, so this
--   evaluates another exported EulerHS setting read through the same 'lookupEnvT', which
--   creates the same map.
initInMemGlobals :: IO ()
initInMemGlobals = do
  void $ CE.evaluate EulerKV.getConfigStreamBasename
  -- Read by the multi-cloud Redis write a clear ('refreshInMem') does; created the same way.
  void $ CE.evaluate masterCloudType
  void $ CE.evaluate freshReadThreads
  void $ CE.evaluate inMemRebuilds
  void $ CE.evaluate inMemRebuildFailures
  void $ CE.evaluate inMemRebuildsDiscarded
  void $ CE.evaluate inMemStaleServed
  void $ CE.evaluate inMemWaitTimeouts
  void $ CE.evaluate inMemRebuildSeconds

-- | The 'backgroundRefreshKeys' infix the key matches, or "other".
keyFamily :: InMemSettings -> Text -> Text
keyFamily settings cacheKey = fromMaybe "other" (DL.find (`T.isInfixOf` cacheKey) settings.backgroundRefreshKeys)

{-# NOINLINE inMemRebuilds #-}
inMemRebuilds :: Prom.Vector Prom.Label2 Prom.Counter
inMemRebuilds =
  Prom.unsafeRegister $
    Prom.vector ("family", "mode") $
      Prom.counter (Prom.Info "inmem_cache_rebuilds_total" "In-memory cache rebuilds, by key family and mode (sync, background, unshared, fallback).")

{-# NOINLINE inMemRebuildFailures #-}
inMemRebuildFailures :: Prom.Vector Prom.Label2 Prom.Counter
inMemRebuildFailures =
  Prom.unsafeRegister $
    Prom.vector ("family", "mode") $
      Prom.counter (Prom.Info "inmem_cache_rebuild_failures_total" "In-memory cache rebuilds whose loader failed.")

{-# NOINLINE inMemRebuildsDiscarded #-}
inMemRebuildsDiscarded :: Prom.Vector Prom.Label1 Prom.Counter
inMemRebuildsDiscarded =
  Prom.unsafeRegister $
    Prom.vector "family" $
      Prom.counter (Prom.Info "inmem_cache_rebuilds_discarded_total" "In-memory cache rebuilds not stored: a clear covering the key came while they ran, a newer load was stored, or the value is larger than maxInMemSize.")

-- No label: this one is bumped on every stale read, and a labelled vector allocates and does a
-- compare-and-swap on its shared map on each use.
{-# NOINLINE inMemStaleServed #-}
inMemStaleServed :: Prom.Counter
inMemStaleServed =
  Prom.unsafeRegister $
    Prom.counter (Prom.Info "inmem_cache_stale_served_total" "Reads served a stale value while a background rebuild ran.")

{-# NOINLINE inMemWaitTimeouts #-}
inMemWaitTimeouts :: Prom.Vector Prom.Label1 Prom.Counter
inMemWaitTimeouts =
  Prom.unsafeRegister $
    Prom.vector "family" $
      Prom.counter (Prom.Info "inmem_cache_wait_timeouts_total" "Requests that stopped waiting for another request's rebuild and built the value themselves.")

{-# NOINLINE inMemRebuildSeconds #-}
inMemRebuildSeconds :: Prom.Vector Prom.Label2 Prom.Histogram
inMemRebuildSeconds =
  Prom.unsafeRegister $
    Prom.vector ("family", "mode") $
      Prom.histogram (Prom.Info "inmem_cache_rebuild_seconds" "Time to rebuild an in-memory cache entry.") Prom.defaultBuckets

incCounter :: MonadIO m => Prom.Vector Prom.Label1 Prom.Counter -> Text -> m ()
incCounter metric family = liftIO $ Prom.withLabel metric family Prom.incCounter

incCounter2 :: MonadIO m => Prom.Vector Prom.Label2 Prom.Counter -> Text -> Text -> m ()
incCounter2 metric family mode = liftIO $ Prom.withLabel metric (family, mode) Prom.incCounter

observeRebuild :: MonadIO m => Text -> Text -> Double -> m ()
observeRebuild family mode seconds = liftIO $ Prom.withLabel inMemRebuildSeconds (family, mode) (`Prom.observe` seconds)
