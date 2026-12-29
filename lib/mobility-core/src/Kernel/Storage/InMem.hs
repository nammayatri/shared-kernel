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
import Data.String.Conversions
import qualified Data.Text as T
import Data.Time (NominalDiffTime, diffUTCTime, timeToTimeOfDay, utctDayTime)
import Data.Typeable
import Database.Redis as Hedis
import qualified EulerHS.KVConnector.Utils as EulerKV
import EulerHS.Prelude
import Kernel.Storage.Hedis.Config
import Kernel.Storage.Hedis.Queries (runInMultiCloudRedisWrite, setExp)
import Kernel.Storage.InMem.Management.SidecarClient (callRefresh, callRegisterKey)
import Kernel.Storage.InMem.Management.Types (RegisterKeyRequest (..), SidecarRefreshRequest (..))
import Kernel.Types.App (MonadFlow)
import Kernel.Types.CacheFlow
import Kernel.Types.Forkable (fork)
import Kernel.Types.Logging (Log (..))
import Kernel.Types.TryException (TryException)
import Kernel.Types.Version (masterCloudType)
import Kernel.Utils.Logging (logWarning)
import Kernel.Utils.Time (Seconds, UTCTime, addUTCTime, getCurrentTime, threadDelaySec)
import qualified Network.HTTP.Client as HTTP
import qualified Prometheus as Prom
import Servant.Client (parseBaseUrl)
import qualified System.Environment as Se
import qualified System.Timeout as Timeout
import Text.Hex (encodeHex)

defaultInMemCacheInfo :: UTCTime -> InMemCacheInfo
defaultInMemCacheInfo now = InMemCacheInfo {cache = mempty, cacheSize = 0, createdAt = now, clearCount = 0, loading = mempty, backgroundLoads = 0}

headMay :: [x] -> Maybe x
headMay [] = Nothing
headMay (x : _xs) = Just x

-- No per-fetch Prometheus timing here: it was redundant with the datastore/handler
-- metrics and, keyed by cache key, was an unbounded-cardinality registry leak.
withInMemCache :: forall b r m. (Ae.ToJSON b, MonadFlow m, MonadReader r m, HasInMemEnv r, Typeable b) => [Text] -> Seconds -> m b -> m b
withInMemCache cacheKeys ttlInSeconds fn = withIOProfile "inmem" "get" (T.intercalate ":" cacheKeys) $ do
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

-- | A fresh value is returned. A stale background-refresh key, stale for at most 'maxStale',
-- returns its old value and starts a background load ('startBackgroundLoad'). Anything else is
-- loaded on this request ('loadNow').
readThrough :: forall b m. (Ae.ToJSON b, MonadFlow m, Typeable b) => InMemEnv -> Text -> Seconds -> m b -> m b
readThrough env cacheKey ttlInSeconds fn = do
  now <- getCurrentTime
  mbEntry <- HM.lookup cacheKey . cache <$> liftIO (readIORef env.inMemHashMap)
  -- The key carries the type name, so the cast only fails on a genuine collision; treat
  -- that as a miss rather than returning a value of the wrong type.
  case mbEntry >>= \keyInfo -> (\value -> (keyInfo, value)) <$> valueOf keyInfo.cachedValue of
    Just (keyInfo, value)
      | isFresh now keyInfo -> do
        touch now keyInfo
        pure value
      | isBackgroundRefreshKey settings cacheKey && staleFor now keyInfo <= settings.maxStale -> do
        startBackgroundLoad env cacheKey ttlInSeconds fn
        liftIO $ Prom.incCounter inMemStaleServed
        pure value
    _ -> loadNow env cacheKey ttlInSeconds fn
  where
    settings = env.inMemSettings
    -- Touch lastUsed at most once per 10s per key: LRU eviction needs real usage info, but
    -- a write per read would make every hit contend on the shared IORef.
    touch now keyInfo =
      when (addUTCTime 10 keyInfo.lastUsed < now) $
        liftIO $
          atomicModifyIORef' env.inMemHashMap $ \cur ->
            (cur {cache = HM.adjust (\(i :: InMemKeyInfo) -> i {lastUsed = now}) cacheKey (cache cur)}, ())

valueOf :: Typeable b => InMemValue -> Maybe b
valueOf (InMemValue a) = cast a

-- Kept here, not in "Kernel.Types.InMemEnv": that module is re-exported to every app
-- (through "Kernel.Utils.Common"), where these common names would clash with local ones.
expiresAt :: InMemKeyInfo -> UTCTime
expiresAt keyInfo = addUTCTime (fromIntegral keyInfo.ttlInSeconds) keyInfo.createdAt

isFresh :: UTCTime -> InMemKeyInfo -> Bool
isFresh now keyInfo = isNothing keyInfo.staleSince && expiresAt keyInfo > now

-- | How long the entry has been stale (since its expiry, or since a clear
-- marked it, whichever came first). Zero or less while it is fresh.
staleFor :: UTCTime -> InMemKeyInfo -> NominalDiffTime
staleFor now keyInfo = diffUTCTime now (maybe (expiresAt keyInfo) (min (expiresAt keyInfo)) keyInfo.staleSince)

-- | Load the key on this request. With 'singleFlight' on, or for a background-refresh key, a
-- request that finds another request's load of the key running waits for it instead
-- ('claimLoad'), while that load's lease lasts ('rebuildWaitLimit' from its start). When the
-- lease runs out, the waiters claim again: the first takes the key over with a new shared load
-- and the rest wait on that. After a failed load they claim again, once. A request waits at most
-- twice 'rebuildWaitLimit' in all; then it uses a value stored meanwhile, or loads alone.
loadNow :: forall b m. (Ae.ToJSON b, MonadFlow m, Typeable b) => InMemEnv -> Text -> Seconds -> m b -> m b
loadNow env cacheKey ttlInSeconds fn
  | settings.singleFlight || isBackgroundRefreshKey settings cacheKey = do
    arrived <- getCurrentTime
    attempt (addUTCTime (2 * settings.rebuildWaitLimit) arrived) False
  | otherwise = runLoad env cacheKey ttlInSeconds fn Nothing
  where
    settings = env.inMemSettings
    attempt deadline retried = do
      claim <- claimLoad env cacheKey False
      case claim of
        Cached value | Just v <- valueOf value -> pure v
        Claimed mine -> runLoad env cacheKey ttlInSeconds fn (Just mine)
        Joined running -> do
          now <- getCurrentTime
          let waitUntil = min deadline (addUTCTime settings.rebuildWaitLimit running.loadStartedAt)
          result <- liftIO $ Timeout.timeout (toMicros (diffUTCTime waitUntil now)) (MVar.readMVar running.loadResult)
          case result of
            Just (Just value) | Just v <- valueOf value -> pure v
            -- The load failed: claim again, once.
            Just _ | not retried -> attempt deadline True
            Nothing -> do
              incCounter inMemWaitTimeouts (keyFamily settings cacheKey)
              later <- getCurrentTime
              if later < deadline then attempt deadline retried else afterWaiting
            _ -> afterWaiting
        _ -> afterWaiting
    -- Out of time or retries: a value stored meanwhile beats loading again.
    afterWaiting = do
      now <- getCurrentTime
      st <- liftIO (readIORef env.inMemHashMap)
      case HM.lookup cacheKey (cache st) >>= \keyInfo -> if isFresh now keyInfo then valueOf keyInfo.cachedValue else Nothing of
        Just v -> pure v
        Nothing -> do
          -- Loads alone, unregistered: like a replaced load, it stores only if no clear came
          -- since it started.
          resultVar <- liftIO MVar.newEmptyMVar
          runLoad env cacheKey ttlInSeconds fn (Just InMemLoad {loadStartedAt = now, loadResult = resultVar, loadCleared = False, loadClearCount = clearCount st})

data Claim
  = -- | A fresh value was stored since the request looked: use it.
    Cached InMemValue
  | -- | This request registered the load and must run it.
    Claimed InMemLoad
  | -- | Another request's load of the key is live: wait on it.
    Joined InMemLoad
  | -- | A background claim found a load of the key registered, or every background slot taken.
    Skipped

-- | Join the live load of the key, or register a new one, in one atomic update of the cache.
-- A load is live while its lease lasts ('rebuildWaitLimit' from its start) and no clear came
-- after it started; a claim replaces one that is not (it keeps running, unregistered). A
-- background claim joins nothing: it registers a load only if none of the key is registered
-- and fewer than 'maxBackgroundRebuilds' background loads are running.
claimLoad :: MonadFlow m => InMemEnv -> Text -> Bool -> m Claim
claimLoad env cacheKey background = do
  now <- getCurrentTime
  resultVar <- liftIO MVar.newEmptyMVar
  let settings = env.inMemSettings
      live running = not running.loadCleared && diffUTCTime now running.loadStartedAt < settings.rebuildWaitLimit
      register st =
        let mine = InMemLoad {loadStartedAt = now, loadResult = resultVar, loadCleared = False, loadClearCount = clearCount st}
         in (st {loading = HM.insert cacheKey mine (loading st), backgroundLoads = backgroundLoads st + (if background then 1 else 0)}, Claimed mine)
  liftIO $
    atomicModifyIORef' env.inMemHashMap $ \st ->
      let running = HM.lookup cacheKey (loading st)
       in case HM.lookup cacheKey (cache st) of
            Just keyInfo | isFresh now keyInfo -> (st, Cached keyInfo.cachedValue)
            _
              | background ->
                if isJust running || backgroundLoads st >= settings.maxBackgroundRebuilds
                  then (st, Skipped)
                  else register st
              | Just r <- running, live r -> (st, Joined r)
              | otherwise -> register st

-- | Start a background load of a stale key, unless 'claimLoad' skips it. It is cancelled
-- 'backgroundLoadLimit' after it starts, so a stuck load cannot hold its slot for good.
--
-- The plain read first keeps the stale reads during a refresh from writing the shared IORef.
-- The claim is made in the forked thread, so a request killed here leaves no record behind.
startBackgroundLoad :: forall b m. (Ae.ToJSON b, MonadFlow m, Typeable b) => InMemEnv -> Text -> Seconds -> m b -> m ()
startBackgroundLoad env cacheKey ttlInSeconds fn = do
  st <- liftIO $ readIORef env.inMemHashMap
  unless (HM.member cacheKey (loading st) || backgroundLoads st >= settings.maxBackgroundRebuilds) $
    fork "inmem-background-load" $ do
      claim <- claimLoad env cacheKey True
      case claim of
        Claimed mine -> do
          me <- liftIO CC.myThreadId
          timer <- liftIO $ CC.forkIO $ CC.threadDelay (toMicros settings.backgroundLoadLimit) >> CC.killThread me
          void (runLoad env cacheKey ttlInSeconds fn (Just mine))
            `Catch.finally` liftIO (CC.killThread timer >> releaseSlot)
        _ -> pure ()
  where
    settings = env.inMemSettings
    releaseSlot = atomicModifyIORef' env.inMemHashMap $ \cur -> (cur {backgroundLoads = backgroundLoads cur - 1}, ())

-- | Run the loader, then store its value. The value is encoded here, up to 'maxInMemSize' + 1
-- bytes: that forces the loader's lazy work on this request rather than on whoever reads it
-- first, gives its size, and fails this load, not every reader, if it cannot be encoded. A value
-- larger than 'maxInMemSize' is stored all the same; the cleanup cycle evicts it.
--
-- A load with a record ('Just') is stored if no clear covering the key came after it started;
-- once another claim replaced it, or if it loads alone, only if no clear at all came. Its
-- waiters get the value either way. A load without one ('Nothing', both flags off) is stored
-- as on main. Neither replaces a value from a load that started later. However the load ends,
-- its record is dropped and its waiters released.
runLoad :: forall b m. (Ae.ToJSON b, MonadFlow m, Typeable b) => InMemEnv -> Text -> Seconds -> m b -> Maybe InMemLoad -> m b
runLoad env cacheKey ttlInSeconds fn mbMine =
  -- 'finally', not 'onException': EulerHS's catch does not see a kill, so its handler would not
  -- run when the request or the background timer kills the load. After a stored value, this
  -- second 'finish' changes nothing.
  flip Catch.finally (liftIO (void (finish Nothing))) $ do
    now0 <- getCurrentTime
    let startedAt = maybe now0 (.loadStartedAt) mbMine
    incCounter inMemRebuilds (keyFamily env.inMemSettings cacheKey)
    res <- fn
    size <- liftIO $ CE.evaluate (encodedSizeUpTo env.maxInMemSize res)
    when (size > env.maxInMemSize) $ logWarning ("in-mem value for " <> cacheKey <> " is larger than maxInMemSize; the cleanup cycle will evict it")
    now <- getCurrentTime
    let keyInfo = InMemKeyInfo {lastUsed = now, cachedValue = InMemValue res, cacheDataSize = size, createdAt = startedAt, ttlInSeconds = ttlInSeconds, staleSince = Nothing}
    stored <- liftIO $ finish (Just keyInfo)
    when stored $ registerKeyWithSidecar env cacheKey ttlInSeconds
    pure res
  where
    finish :: Maybe InMemKeyInfo -> IO Bool
    finish mbKeyInfo = do
      stored <- atomicModifyIORef' env.inMemHashMap $ \st ->
        let registered = HM.lookup cacheKey (loading st)
            ours = case (mbMine, registered) of
              (Just mine, Just running) -> running.loadResult == mine.loadResult
              _ -> False
            mayStore = case mbMine of
              Nothing -> True
              Just mine
                | ours -> not (maybe False (.loadCleared) registered)
                -- Replaced by another claim (its lease ran out): nobody marks it if a clear
                -- comes, so it stores only if no clear came at all since it started.
                | otherwise -> clearCount st == mine.loadClearCount
            newLoading = if ours then HM.delete cacheKey (loading st) else loading st
            existing = HM.lookup cacheKey (cache st)
         in case mbKeyInfo of
              Just keyInfo
                | mayStore && maybe True (\old -> old.createdAt <= keyInfo.createdAt) existing ->
                  let newCache = HM.insert cacheKey keyInfo (cache st)
                      newSize = cacheSize st - maybe 0 (.cacheDataSize) existing + keyInfo.cacheDataSize
                   in -- seq: the records are lazy, so without it the insert stays an unevaluated
                      -- thunk that some later reader forces on the request path.
                      newCache `seq` newSize `seq` (st {cache = newCache, cacheSize = newSize, loading = newLoading}, True)
              _ -> (st {loading = newLoading}, False)
      whenJust mbMine $ \mine -> void $ MVar.tryPutMVar mine.loadResult ((\keyInfo -> keyInfo.cachedValue) <$> mbKeyInfo)
      pure stored

-- | The length of the value's JSON encoding, encoding at most @maxSize@ + 1 bytes: enough to
-- tell whether it fits, without building all of a value far too large to keep.
encodedSizeUpTo :: Ae.ToJSON a => Bytes -> a -> Bytes
encodedSizeUpTo maxSize a = fromIntegral (BSL.length (BSL.take (fromIntegral maxSize + 1) (Ae.encode a)))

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

-- | Drop the keys the infix covers ('Nothing' = every key), or mark them stale if they are
-- background-refresh keys, and mark the loads of those keys as cleared, so their values are not
-- stored. One atomic update. Returns how many keys were dropped and how many are left.
clearInMem :: InMemEnv -> UTCTime -> Maybe Text -> IO (Int, Int)
clearInMem env now mbInfix =
  atomicModifyIORef' env.inMemHashMap $ \st ->
    let covers key = maybe True (`T.isInfixOf` key) mbInfix
        step key keyInfo
          | not (covers key) = Just keyInfo
          | isBackgroundRefreshKey env.inMemSettings key = Just keyInfo {staleSince = Just (fromMaybe now keyInfo.staleSince)}
          | otherwise = Nothing
        newCache = HM.mapMaybeWithKey step (cache st)
        newSize = foldl' (\acc keyInfo -> acc + keyInfo.cacheDataSize) 0 (HM.elems newCache)
        newLoading = HM.mapWithKey (\key running -> if covers key then running {loadCleared = True} else running) (loading st)
        remaining = HM.size newCache
     in newCache `seq` newSize `seq` newLoading `seq` (st {cache = newCache, cacheSize = newSize, clearCount = clearCount st + 1, loading = newLoading}, (HM.size (cache st) - remaining, remaining))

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
inMemCleanupThread mbHedisEnv inMemEnv lastAppliedForceCleanup = do
  -- One Redis hiccup must not kill the sweeper for the rest of the pod's
  -- life — without this catch, a single connection error stops TTL cleanup
  -- permanently and the cache grows without any brake.
  inMemCleanupCycle mbHedisEnv inMemEnv lastAppliedForceCleanup
    `catch` \(e :: SomeException) -> putStrLn ("inMemCleanupThread: cycle failed: " <> show e :: String)
  threadDelaySec $ 60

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
  -- The forced cleanup from the Redis flag is a clear like any other.
  whenJust mbForceCleanup $ \mbInfix -> void $ clearInMem inMemEnv now mbInfix
  snapshot <- readIORef inMemCache
  let -- A background-refresh key stays while its old value may still be served.
      isDroppable k keyInfo
        | isBackgroundRefreshKey settings k = staleFor now keyInfo > settings.maxStale
        | otherwise = not (isFresh now keyInfo)
      liveEntries = HM.filterWithKey (\k v -> not (isDroppable k v)) (cache snapshot)
      liveSize = foldl' (\acc keyInfo -> acc + keyInfo.cacheDataSize) 0 (HM.elems liveEntries)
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
      -- Re-checked against the entry actually in the live map: an LRU drop applies only to the
      -- entry the snapshot saw, not to a value stored since.
      shouldDrop k v = isDroppable k v || HM.lookup k lruDropSet == Just v.createdAt
      -- A load drops its record when it ends; one this old was left by a thread killed before
      -- it could.
      leftBehind running = diffUTCTime now running.loadStartedAt > 2 * settings.backgroundLoadLimit
      anyDroppable = HM.size liveEntries < HM.size (cache snapshot)
  when (anyDroppable || not (HM.null lruDropSet) || any leftBehind (loading snapshot)) $
    atomicModifyIORef' inMemCache $ \cur ->
      let newCache = HM.filterWithKey (\k v -> not (shouldDrop k v)) (cache cur)
          newSize = foldl' (\acc keyInfo -> acc + keyInfo.cacheDataSize) 0 (HM.elems newCache)
          newLoading = HM.filter (not . leftBehind) (loading cur)
       in (newCache `seq` newSize `seq` cur {cache = newCache, cacheSize = newSize, loading = newLoading}, ())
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

-- | Cache settings from env vars; any that is unset or unreadable keeps its default:
-- @INMEM_SINGLE_FLIGHT@ (true/false), @INMEM_BACKGROUND_REFRESH_KEYS@ (comma-separated key
-- infixes), @INMEM_MAX_STALE_SECONDS@, @INMEM_MAX_BACKGROUND_REBUILDS@, and
-- @INMEM_REBUILD_WAIT_SECONDS@ and @INMEM_BACKGROUND_LOAD_LIMIT_SECONDS@ (both at least 1).
readInMemSettings :: IO InMemSettings
readInMemSettings = do
  let d = defaultInMemSettings
  singleFlightOn <- maybe d.singleFlight (\v -> T.toLower (T.strip (T.pack v)) `elem` ["true", "1", "yes"]) <$> Se.lookupEnv "INMEM_SINGLE_FLIGHT"
  refreshKeys <- maybe d.backgroundRefreshKeys (filter (not . T.null) . map T.strip . T.splitOn "," . T.pack) <$> Se.lookupEnv "INMEM_BACKGROUND_REFRESH_KEYS"
  maxStaleSeconds <- readNum "INMEM_MAX_STALE_SECONDS"
  backgroundCap <- readNum "INMEM_MAX_BACKGROUND_REBUILDS"
  waitSeconds <- mfilter (> 0) <$> readNum "INMEM_REBUILD_WAIT_SECONDS"
  backgroundLimitSeconds <- mfilter (> 0) <$> readNum "INMEM_BACKGROUND_LOAD_LIMIT_SECONDS"
  pure
    InMemSettings
      { singleFlight = singleFlightOn,
        backgroundRefreshKeys = refreshKeys,
        maxStale = maybe d.maxStale fromIntegral maxStaleSeconds,
        maxBackgroundRebuilds = maybe d.maxBackgroundRebuilds (fromInteger . min 1000) backgroundCap,
        rebuildWaitLimit = maybe d.rebuildWaitLimit fromIntegral waitSeconds,
        backgroundLoadLimit = maybe d.backgroundLoadLimit fromIntegral backgroundLimitSeconds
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
  let inMemEnv =
        InMemEnv
          { enableInMem = inMemConfig.enableInMem,
            maxInMemSize = if inMemConfig.enableInMem then inMemConfig.maxInMemSize else 0,
            inMemHashMap = inMemHashMap,
            inMemSidecarEnv = mbSidecarEnv,
            inMemManagementToken = mgmtToken,
            inMemServiceName = svcName,
            inMemSettings = settings
          }
  when inMemConfig.enableInMem $ do
    lastAppliedForceCleanup <- newIORef Nothing
    void $ forkIO $ forever $ inMemCleanupThread mbHedisEnv inMemEnv lastAppliedForceCleanup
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

-- | Create, at startup, the lazily created globals a background load uses. If the first thread
-- to touch one were a request cancelled while creating it, the global would re-throw that
-- cancellation to every later use, for the life of the process: the metrics, and the env map
-- EulerHS's logger reads (created by evaluating another setting read the same way).
initInMemGlobals :: IO ()
initInMemGlobals = do
  void $ CE.evaluate EulerKV.getConfigStreamBasename
  void $ CE.evaluate masterCloudType
  void $ CE.evaluate inMemRebuilds
  void $ CE.evaluate inMemStaleServed
  void $ CE.evaluate inMemWaitTimeouts

-- | The 'backgroundRefreshKeys' infix the key matches, or "other": a bounded metric label.
keyFamily :: InMemSettings -> Text -> Text
keyFamily settings cacheKey = fromMaybe "other" (DL.find (`T.isInfixOf` cacheKey) settings.backgroundRefreshKeys)

{-# NOINLINE inMemRebuilds #-}
inMemRebuilds :: Prom.Vector Prom.Label1 Prom.Counter
inMemRebuilds =
  Prom.unsafeRegister $
    Prom.vector "family" $
      Prom.counter (Prom.Info "inmem_cache_rebuilds_total" "In-memory cache loads, by key family.")

-- No label: bumped on every stale read.
{-# NOINLINE inMemStaleServed #-}
inMemStaleServed :: Prom.Counter
inMemStaleServed =
  Prom.unsafeRegister $
    Prom.counter (Prom.Info "inmem_cache_stale_served_total" "Reads served a stale value while a background load ran.")

{-# NOINLINE inMemWaitTimeouts #-}
inMemWaitTimeouts :: Prom.Vector Prom.Label1 Prom.Counter
inMemWaitTimeouts =
  Prom.unsafeRegister $
    Prom.vector "family" $
      Prom.counter (Prom.Info "inmem_cache_wait_timeouts_total" "Waits on another request's load that ran out of time.")

incCounter :: MonadIO m => Prom.Vector Prom.Label1 Prom.Counter -> Text -> m ()
incCounter metric family = liftIO $ Prom.withLabel metric family Prom.incCounter
