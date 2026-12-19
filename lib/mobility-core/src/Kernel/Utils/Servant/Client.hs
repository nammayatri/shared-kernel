{-
  Copyright 2022-23, Juspay India Pvt Ltd

  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program is

  distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS

  FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of the GNU Affero

  General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
module Kernel.Utils.Servant.Client where

import qualified Control.Concurrent as Conc
import qualified Control.Concurrent.STM as STM
import qualified Control.Exception as Exc
import qualified Data.Aeson as A
import qualified Data.CaseInsensitive as CI
import qualified Data.HashMap.Strict as HM
import qualified Data.HashMap.Strict as HMS
import qualified Data.Sequence as Seq
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified EulerHS.Language as L
import EulerHS.Prelude hiding (id, notElem)
import qualified EulerHS.Types as ET
import Kernel.Prelude as KP
import qualified Kernel.Tools.Metrics.CoreMetrics as Metrics
import Kernel.Types.Common
import Kernel.Types.Error (ExternalAPICallError (..))
import Kernel.Types.Error.BaseError.HTTPError
import Kernel.Types.Error.BaseError.HTTPError.CallAPIError
import Kernel.Types.Error.BaseError.HTTPError.FromResponse
import Kernel.Utils.Dhall (FromDhall)
import Kernel.Utils.Error.Throwing
import Kernel.Utils.Logging
import Kernel.Utils.Monitoring.Prometheus.Servant
import Kernel.Utils.Redact (redactSecrets)
import Kernel.Utils.Servant.BaseUrl
import Kernel.Utils.Text
import Kernel.Utils.Time
import qualified Network.HTTP.Client as Http
import qualified Network.HTTP.Client.Internal as HttpInternal
import qualified Network.HTTP.Client.TLS as Http
import Network.HTTP.Types (Status (..), status404)
import qualified Network.Socket as NS
import qualified Network.Wai as Wai
import Network.Wai.Application.Static (staticApp)
import qualified Servant
import Servant.Client.Core
import qualified Servant.Client.Core as SCC
import qualified Servant.Client.Free as SCF
import qualified Text.Regex as TR
import WaiAppStatic.Storage.Filesystem
import WaiAppStatic.Types (StaticSettings (..))

newtype HttpClientOptions = HttpClientOptions
  { timeoutMs :: Int
  }
  deriving (Generic, FromDhall)

data RetryCfg = RetryCfg
  { maxRetries :: Int,
    baseCoefficient :: Int
  }
  deriving (Generic, FromDhall)

type HasHttpClientOptions r c = HasField "httpClientOptions" r HttpClientOptions

type HasRetryCfg r c = HasField "retryCfg" r RetryCfg

type HasShortDurationRetryCfg r c = HasField "shortDurationRetryCfg" r RetryCfg

type HasLongDurationRetryCfg r c = HasField "longDurationRetryCfg" r RetryCfg

type HasRequestId r = HasField "requestId" r (Maybe Text)

data RetryType = ShortDurationRetry | LongDurationRetry

type CallAPI' m r api res res' =
  ( HasCallStack,
    Metrics.CoreMetrics m,
    SanitizedUrl api,
    MonadFlow m,
    MonadReader r m,
    ToJSON res,
    HasRequestId r
  ) =>
  BaseUrl ->
  ET.EulerClient res ->
  Text ->
  Proxy api ->
  m res'

type CallAPI m r api res = CallAPI' m r api res res

-- | Add multiple headers to an EulerClient. Headers are added to all requests made by the client.
-- Headers are added in addition to any headers already present in the request.
--
-- > let headers = [("Authorization", "Bearer token123"), ("X-Custom-Header", "value")]
-- > clientWithHeaders <- withHeaders headers myClient
-- > result <- callAPI' Nothing baseUrl clientWithHeaders
withHeaders :: [(Text, Text)] -> ET.EulerClient a -> ET.EulerClient a
withHeaders headerPairs (ET.EulerClient f) =
  ET.EulerClient $ foldFree addHeadersToClientF f
  where
    addHeadersToClientF :: SCF.ClientF a -> Free SCF.ClientF a
    addHeadersToClientF (SCF.RunRequest req next) =
      let newHeaders = Seq.fromList $ fmap (\(name, value) -> (CI.mk $ TE.encodeUtf8 name, TE.encodeUtf8 value)) headerPairs
          reqWithHeaders = req {SCC.requestHeaders = SCC.requestHeaders req <> newHeaders}
       in Free $ SCF.RunRequest reqWithHeaders (\resp -> return (next resp))
    addHeadersToClientF (SCF.Throw e) = Free $ SCF.Throw e

-- | Redact sensitive query parameter values (e.g. Google API keys) from logged strings.
redactClientError :: Text -> Text
redactClientError t = redactSecrets . redactSecretHeaders . redactApiSecret . T.pack $ TR.subRegex (TR.mkRegex "AIza[A-Za-z0-9_-]+") (T.unpack t) "[REDACTED]"

-- | A failed 'ClientError' carries the request it sent, and its 'show' prints the headers as
-- @("Name","value")@ pairs. Mask the value of every header that holds a credential.
redactSecretHeaders :: Text -> Text
redactSecretHeaders t =
  T.pack $ TR.subRegex secretHeader (T.unpack t) "(\"\\1\",\"[REDACTED]\")"
  where
    secretHeader =
      TR.mkRegexWithOpts
        "\\(\"(authorization|proxy-authorization|apikey|api-key|x-api-key|idtoken)\",\"([^\"\\]|\\\\.)*\"\\)"
        True
        False

-- | The GA4 Measurement Protocol passes @api_secret@ as a query parameter, and a
-- failed 'ClientError' carries the whole request, so mask it in both the URL form
-- and the form servant's 'show' produces for query items.
redactApiSecret :: Text -> Text
redactApiSecret =
  T.pack
    . (\s -> TR.subRegex (TR.mkRegex "api_secret=[^&\" ]*") s "api_secret=[REDACTED]")
    . (\s -> TR.subRegex (TR.mkRegex "\"api_secret\",Just \"[^\"]*\"") s "\"api_secret\",Just \"[REDACTED]\"")
    . T.unpack

callAPI ::
  CallAPI' m r api res (Either ClientError res)
callAPI = callAPI' Nothing

-- Why do we call L.callAPI' (Just "default") instead of L.callAPI' Nothing?
callAPI' ::
  Maybe ET.ManagerSelector ->
  CallAPI' m r api res (Either ClientError res)
callAPI' mbManagerSelector baseUrl eulerClient desc api =
  withLogTag "callAPI" $ do
    let managerSelector = fromMaybe defaultHttpManager mbManagerSelector
    logDebug $ "Sanitized URL is " <> buildSanitizedUrl
    mbRequestId <- asks (.requestId)
    let modifiedEulerClient =
          case mbRequestId of
            Just requestId -> withHeaders [("x-request-id", requestId)] eulerClient
            Nothing -> eulerClient
    res <-
      withIOProfileChecked "http" "callAPI" (desc <> " " <> buildSanitizedUrl) isRight $
        measuringDuration (Metrics.addRequestLatency buildSanitizedUrl desc) $
          L.callAPI' (Just managerSelector) baseUrl modifiedEulerClient
    case res of
      Right r -> logDebug $ "Ok response: " <> truncateText (decodeUtf8 (A.encode r))
      Left err -> logError $ "Error occured during client call: " <> redactClientError (show err)
    return res
  where
    buildSanitizedUrl =
      fromMaybe (removeUUID $ showBaseUrlText baseUrl) (getSanitizedUrl api Nothing)

    removeUUID url = T.pack $ TR.subRegex (TR.mkRegex "[0-9a-z]{8}-([0-9a-z]{4}-){3}[0-9a-z]{12}") (T.unpack url) ":id"

callApiExtractingApiError ::
  ( Metrics.CoreMetrics m,
    HasRequestId r,
    FromResponse err
  ) =>
  Maybe ET.ManagerSelector ->
  CallAPI' m r api a (Either (CallAPIError err) a)
callApiExtractingApiError mbManagerSelector baseUrl eulerClient desc api =
  callAPI' mbManagerSelector baseUrl eulerClient desc api
    <&> extractApiError

callApiUnwrappingApiError ::
  ( Metrics.CoreMetrics m,
    FromResponse err,
    IsHTTPException exc
  ) =>
  (err -> exc) ->
  Maybe ET.ManagerSelector ->
  Maybe Text ->
  Maybe (HM.HashMap BaseUrl BaseUrl) ->
  CallAPI m r api a
callApiUnwrappingApiError toAPIException mbManagerSelector errorCodeMb internalEndPointHashMap baseUrl eulerClient desc api = do
  newBaseUrl <-
    HM.foldrWithKey
      ( \k v acc ->
          if T.isInfixOf (showBaseUrlText k) (showBaseUrlText baseUrl)
            then do
              KP.parseBaseUrl (T.replace (showBaseUrlText k) (showBaseUrlText v) (showBaseUrlText baseUrl))
            else acc
      )
      (return baseUrl)
      (fromMaybe HM.empty internalEndPointHashMap)
  logDebug $ "newBaseUrl " <> showBaseUrlText newBaseUrl

  callApiExtractingApiError mbManagerSelector newBaseUrl eulerClient desc api
    >>= unwrapEitherCallAPIError errorCodeMb newBaseUrl toAPIException

-- Note on change:-
-- As "ManagerSelector" is now a newtype wrapper around "Text" in new Euler-hs
defaultHttpManager :: ET.ManagerSelector
defaultHttpManager = ET.ManagerSelector "default"

setResponseTimeout :: Int -> Http.ManagerSettings -> Http.ManagerSettings
setResponseTimeout timeout settings =
  settings {Http.managerResponseTimeout = Http.responseTimeoutMicro (timeout * 1000)}

createManagers ::
  ( MonadReader r m,
    HasHttpClientOptions r c,
    MonadFlow m
  ) =>
  HashMap Text Http.ManagerSettings ->
  m (HashMap Text Http.Manager)
createManagers managerSettings = do
  timeout <- asks (.httpClientOptions.timeoutMs)
  liftIO $ managersFromManagersSettings timeout managerSettings

createManagersWithTimeout ::
  ( MonadReader r m,
    HasHttpClientOptions r c,
    MonadFlow m
  ) =>
  HashMap Text Http.ManagerSettings ->
  Maybe Int ->
  m (HashMap Text Http.Manager)
createManagersWithTimeout managerSettings Nothing = createManagers managerSettings
createManagersWithTimeout managerSettings (Just timeout) = liftIO $ managersFromManagersSettings timeout managerSettings

connectionAttemptCeilingMicros :: Int
connectionAttemptCeilingMicros = 250 * 1000

openSocketNoFixedDelay :: NS.AddrInfo -> IO NS.Socket
openSocketNoFixedDelay addr =
  Exc.bracketOnError
    (NS.socket (NS.addrFamily addr) (NS.addrSocketType addr) (NS.addrProtocol addr))
    NS.close
    ( \sock -> do
        NS.setSocketOption sock NS.NoDelay 1
        NS.connect sock (NS.addrAddress addr)
        pure sock
    )

connectFirstAvailable :: [NS.AddrInfo] -> IO NS.Socket
connectFirstAvailable [] = Exc.throwIO $ userError "getAddrInfo returned empty list"
connectFirstAvailable addrs = do
  result <- Conc.newEmptyMVar
  failures <- STM.newTVarIO (0 :: Int)
  let total = KP.length addrs
      waitTurn idx = do
        gate <- STM.newTVarIO False
        Exc.bracket
          ( Conc.forkIO $ do
              Conc.threadDelay (idx * connectionAttemptCeilingMicros)
              STM.atomically $ STM.writeTVar gate True
          )
          Conc.killThread
          ( \_ ->
              STM.atomically $ do
                elapsed <- STM.readTVar gate
                failed <- STM.readTVar failures
                STM.check (elapsed || failed >= idx)
          )
      attempt (addr, idx) = do
        when (idx > 0) $ waitTurn idx
        eSock <- Exc.try (openSocketNoFixedDelay addr) :: IO (Either Exc.SomeException NS.Socket)
        case eSock of
          Right sock -> do
            placed <- Conc.tryPutMVar result (Right sock)
            unless placed $ NS.close sock
          Left err -> do
            failed <- STM.atomically $ do
              STM.modifyTVar' failures (+ 1)
              STM.readTVar failures
            when (failed >= total) . void $ Conc.tryPutMVar result (Left err)
  workers <- mapM (Conc.forkIO . attempt) (zip addrs [0 :: Int ..])
  outcome <- Conc.takeMVar result
  KP.mapM_ Conc.killThread workers
  either Exc.throwIO pure outcome

rawConnectionNoFixedDelay :: IO (Maybe NS.HostAddress -> String -> Int -> IO HttpInternal.Connection)
rawConnectionNoFixedDelay =
  pure $ \mbHostAddress host port -> do
    addrs <- case mbHostAddress of
      Nothing -> do
        let hints = NS.defaultHints {NS.addrSocketType = NS.Stream}
        NS.getAddrInfo (Just hints) (Just (HttpInternal.strippedHostName host)) (Just (show port))
      Just hostAddress ->
        pure
          [ NS.AddrInfo
              { NS.addrFlags = [],
                NS.addrFamily = NS.AF_INET,
                NS.addrSocketType = NS.Stream,
                NS.addrProtocol = 6,
                NS.addrAddress = NS.SockAddrInet (toEnum port) hostAddress,
                NS.addrCanonName = Nothing
              }
          ]
    Exc.bracketOnError (connectFirstAvailable addrs) NS.close $ \sock ->
      HttpInternal.socketConnection sock 8192

setFastConnect :: Http.ManagerSettings -> Http.ManagerSettings
setFastConnect settings = settings {HttpInternal.managerRawConnection = rawConnectionNoFixedDelay}

managersFromManagersSettings ::
  Int ->
  HashMap Text Http.ManagerSettings ->
  IO (HashMap Text Http.Manager)
managersFromManagersSettings timeout =
  mapM Http.newManager
    . fmap (setFastConnect . setResponseTimeout timeout)
    . HMS.insert defaultHttpManagerString Http.tlsManagerSettings
  where
    extractDefaultManagerString (ET.ManagerSelector x) = x
    defaultHttpManagerString = extractDefaultManagerString defaultHttpManager

catchConnectionErrors :: (MonadCatch m, Log m) => m a -> (ExternalAPICallError -> m a) -> m a
catchConnectionErrors action errorHandler =
  action `catch` \err -> do
    case err.clientError of
      ConnectionError _ -> errorHandler err
      FailureResponse _ (Response (Status {statusCode = code}) _ _ _) -> if code == 503 then errorHandler err else throwError err
      _ -> throwError err

retryAction ::
  ( MonadCatch m,
    Metrics.CoreMetrics m,
    MonadIO m,
    Log m
  ) =>
  ExternalAPICallError ->
  Int ->
  Int ->
  Int ->
  m a ->
  m a
retryAction currentErr currentRetryCount maxRetries baseCoefficient action = do
  logWarning $ "Error calling " <> showBaseUrlText currentErr.baseUrl <> ": " <> redactClientError (show currentErr.clientError)
  logWarning $ "Retrying attempt " <> show currentRetryCount <> " calling " <> showBaseUrlText currentErr.baseUrl
  Metrics.addUrlCallRetries currentErr.baseUrl currentRetryCount
  catchConnectionErrors action $ \err -> do
    if currentRetryCount < maxRetries
      then do
        liftIO $ threadDelaySec $ Seconds $ baseCoefficient * (2 ^ currentRetryCount)
        retryAction err (currentRetryCount + 1) maxRetries baseCoefficient action
      else do
        logError $ "Maximum of retrying attempts is reached calling " <> showBaseUrlText err.baseUrl
        Metrics.addUrlCallRetryFailures currentErr.baseUrl
        throwError err

withRetryConfig ::
  ( MonadCatch m,
    MonadReader r m,
    MonadIO m,
    Metrics.CoreMetrics m,
    Log m
  ) =>
  RetryCfg ->
  m a ->
  m a
withRetryConfig retryConfig action = do
  let maxRetries = retryConfig.maxRetries
      baseCoefficient = retryConfig.baseCoefficient

  catchConnectionErrors action $ \err -> do
    if maxRetries > 0
      then retryAction err 1 maxRetries baseCoefficient action
      else do
        Metrics.addUrlCallRetryFailures err.baseUrl
        throwError err

withShortRetry ::
  ( MonadCatch m,
    MonadReader r m,
    MonadIO m,
    HasShortDurationRetryCfg r c,
    Metrics.CoreMetrics m,
    Log m
  ) =>
  m a ->
  m a
withShortRetry action = do
  retryConfig <- asks (.shortDurationRetryCfg)
  withRetryConfig retryConfig action

withLongRetry ::
  ( MonadCatch m,
    MonadReader r m,
    MonadIO m,
    HasLongDurationRetryCfg r c,
    Metrics.CoreMetrics m,
    Log m
  ) =>
  m a ->
  m a
withLongRetry action = do
  retryConfig <- asks (.longDurationRetryCfg)
  withRetryConfig retryConfig action

serveDirectoryWebApp :: FilePath -> Servant.ServerT Servant.Raw m
serveDirectoryWebApp = serveDirectoryWith' . settings . defaultWebAppSettings
  where
    staticApp' :: StaticSettings -> Wai.Application
    staticApp' _ req sendResponse
      | Wai.requestMethod req `notElem` ["GET", "HEAD"] =
        sendError404 sendResponse
    staticApp' set req sendResponse = staticApp set req sendResponse
    serveDirectoryWith' = Servant.Tagged . staticApp'
    settings StaticSettings {..} = StaticSettings {ss404Handler = Just $ \_ sendResponse -> sendError404 sendResponse, ..}
    sendError404 sendResponse =
      sendResponse $
        Wai.responseLBS
          status404
          [("Content-Type", "text/plain")]
          "Not found"
