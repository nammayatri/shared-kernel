module Kernel.External.SocialSecurity.Interface.EShram where

import qualified Data.Aeson as A
import qualified Data.Text as T
import Kernel.External.Encryption (EncFlow, decrypt)
import qualified Kernel.External.SocialSecurity.EShram.Flow as Flow
import qualified Kernel.External.SocialSecurity.EShram.Registration as Registration
import qualified Kernel.External.SocialSecurity.EShram.Types as EShram
import Kernel.External.SocialSecurity.Interface.Types
import Kernel.Prelude
import qualified Kernel.Tools.Metrics.CoreMetrics as Metrics
import Kernel.Types.Error (GenericError (..))
import Kernel.Utils.Common (MonadFlow, fromEitherM, fromMaybeM, generateGUID, getCurrentTime, throwError)
import Kernel.Utils.Servant.Client (HasRequestId)

generateAuthToken ::
  ( Metrics.CoreMetrics m,
    EncFlow m r,
    HasRequestId r,
    MonadReader r m
  ) =>
  EShram.EShramConfig ->
  m AuthTokenResp
generateAuthToken config = do
  resp <- Flow.generateAuthToken config
  case (resp.code, resp.jwtToken) of
    -- eShram returns the token as "Bearer <token>"; keep only the token
    (1, Just token) -> pure AuthTokenResp {authToken = stripBearer token}
    _ -> throwApiFailure "generateAuthTokenPA" resp
  where
    stripBearer token = let t = T.strip token in fromMaybe t (T.strip <$> T.stripPrefix "Bearer " t)

buildWorkerRegistration ::
  (EncFlow m r) =>
  EShram.EShramConfig ->
  WorkerRegistrationReq ->
  m WorkerRegistrationResp
buildWorkerRegistration config req = do
  (cfg, keys) <- loadRegistrationConfig config
  now <- getCurrentTime
  nonce <- generateGUID
  let claims = Registration.mkRequestClaims cfg now nonce req.sessionId (mkProfile <$> req.workerProfile)
  void . fromEitherM InvalidRequest $ Registration.validateRequest req.sessionId req.state
  requestJwe <-
    liftIO (Registration.sealRequest cfg keys claims)
      >>= fromEitherM (\err -> InternalError $ "Failed to build eShram registration token: " <> err)
  pure
    WorkerRegistrationResp
      { actionUrl = showBaseUrl cfg.onboardUrl,
        formFields = WorkerRegistrationForm {client_id = cfg.aggregatorId, state = req.state, request_jwe = requestJwe},
        nonce,
        expiresAt = Registration.requestExpiry claims
      }
  where
    mkProfile :: WorkerProfile -> Registration.WorkerProfileClaims
    mkProfile p =
      Registration.WorkerProfileClaims
        { mobileNumber = p.mobileNumber,
          panNumber = p.panNumber,
          primaryOccupationCode = p.primaryOccupationCode,
          primaryOccupationLabel = p.primaryOccupationLabel,
          educationCode = p.educationCode,
          socialCategoryCode = p.socialCategoryCode,
          fullName = p.fullName,
          dateOfBirth = show <$> p.dateOfBirth,
          gender = p.gender,
          stateLgdCode = p.stateLgdCode,
          districtLgdCode = p.districtLgdCode
        }

verifyWorkerRegistrationResult ::
  (EncFlow m r) =>
  EShram.EShramConfig ->
  Text ->
  m WorkerRegistrationResult
verifyWorkerRegistrationResult config resultJwe = do
  (cfg, keys) <- loadRegistrationConfig config
  now <- getCurrentTime
  claims <-
    liftIO (Registration.openResult cfg keys now resultJwe)
      >>= fromEitherM (\err -> InvalidRequest $ "Invalid eShram registration result: " <> err)
  pure
    WorkerRegistrationResult
      { sessionId = claims.sub,
        status = if claims.status == "SUCCESS" then RegistrationSuccess else RegistrationFailed,
        uanNo = claims.uanNumber
      }

loadRegistrationConfig :: (EncFlow m r) => EShram.EShramConfig -> m (EShram.EShramRegistrationConfig, Registration.RegistrationKeys)
loadRegistrationConfig config = do
  cfg <- config.registrationConfig & fromMaybeM (InternalError "eShram registrationConfig is not configured")
  privateKeyPem <- decrypt cfg.aggregatorPrivateKey
  keys <- fromEitherM (\err -> InternalError $ "Invalid eShram registration keys: " <> err) $ Registration.parseKeys privateKeyPem cfg.eshramPublicKey
  pure (cfg, keys)

insertMonthlyUtilization ::
  ( Metrics.CoreMetrics m,
    EncFlow m r,
    HasRequestId r,
    MonadReader r m
  ) =>
  EShram.EShramConfig ->
  Text ->
  [WorkerMonthlyUtilization] ->
  m MonthlyUtilizationResp
insertMonthlyUtilization config authToken utilizations = do
  resp <- Flow.insertPWMonthlyUtilization config authToken (map mkMonthlyUtilization utilizations)
  result :: EShram.InsertPWMonthlyUtilizationResult <- parseResponseData "insertPWMonthlyUtilization" resp
  pure
    MonthlyUtilizationResp
      { recordsUpdated = mkRecordResult result.recordsUpdated,
        recordsInserted = mkRecordResult result.recordsInserted,
        recordsNotFound = mkRecordResult result.recordsNotFound,
        validationError = mkRecordResult result.validationError
      }
  where
    mkMonthlyUtilization :: WorkerMonthlyUtilization -> EShram.MonthlyUtilization
    mkMonthlyUtilization u = EShram.MonthlyUtilization u.month u.noOfDays u.uanNo u.year

mkRecordResult :: EShram.RecordBucket -> RecordResult
mkRecordResult b = RecordResult {recordCount = b.recordCount, dataList = b.dataList}

parseResponseData :: (MonadFlow m, FromJSON a) => Text -> EShram.EShramResp -> m a
parseResponseData apiName resp = case (resp.code, resp.responseData) of
  (1, Just dataValue) -> case A.fromJSON dataValue of
    A.Success result -> pure result
    A.Error err -> throwError . InternalError $ "Failed to parse eShram " <> apiName <> " data: " <> T.pack err
  _ -> throwApiFailure apiName resp

throwApiFailure :: MonadFlow m => Text -> EShram.EShramResp -> m a
throwApiFailure apiName resp =
  throwError . InternalError $
    "eShram " <> apiName <> " failed: code=" <> show resp.code <> " message=" <> fromMaybe "<none>" resp.message
