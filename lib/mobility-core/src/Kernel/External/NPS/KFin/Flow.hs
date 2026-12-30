module Kernel.External.NPS.KFin.Flow where

import qualified Data.Aeson as A
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text.Encoding as TE
import EulerHS.Types as Euler
import Kernel.External.Encryption
import Kernel.External.NPS.KFin.Config
import Kernel.External.NPS.KFin.Crypto
import Kernel.External.NPS.KFin.Types
import Kernel.Prelude
import Kernel.Randomizer (getRandomInRange)
import qualified Kernel.Tools.Metrics.CoreMetrics as Metrics
import Kernel.Types.Error
import Kernel.Utils.Common
import Servant hiding (throwError)

type PranGenerationAPI =
  "API"
    :> "V1"
    :> "PRANGeneration"
    :> ReqBody '[JSON] KFinEncryptedReq
    :> Post '[JSON] KFinPranResp

type ContributionStatusAPI =
  "API"
    :> "V1"
    :> "ContributionStatus"
    :> ReqBody '[JSON] KFinEncryptedReq
    :> Post '[JSON] KFinContributionStatusResp

type SaveContributionsAPI =
  "API"
    :> "V4"
    :> "SAVECONTRIBUTEDETAILS"
    :> ReqBody '[JSON] KFinEncryptedReq
    :> Post '[JSON] KFinContributionsResp

type PortfolioAPI =
  "API"
    :> "V3"
    :> "PORTFOLIO"
    :> ReqBody '[JSON] KFinPortfolioReq
    :> Post '[JSON] KFinPortfolioResp

pranGenerationClient :: KFinEncryptedReq -> Euler.EulerClient KFinPranResp
pranGenerationClient = Euler.client (Proxy @PranGenerationAPI)

contributionStatusClient :: KFinEncryptedReq -> Euler.EulerClient KFinContributionStatusResp
contributionStatusClient = Euler.client (Proxy @ContributionStatusAPI)

saveContributionsClient :: KFinEncryptedReq -> Euler.EulerClient KFinContributionsResp
saveContributionsClient = Euler.client (Proxy @SaveContributionsAPI)

portfolioClient :: KFinPortfolioReq -> Euler.EulerClient KFinPortfolioResp
portfolioClient = Euler.client (Proxy @PortfolioAPI)

generatePran ::
  ( Metrics.CoreMetrics m,
    EncFlow m r,
    HasRequestId r,
    MonadReader r m,
    MonadFlow m
  ) =>
  KFinCfg ->
  KFinPranPayload ->
  m KFinPranResp
generatePran config payload = do
  req <- encryptPayload config payload
  callAPI config.url (pranGenerationClient req) "kfin-pran-generation" (Proxy @PranGenerationAPI)
    >>= fromEitherM (\err -> InternalError $ "Failed to call KFin PRANGeneration API: " <> redactClientError (show err))

getContributionStatus ::
  ( Metrics.CoreMetrics m,
    EncFlow m r,
    HasRequestId r,
    MonadReader r m,
    MonadFlow m
  ) =>
  KFinCfg ->
  KFinContributionStatusPayload ->
  m KFinContributionStatusResp
getContributionStatus config payload = do
  req <- encryptPayload config payload
  callAPI config.url (contributionStatusClient req) "kfin-contribution-status" (Proxy @ContributionStatusAPI)
    >>= fromEitherM (\err -> InternalError $ "Failed to call KFin ContributionStatus API: " <> redactClientError (show err))

saveContributions ::
  ( Metrics.CoreMetrics m,
    EncFlow m r,
    HasRequestId r,
    MonadReader r m,
    MonadFlow m
  ) =>
  KFinCfg ->
  KFinContributionsPayload ->
  m KFinContributionsResp
saveContributions config payload = do
  req <- encryptPayload config payload
  let reqWithCount = req {noOfRecords = Just . show $ length payload.contributions}
  callAPI config.url (saveContributionsClient reqWithCount) "kfin-save-contributions" (Proxy @SaveContributionsAPI)
    >>= fromEitherM (\err -> InternalError $ "Failed to call KFin SAVECONTRIBUTEDETAILS API: " <> redactClientError (show err))

encryptPayload :: (EncFlow m r, MonadFlow m, ToJSON payload) => KFinCfg -> payload -> m KFinEncryptedReq
encryptPayload config payload = do
  licenseKey <- decrypt config.licenseKey
  encryptionKey <- decrypt config.encryptionKey
  randomNo <- generateRandomNo
  mkEncryptedReq config licenseKey encryptionKey randomNo payload
    & fromEitherM (\err -> InternalError $ "KFin request encryption failed: " <> show err)

mkEncryptedReq :: (ToJSON payload) => KFinCfg -> Text -> Text -> Text -> payload -> Either KFinCryptoError KFinEncryptedReq
mkEncryptedReq config licenseKey encryptionKey randomNo payload = do
  encUniqueKey <- mkEncUniqueKey licenseKey encryptionKey randomNo
  jsonString <- encryptField encryptionKey (payloadBytes payload)
  pure
    KFinEncryptedReq
      { popCode = config.popCode,
        popSpCode = config.popSpCode,
        userId = config.userId,
        noOfRecords = Nothing,
        ..
      }

payloadBytes :: (ToJSON payload) => payload -> ByteString
payloadBytes = BL.toStrict . A.encode

-- | Fetch a subscriber's holdings. 'Left' is a refusal by KFintech.
getPortfolio ::
  ( Metrics.CoreMetrics m,
    EncFlow m r,
    HasRequestId r,
    MonadReader r m,
    MonadFlow m
  ) =>
  KFinCfg ->
  Text ->
  m (Either KFinStatus KFinPortfolio)
getPortfolio config pran = do
  licenseKey <- decrypt config.licenseKey
  encryptionKey <- decrypt config.encryptionKey
  randomNo <- generateRandomNo
  req <-
    mkPortfolioReq config licenseKey encryptionKey randomNo pran
      & fromEitherM (\err -> InternalError $ "KFin request encryption failed: " <> show err)
  resp <-
    callAPI config.url (portfolioClient req) "kfin-portfolio" (Proxy @PortfolioAPI)
      >>= fromEitherM (\err -> InternalError $ "Failed to call KFin PORTFOLIO API: " <> redactClientError (show err))
  openPortfolioResp encryptionKey resp & fromEitherM InternalError

mkPortfolioReq :: KFinCfg -> Text -> Text -> Text -> Text -> Either KFinCryptoError KFinPortfolioReq
mkPortfolioReq config licenseKey encryptionKey randomNo pran = do
  encUniqueKey <- mkEncUniqueKey licenseKey encryptionKey randomNo
  encryptedPran <- encryptField encryptionKey (TE.encodeUtf8 pran)
  pure
    KFinPortfolioReq
      { popCode = config.popCode,
        popSpCode = config.popSpCode,
        userId = config.userId,
        ..
      }

-- | Outer 'Left': a reply we could not read. Inner 'Left': KFintech refused the request.
-- Parse errors are not included in the message because they can quote the decrypted data.
openPortfolioResp :: Text -> KFinPortfolioResp -> Either Text (Either KFinStatus KFinPortfolio)
openPortfolioResp encryptionKey = \case
  PlainPortfolio portfolio -> Right (Right portfolio)
  PortfolioFailure st -> Right (Left st)
  EncryptedPortfolio ciphertext -> do
    plaintext <- either (\err -> Left $ "KFin portfolio decryption failed: " <> show err) Right $ decryptField encryptionKey ciphertext
    case A.decodeStrict plaintext of
      Just (PlainPortfolio portfolio) -> Right (Right portfolio)
      Just (PortfolioFailure st) -> Right (Left st)
      _ -> Left "KFin portfolio decrypted to an unexpected format"

mkEncUniqueKey :: Text -> Text -> Text -> Either KFinCryptoError Text
mkEncUniqueKey licenseKey encryptionKey randomNo =
  encryptField encryptionKey (TE.encodeUtf8 (licenseKey <> randomNo))

generateRandomNo :: (MonadIO m) => m Text
generateRandomNo = show <$> getRandomInRange (100000, 999999 :: Int)
