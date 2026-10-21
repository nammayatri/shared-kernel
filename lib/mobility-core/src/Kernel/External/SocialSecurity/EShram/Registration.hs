-- | Token handling for eShram's third-party (Platform Aggregator) registration, Annexure A of
-- the "Third-Party Registration of Platform Workers" user guide v1.2.
--
-- There is no server-to-server call here. The worker's browser is sent to eShram with a form
-- POST carrying a signed (RS256) and then encrypted (RSA-OAEP-256 + A256GCM) JWT, and eShram
-- sends the result back as a token signed and encrypted the other way round.
module Kernel.External.SocialSecurity.EShram.Registration
  ( RegistrationKeys (..),
    RequestClaims (..),
    WorkerProfileClaims (..),
    ResultClaims (..),
    parseKeys,
    validateRequest,
    mkRequestClaims,
    requestExpiry,
    sealRequest,
    openResult,
  )
where

import Control.Monad.Except (ExceptT (..), liftEither, runExceptT)
import Data.Aeson
import Data.Aeson.Types (Parser)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Char (isPrint)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Kernel.External.SocialSecurity.EShram.Types
import Kernel.Prelude
import qualified Kernel.Utils.Jose as Jose

data RegistrationKeys = RegistrationKeys
  { aggregatorPrivateKey :: Jose.PrivateKey,
    eshramPublicKey :: Jose.PublicKey
  }

data RequestClaims = RequestClaims
  { iss :: Text,
    aud :: Text,
    sub :: Text,
    iat :: Integer,
    exp :: Integer,
    nonce :: Text,
    redirectUri :: Text,
    workerProfile :: Maybe WorkerProfileClaims
  }
  deriving (Show, Eq, Generic)

instance FromJSON RequestClaims where
  parseJSON = genericParseJSON claimOptions

instance ToJSON RequestClaims where
  toJSON = genericToJSON claimOptions

data WorkerProfileClaims = WorkerProfileClaims
  { mobileNumber :: Maybe Text,
    panNumber :: Maybe Text,
    primaryOccupationCode :: Maybe Text,
    primaryOccupationLabel :: Maybe Text,
    educationCode :: Maybe Text,
    socialCategoryCode :: Maybe Text,
    fullName :: Maybe Text,
    dateOfBirth :: Maybe Text,
    gender :: Maybe Text,
    stateLgdCode :: Maybe Text,
    districtLgdCode :: Maybe Text
  }
  deriving (Show, Eq, Generic)

instance FromJSON WorkerProfileClaims where
  parseJSON = genericParseJSON claimOptions

instance ToJSON WorkerProfileClaims where
  toJSON = genericToJSON claimOptions

-- | The claims we use; eShram also sends the worker's name, date of birth and gender.
data ResultClaims = ResultClaims
  { iss :: Text,
    aud :: [Text],
    sub :: Text,
    exp :: Integer,
    status :: Text,
    uanNumber :: Maybe Text
  }
  deriving (Show, Eq, Generic)

instance FromJSON ResultClaims where
  parseJSON = withObject "ResultClaims" $ \v ->
    ResultClaims
      <$> v .: "iss"
      <*> (v .: "aud" >>= parseAudience)
      <*> v .: "sub"
      <*> parseExpiry v
      <*> v .: "status"
      <*> (v .:? "uan_number" >>= traverse textOrInteger)
    where
      -- the technical spec's results carry only a timestamp, the user guide's also an exp
      parseExpiry :: Object -> Parser Integer
      parseExpiry v =
        v .:? "exp" >>= \case
          Just expiry -> pure $ floor @Double expiry
          Nothing -> (+ resultValiditySeconds) . floor @Double <$> v .: "timestamp"

      -- a JWT audience is either a single value or a list
      parseAudience :: Value -> Parser [Text]
      parseAudience val = case val of
        Array _ -> parseJSON val >>= traverse textOrInteger
        _ -> pure <$> textOrInteger val

      -- the guide does not say whether numeric ids are sent as strings or numbers
      textOrInteger :: Value -> Parser Text
      textOrInteger val = case val of
        String t -> pure t
        _ -> show <$> parseJSON @Integer val

claimOptions :: Options
claimOptions = defaultOptions {fieldLabelModifier = camelTo2 '_', omitNothingFields = True}

-- | eShram allows at most 300 seconds between iat and exp.
requestValiditySeconds :: Integer
requestValiditySeconds = 300

-- | eShram rejects an iat in the future, so it is backdated in case our clock runs ahead.
issuedAtBackdateSeconds :: Integer
issuedAtBackdateSeconds = 10

-- | Validity of a result that has no exp, the same as eShram gives those that have one.
resultValiditySeconds :: Integer
resultValiditySeconds = 300

resultExpiryLeewaySeconds :: Integer
resultExpiryLeewaySeconds = 60

-- | request_jwe must be under 16 KB.
maxRequestJweBytes :: Int
maxRequestJweBytes = 16 * 1024

parseKeys :: Text -> Text -> Either Text RegistrationKeys
parseKeys privateKeyPem publicKeyPem = do
  aggregatorPrivateKey <- mapLeft (("aggregator private key: " <>) . show) $ Jose.parseRsaPrivateKeyPem privateKeyPem
  eshramPublicKey <- mapLeft (("eShram public key: " <>) . show) $ Jose.parseRsaPublicKeyPem publicKeyPem
  pure RegistrationKeys {..}

validateRequest :: Text -> Text -> Either Text ()
validateRequest sessionId state = do
  when (T.null sessionId || T.length sessionId > 128) $ Left "sessionId must be 1 to 128 characters"
  when (T.null state || T.length state > 256 || not (T.all isPrint state)) $ Left "state must be 1 to 256 printable characters"

mkRequestClaims :: EShramRegistrationConfig -> UTCTime -> Text -> Text -> Maybe WorkerProfileClaims -> RequestClaims
mkRequestClaims cfg now nonce sessionId workerProfile =
  RequestClaims
    { iss = cfg.aggregatorId,
      aud = cfg.eshramIdentity,
      sub = sessionId,
      iat = issuedAt,
      exp = issuedAt + requestValiditySeconds,
      nonce,
      redirectUri = cfg.redirectUri,
      workerProfile
    }
  where
    issuedAt = toEpoch now - issuedAtBackdateSeconds

requestExpiry :: RequestClaims -> UTCTime
requestExpiry claims = posixSecondsToUTCTime $ fromInteger claims.exp

-- | Sign with our key, then encrypt to eShram's key.
sealRequest :: EShramRegistrationConfig -> RegistrationKeys -> RequestClaims -> IO (Either Text Text)
sealRequest cfg keys claims = runExceptT $ do
  jws <- joseStep "sign" $ Jose.signJWS keys.aggregatorPrivateKey cfg.aggregatorKeyId (BL.toStrict $ encode claims)
  jwe <- joseStep "encrypt" $ Jose.encryptNestedJWT keys.eshramPublicKey cfg.eshramKeyId jws
  when (BS.length (TE.encodeUtf8 jwe) >= maxRequestJweBytes) $ liftEither (Left "token exceeds 16 KB")
  pure jwe

-- | Decrypt with our key, verify eShram's signature, then check issuer, audience and expiry.
openResult :: EShramRegistrationConfig -> RegistrationKeys -> UTCTime -> Text -> IO (Either Text ResultClaims)
openResult cfg keys now resultJwe = runExceptT $ do
  jws <- joseStep "decrypt" $ Jose.decryptJWE keys.aggregatorPrivateKey resultJwe
  jwsText <- liftEither . mapLeft (const "signed token is not valid UTF-8") $ TE.decodeUtf8' jws
  payload <- joseStep "verify" . pure $ Jose.verifyJWS keys.eshramPublicKey jwsText
  claims :: ResultClaims <- liftEither . mapLeft (("claims: " <>) . T.pack) $ eitherDecodeStrict payload
  liftEither $ do
    when (claims.iss /= cfg.eshramIdentity) $ Left "unexpected issuer"
    unless (cfg.aggregatorId `elem` claims.aud) $ Left "not issued to this aggregator"
    when (claims.exp + resultExpiryLeewaySeconds < toEpoch now) $ Left "expired"
  pure claims

joseStep :: Text -> IO (Either Jose.JoseError a) -> ExceptT Text IO a
joseStep what = ExceptT . fmap (mapLeft (\err -> what <> ": " <> show err))

toEpoch :: UTCTime -> Integer
toEpoch = floor . utcTimeToPOSIXSeconds

mapLeft :: (a -> b) -> Either a c -> Either b c
mapLeft f = either (Left . f) Right
