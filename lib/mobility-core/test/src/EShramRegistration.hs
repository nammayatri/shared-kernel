-- | Tests for the token handling of eShram's third-party registration. eShram's side is played
-- by a second key pair, so these prove we follow the guide, not that eShram accepts our token.
module EShramRegistration (eshramRegistrationTests) where

import qualified Crypto.PubKey.RSA as RSA
import Data.Aeson
import qualified Data.Aeson.KeyMap as KM
import Data.ByteArray.Encoding (Base (Base64URLUnpadded), convertFromBase)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as BL
import Data.Either (isLeft)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (addUTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Kernel.External.Encryption (Encrypted (..))
import Kernel.External.SocialSecurity.EShram.Registration
import Kernel.External.SocialSecurity.EShram.Types
import Kernel.Prelude
import qualified Kernel.Utils.Jose as Jose
import Test.Tasty
import Test.Tasty.HUnit

data Party = Party {pub :: RSA.PublicKey, priv :: RSA.PrivateKey}

genParty :: IO Party
genParty = uncurry Party <$> RSA.generate 256 65537 -- 2048-bit

mkConfig :: IO EShramRegistrationConfig
mkConfig = do
  onboardUrl <- parseBaseUrl "https://eshram.example/federated/onboard"
  pure
    EShramRegistrationConfig
      { onboardUrl,
        aggregatorId = "99999",
        aggregatorKeyId = "test-aggregator-key",
        aggregatorPrivateKey = Encrypted "unused: keys are passed separately",
        eshramPublicKey = "unused: keys are passed separately",
        eshramKeyId = "test-eshram-key",
        eshramIdentity = "https://identity.eshram.example",
        redirectUri = "https://aggregator.example/eshram/return"
      }

now :: UTCTime
now = posixSecondsToUTCTime 1797335532

profile :: WorkerProfileClaims
profile =
  WorkerProfileClaims
    { mobileNumber = Just "9876543210",
      panNumber = Just "ABCDE1234F",
      primaryOccupationCode = Nothing,
      primaryOccupationLabel = Nothing,
      educationCode = Nothing,
      socialCategoryCode = Just "GEN",
      fullName = Nothing,
      dateOfBirth = Just "1995-06-01",
      gender = Nothing,
      stateLgdCode = Nothing,
      districtLgdCode = Nothing
    }

expectRight :: (Show e) => Either e a -> IO a
expectRight = either (\err -> assertFailure $ "unexpected failure: " <> show err) pure

headerOf :: Text -> IO Value
headerOf compact = do
  raw <- expectRight . convertFromBase Base64URLUnpadded . TE.encodeUtf8 $ T.takeWhile (/= '.') compact
  expectRight $ eitherDecodeStrict (raw :: ByteString)

requestFormat :: TestTree
requestFormat = testCase "Request: headers and claims are as given in Annexure A" $ do
  us <- genParty
  eshram <- genParty
  cfg <- mkConfig
  let claims = mkRequestClaims cfg now "nonce-1" "session-1" (Just profile)
  jwe <- expectRight =<< sealRequest cfg (RegistrationKeys us.priv eshram.pub) claims
  jweHeader <- headerOf jwe
  jweHeader @?= object ["alg" .= String "RSA-OAEP-256", "enc" .= String "A256GCM", "cty" .= String "JWT", "kid" .= String "test-eshram-key"]
  jws <- fmap TE.decodeUtf8 . expectRight =<< Jose.decryptJWE eshram.priv jwe
  jwsHeader <- headerOf jws
  jwsHeader @?= object ["alg" .= String "RS256", "typ" .= String "JWT", "kid" .= String "test-aggregator-key"]
  payload <- expectRight $ Jose.verifyJWS us.pub jws
  decoded <- expectRight $ eitherDecodeStrict payload
  decoded
    @?= object
      [ "iss" .= String "99999",
        "aud" .= String "https://identity.eshram.example",
        "sub" .= String "session-1",
        "iat" .= Number 1797335522,
        "exp" .= Number 1797335822,
        "nonce" .= String "nonce-1",
        "redirect_uri" .= String "https://aggregator.example/eshram/return",
        "worker_profile"
          .= object
            [ "mobile_number" .= String "9876543210",
              "pan_number" .= String "ABCDE1234F",
              "social_category_code" .= String "GEN",
              "date_of_birth" .= String "1995-06-01"
            ]
      ]

requestValidation :: TestTree
requestValidation = testCase "Request: session id and state limits are enforced" $ do
  validateRequest (T.replicate 128 "a") (T.replicate 256 "b") @?= Right ()
  assertBool "long session id" . isLeft $ validateRequest (T.replicate 129 "a") "state"
  assertBool "long state" . isLeft $ validateRequest "session" (T.replicate 257 "b")
  assertBool "unprintable state" . isLeft $ validateRequest "session" "a\nb"

-- | The sample result printed in the guide.
successResult :: Object
successResult =
  KM.fromList
    [ "sub" .= String "session-1",
      "status_code" .= String "EKYC_200_UAN_ISSUED",
      "iss" .= String "https://identity.eshram.example",
      "kyc_verified_name" .= String "Test Worker",
      "kyc_verified_dob" .= String "1995-06-01",
      "nonce" .= String "nonce-1",
      "uan_number" .= String "100000000001",
      "kyc_verified_gender" .= String "M",
      "aud" .= [String "99999"],
      "uan_status" .= String "NEWLY_GENERATED",
      "exp" .= Number 1797335832,
      "iat" .= Number 1797335532,
      "jti" .= String "jti-1",
      "status" .= String "SUCCESS",
      "timestamp" .= Number 1797335532
    ]

-- | Seal a result with the first party's key as eShram would, and open it as the aggregator.
openAs :: (Party -> Party -> Party) -> UTCTime -> Object -> IO (Either Text ResultClaims)
openAs signer openedAt result = do
  us <- genParty
  eshram <- genParty
  cfg <- mkConfig
  jws <- expectRight =<< Jose.signJWS (signer eshram us).priv "test-eshram-key" (BL.toStrict $ encode result)
  jwe <- expectRight =<< Jose.encryptNestedJWT us.pub "test-aggregator-key" jws
  openResult cfg (RegistrationKeys us.priv eshram.pub) openedAt jwe

open :: Object -> IO (Either Text ResultClaims)
open = openAs const now

resultSuccess :: TestTree
resultSuccess = testCase "Result: a success in the guide's format is verified and decoded" $ do
  claims <- expectRight =<< open successResult
  claims.sub @?= "session-1"
  claims.status @?= "SUCCESS"
  claims.uanNumber @?= Just "100000000001"

resultNumericIds :: TestTree
resultNumericIds = testCase "Result: audience and UAN may be plain numbers" $ do
  claims <- expectRight =<< open (KM.insert "aud" (Number 99999) $ KM.insert "uan_number" (Number 100000000001) successResult)
  claims.aud @?= ["99999"]
  claims.uanNumber @?= Just "100000000001"

resultFailure :: TestTree
resultFailure = testCase "Result: a failure without a UAN is decoded" $ do
  claims <- expectRight =<< open (KM.insert "uan_number" Null $ KM.insert "status" (String "FAILURE") successResult)
  claims.uanNumber @?= Nothing
  claims.status @?= "FAILURE"

resultWithoutExp :: TestTree
resultWithoutExp = testCase "Result: without an exp, validity is counted from the timestamp" $ do
  let result = KM.delete "exp" $ KM.delete "iat" successResult
  claims <- expectRight =<< open result
  claims.uanNumber @?= Just "100000000001"
  openAs const (addUTCTime 361 now) result >>= (@?= Left "expired")

resultRejected :: TestTree
resultRejected = testCase "Result: wrong signer, issuer, audience or expiry is rejected" $ do
  openAs (\_ us -> us) now successResult >>= (@?= Left "verify: SignatureVerificationFailed")
  open (KM.insert "iss" (String "https://evil.example") successResult) >>= (@?= Left "unexpected issuer")
  open (KM.insert "aud" (String "999") successResult) >>= (@?= Left "not issued to this aggregator")
  openAs const (addUTCTime 361 now) successResult >>= (@?= Left "expired")

eshramRegistrationTests :: TestTree
eshramRegistrationTests =
  testGroup
    "eShram registration"
    [requestFormat, requestValidation, resultSuccess, resultNumericIds, resultFailure, resultWithoutExp, resultRejected]
