{-
  Copyright 2022-23, Juspay India Pvt Ltd

  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program is

  distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS

  FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of the GNU Affero

  General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module KFinNPS (kfinNPSTests) where

import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy.Char8 as BLC
import Data.Either (isLeft, isRight)
import Data.List (sort)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Calendar (Day, fromGregorian)
import Kernel.External.Encryption (Encrypted (..))
import Kernel.External.NPS.Interface.KFin (ReceiptType (..), failureLogLine, fromKFinContributionStatus, fromKFinContributions, fromKFinPortfolio, fromKFinPranResp, mkContributionStatusPayload, mkContributionsPayload, mkPranPayload, mkReceiptNumber)
import Kernel.External.NPS.Interface.Types
import Kernel.External.NPS.KFin.Config
import Kernel.External.NPS.KFin.Crypto
import Kernel.External.NPS.KFin.Flow (mkEncryptedReq, mkPortfolioReq, openPortfolioResp, payloadBytes)
import Kernel.External.NPS.KFin.Types (KFinContributionStatusResp, KFinContributionsResp, KFinEncryptedReq (..), KFinPortfolioReq (..), KFinPortfolioResp, KFinPranResp)
import Kernel.Prelude
import Kernel.Types.Beckn.IndianState (IndianState (..))
import Kernel.Types.Price (HighPrecMoney)
import Servant.Client.Core (Scheme (Https))
import Test.Tasty
import Test.Tasty.HUnit

kfinNPSTests :: TestTree
kfinNPSTests = testGroup "KFin NPS" [pranTests, saveContributionsTests, contributionStatusTests, portfolioTests]

-- ---------------------------------------------------------------------------
-- PRAN generation
-- ---------------------------------------------------------------------------

pranTests :: TestTree
pranTests =
  testGroup
    "KFin PRAN generation"
    [ testCase "encryption matches a value computed with OpenSSL" knownVector,
      testCase "rejects a key that is not 32 bytes" $
        encryptField "short" "x"
          @?= Left (InvalidKeyLength 5),
      testCase "EncUniqueKey is the encrypted license key followed by RandomNo" uniqueKey,
      testCase "payload is compact JSON in the documented field order" payloadOrder,
      testCase "bank section is omitted when there is no bank account" noBank,
      testCase "receipt number is 11 or 12 + POP-SP code + padded sequence" $ do
        mkReceiptNumber RegistrationReceipt cfg 13347 @?= Right "11222222200013347"
        mkReceiptNumber ContributionReceipt cfg 13347 @?= Right "12222222200013347"
        assertBool "9-digit sequence" $ isLeft (mkReceiptNumber RegistrationReceipt cfg 100000000),
      testCase "success response" $
        parsePran "{\"Status\":[{\"Code\":0,\"Message\":\"ok\"}],\"Details\":[{\"PRAN\":500000000001,\"PoPRegNumber\":\"1111111\"}]}"
          >>= (@?= Right (resp PRAN_GENERATED (Just "500000000001") (Just "1111111") "ok" [])),
      testCase "already registered response" $
        parsePran "{\"Status\":[{\"Code\":3,\"Message\":\"dup\"}],\"Details\":[{\"PRAN\":500000000001,\"PoPRegNumber\":\"1111111\"}]}"
          >>= (@?= Right (resp PRAN_ALREADY_GENERATED (Just "500000000001") (Just "1111111") "dup" [])),
      testCase "validation failure lists every code" $
        parsePran "{\"Status\":[{\"Code\":1,\"Message\":\"bad\"}],\"Details\":[{\"Identifier\":\"1\",\"ErrorCode\":\"5023, 5526\"}]}"
          >>= ( @?=
                  Right
                    ( resp
                        PRAN_VALIDATION_FAILED
                        Nothing
                        Nothing
                        "bad"
                        [ NPSError "5023" "Unknown KFin validation error",
                          NPSError "5526" "PAN is already mapped with existing PRAN."
                        ]
                    )
              ),
      testCase "authentication failure, nested and bare" $ do
        let expected = Right (resp PRAN_REQUEST_REJECTED Nothing Nothing "no" [NPSError "2001" "no"])
        parsePran "{\"Status\":[{\"Code\":\"2001\",\"Message\":\"no\"}]}" >>= (@?= expected)
        parsePran "{\"Code\":\"2001\",\"Message\":\"no\"}" >>= (@?= expected),
      testCase "failure log keeps the provider message and unknown codes" $
        failureLogLine "PRANGeneration, receipt 1" "Data validation failed with Acknowledgement ID 9" [NPSError "5023" "Unknown KFin validation error", NPSError "5526" "PAN is already mapped with existing PRAN."]
          @?= "KFin PRANGeneration, receipt 1: Data validation failed with Acknowledgement ID 9 [5023 Unknown KFin validation error; 5526 PAN is already mapped with existing PRAN.]",
      testCase "provider timeout is unconfirmed and keeps its code" $
        parsePran "{\"Status\":[{\"Code\":\"99996\",\"Message\":\"Request is Timed Out\"}]}"
          >>= (@?= Right (resp PRAN_UNCONFIRMED Nothing Nothing "Request is Timed Out" [NPSError "99996" "Request is Timed Out"])),
      testCase "blank or null PRAN is not a success" $ do
        parsePran "{\"Status\":[{\"Code\":0,\"Message\":\"ok\"}],\"Details\":[{\"PRAN\":\"\"}]}" >>= assertBool "blank" . isLeft
        parsePran "{\"Status\":[{\"Code\":0,\"Message\":\"ok\"}],\"Details\":[{\"PRAN\":null}]}" >>= assertBool "null" . isLeft,
      testCase "validation failure without readable details keeps the status error" $ do
        let failed = Right (resp PRAN_VALIDATION_FAILED Nothing Nothing "bad" [NPSError "1" "bad"])
        parsePran "{\"Status\":[{\"Code\":1,\"Message\":\"bad\"}],\"Details\":null}" >>= (@?= failed)
        parsePran "{\"Status\":[{\"Code\":1,\"Message\":\"bad\"}],\"Details\":\"\"}" >>= (@?= failed),
      testCase "success without a PRAN is an error" $
        parsePran "{\"Status\":[{\"Code\":0,\"Message\":\"ok\"}],\"Details\":[]}"
          >>= assertBool "expected Left"
            . isLeft
    ]

exampleLicense, exampleKey, exampleRandomNo, exampleCipher :: Text
exampleLicense = "0123456789abcdef0123456789abcdef"
exampleKey = "dummy-encryption-key-32-bytes-ok"
exampleRandomNo = "123456"
exampleCipher = "173EA1F72AE7BAA6D3FBE3D8763D4A985DE592915672948D8F56A3029903618F44717AA056477C496AE33D70C5A8F7360D06EC028C86"

knownVector :: Assertion
knownVector = encryptField exampleKey (TE.encodeUtf8 (exampleLicense <> exampleRandomNo)) @?= Right exampleCipher

uniqueKey :: Assertion
uniqueKey = do
  payload <- either (assertFailure . T.unpack) pure $ mkPranPayload cfg "11222222200013347" req
  fmap (.encUniqueKey) (mkEncryptedReq cfg exampleLicense exampleKey exampleRandomNo payload) @?= Right exampleCipher

payloadOrder :: Assertion
payloadOrder =
  payloadText req
    >>= ( @?=
            "{\"Subscriber_details\":[{\"SNo\":\"1\",\"Title\":\"Shri\",\"Subscriber_Name\":\"Test Driver\",\"Date_of_Birth\":\"01/01/1990\",\"Gender\":\"M\",\"Father_Name\":\"Test Father\",\"Mobile_Number\":\"919999999999\",\"PAN\":\"AAAPA0000A\",\"Reg_ReceiptNumber\":\"11222222200013347\",\"CBO_Reg_No\":\"3333333\",\"Employee_Code\":\"EMP001\"}],\
            \\"Address_Details\":[{\"SNo\":\"1\",\"Address\":\"01\",\"Address_Line1\":\"1 Test Street\",\"Address_Line2\":\"Test City\",\"PIN_Code\":\"500001\",\"City_Town_District\":\"Test City\",\"State_Province\":\"36\",\"Country\":\"IN\"}],\
            \\"Bank_Details\":[{\"SNo\":\"1\",\"Bank_Account_Type\":\"Savings\",\"Bank_Account_Number\":\"000000000001\",\"Bank_IFS_Code\":\"TEST0000001\",\"Bank_Name\":\"TESTBANK\"}],\
            \\"Documents\":[{\"SNo\":\"1\",\"Document_Type\":\"PH\",\"Document_Name\":\"PH.jpg\",\"Image\":\"/9j/4AAQ\",\"KYC_verified_Flag\":\"Y\"}]}"
        )

noBank :: Assertion
noBank = do
  json <- payloadText (req {bankAccount = Nothing} :: GeneratePranReq)
  assertBool "no Bank_Details key" $ not ("Bank_Details" `T.isInfixOf` json)

payloadText :: GeneratePranReq -> IO Text
payloadText r = either (assertFailure . T.unpack) (pure . TE.decodeUtf8 . payloadBytes) $ mkPranPayload cfg "11222222200013347" r

parsePran :: String -> IO (Either Text GeneratePranResp)
parsePran body = case A.eitherDecode (BLC.pack body) :: Either String KFinPranResp of
  Left err -> assertFailure err
  Right r -> pure $ fromKFinPranResp "11222222200013347" r

resp :: GeneratePranStatus -> Maybe Text -> Maybe Text -> Text -> [NPSError] -> GeneratePranResp
resp status pran popRegistrationNumber message errors = GeneratePranResp {receiptNumber = "11222222200013347", ..}

cfg :: KFinCfg
cfg =
  KFinCfg
    { url = BaseUrl Https "uatcra.kfintech.com" 443 "/KCRAAPIService",
      popCode = "1111111",
      popSpCode = "2222222",
      userId = "111111101",
      cboRegistrationNumber = "3333333",
      licenseKey = Encrypted "",
      encryptionKey = Encrypted ""
    }

req :: GeneratePranReq
req =
  GeneratePranReq
    { title = Shri,
      fullName = "Test Driver",
      dateOfBirth = fromGregorian 1990 1 1,
      gender = Male,
      fatherName = "Test Father",
      mobileCountryCode = "+91",
      mobileNumber = "9999999999",
      pan = "AAAPA0000A",
      employeeCode = Just "EMP001",
      receiptSequence = 13347,
      address = SubscriberAddress {line1 = "1 Test Street", line2 = "Test City", pincode = "500001", city = "Test City", state = Telangana},
      bankAccount = Just SubscriberBankAccount {accountType = Savings, accountNumber = "000000000001", ifscCode = "TEST0000001", bankName = "TESTBANK"},
      photo = "/9j/4AAQ",
      kycStatus = SubscriberKycStatus {kycVerified = True, employmentVerified = True}
    }

-- ---------------------------------------------------------------------------
-- Save contributions
-- ---------------------------------------------------------------------------

saveContributionsTests :: TestTree
saveContributionsTests =
  testGroup
    "KFin save contributions"
    [ testCase "payload has every field in the documented order" $
        fmap payloadBytes (mkContributionsPayload (SaveContributionsReq [firstContribution]))
          @?= Right "{\"Contribution_Details\":[{\"SNo\":\"1\",\"PRAN\":\"500000000002\",\"ContributionType\":\"S\",\"T1CNTamount\":\"5000.00\",\"T1SGST\":\"10.00\",\"T1CGST\":\"0.00\",\"T1UTGST\":\"0.00\",\"T1IGST\":\"0.00\",\"T1ServiceCharge\":\"0.00\",\"T2CNTamount\":\"0\",\"T2SGST\":\"0\",\"T2CGST\":\"0\",\"T2UTGST\":\"0\",\"T2IGST\":\"0\",\"T2ServiceCharge\":\"0\",\"GatewayCharges\":\"0.00\",\"PoPCharges\":\"10.00\",\"AccountType\":\"1\",\"TotalAmount\":\"5020.00\",\"Transactionid\":\"T1\",\"ReceiptNumber\":\"12222222200000001\",\"SchemeFlag\":\"R\"}]}",
      testCase "invalid batches are refused before sending" $ do
        let refusedBatch name cs = assertBool name . isLeft $ mkContributionsPayload (SaveContributionsReq cs)
        refusedBatch "empty" []
        refusedBatch "duplicate" [firstContribution, firstContribution]
        refusedBatch "too many" $ replicate 1000 firstContribution
        refusedBatch "zero" [mkTestContribution "T3" "3" 0]
        refusedBatch "negative" [mkTestContribution "T3" "3" (-1)]
        refusedBatch "3 decimals" [mkTestContribution "T3" "3" 1.005],
      testCase "amounts built from doubles keep their paise" $
        assertBool "10.10 accepted"
          . isRight
          $ mkContributionsPayload (SaveContributionsReq [mkTestContribution "T3" "3" (realToFrac (10.1 :: Double))]),
      testCase "all saved" $
        savedStatuses (reply "0" [ok "\"Receipt Number\":\"12222222200000001\"" "5020.00", ok "\"Receipt Number\":\"2\"" "100.00"] [])
          >>= (@?= (SAVE_PROCESSED, [SAVE_ACCEPTED, SAVE_ACCEPTED])),
      testCase "partly saved" $
        savedStatuses (reply "2" [ok "\"ReceiptNumber\":\"12222222200000001\"" "5020.00"] [bad "2" "5640, 5657"])
          >>= (@?= (SAVE_PROCESSED, [SAVE_ACCEPTED, SAVE_FAILED])),
      testCase "repeat of a saved contribution is accepted" $
        savedStatuses (reply "3" [ok "\"ReceiptNumber\":\"12222222200000001\"" "5020.00"] [bad "12222222200000001" "5620", bad "2" "5620"])
          >>= (@?= (SAVE_PROCESSED, [SAVE_ACCEPTED, SAVE_UNCONFIRMED])),
      testCase "wrong amount or missing contribution is unconfirmed" $
        savedStatuses (reply "0" [ok "\"ReceiptNumber\":\"12222222200000001\"" "7020.00"] [])
          >>= (@?= (SAVE_PROCESSED, [SAVE_UNCONFIRMED, SAVE_UNCONFIRMED])),
      testCase "one unreadable row does not affect the others" $
        savedStatuses (reply "2" [ok "\"ReceiptNumber\":\"12222222200000001\"" "5,020.00", "{\"PRAN\":null,\"ReceiptNumber\":\"2\",\"Amount\":null}"] [])
          >>= (@?= (SAVE_PROCESSED, [SAVE_ACCEPTED, SAVE_UNCONFIRMED])),
      testCase "failed row without codes is unconfirmed" $
        savedStatuses (reply "2" [] [bad "2" "", bad "12222222200000001" "5640"])
          >>= (@?= (SAVE_PROCESSED, [SAVE_FAILED, SAVE_UNCONFIRMED])),
      testCase "provider timeout leaves everything unconfirmed" $
        savedStatuses (reply "99996" [] [])
          >>= (@?= (SAVE_PROCESSED, [SAVE_UNCONFIRMED, SAVE_UNCONFIRMED])),
      testCase "setup error rejects the request" $
        savedStatuses (reply "2001" [] [])
          >>= (@?= (SAVE_REQUEST_REJECTED, []))
    ]
  where
    reply code oks bads = "{\"Status\":[{\"Code\":" <> code <> ",\"Message\":\"m\"}],\"Success Details\":[" <> T.intercalate "," oks <> "],\"FailedDetails\":[" <> T.intercalate "," bads <> "]}"
    ok receipt amount = "{\"PRAN\":500000000002," <> receipt <> ",\"Amount\":\"" <> amount <> "\",\"Reference ID\":\"R\",\"Transaction ID\":\"K\"}"
    bad receipt codes = "{\"PRAN\":\"500000000002\",\"ReceiptNumber\":\"" <> receipt <> "\",\"ErrorCode(s)\":\"" <> codes <> "\"}"

savedStatuses :: Text -> IO (SaveContributionsStatus, [ContributionResultStatus])
savedStatuses body = case A.eitherDecodeStrict (TE.encodeUtf8 body) :: Either String KFinContributionsResp of
  Left err -> assertFailure err
  Right r -> do
    let saved = fromKFinContributions (SaveContributionsReq [firstContribution, mkTestContribution "T2" "2" 100]) r
    pure (saved.status, map (.status) saved.results)

firstContribution :: ContributionReq
firstContribution =
  (mkTestContribution "T1" "12222222200000001" 5000)
    { charges = Just ContributionCharges {sgst = 10, cgst = 0, utgst = 0, igst = 0, serviceCharge = 0, gatewayCharges = 0, popCharges = 10}
    }

mkTestContribution :: Text -> Text -> HighPrecMoney -> ContributionReq
mkTestContribution transactionId receiptNumber amount = ContributionReq {pran = "500000000002", contributionType = Subsequent, charges = Nothing, ..}

-- ---------------------------------------------------------------------------
-- Contribution status
-- ---------------------------------------------------------------------------

contributionStatusTests :: TestTree
contributionStatusTests =
  testGroup
    "KFin contribution status"
    [ testCase "payload is compact JSON in the documented field order, blank date included" $
        payloadBytes (mkContributionStatusPayload (statusReq Nothing))
          @?= "{\"Request_Details\":{\"PRAN\":\"500000000003\",\"ReceiptNumber\":\"12222222200000002\",\"Transactionid\":\"TXN0000000001\",\"DateofRequest\":\"\"}}",
      testCase "request date is sent as DD/MM/YYYY" $
        payloadBytes (mkContributionStatusPayload (statusReq (Just (fromGregorian 2024 2 19))))
          @?= "{\"Request_Details\":{\"PRAN\":\"500000000003\",\"ReceiptNumber\":\"12222222200000002\",\"Transactionid\":\"TXN0000000001\",\"DateofRequest\":\"19/02/2024\"}}",
      testCase "recorded, with the spaced keys and values of the document" $
        parseStatus (success "500000000003" "\" Receipt Number \":\" 12222222200000002 \"" "\" Reference ID \":\" REF0000000001 \"")
          >>= (@?= Right recorded),
      testCase "recorded, with unspaced keys" $
        parseStatus (success "\"500000000003\"" "\"ReceiptNumber\":\"12222222200000002\"" "\"ReferenceID\":\"REF0000000001\"")
          >>= (@?= Right recorded),
      testCase "success for another receipt or PRAN is an error" $ do
        parseStatus (success "500000000003" "\"ReceiptNumber\":\"12222222200000009\"" "\"ReferenceID\":\"x\"") >>= assertBool "receipt" . isLeft
        parseStatus (success "500000000009" "\"ReceiptNumber\":\"12222222200000002\"" "\"ReferenceID\":\"x\"") >>= assertBool "pran" . isLeft,
      testCase "success without details is an error" $
        parseStatus "{\"Status\":[{\"Code\":0,\"Message\":\"Success\"}]}"
          >>= assertBool "expected Left"
            . isLeft,
      testCase "other codes" $ do
        parseStatus (failure "1") >>= (@?= Right (notRecorded CONTRIBUTION_DETAILS_INVALID [NPSError "1" "m"]))
        parseStatus (failure "2") >>= (@?= Right (notRecorded CONTRIBUTION_UNDER_PROCESS []))
        parseStatus (failure "3") >>= (@?= Right (notRecorded CONTRIBUTION_NOT_FOUND []))
        parseStatus "{\"Code\":\"2001\",\"Message\":\"m\"}" >>= (@?= Right (notRecorded CONTRIBUTION_REQUEST_REJECTED [NPSError "2001" "m"]))
    ]

statusReq :: Maybe Day -> GetContributionStatusReq
statusReq requestDate = GetContributionStatusReq {pran = "500000000003", receiptNumber = "12222222200000002", transactionId = "TXN0000000001", ..}

success :: Text -> Text -> Text -> Text
success pran receipt reference =
  "{\"Status\":[{\"Code\":0,\"Message\":\"Success\"}],\"Details\":[{\"PRAN\":" <> pran <> "," <> receipt <> ",\"Amount\":\"150.00\"," <> reference <> ",\"PoPRegNumber\":\"1111111\",\"TransactionID\":\"PTXN000000001\"}]}"

failure :: Text -> Text
failure code = "{\"Status\":[{\"Code\":" <> code <> ",\"Message\":\"m\"}]}"

recorded :: GetContributionStatusResp
recorded =
  GetContributionStatusResp
    { status = CONTRIBUTION_RECORDED,
      contribution = Just RecordedContribution {amount = 150, providerReferenceId = Just "REF0000000001", providerTransactionId = Just "PTXN000000001"},
      message = "Success",
      errors = []
    }

notRecorded :: ContributionStatus -> [NPSError] -> GetContributionStatusResp
notRecorded status errors = GetContributionStatusResp {contribution = Nothing, message = "m", ..}

parseStatus :: Text -> IO (Either Text GetContributionStatusResp)
parseStatus body = case A.eitherDecodeStrict (TE.encodeUtf8 body) :: Either String KFinContributionStatusResp of
  Left err -> assertFailure err
  Right r -> pure $ fromKFinContributionStatus (statusReq Nothing) r

-- ---------------------------------------------------------------------------
-- Portfolio
-- ---------------------------------------------------------------------------

portfolioTests :: TestTree
portfolioTests =
  testGroup
    "KFin portfolio"
    [ testCase "decryption matches a value computed with OpenSSL" $
        decryptField exampleKey exampleCipher
          @?= Right (TE.encodeUtf8 (exampleLicense <> exampleRandomNo)),
      testCase "decryption failures are reported" $ do
        decryptField (T.reverse exampleKey) exampleCipher @?= Left AuthenticationFailed
        decryptField exampleKey "not hex" @?= Left InvalidHex
        decryptField exampleKey "ABCD" @?= Left (CiphertextTooShort 2),
      testCase "request carries the PRAN encrypted" requestShape,
      testCase "plain reply" $ openPortfolio samplePortfolio >>= (@?= Right expectedPortfolio),
      testCase "encrypted reply" $ do
        ciphertext <- either (assertFailure . show) pure $ encryptField exampleKey (TE.encodeUtf8 samplePortfolio)
        openPortfolio ("{\"Code\":\"0\",\"ResponseString\":\"" <> ciphertext <> "\"}") >>= (@?= Right expectedPortfolio),
      testCase "reply encrypted with another key is an error" $
        openPortfolio ("{\"Code\":\"0\",\"ResponseString\":\"" <> T.replicate 40 "AB" <> "\"}")
          >>= (@?= Left "KFin portfolio decryption failed: AuthenticationFailed"),
      testCase "blank totals, numeric return and no schemes" $ do
        result <- openPortfolio "{\"PortfolioDetails\":[{\"PRAN\":\"500000000005\",\"T1TotalContribution\":\"\",\"T2TotalContribution\":null,\"T1XIRR\":12.5}],\"Tier-1-Schemes\":null}"
        case result of
          Right GetPortfolioResp {portfolio = Just p} -> p.tier1 @?= TierPortfolio {totalContribution = 0, totalWithdrawal = 0, currentValue = 0, xirrPercent = Just 12.5, schemes = []}
          other -> assertFailure (show other),
      testCase "unreadable scheme fails instead of showing a lower balance" $
        assertBool "expected Left" $
          isLeft (A.eitherDecodeStrict "{\"PortfolioDetails\":[{\"PRAN\":\"1\"}],\"Tier-1-Schemes\":[{\"FundName\":\"Test Fund\"}]}" :: Either String KFinPortfolioResp),
      testCase "PRAN refusal and setup refusal are told apart" $ do
        openPortfolio "{\"Code\":\"2009\",\"Message\":\"no\"}" >>= (@?= Right (refused PORTFOLIO_PRAN_REJECTED "2009"))
        openPortfolio "{\"Code\":\"2001\",\"Message\":\"no\"}" >>= (@?= Right (refused PORTFOLIO_REQUEST_REJECTED "2001"))
        openPortfolio "{\"Status\":[{\"Code\":\"2001\",\"Message\":\"no\"}]}" >>= (@?= Right (refused PORTFOLIO_REQUEST_REJECTED "2001")),
      testCase "holdings are not written to logs" $ do
        reply <- decodeReply samplePortfolio
        A.toJSON reply @?= A.String "portfolio"
    ]

requestShape :: Assertion
requestShape = do
  portfolioReq <- either (assertFailure . show) pure $ mkPortfolioReq cfg exampleLicense exampleKey exampleRandomNo "500000000004"
  portfolioReq.encUniqueKey @?= exampleCipher
  decryptField exampleKey portfolioReq.encryptedPran @?= Right "500000000004"
  case A.toJSON portfolioReq of
    A.Object o -> sort (KM.keys o) @?= ["EncUniqueKey", "POP_Code", "POP_SP_Code", "PRAN", "RandomNo", "UserID"]
    _ -> assertFailure "expectedPortfolio an object"

decodeReply :: Text -> IO KFinPortfolioResp
decodeReply = either assertFailure pure . A.eitherDecodeStrict . TE.encodeUtf8

openPortfolio :: Text -> IO (Either Text GetPortfolioResp)
openPortfolio body = fmap fromKFinPortfolio . openPortfolioResp exampleKey <$> decodeReply body

refused :: GetPortfolioStatus -> Text -> GetPortfolioResp
refused status code = GetPortfolioResp {portfolio = Nothing, errors = [NPSError {errorCode = code, errorMessage = "no"}], ..}

samplePortfolio :: Text
samplePortfolio =
  "{\"PortfolioDetails\":[{\"PRAN\":500000000005,\"Subscriber Name\":\"Test Father\",\"Sector\":\"All Citizens Model\",\"Date of birth\":\"01/01/1990\",\"T1TotalContribution\":1000.50,\"T2TotalContribution\":0.00,\"T1WithdrawalAmount\":0.00,\"T2WithdrawalAmount\":0.00,\"T1XIRR\":\"12.5%\",\"T2XIRR\":\"\"}],\
  \\"Tier-1-Schemes\":[\
  \{\"AccountType\":\"Tier-1\",\"FundName\":\"Test Fund\",\"SchemeName\":\"Scheme E\",\"InvestedAmount\":600.50,\"PercentageAllocation\":50.0,\"InvestmentOption\":\"LC-50\",\"NAVDate\":\"10/11/2025\",\"CurrentNav\":10.5,\"BalanceUnits\":70.5,\"CurrentAmount\":700.25,\"SchemeCode\":\"SCHEME01\"},\
  \{\"AccountType\":\"Tier-1\",\"FundName\":\"Test Fund\",\"SchemeName\":\"Scheme C\",\"InvestedAmount\":\"400.25\",\"PercentageAllocation\":30.0,\"InvestmentOption\":\"LC-50\",\"NAVDate\":\"10/11/2025\",\"CurrentNav\":9.75,\"BalanceUnits\":40.25,\"CurrentAmount\":400.50,\"SchemeCode\":\"SCHEME02\"}]}"

expectedPortfolio :: GetPortfolioResp
expectedPortfolio =
  GetPortfolioResp
    { status = PORTFOLIO_FETCHED,
      errors = [],
      portfolio =
        Just
          Portfolio
            { pran = "500000000005",
              subscriberName = Just "Test Father",
              tier1 =
                TierPortfolio
                  { totalContribution = 1000.50,
                    totalWithdrawal = 0,
                    currentValue = 1100.75,
                    xirrPercent = Just 12.5,
                    schemes =
                      [ scheme "Scheme E" "SCHEME01" 50 600.50 700.25 70.5 10.5,
                        scheme "Scheme C" "SCHEME02" 30 400.25 400.50 40.25 9.75
                      ]
                  },
              tier2 = TierPortfolio {totalContribution = 0, totalWithdrawal = 0, currentValue = 0, xirrPercent = Nothing, schemes = []}
            }
    }
  where
    scheme schemeName schemeCode allocation investedAmount currentValue units nav =
      PortfolioScheme
        { fundName = "Test Fund",
          investmentOption = Just "LC-50",
          allocationPercent = Just allocation,
          navDate = Just (fromGregorian 2025 11 10),
          ..
        }
