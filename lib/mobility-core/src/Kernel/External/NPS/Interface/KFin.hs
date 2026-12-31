module Kernel.External.NPS.Interface.KFin where

import Data.List (nub)
import qualified Data.Text as T
import Data.Time.Calendar (Day)
import Data.Time.Format (defaultTimeLocale, formatTime, parseTimeM)
import Kernel.External.Encryption (EncFlow)
import Kernel.External.NPS.Interface.Types
import Kernel.External.NPS.KFin.Config
import Kernel.External.NPS.KFin.Error (validationErrorMessage)
import qualified Kernel.External.NPS.KFin.Flow as Flow
import Kernel.External.NPS.KFin.Types
import Kernel.Prelude
import qualified Kernel.Tools.Metrics.CoreMetrics as Metrics
import Kernel.Types.Beckn.IndianState (IndianState (..))
import Kernel.Types.Error (GenericError (..))
import Kernel.Types.Price (HighPrecMoney)
import Kernel.Utils.Common (MonadFlow, fromEitherM, logError, logWarning)
import Kernel.Utils.Servant.Client (HasRequestId)

generatePran ::
  ( Metrics.CoreMetrics m,
    EncFlow m r,
    HasRequestId r,
    MonadReader r m,
    MonadFlow m
  ) =>
  KFinCfg ->
  GeneratePranReq ->
  m GeneratePranResp
generatePran config req = do
  receiptNumber <- mkReceiptNumber RegistrationReceipt config req.receiptSequence & fromEitherM InvalidRequest
  payload <- mkPranPayload config receiptNumber req & fromEitherM InvalidRequest
  resp <- Flow.generatePran config payload
  result <- fromKFinPranResp receiptNumber resp & fromEitherM InternalError
  logFailure (result.status == PRAN_REQUEST_REJECTED) ("PRANGeneration, receipt " <> receiptNumber) result.message result.errors
  pure result

data ReceiptType = RegistrationReceipt | ContributionReceipt

mkReceiptNumber :: ReceiptType -> KFinCfg -> Int -> Either Text Text
mkReceiptNumber receiptType config receiptSequence
  | receiptSequence < 0 || receiptSequence > 99999999 = Left "NPS receiptSequence must be between 0 and 99999999"
  | otherwise = Right $ prefix <> config.popSpCode <> T.justifyRight 8 '0' (show receiptSequence)
  where
    prefix = case receiptType of
      RegistrationReceipt -> "11"
      ContributionReceipt -> "12"

mkPranPayload :: KFinCfg -> Text -> GeneratePranReq -> Either Text KFinPranPayload
mkPranPayload config receiptNumber req = do
  stateCode <- maybe (Left $ "No KFin state code for " <> show req.address.state) Right $ kfinStateCode req.address.state
  pure
    KFinPranPayload
      { subscriber =
          KFinSubscriber
            { title = show req.title,
              subscriberName = req.fullName,
              dateOfBirth = formatDay req.dateOfBirth,
              gender = case req.gender of
                Male -> "M"
                Female -> "F"
                Transgender -> "T",
              fatherName = req.fatherName,
              mobileNumber = T.dropWhile (== '+') req.mobileCountryCode <> req.mobileNumber,
              pan = req.pan,
              regReceiptNumber = receiptNumber,
              cboRegNo = config.cboRegistrationNumber,
              employeeCode = fromMaybe "" req.employeeCode
            },
        address =
          KFinAddress
            { addressLine1 = req.address.line1,
              addressLine2 = req.address.line2,
              pinCode = req.address.pincode,
              city = req.address.city,
              stateCode = stateCode
            },
        bank = mkBank <$> req.bankAccount,
        document =
          KFinDocument
            { image = req.photo,
              kycVerifiedFlag = kycFlag req.kycStatus
            }
      }
  where
    mkBank b =
      KFinBank
        { accountType = show b.accountType,
          accountNumber = b.accountNumber,
          ifsCode = b.ifscCode,
          bankName = b.bankName
        }

kycFlag :: SubscriberKycStatus -> Text
kycFlag s = case (s.kycVerified, s.employmentVerified) of
  (True, True) -> "Y"
  (True, False) -> "K"
  (False, True) -> "E"
  (False, False) -> "N"

fromKFinPranResp :: Text -> KFinPranResp -> Either Text GeneratePranResp
fromKFinPranResp receiptNumber resp = do
  st <- maybe (Left "KFin PRANGeneration response has no status") Right $ listToMaybe resp.status
  let mbPran = listToMaybe $ mapMaybe (.pran) resp.details
      mkResp status errors =
        GeneratePranResp
          { pran = mbPran,
            popRegistrationNumber = listToMaybe $ mapMaybe (.popRegNumber) resp.details,
            message = st.message,
            ..
          }
      withPran status
        | isJust mbPran = Right $ mkResp status []
        | otherwise = Left $ "KFin PRANGeneration returned code " <> st.code <> " without a PRAN: " <> st.message
  case st.code of
    "0" -> withPran PRAN_GENERATED
    "3" -> withPran PRAN_ALREADY_GENERATED
    "1" ->
      let codes = concatMap (maybe [] validationErrors . (.errorCode)) resp.details
       in Right $ mkResp PRAN_VALIDATION_FAILED (if null codes then [statusError st] else codes)
    code -> Right $ mkResp (if isRequestRejection code then PRAN_REQUEST_REJECTED else PRAN_UNCONFIRMED) [statusError st]
  where
    statusError st = NPSError {errorCode = st.code, errorMessage = st.message}

isRequestRejection :: Text -> Bool
isRequestRejection code = T.length code == 4 && "2" `T.isPrefixOf` code

validationErrors :: Text -> [NPSError]
validationErrors codes =
  [ NPSError {errorCode = code, errorMessage = validationErrorMessage code}
    | code <- map T.strip (T.splitOn "," codes),
      not (T.null code)
  ]

-- | KFintech's own state codes; they are not GST or census codes.
kfinStateCode :: IndianState -> Maybe Text
kfinStateCode = \case
  AndamanAndNicobarIslands -> Just "01"
  AndhraPradesh -> Just "02"
  ArunachalPradesh -> Just "03"
  Assam -> Just "04"
  Bihar -> Just "05"
  ChandigarhUT -> Just "06"
  Delhi -> Just "09"
  NationalCapitalTerritory -> Just "09"
  Goa -> Just "10"
  Gujarat -> Just "11"
  Haryana -> Just "12"
  HimachalPradesh -> Just "13"
  JammuAndKashmir -> Just "14"
  Karnataka -> Just "15"
  Kerala -> Just "16"
  Lakshadweep -> Just "17"
  MadhyaPradesh -> Just "18"
  Maharashtra -> Just "19"
  Manipur -> Just "20"
  Meghalaya -> Just "21"
  Mizoram -> Just "22"
  Nagaland -> Just "23"
  Odisha -> Just "24"
  Puducherry -> Just "25"
  Punjab -> Just "26"
  Rajasthan -> Just "27"
  Sikkim -> Just "28"
  TamilNadu -> Just "29"
  Tripura -> Just "30"
  UttarPradesh -> Just "31"
  WestBengal -> Just "32"
  Chhattisgarh -> Just "33"
  Uttarakhand -> Just "34"
  Jharkhand -> Just "35"
  Telangana -> Just "36"
  Ladakh -> Just "37"
  DadraAndNagarHaveliAndDamanAndDiu -> Nothing
  Minnesota -> Nothing
  NorthHolland -> Nothing
  Uusimaa -> Nothing
  Amman -> Nothing
  AnyState -> Nothing

getPortfolio ::
  ( Metrics.CoreMetrics m,
    EncFlow m r,
    HasRequestId r,
    MonadReader r m,
    MonadFlow m
  ) =>
  KFinCfg ->
  GetPortfolioReq ->
  m GetPortfolioResp
getPortfolio config req = do
  result <- fromKFinPortfolio <$> Flow.getPortfolio config req.pran
  logFailure (result.status == PORTFOLIO_REQUEST_REJECTED) "PORTFOLIO" "refused" result.errors
  pure result

fromKFinPortfolio :: Either KFinStatus KFinPortfolio -> GetPortfolioResp
fromKFinPortfolio = \case
  Left st ->
    GetPortfolioResp
      { status = if st.code `elem` ["2008", "2009"] then PORTFOLIO_PRAN_REJECTED else PORTFOLIO_REQUEST_REJECTED,
        portfolio = Nothing,
        errors = [NPSError {errorCode = st.code, errorMessage = st.message}]
      }
  Right p ->
    GetPortfolioResp
      { status = PORTFOLIO_FETCHED,
        portfolio =
          Just
            Portfolio
              { pran = p.details.pran,
                subscriberName = p.details.subscriberName,
                tier1 = mkTier p.details.t1TotalContribution p.details.t1WithdrawalAmount p.details.t1Xirr p.tier1Schemes,
                tier2 = mkTier p.details.t2TotalContribution p.details.t2WithdrawalAmount p.details.t2Xirr p.tier2Schemes
              },
        errors = []
      }
  where
    mkTier contribution withdrawal xirr kfinSchemes =
      TierPortfolio
        { totalContribution = realToFrac contribution,
          totalWithdrawal = realToFrac withdrawal,
          currentValue = realToFrac . sum $ map (.currentAmount) kfinSchemes,
          xirrPercent = readMaybe . T.unpack . T.strip . T.dropWhileEnd (== '%') . T.strip =<< xirr,
          schemes = map mkScheme kfinSchemes
        }
    mkScheme s =
      PortfolioScheme
        { fundName = s.fundName,
          schemeName = s.schemeName,
          schemeCode = s.schemeCode,
          investmentOption = s.investmentOption,
          allocationPercent = realToFrac <$> s.percentageAllocation,
          investedAmount = realToFrac s.investedAmount,
          currentValue = realToFrac s.currentAmount,
          units = realToFrac s.balanceUnits,
          nav = realToFrac s.currentNav,
          navDate = parseTimeM True defaultTimeLocale "%d/%m/%Y" . T.unpack =<< s.navDate
        }

getContributionStatus ::
  ( Metrics.CoreMetrics m,
    EncFlow m r,
    HasRequestId r,
    MonadReader r m,
    MonadFlow m
  ) =>
  KFinCfg ->
  GetContributionStatusReq ->
  m GetContributionStatusResp
getContributionStatus config req = do
  resp <- Flow.getContributionStatus config (mkContributionStatusPayload req)
  result <- fromKFinContributionStatus req resp & fromEitherM InternalError
  logFailure (result.status == CONTRIBUTION_REQUEST_REJECTED) ("ContributionStatus, receipt " <> req.receiptNumber) result.message result.errors
  pure result

mkContributionStatusPayload :: GetContributionStatusReq -> KFinContributionStatusPayload
mkContributionStatusPayload req =
  KFinContributionStatusPayload
    { pran = req.pran,
      receiptNumber = req.receiptNumber,
      transactionId = req.transactionId,
      dateOfRequest = maybe "" formatDay req.requestDate
    }

-- | A success is accepted only with details for the receipt and PRAN we asked about, so an
-- incomplete or mismatched reply can never mark a payment as recorded.
fromKFinContributionStatus :: GetContributionStatusReq -> KFinContributionStatusResp -> Either Text GetContributionStatusResp
fromKFinContributionStatus req resp = case resp.status.code of
  "0" -> case find (\d -> d.receiptNumber == req.receiptNumber && d.pran == req.pran) resp.details of
    Just d ->
      Right $
        (mkResp CONTRIBUTION_RECORDED [])
          { contribution =
              Just
                RecordedContribution
                  { amount = realToFrac d.amount,
                    providerReferenceId = d.referenceId,
                    providerTransactionId = d.transactionId
                  }
          }
    Nothing -> Left $ "KFin ContributionStatus succeeded without details for receipt " <> req.receiptNumber
  "1" -> Right $ mkResp CONTRIBUTION_DETAILS_INVALID [providerError]
  "2" -> Right $ mkResp CONTRIBUTION_UNDER_PROCESS []
  "3" -> Right $ mkResp CONTRIBUTION_NOT_FOUND []
  _ -> Right $ mkResp CONTRIBUTION_REQUEST_REJECTED [providerError]
  where
    mkResp status errors = GetContributionStatusResp {contribution = Nothing, message = resp.status.message, ..}
    providerError = NPSError {errorCode = resp.status.code, errorMessage = resp.status.message}

formatDay :: Day -> Text
formatDay = T.pack . formatTime defaultTimeLocale "%d/%m/%Y"

saveContributions ::
  ( Metrics.CoreMetrics m,
    EncFlow m r,
    HasRequestId r,
    MonadReader r m,
    MonadFlow m
  ) =>
  KFinCfg ->
  SaveContributionsReq ->
  m SaveContributionsResp
saveContributions config req = do
  payload <- mkContributionsPayload req & fromEitherM InvalidRequest
  result <- fromKFinContributions req <$> Flow.saveContributions config payload
  logFailure True "SAVECONTRIBUTEDETAILS" result.message result.errors
  when (null result.errors) $
    forM_ result.results $
      \r ->
        logFailure False ("SAVECONTRIBUTEDETAILS, receipt " <> r.receiptNumber) result.message r.errors
  pure result

mkContributionsPayload :: SaveContributionsReq -> Either Text KFinContributionsPayload
mkContributionsPayload req
  | null req.contributions = Left "No NPS contributions to save"
  | length req.contributions > 999 = Left "At most 999 NPS contributions can be saved at once"
  | hasDuplicates (map (.receiptNumber) req.contributions) = Left "Duplicate receiptNumber in NPS contributions"
  | hasDuplicates (map (.transactionId) req.contributions) = Left "Duplicate transactionId in NPS contributions"
  | otherwise = KFinContributionsPayload <$> zipWithM mkContribution [1 :: Int ..] req.contributions
  where
    hasDuplicates xs = length (nub xs) /= length xs
    mkContribution sNo c = do
      amount <- toPaise c.amount
      when (amount <= 0) $ Left "NPS contribution amount must be positive"
      let charge field = maybe (Right 0) (toPaise . field) c.charges
      sgst <- charge (.sgst)
      cgst <- charge (.cgst)
      utgst <- charge (.utgst)
      igst <- charge (.igst)
      serviceCharge <- charge (.serviceCharge)
      gatewayCharges <- charge (.gatewayCharges)
      popCharges <- charge (.popCharges)
      pure
        KFinContribution
          { sNo = show sNo,
            pran = c.pran,
            contributionType = case c.contributionType of
              Initial -> "I"
              Subsequent -> "S",
            amount = showPaise amount,
            sgst = showPaise sgst,
            cgst = showPaise cgst,
            utgst = showPaise utgst,
            igst = showPaise igst,
            serviceCharge = showPaise serviceCharge,
            gatewayCharges = showPaise gatewayCharges,
            popCharges = showPaise popCharges,
            totalAmount = showPaise $ amount + sgst + cgst + utgst + igst + serviceCharge + gatewayCharges + popCharges,
            transactionId = c.transactionId,
            receiptNumber = c.receiptNumber
          }

toPaise :: HighPrecMoney -> Either Text Integer
toPaise money
  | paise < 0 = Left "NPS amounts cannot be negative"
  | abs (exact - fromIntegral paise) > 0.001 = Left "NPS amounts can have at most 2 decimal places"
  | otherwise = Right paise
  where
    exact = toRational money * 100
    paise = round exact :: Integer

showPaise :: Integer -> Text
showPaise paise = show rupees <> "." <> T.justifyRight 2 '0' (show rest)
  where
    (rupees, rest) = paise `divMod` 100

fromKFinContributions :: SaveContributionsReq -> KFinContributionsResp -> SaveContributionsResp
fromKFinContributions req resp
  | isRequestRejection code = mkResp SAVE_REQUEST_REJECTED [] [statusError]
  | code `elem` ["0", "1", "2", "3", "4"] = mkResp SAVE_PROCESSED (map mkResult req.contributions) []
  | otherwise = mkResp SAVE_PROCESSED (map (mkUnmatched SAVE_UNCONFIRMED [statusError]) req.contributions) [statusError]
  where
    code = resp.status.code
    statusError = NPSError {errorCode = code, errorMessage = resp.status.message}
    mkResp status results errors = SaveContributionsResp {message = resp.status.message, ..}
    mkResult c = case (find (isSaved c) resp.successDetails, filter ((== c.receiptNumber) . (.receiptNumber)) resp.failedDetails) of
      (Just d, _) ->
        ContributionResult
          { status = SAVE_ACCEPTED,
            transactionId = c.transactionId,
            receiptNumber = c.receiptNumber,
            providerReferenceId = d.referenceId,
            providerTransactionId = d.transactionId,
            errors = []
          }
      (Nothing, failures) ->
        let errors = concatMap (validationErrors . (.errorCodes)) failures
            isDuplicate = any ((`elem` ["5620", "5644"]) . (.errorCode)) errors
         in mkUnmatched (if null errors || isDuplicate then SAVE_UNCONFIRMED else SAVE_FAILED) errors c
    mkUnmatched status errors c =
      ContributionResult
        { transactionId = c.transactionId,
          receiptNumber = c.receiptNumber,
          providerReferenceId = Nothing,
          providerTransactionId = Nothing,
          ..
        }
    isSaved c d =
      d.receiptNumber
        == c.receiptNumber
        && d.pran
        == c.pran
        && toPaise (realToFrac d.amount)
        == totalPaise c
    totalPaise c =
      sum <$> traverse toPaise (c.amount : maybe [] chargeList c.charges)
    chargeList ch = [ch.sgst, ch.cgst, ch.utgst, ch.igst, ch.serviceCharge, ch.gatewayCharges, ch.popCharges]

logFailure :: (MonadFlow m) => Bool -> Text -> Text -> [NPSError] -> m ()
logFailure isOurFault context providerMessage errors =
  unless (null errors) . (if isOurFault then logError else logWarning) $ failureLogLine context providerMessage errors

failureLogLine :: Text -> Text -> [NPSError] -> Text
failureLogLine context providerMessage errors =
  "KFin " <> context <> ": " <> providerMessage <> " [" <> T.intercalate "; " (map showError errors) <> "]"
  where
    showError e = e.errorCode <> " " <> e.errorMessage
