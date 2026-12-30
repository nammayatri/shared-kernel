-- | Wire types for KFintech CRA's PRANGeneration (Aggregator model, v1.1),
-- ContributionStatus (v1.1) and PORTFOLIO (v3) APIs.
module Kernel.External.NPS.KFin.Types where

import Control.Applicative ((<|>))
import Data.Aeson
import qualified Data.Aeson.Encoding as AE
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (Parser, parseMaybe, typeMismatch)
import Data.Scientific (Scientific)
import qualified Data.Text as T
import Kernel.Prelude

-- ---------------------------------------------------------------------------
-- PRANGeneration request
-- ---------------------------------------------------------------------------

-- | Envelope shared by the APIs that take an encrypted JSON payload.
data KFinEncryptedReq = KFinEncryptedReq
  { encUniqueKey :: Text,
    randomNo :: Text,
    popCode :: Text,
    popSpCode :: Text,
    noOfRecords :: Maybe Text,
    userId :: Text,
    -- | encrypted payload, e.g. 'KFinPranPayload'
    jsonString :: Text
  }
  deriving (Generic)

instance ToJSON KFinEncryptedReq where
  toJSON = object . encryptedReqPairs
  toEncoding = pairs . mconcat . encryptedReqPairs

encryptedReqPairs :: (KeyValue e kv) => KFinEncryptedReq -> [kv]
encryptedReqPairs r =
  [ "EncUniqueKey" .= r.encUniqueKey,
    "RandomNo" .= r.randomNo,
    "POP_Code" .= r.popCode,
    "POP_SP_Code" .= r.popSpCode
  ]
    <> maybe [] (\n -> ["No_of_Records" .= n]) r.noOfRecords
    <> [ "UserID" .= r.userId,
         "jsonstring" .= r.jsonString
       ]

-- | The plain JSON that gets encrypted. KFintech require sections and fields in exactly the
-- documented order, which generic encoding does not preserve, so every instance below is
-- hand-written. Always serialise with 'encode', never through 'toJSON'.
data KFinPranPayload = KFinPranPayload
  { subscriber :: KFinSubscriber,
    address :: KFinAddress,
    bank :: Maybe KFinBank,
    document :: KFinDocument
  }
  deriving (Generic)

instance ToJSON KFinPranPayload where
  toJSON = object . payloadPairs
  toEncoding = pairs . mconcat . payloadPairs

payloadPairs :: (KeyValue e kv) => KFinPranPayload -> [kv]
payloadPairs p =
  ["Subscriber_details" .= [p.subscriber], "Address_Details" .= [p.address]]
    <> maybe [] (\b -> ["Bank_Details" .= [b]]) p.bank
    <> ["Documents" .= [p.document]]

data KFinSubscriber = KFinSubscriber
  { title :: Text,
    subscriberName :: Text,
    dateOfBirth :: Text, -- DD/MM/YYYY
    gender :: Text,
    fatherName :: Text,
    mobileNumber :: Text, -- 91 followed by 10 digits
    pan :: Text,
    regReceiptNumber :: Text,
    cboRegNo :: Text,
    employeeCode :: Text
  }
  deriving (Generic)

instance ToJSON KFinSubscriber where
  toJSON = object . subscriberPairs
  toEncoding = pairs . mconcat . subscriberPairs

subscriberPairs :: (KeyValue e kv) => KFinSubscriber -> [kv]
subscriberPairs s =
  [ serialNo,
    "Title" .= s.title,
    "Subscriber_Name" .= s.subscriberName,
    "Date_of_Birth" .= s.dateOfBirth,
    "Gender" .= s.gender,
    "Father_Name" .= s.fatherName,
    "Mobile_Number" .= s.mobileNumber,
    "PAN" .= s.pan,
    "Reg_ReceiptNumber" .= s.regReceiptNumber,
    "CBO_Reg_No" .= s.cboRegNo,
    "Employee_Code" .= s.employeeCode
  ]

data KFinAddress = KFinAddress
  { addressLine1 :: Text,
    addressLine2 :: Text,
    pinCode :: Text,
    city :: Text,
    stateCode :: Text
  }
  deriving (Generic)

instance ToJSON KFinAddress where
  toJSON = object . addressPairs
  toEncoding = pairs . mconcat . addressPairs

addressPairs :: (KeyValue e kv) => KFinAddress -> [kv]
addressPairs a =
  [ serialNo,
    "Address" .= ("01" :: Text), -- Indian address, the only allowed value
    "Address_Line1" .= a.addressLine1,
    "Address_Line2" .= a.addressLine2,
    "PIN_Code" .= a.pinCode,
    "City_Town_District" .= a.city,
    "State_Province" .= a.stateCode,
    "Country" .= ("IN" :: Text)
  ]

data KFinBank = KFinBank
  { accountType :: Text,
    accountNumber :: Text,
    ifsCode :: Text,
    bankName :: Text
  }
  deriving (Generic)

instance ToJSON KFinBank where
  toJSON = object . bankPairs
  toEncoding = pairs . mconcat . bankPairs

bankPairs :: (KeyValue e kv) => KFinBank -> [kv]
bankPairs b =
  [ serialNo,
    "Bank_Account_Type" .= b.accountType,
    "Bank_Account_Number" .= b.accountNumber,
    "Bank_IFS_Code" .= b.ifsCode,
    "Bank_Name" .= b.bankName
  ]

data KFinDocument = KFinDocument
  { image :: Text, -- base64 JPEG
    kycVerifiedFlag :: Text
  }
  deriving (Generic)

instance ToJSON KFinDocument where
  toJSON = object . documentPairs
  toEncoding = pairs . mconcat . documentPairs

documentPairs :: (KeyValue e kv) => KFinDocument -> [kv]
documentPairs d =
  [ serialNo,
    "Document_Type" .= ("PH" :: Text), -- photo, the only accepted type
    "Document_Name" .= ("PH.jpg" :: Text),
    "Image" .= d.image,
    "KYC_verified_Flag" .= d.kycVerifiedFlag
  ]

-- | We always register one subscriber per request.
serialNo :: (KeyValue e kv) => kv
serialNo = "SNo" .= ("1" :: Text)

-- ---------------------------------------------------------------------------
-- PRANGeneration response
-- ---------------------------------------------------------------------------

data KFinPranResp = KFinPranResp
  { status :: [KFinStatus],
    details :: [KFinDetail]
  }
  deriving (Show, Eq, Generic, ToJSON)

-- | Authentication failures are documented here inside @Status@, but as a bare
-- @{Code, Message}@ in the sibling KFintech APIs; accept both.
instance FromJSON KFinPranResp where
  parseJSON = withObject "KFinPranResp" $ \o ->
    if KM.member "Status" o
      then (`KFinPranResp` readableRows o "Details") <$> o .: "Status"
      else (\s -> KFinPranResp [s] []) <$> parseJSON (Object o)

data KFinStatus = KFinStatus
  { code :: Text,
    message :: Text
  }
  deriving (Show, Eq, Generic, ToJSON)

instance FromJSON KFinStatus where
  parseJSON = withObject "KFinStatus" $ \o ->
    KFinStatus <$> (o .: "Code" >>= textOrInteger) <*> (fromMaybe "" <$> o .:? "Message")

data KFinDetail = KFinDetail
  { pran :: Maybe Text,
    popRegNumber :: Maybe Text,
    -- | comma separated, e.g. @"5023, 5526"@
    errorCode :: Maybe Text
  }
  deriving (Show, Eq, Generic, ToJSON)

instance FromJSON KFinDetail where
  parseJSON = withObject "KFinDetail" $ \raw -> do
    let o = withoutKeySpaces raw
    KFinDetail
      <$> optionalText o "PRAN"
      <*> optionalText o "PoPRegNumber"
      <*> errorCodesField o

optionalText :: Object -> Key -> Parser (Maybe Text)
optionalText o key = mfilter (not . T.null) <$> (o .:? key >>= traverse textOrInteger)

errorCodesField :: Object -> Parser (Maybe Text)
errorCodesField o = (<|>) <$> optionalText o "ErrorCode" <*> optionalText o "ErrorCode(s)"

-- | Unreadable rows are dropped; callers must treat a missing row as unconfirmed.
readableRows :: (FromJSON a) => Object -> Key -> [a]
readableRows o key = case KM.lookup key o of
  Just (Array rows) -> mapMaybe (parseMaybe parseJSON) (toList rows)
  _ -> []

-- | KFintech send codes and PRANs as numbers in some responses and strings in others.
textOrInteger :: Value -> Parser Text
textOrInteger = \case
  String t -> pure (T.strip t)
  v@(Number _) -> show <$> (parseJSON v :: Parser Integer)
  v -> typeMismatch "String or integer" v

-- ---------------------------------------------------------------------------
-- PORTFOLIO request
-- ---------------------------------------------------------------------------

data KFinPortfolioReq = KFinPortfolioReq
  { encUniqueKey :: Text,
    randomNo :: Text,
    popCode :: Text,
    popSpCode :: Text,
    userId :: Text,
    -- | encrypted on its own; this API has no @jsonstring@
    encryptedPran :: Text
  }
  deriving (Generic)

instance ToJSON KFinPortfolioReq where
  toJSON = object . portfolioReqPairs
  toEncoding = pairs . mconcat . portfolioReqPairs

portfolioReqPairs :: (KeyValue e kv) => KFinPortfolioReq -> [kv]
portfolioReqPairs r =
  [ "EncUniqueKey" .= r.encUniqueKey,
    "RandomNo" .= r.randomNo,
    "POP_Code" .= r.popCode,
    "POP_SP_Code" .= r.popSpCode,
    "UserID" .= r.userId,
    "PRAN" .= r.encryptedPran
  ]

-- ---------------------------------------------------------------------------
-- PORTFOLIO response
-- ---------------------------------------------------------------------------

-- | The v3 PDF shows a plain JSON reply while the sample file that ships with it shows
-- @{Code, ResponseString}@ with the same JSON encrypted; accept both.
data KFinPortfolioResp
  = EncryptedPortfolio Text
  | PlainPortfolio KFinPortfolio
  | PortfolioFailure KFinStatus
  deriving (Show, Eq, Generic)

instance FromJSON KFinPortfolioResp where
  parseJSON v = flip (withObject "KFinPortfolioResp") v $ \o ->
    if
        | KM.member "PortfolioDetails" o -> PlainPortfolio <$> parseJSON v
        | Just (String t) <- KM.lookup "ResponseString" o, not (T.null t) -> pure $ EncryptedPortfolio t
        | otherwise -> do
          resp <- parseJSON v :: Parser KFinPranResp
          maybe (fail "KFin PORTFOLIO response has no status") (pure . PortfolioFailure) $ listToMaybe resp.status

-- | 'callAPI' logs responses through this instance, so holdings are deliberately left out.
instance ToJSON KFinPortfolioResp where
  toJSON = \case
    EncryptedPortfolio _ -> String "encrypted portfolio"
    PlainPortfolio _ -> String "portfolio"
    PortfolioFailure st -> toJSON st

data KFinPortfolio = KFinPortfolio
  { details :: KFinPortfolioDetails,
    tier1Schemes :: [KFinScheme],
    tier2Schemes :: [KFinScheme]
  }
  deriving (Show, Eq, Generic)

instance FromJSON KFinPortfolio where
  parseJSON = withObject "KFinPortfolio" $ \o -> do
    detailsList <- o .: "PortfolioDetails"
    KFinPortfolio
      <$> maybe (fail "PortfolioDetails is empty") pure (listToMaybe detailsList)
      <*> (fromMaybe [] <$> o .:? "Tier-1-Schemes")
      <*> (fromMaybe [] <$> o .:? "Tier-2-Schemes")

data KFinPortfolioDetails = KFinPortfolioDetails
  { pran :: Text,
    subscriberName :: Maybe Text,
    t1TotalContribution :: Scientific,
    t2TotalContribution :: Scientific,
    t1WithdrawalAmount :: Scientific,
    t2WithdrawalAmount :: Scientific,
    t1Xirr :: Maybe Text, -- e.g. "35.42%"
    t2Xirr :: Maybe Text
  }
  deriving (Show, Eq, Generic)

instance FromJSON KFinPortfolioDetails where
  parseJSON = withObject "KFinPortfolioDetails" $ \o ->
    KFinPortfolioDetails
      <$> (o .: "PRAN" >>= textOrInteger)
      <*> o
      .:? "Subscriber Name"
      <*> amountOrZero o "T1TotalContribution"
      <*> amountOrZero o "T2TotalContribution"
      <*> amountOrZero o "T1WithdrawalAmount"
      <*> amountOrZero o "T2WithdrawalAmount"
      <*> (o .:? "T1XIRR" >>= traverse textOrDecimal)
      <*> (o .:? "T2XIRR" >>= traverse textOrDecimal)
    where
      amountOrZero o key =
        o .:? key >>= \case
          Nothing -> pure 0
          Just (String t) | T.null (T.strip t) -> pure 0
          Just v -> numberOrText v
      textOrDecimal = \case
        String t -> pure t
        v -> show <$> (parseJSON v :: Parser Double)

data KFinScheme = KFinScheme
  { fundName :: Text,
    schemeName :: Text,
    schemeCode :: Text,
    investmentOption :: Maybe Text,
    investedAmount :: Scientific,
    percentageAllocation :: Maybe Scientific,
    navDate :: Maybe Text, -- DD/MM/YYYY
    currentNav :: Scientific,
    balanceUnits :: Scientific,
    currentAmount :: Scientific
  }
  deriving (Show, Eq, Generic)

instance FromJSON KFinScheme where
  parseJSON = withObject "KFinScheme" $ \o ->
    KFinScheme
      <$> o
      .: "FundName"
      <*> o
      .: "SchemeName"
      <*> o
      .: "SchemeCode"
      <*> o
      .:? "InvestmentOption"
      <*> (o .: "InvestedAmount" >>= numberOrText)
      <*> (o .:? "PercentageAllocation" >>= traverse numberOrText)
      <*> o
      .:? "NAVDate"
      <*> (o .: "CurrentNav" >>= numberOrText)
      <*> (o .: "BalanceUnits" >>= numberOrText)
      <*> (o .: "CurrentAmount" >>= numberOrText)

-- | Amounts, like codes, switch between numbers and strings across KFintech's samples.
numberOrText :: Value -> Parser Scientific
numberOrText = \case
  Number n -> pure n
  String t -> maybe (fail "Expected a decimal amount") pure . readMaybe . T.unpack . T.filter (/= ',') $ T.strip t
  v -> typeMismatch "Number or numeric String" v

-- ---------------------------------------------------------------------------
-- ContributionStatus
-- ---------------------------------------------------------------------------

data KFinContributionStatusPayload = KFinContributionStatusPayload
  { pran :: Text,
    receiptNumber :: Text,
    transactionId :: Text, -- ours, as sent with the contribution
    dateOfRequest :: Text -- DD/MM/YYYY, or "" when not given
  }
  deriving (Generic)

instance ToJSON KFinContributionStatusPayload where
  toJSON p = object ["Request_Details" .= object (contributionStatusPairs p)]
  toEncoding p = pairs $ AE.pair "Request_Details" (pairs . mconcat $ contributionStatusPairs p)

contributionStatusPairs :: (KeyValue e kv) => KFinContributionStatusPayload -> [kv]
contributionStatusPairs p =
  [ "PRAN" .= p.pran,
    "ReceiptNumber" .= p.receiptNumber,
    "Transactionid" .= p.transactionId,
    "DateofRequest" .= p.dateOfRequest
  ]

data KFinContributionStatusResp = KFinContributionStatusResp
  { status :: KFinStatus,
    details :: [KFinContributionDetail]
  }
  deriving (Show, Eq, Generic, ToJSON)

instance FromJSON KFinContributionStatusResp where
  parseJSON = withObject "KFinContributionStatusResp" $ \o ->
    if KM.member "Status" o
      then do
        statuses <- o .: "Status"
        KFinContributionStatusResp
          <$> maybe (fail "Status is empty") pure (listToMaybe statuses)
          <*> pure (readableRows o "Details")
      else (`KFinContributionStatusResp` []) <$> parseJSON (Object o)

data KFinContributionDetail = KFinContributionDetail
  { pran :: Text,
    receiptNumber :: Text,
    amount :: Scientific,
    referenceId :: Maybe Text,
    transactionId :: Maybe Text -- KFintech's
  }
  deriving (Show, Eq, Generic, ToJSON)

-- | KFintech write the same key as @"Receipt Number"@, @" Receipt Number "@ and
-- @"ReceiptNumber"@ across their samples, so spaces in keys are ignored.
instance FromJSON KFinContributionDetail where
  parseJSON = withObject "KFinContributionDetail" $ \raw -> do
    let o = withoutKeySpaces raw
    KFinContributionDetail
      <$> (o .: "PRAN" >>= textOrInteger)
      <*> (o .: "ReceiptNumber" >>= textOrInteger)
      <*> (o .: "Amount" >>= numberOrText)
      <*> optionalText o "ReferenceID"
      <*> optionalText o "TransactionID"

withoutKeySpaces :: Object -> Object
withoutKeySpaces o = KM.fromList [(K.fromText . T.filter (/= ' ') $ K.toText k, v) | (k, v) <- KM.toList o]

-- ---------------------------------------------------------------------------
-- SAVECONTRIBUTEDETAILS
-- ---------------------------------------------------------------------------

newtype KFinContributionsPayload = KFinContributionsPayload
  { contributions :: [KFinContribution]
  }
  deriving (Generic)

instance ToJSON KFinContributionsPayload where
  toJSON p = object ["Contribution_Details" .= p.contributions]
  toEncoding p = pairs ("Contribution_Details" .= p.contributions)

data KFinContribution = KFinContribution
  { sNo :: Text,
    pran :: Text,
    contributionType :: Text,
    amount :: Text,
    sgst :: Text,
    cgst :: Text,
    utgst :: Text,
    igst :: Text,
    serviceCharge :: Text,
    gatewayCharges :: Text,
    popCharges :: Text,
    totalAmount :: Text,
    transactionId :: Text,
    receiptNumber :: Text
  }
  deriving (Generic)

instance ToJSON KFinContribution where
  toJSON = object . contributionPairs
  toEncoding = pairs . mconcat . contributionPairs

contributionPairs :: (KeyValue e kv) => KFinContribution -> [kv]
contributionPairs c =
  [ "SNo" .= c.sNo,
    "PRAN" .= c.pran,
    "ContributionType" .= c.contributionType,
    "T1CNTamount" .= c.amount,
    "T1SGST" .= c.sgst,
    "T1CGST" .= c.cgst,
    "T1UTGST" .= c.utgst,
    "T1IGST" .= c.igst,
    "T1ServiceCharge" .= c.serviceCharge,
    "T2CNTamount" .= zero,
    "T2SGST" .= zero,
    "T2CGST" .= zero,
    "T2UTGST" .= zero,
    "T2IGST" .= zero,
    "T2ServiceCharge" .= zero,
    "GatewayCharges" .= c.gatewayCharges,
    "PoPCharges" .= c.popCharges,
    "AccountType" .= ("1" :: Text),
    "TotalAmount" .= c.totalAmount,
    "Transactionid" .= c.transactionId,
    "ReceiptNumber" .= c.receiptNumber,
    "SchemeFlag" .= ("R" :: Text)
  ]
  where
    zero = "0" :: Text

data KFinContributionsResp = KFinContributionsResp
  { status :: KFinStatus,
    successDetails :: [KFinContributionDetail],
    failedDetails :: [KFinFailedContribution]
  }
  deriving (Show, Eq, Generic)

instance FromJSON KFinContributionsResp where
  parseJSON = withObject "KFinContributionsResp" $ \raw -> do
    let o = withoutKeySpaces raw
    if KM.member "Status" o
      then do
        statuses <- o .: "Status"
        KFinContributionsResp
          <$> maybe (fail "Status is empty") pure (listToMaybe statuses)
          <*> pure (readableRows o "SuccessDetails")
          <*> pure (readableRows o "FailedDetails")
      else (\st -> KFinContributionsResp st [] []) <$> parseJSON (Object o)

instance ToJSON KFinContributionsResp where
  toJSON r = object ["status" .= r.status, "failed" .= r.failedDetails]

data KFinFailedContribution = KFinFailedContribution
  { receiptNumber :: Text,
    errorCodes :: Text
  }
  deriving (Show, Eq, Generic, ToJSON)

instance FromJSON KFinFailedContribution where
  parseJSON = withObject "KFinFailedContribution" $ \raw -> do
    let o = withoutKeySpaces raw
    KFinFailedContribution
      <$> (o .: "ReceiptNumber" >>= textOrInteger)
      <*> (fromMaybe "" <$> errorCodesField o)
