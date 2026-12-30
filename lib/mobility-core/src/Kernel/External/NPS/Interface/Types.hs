module Kernel.External.NPS.Interface.Types where

import Data.Time.Calendar (Day)
import qualified Kernel.External.NPS.KFin.Config as KFin
import Kernel.Prelude
import Kernel.Types.Beckn.IndianState (IndianState)
import Kernel.Types.Price (HighPrecMoney)

newtype NPSServiceConfig = KFinConfig KFin.KFinCfg
  deriving (Show, Generic, ToJSON, FromJSON)

data GeneratePranReq = GeneratePranReq
  { title :: SubscriberTitle,
    fullName :: Text,
    dateOfBirth :: Day,
    gender :: SubscriberGender,
    fatherName :: Text,
    -- | e.g. "+91"
    mobileCountryCode :: Text,
    -- | without the country code
    mobileNumber :: Text,
    pan :: Text,
    employeeCode :: Maybe Text,
    -- | Unique per registration, 0 to 99999999. Reuse the same value when retrying the same
    -- registration; it becomes the tail of 'GeneratePranResp.receiptNumber'.
    receiptSequence :: Int,
    address :: SubscriberAddress,
    bankAccount :: Maybe SubscriberBankAccount,
    -- | Base64 JPEG, 2 KB to 2 MB, without a @data:@ prefix
    photo :: Text,
    kycStatus :: SubscriberKycStatus
  }
  deriving (Generic, ToJSON, FromJSON)

data SubscriberTitle = Shri | Smt | Kumari
  deriving (Show, Read, Eq, Ord, Generic, ToJSON, FromJSON)

data SubscriberGender = Male | Female | Transgender
  deriving (Show, Read, Eq, Ord, Generic, ToJSON, FromJSON)

data SubscriberAddress = SubscriberAddress
  { line1 :: Text,
    line2 :: Text,
    pincode :: Text,
    city :: Text,
    state :: IndianState
  }
  deriving (Generic, ToJSON, FromJSON)

data SubscriberBankAccount = SubscriberBankAccount
  { accountType :: BankAccountType,
    accountNumber :: Text,
    ifscCode :: Text,
    bankName :: Text
  }
  deriving (Generic, ToJSON, FromJSON)

data BankAccountType = Savings | Current
  deriving (Show, Read, Eq, Ord, Generic, ToJSON, FromJSON)

-- | Which checks were completed before registering. The PRAN is active only when both were.
data SubscriberKycStatus = SubscriberKycStatus
  { kycVerified :: Bool,
    employmentVerified :: Bool
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data GeneratePranStatus
  = PRAN_GENERATED
  | -- | the same registration was accepted earlier; its PRAN is returned again
    PRAN_ALREADY_GENERATED
  | -- | the subscriber's data was rejected, see 'errors'
    PRAN_VALIDATION_FAILED
  | -- | the request itself was refused (credentials, encryption, format), see 'errors'
    PRAN_REQUEST_REJECTED
  | -- | the PRAN may exist; retry with the same 'receiptSequence'
    PRAN_UNCONFIRMED
  deriving (Show, Read, Eq, Ord, Generic, ToJSON, FromJSON)

data GeneratePranResp = GeneratePranResp
  { status :: GeneratePranStatus,
    pran :: Maybe Text,
    popRegistrationNumber :: Maybe Text,
    receiptNumber :: Text,
    message :: Text,
    errors :: [NPSError]
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data NPSError = NPSError
  { errorCode :: Text,
    errorMessage :: Text
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

newtype GetPortfolioReq = GetPortfolioReq
  { pran :: Text
  }
  deriving (Generic, ToJSON, FromJSON)

data GetPortfolioStatus
  = PORTFOLIO_FETCHED
  | -- | the PRAN is invalid or not registered under us
    PORTFOLIO_PRAN_REJECTED
  | -- | the request itself was refused (credentials, encryption, format)
    PORTFOLIO_REQUEST_REJECTED
  deriving (Show, Read, Eq, Ord, Generic, ToJSON, FromJSON)

data GetPortfolioResp = GetPortfolioResp
  { status :: GetPortfolioStatus,
    -- | present only when 'status' is 'PORTFOLIO_FETCHED'
    portfolio :: Maybe Portfolio,
    errors :: [NPSError]
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data Portfolio = Portfolio
  { pran :: Text,
    subscriberName :: Maybe Text,
    tier1 :: TierPortfolio,
    tier2 :: TierPortfolio
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data TierPortfolio = TierPortfolio
  { totalContribution :: HighPrecMoney,
    totalWithdrawal :: HighPrecMoney,
    -- | sum over 'schemes'; providers do not report it
    currentValue :: HighPrecMoney,
    -- | annualised return, 35.42 for 35.42%
    xirrPercent :: Maybe Double,
    schemes :: [PortfolioScheme]
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data PortfolioScheme = PortfolioScheme
  { fundName :: Text,
    schemeName :: Text,
    schemeCode :: Text,
    investmentOption :: Maybe Text,
    allocationPercent :: Maybe Double,
    investedAmount :: HighPrecMoney,
    currentValue :: HighPrecMoney,
    units :: Double,
    nav :: HighPrecMoney,
    navDate :: Maybe Day
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data GetContributionStatusReq = GetContributionStatusReq
  { pran :: Text,
    -- | the full receipt number sent with the contribution
    receiptNumber :: Text,
    -- | our transaction id sent with the contribution, not the provider's
    transactionId :: Text,
    requestDate :: Maybe Day
  }
  deriving (Generic, ToJSON, FromJSON)

data ContributionStatus
  = -- | the provider has recorded the contribution; this does not say the money was received
    CONTRIBUTION_RECORDED
  | -- | ask again later
    CONTRIBUTION_UNDER_PROCESS
  | -- | no successful contribution exists for these details
    CONTRIBUTION_NOT_FOUND
  | -- | one of the given details is missing or malformed, see 'errors'
    CONTRIBUTION_DETAILS_INVALID
  | -- | the request itself was refused (credentials, encryption, format), see 'errors'
    CONTRIBUTION_REQUEST_REJECTED
  deriving (Show, Read, Eq, Ord, Generic, ToJSON, FromJSON)

data GetContributionStatusResp = GetContributionStatusResp
  { status :: ContributionStatus,
    -- | present only when 'status' is 'CONTRIBUTION_RECORDED'
    contribution :: Maybe RecordedContribution,
    message :: Text,
    errors :: [NPSError]
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data RecordedContribution = RecordedContribution
  { amount :: HighPrecMoney,
    providerReferenceId :: Maybe Text,
    providerTransactionId :: Maybe Text
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

newtype SaveContributionsReq = SaveContributionsReq
  { contributions :: [ContributionReq]
  }
  deriving (Generic, ToJSON, FromJSON)

data ContributionReq = ContributionReq
  { pran :: Text,
    contributionType :: ContributionType,
    amount :: HighPrecMoney,
    charges :: Maybe ContributionCharges,
    transactionId :: Text,
    receiptNumber :: Text
  }
  deriving (Generic, ToJSON, FromJSON)

data ContributionType = Initial | Subsequent
  deriving (Show, Read, Eq, Ord, Generic, ToJSON, FromJSON)

data ContributionCharges = ContributionCharges
  { sgst :: HighPrecMoney,
    cgst :: HighPrecMoney,
    utgst :: HighPrecMoney,
    igst :: HighPrecMoney,
    serviceCharge :: HighPrecMoney,
    gatewayCharges :: HighPrecMoney,
    popCharges :: HighPrecMoney
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data SaveContributionsStatus = SAVE_PROCESSED | SAVE_REQUEST_REJECTED
  deriving (Show, Read, Eq, Ord, Generic, ToJSON, FromJSON)

data SaveContributionsResp = SaveContributionsResp
  { status :: SaveContributionsStatus,
    results :: [ContributionResult],
    message :: Text,
    errors :: [NPSError]
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | Never resubmit a 'SAVE_UNCONFIRMED' contribution under new ids: it may already be saved.
data ContributionResultStatus = SAVE_ACCEPTED | SAVE_FAILED | SAVE_UNCONFIRMED
  deriving (Show, Read, Eq, Ord, Generic, ToJSON, FromJSON)

data ContributionResult = ContributionResult
  { status :: ContributionResultStatus,
    transactionId :: Text,
    receiptNumber :: Text,
    providerReferenceId :: Maybe Text,
    providerTransactionId :: Maybe Text,
    errors :: [NPSError]
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)
