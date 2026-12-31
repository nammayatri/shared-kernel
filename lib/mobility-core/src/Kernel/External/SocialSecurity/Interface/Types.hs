module Kernel.External.SocialSecurity.Interface.Types where

import Data.Time (Day)
import qualified Kernel.External.SocialSecurity.EShram.Types as EShram
import Kernel.Prelude

data SocialSecurityConfig
  = EShramSocialSecurityConfig EShram.EShramConfig
  deriving (Show, Generic, ToJSON, FromJSON)

newtype AuthTokenResp = AuthTokenResp
  { authToken :: Text
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data WorkerRegistrationReq = WorkerRegistrationReq
  { sessionId :: Text,
    state :: Text,
    workerProfile :: Maybe WorkerProfile
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | Details we already hold. Valid ones are prefilled by the provider and not asked again.
data WorkerProfile = WorkerProfile
  { mobileNumber :: Maybe Text,
    panNumber :: Maybe Text,
    primaryOccupationCode :: Maybe Text,
    primaryOccupationLabel :: Maybe Text,
    educationCode :: Maybe Text,
    socialCategoryCode :: Maybe Text,
    fullName :: Maybe Text,
    dateOfBirth :: Maybe Day,
    gender :: Maybe Text,
    stateLgdCode :: Maybe Text,
    districtLgdCode :: Maybe Text
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data WorkerRegistrationResp = WorkerRegistrationResp
  { actionUrl :: Text,
    formFields :: WorkerRegistrationForm,
    nonce :: Text,
    expiresAt :: UTCTime
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data WorkerRegistrationForm = WorkerRegistrationForm
  { client_id :: Text,
    state :: Text,
    request_jwe :: Text
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data WorkerRegistrationStatus = RegistrationSuccess | RegistrationFailed
  deriving (Show, Eq, Ord, Generic, ToJSON, FromJSON)

-- | Verified registration result. The caller must check that @sessionId@ belongs to the worker
-- it is about to update: the result arrives through the worker's browser.
data WorkerRegistrationResult = WorkerRegistrationResult
  { sessionId :: Text,
    status :: WorkerRegistrationStatus,
    uanNo :: Maybe Text
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data WorkerMonthlyUtilization = WorkerMonthlyUtilization
  { uanNo :: Text,
    month :: Int,
    year :: Int,
    noOfDays :: Int
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data MonthlyUtilizationResp = MonthlyUtilizationResp
  { recordsUpdated :: RecordResult,
    recordsInserted :: RecordResult,
    recordsNotFound :: RecordResult,
    validationError :: RecordResult
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data RecordResult = RecordResult
  { recordCount :: Int,
    dataList :: [Text]
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)
