{-
  Copyright 2022-23, Juspay India Pvt Ltd

  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program is

  distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS

  FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of the GNU Affero

  General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module Kernel.Types.Error where

import qualified Data.Aeson as DA
import qualified Data.Text as T
import EulerHS.Prelude
import EulerHS.Types (KVDBReply)
import qualified Kafka.Types as Kafka
import Kernel.External.SMS.MyValueFirst.Types (SubmitSmsRes, submitSmsResToText)
import Kernel.Types.Error.BaseError
import Kernel.Types.Error.BaseError.HTTPError
import Kernel.Types.Error.BaseError.HTTPError.FromResponse (FromResponse (fromResponse))
import Kernel.Utils.Redact (redactSecrets)
import Kernel.Utils.Servant.BaseUrl
import Network.HTTP.Types (Header, Status (statusCode))
import Network.HTTP.Types.Header (HeaderName)
import Servant.Client (BaseUrl, ClientError, ResponseF (responseStatusCode))

-- TODO: sort out proper codes, namings and usages for Unauthorized and AccessDenied
data AuthError
  = Unauthorized
  | InvalidAuthData
  | TokenExpired
  | BusinessEmailTokenExpired
  | TokenIsNotVerified
  | TokenNotFound Text
  | InvalidToken Text
  | AuthBlocked Text
  | IncorrectOTP
  | AccessDenied
  | HitsLimitError Int
  | CapabilityMissing [Text]
  | CapabilityEndpointUnmapped
  | MerchantAccessMissing Text
  | MerchantCityAccessMissing Text Text
  | SessionCityMismatch Text Text
  | SessionMerchantMismatch Text
  | RoleNotPermitted Text
  | PlatformNotServed Text Text
  | CityNotSupported Text Text
  | FleetOutOfScope
  | OtpSessionNotAllowed
  | SuperAdminOnly
  | PersonNotManageable
  | ResourceNotInMerchant Text
  | S2SRequestRejected
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''AuthError

instance IsBaseError AuthError where
  toMessage = \case
    TokenNotFound _ -> Just "Token not found."
    InvalidToken token -> Just $ "Invalid token: " <> token
    AuthBlocked reason -> Just $ "Authentication process blocked: " <> reason
    AccessDenied -> Just "You have no access to this operation."
    HitsLimitError hitsLimitResetTime -> Just $ "Hits limit reached. Try again in " <> show hitsLimitResetTime <> " sec."
    CapabilityMissing capabilityIds -> Just $ "You need one of these permissions to do this: " <> T.intercalate ", " capabilityIds
    CapabilityEndpointUnmapped -> Just "This action is not set up for permissions yet. Contact support."
    MerchantAccessMissing merchant -> Just $ "You don't have access to " <> merchant <> "."
    MerchantCityAccessMissing merchant city -> Just $ "You don't have access to " <> merchant <> " in " <> city <> "."
    SessionCityMismatch sessionCity requestCity -> Just $ "You are working in " <> sessionCity <> ", but this request is for " <> requestCity <> ". Switch city and try again."
    SessionMerchantMismatch merchant -> Just $ "Your session is not for " <> merchant <> ". Switch merchant and try again."
    RoleNotPermitted accessType -> Just $ "This action needs the " <> accessType <> " role."
    PlatformNotServed merchant server -> Just $ merchant <> " is not set up for " <> server <> "."
    CityNotSupported merchant city -> Just $ merchant <> " does not operate in " <> city <> "."
    FleetOutOfScope -> Just "One or more selected fleets are outside your access."
    OtpSessionNotAllowed -> Just "Your role needs a password and TOTP login. Log in again."
    SuperAdminOnly -> Just "Only a super admin can do this."
    PersonNotManageable -> Just "You can't manage this user."
    ResourceNotInMerchant resource -> Just $ "This " <> resource <> " does not belong to the selected merchant."
    S2SRequestRejected -> Just "This API key is not allowed to make this request."
    _ -> Nothing

instance IsHTTPError AuthError where
  toErrorCode = \case
    Unauthorized -> "UNAUTHORIZED"
    InvalidAuthData -> "INVALID_AUTH_DATA"
    TokenExpired -> "TOKEN_EXPIRED"
    BusinessEmailTokenExpired -> "BUSINESS_EMAIL_TOKEN_EXPIRED"
    TokenIsNotVerified -> "TOKEN_IS_NOT_VERIFIED"
    TokenNotFound _ -> "TOKEN_NOT_FOUND"
    InvalidToken _ -> "INVALID_TOKEN"
    AuthBlocked _ -> "AUTH_BLOCKED"
    IncorrectOTP -> "INCORRECT_OTP"
    AccessDenied -> "ACCESS_DENIED"
    HitsLimitError _ -> "HITS_LIMIT_EXCEED"
    CapabilityMissing _ -> "CAPABILITY_MISSING"
    CapabilityEndpointUnmapped -> "CAPABILITY_ENDPOINT_UNMAPPED"
    MerchantAccessMissing _ -> "MERCHANT_ACCESS_MISSING"
    MerchantCityAccessMissing _ _ -> "MERCHANT_CITY_ACCESS_MISSING"
    SessionCityMismatch _ _ -> "SESSION_CITY_MISMATCH"
    SessionMerchantMismatch _ -> "SESSION_MERCHANT_MISMATCH"
    RoleNotPermitted _ -> "ROLE_NOT_PERMITTED"
    PlatformNotServed _ _ -> "PLATFORM_NOT_SERVED"
    CityNotSupported _ _ -> "CITY_NOT_SUPPORTED"
    FleetOutOfScope -> "FLEET_OUT_OF_SCOPE"
    OtpSessionNotAllowed -> "OTP_SESSION_NOT_ALLOWED"
    SuperAdminOnly -> "SUPER_ADMIN_ONLY"
    PersonNotManageable -> "PERSON_NOT_MANAGEABLE"
    ResourceNotInMerchant _ -> "RESOURCE_NOT_IN_MERCHANT"
    S2SRequestRejected -> "S2S_REQUEST_REJECTED"
  toHttpCode = \case
    Unauthorized -> E401
    InvalidToken _ -> E401
    AccessDenied -> E403
    TokenIsNotVerified -> E403
    HitsLimitError _ -> E429
    CapabilityMissing _ -> E403
    CapabilityEndpointUnmapped -> E403
    MerchantAccessMissing _ -> E403
    MerchantCityAccessMissing _ _ -> E403
    SessionCityMismatch _ _ -> E403
    SessionMerchantMismatch _ -> E403
    RoleNotPermitted _ -> E403
    PlatformNotServed _ _ -> E403
    CityNotSupported _ _ -> E403
    FleetOutOfScope -> E403
    OtpSessionNotAllowed -> E403
    SuperAdminOnly -> E403
    PersonNotManageable -> E403
    ResourceNotInMerchant _ -> E403
    S2SRequestRejected -> E403
    _ -> E400

instance IsAPIError AuthError

data HeaderError
  = MissingHeader HeaderName
  | InvalidHeader HeaderName Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''HeaderError

instance IsBaseError HeaderError where
  toMessage = \case
    MissingHeader headerName -> Just $ "Header " +|| headerName ||+ " is missing"
    InvalidHeader headerName err -> Just $ "Header " +|| headerName ||+ " is invalid: " +|| err ||+ ""

instance IsHTTPError HeaderError where
  toErrorCode = \case
    MissingHeader _ -> "MISSING_HEADER"
    InvalidHeader _ _ -> "INVALID_HEADER"
  toHttpCode _ = E400

instance IsAPIError HeaderError

data SignatureError
  = SignatureVerificationFailure [Header]
  | CannotDecodeSignature String
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''SignatureError

instance IsBaseError SignatureError where
  toMessage = \case
    CannotDecodeSignature err -> Just (fromString err)
    _ -> Nothing

instance IsHTTPError SignatureError where
  toErrorCode = \case
    SignatureVerificationFailure _ -> "SIGNATURE_VERIFICATION_FAILURE"
    CannotDecodeSignature _ -> "CANNOT_DECODE_SIGNATURE"
  toHttpCode _ = E401
  toCustomHeaders (SignatureVerificationFailure headers) = headers
  toCustomHeaders _ = []

instance IsAPIError SignatureError

data AuthPIError = NotAnExecutor deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''AuthPIError

instance IsBaseError AuthPIError where
  toMessage NotAnExecutor = Just "You are not an executor of this operation."

instance IsHTTPError AuthPIError where
  toErrorCode NotAnExecutor = "NOT_AN_EXECUTOR"
  toHttpCode NotAnExecutor = E403

instance IsAPIError AuthPIError

data VehicleError
  = VehicleNotFound Text
  | VehicleDoesNotExist Text
  | VehicleAlreadyLinked
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''VehicleError

instance IsBaseError VehicleError where
  toMessage = \case
    VehicleNotFound _ -> Just "Vehicle not found."
    VehicleDoesNotExist _ -> Just "Vehicle does not exist."
    _ -> Nothing

instance IsHTTPError VehicleError where
  toErrorCode = \case
    VehicleNotFound _ -> "VEHICLE_NOT_FOUND"
    VehicleDoesNotExist _ -> "VEHICLE_DOES_NOT_EXIST"
    VehicleAlreadyLinked -> "VEHICLE_ALREADY_LINKED"
  toHttpCode = \case
    VehicleNotFound _ -> E404
    VehicleDoesNotExist _ -> E400
    VehicleAlreadyLinked -> E400

instance IsAPIError VehicleError

data PersonError
  = PersonNotFound Text
  | PersonDoesNotExist Text
  | PersonFieldNotPresent Text
  | PersonWithPhoneNotFound Text
  | PersonEmailExists
  | PersonCityInformationDoesNotExist Text
  | PersonCityInformationNotFound Text
  | PersonMobileNumberIsNULL Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''PersonError

instance IsBaseError PersonError where
  toMessage = \case
    PersonNotFound _ -> Just "Person not found."
    PersonDoesNotExist _ -> Just "Person does not exist."
    PersonFieldNotPresent field -> Just $ "Required field " <> field <> " is null for this person."
    PersonWithPhoneNotFound phone -> Just $ "Person with mobile number \"" <> show phone <> "\" not found."
    PersonEmailExists -> Just "Email is already registered."
    PersonCityInformationDoesNotExist _ -> Just "Person city information does not exist."
    PersonCityInformationNotFound searchKey -> Just $ "Person city information with personId \"" <> show searchKey <> "\" not found."
    PersonMobileNumberIsNULL _ -> Just "Mobile number is not available for this person."

instance IsHTTPError PersonError where
  toErrorCode = \case
    PersonNotFound _ -> "PERSON_NOT_FOUND"
    PersonDoesNotExist _ -> "PERSON_DOES_NOT_EXIST"
    PersonFieldNotPresent _ -> "PERSON_FIELD_NOT_PRESENT"
    PersonWithPhoneNotFound _ -> "PERSON_NOT_FOUND"
    PersonEmailExists -> "PERSON_EMAIL_ALREADY_EXISTS"
    PersonCityInformationDoesNotExist _ -> "PERSON_CITY_INFORMATION_DOES_NOT_EXIST"
    PersonCityInformationNotFound _ -> "PERSON_CITY_INFORMATION_NOT_FOUND"
    PersonMobileNumberIsNULL _ -> "PERSON_MOBILE_NUMBER_IS_NULL"
  toHttpCode = \case
    PersonNotFound _ -> E404
    PersonDoesNotExist _ -> E400
    PersonFieldNotPresent _ -> E500
    PersonWithPhoneNotFound _ -> E422
    PersonEmailExists -> E400
    PersonCityInformationDoesNotExist _ -> E400
    PersonCityInformationNotFound _ -> E500
    PersonMobileNumberIsNULL _ -> E400

instance IsAPIError PersonError

data TransporterError
  = TransporterConfigNotFound Text
  | TransporterConfigDoesNotExist Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''TransporterError

instance IsBaseError TransporterError where
  toMessage (TransporterConfigNotFound merchantOperatingCityId) = Just $ "Transporter with merchantOperatingCityId \"" <> show merchantOperatingCityId <> "\" not found."
  toMessage (TransporterConfigDoesNotExist merchantOperatingCityId) = Just $ "Transporter with merchantOperatingCityId \"" <> show merchantOperatingCityId <> "\" does not exist."

instance IsHTTPError TransporterError where
  toErrorCode = \case
    TransporterConfigNotFound _ -> "TRANSPORTER_NOT_FOUND"
    TransporterConfigDoesNotExist _ -> "TRANSPORTER_NOT_EXISTS"
  toHttpCode = \case
    TransporterConfigNotFound _ -> E500
    TransporterConfigDoesNotExist _ -> E400

instance IsAPIError TransporterError

data MerchantError
  = MerchantNotFound Text
  | MerchantDoesNotExist Text
  | MerchantServiceUsageConfigNotFound Text
  | MerchantServiceConfigNotFound Text Text Text
  | MerchantOperatingCityNotFound Text
  | MerchantOperatingCityDoesNotExist Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''MerchantError

instance IsBaseError MerchantError where
  toMessage (MerchantNotFound merchantId) = Just $ "Merchant with merchantId \"" <> show merchantId <> "\" not found."
  toMessage (MerchantDoesNotExist _) = Just "Merchant does not exist."
  toMessage (MerchantServiceUsageConfigNotFound merchantOperatingCityId) = Just $ "MerchantServiceUsageConfig with merchantOperatingCityId \"" <> show merchantOperatingCityId <> "\" not found."
  toMessage (MerchantServiceConfigNotFound merchantId serviceType service) = Just $ "MerchantServiceConfig for " <> serviceType <> " service " <> service <> " with merchantId \"" <> merchantId <> "\" not found."
  toMessage (MerchantOperatingCityNotFound _) = Just "Merchant operating city not found."
  toMessage (MerchantOperatingCityDoesNotExist _) = Just "Merchant operating city does not exist."

instance IsHTTPError MerchantError where
  toErrorCode = \case
    MerchantNotFound _ -> "MERCHANT_NOT_FOUND"
    MerchantDoesNotExist _ -> "MERCHANT_DOES_NOT_EXIST"
    MerchantServiceUsageConfigNotFound _ -> "MERCHANT_SERVICE_USAGE_CONFIG_NOT_FOUND"
    MerchantServiceConfigNotFound {} -> "MERCHANT_SERVICE_CONFIG_NOT_FOUND"
    MerchantOperatingCityNotFound _ -> "MERCHANT_OPERATING_CITY_NOT_FOUND"
    MerchantOperatingCityDoesNotExist _ -> "MERCHANT_OPERATING_CITY_DOES_NOT_EXIST"

  toHttpCode = \case
    MerchantNotFound _ -> E500
    MerchantDoesNotExist _ -> E400
    MerchantServiceUsageConfigNotFound _ -> E500
    MerchantServiceConfigNotFound {} -> E500
    MerchantOperatingCityNotFound _ -> E404
    MerchantOperatingCityDoesNotExist _ -> E400

instance IsAPIError MerchantError

data ExophoneError
  = ExophoneNotFound Text
  | ExophoneDoesNotExist Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''ExophoneError

instance IsBaseError ExophoneError where
  toMessage (ExophoneNotFound merchantOperatingCityId) = Just $ "Exophone for merchantOperatingCityId \"" <> show merchantOperatingCityId <> "\" not found."
  toMessage (ExophoneDoesNotExist phoneNumber) = Just $ "No exophone matches passed data " <> show phoneNumber <> "."

instance IsHTTPError ExophoneError where
  toErrorCode = \case
    ExophoneNotFound _ -> "EXOPHONE_NOT_FOUND"
    ExophoneDoesNotExist _ -> "EXOPHONE_DOES_NOT_EXIST"
  toHttpCode = \case
    ExophoneNotFound _ -> E500
    ExophoneDoesNotExist _ -> E400

instance IsAPIError ExophoneError

data LocationError = LocationNotFound
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''LocationError

instance IsBaseError LocationError where
  toMessage LocationNotFound = Just "Location not found."

instance IsHTTPError LocationError where
  toErrorCode LocationNotFound = "LOCATION_NOT_FOUND"
  toHttpCode LocationNotFound = E500

instance IsAPIError LocationError

data GenericError
  = InternalError Text
  | InvalidRequest Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''GenericError

instance IsBaseError GenericError where
  toMessage = \case
    InternalError msg -> Just msg
    InvalidRequest msg -> Just msg

instance IsHTTPError GenericError where
  toErrorCode = \case
    InternalError _ -> "INTERNAL_ERROR"
    InvalidRequest _ -> "INVALID_REQUEST"
  toHttpCode = \case
    InternalError _ -> E500
    InvalidRequest _ -> E400

instance IsAPIError GenericError

data SearchRequestError
  = SearchRequestNotFound Text
  | SearchRequestDoesNotExist Text
  | SearchRequestExpired
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''SearchRequestError

instance IsBaseError SearchRequestError where
  toMessage = \case
    SearchRequestNotFound _ -> Just "Search request not found."
    SearchRequestDoesNotExist _ -> Just "Search request does not exist."
    _ -> Nothing

instance IsHTTPError SearchRequestError where
  toErrorCode = \case
    SearchRequestNotFound _ -> "SEARCH_REQUEST_NOT_FOUND"
    SearchRequestDoesNotExist _ -> "SEARCH_REQUEST_DOES_NOT_EXIST"
    SearchRequestExpired -> "SEARCH_REQUEST_EXPIRED"
  toHttpCode = \case
    SearchRequestNotFound _ -> E404
    SearchRequestDoesNotExist _ -> E400
    SearchRequestExpired -> E400

instance IsAPIError SearchRequestError

data QuoteError
  = QuoteNotFound Text
  | QuoteDoesNotExist Text
  | QuoteExpired Text
  | QuoteFieldNotPresent Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''QuoteError

instance IsBaseError QuoteError where
  toMessage = \case
    QuoteNotFound _ -> Just "Quote not found."
    QuoteDoesNotExist _ -> Just "Quote does not exist."
    QuoteExpired _ -> Just "Quote has already expired."
    QuoteFieldNotPresent field -> Just $ "Required field " <> field <> " is null for this quote."

instance IsHTTPError QuoteError where
  toErrorCode = \case
    QuoteNotFound _ -> "QUOTE_NOT_FOUND"
    QuoteDoesNotExist _ -> "QUOTE_DOES_NOT_EXIST"
    QuoteExpired _ -> "QUOTE_EXPIRED"
    QuoteFieldNotPresent _ -> "QUOTE_FIELD_NOT_PRESENT"
  toHttpCode = \case
    QuoteNotFound _ -> E404
    QuoteDoesNotExist _ -> E400
    QuoteExpired _ -> E400
    QuoteFieldNotPresent _ -> E500

instance IsAPIError QuoteError

data ShouldNotHappenError
  = ShouldNotHappen Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''ShouldNotHappenError

instance IsBaseError ShouldNotHappenError where
  toMessage = \case
    ShouldNotHappen txt -> Just $ "This shouldn't have happened -" <> show txt

instance IsHTTPError ShouldNotHappenError where
  toErrorCode = \case
    ShouldNotHappen _ -> "SHOULD_NOT_HAPPEN"
  toHttpCode = \case
    ShouldNotHappen _ -> E500

instance IsAPIError ShouldNotHappenError

data BookingError
  = BookingNotFound Text
  | BookingDoesNotExist Text
  | BookingFieldNotPresent Text
  | BookingForRiderNotFound Text
  | BookingInvalidStatus Text
  | BookingBppOrderIdNotFound
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''BookingError

instance IsBaseError BookingError where
  toMessage = \case
    BookingNotFound _ -> Just "Booking not found."
    BookingDoesNotExist _ -> Just "Booking does not exist."
    BookingFieldNotPresent field -> Just $ "Required field " <> field <> " is null for this booking."
    BookingForRiderNotFound _ -> Just "Booking not found for this rider."
    BookingInvalidStatus msg -> Just $ "Attempted to do some action in wrong booking status. " <> msg
    _ -> Nothing

instance IsHTTPError BookingError where
  toErrorCode = \case
    BookingNotFound _ -> "BOOKING_NOT_FOUND"
    BookingDoesNotExist _ -> "BOOKING_DOES_NOT_EXIST"
    BookingFieldNotPresent _ -> "BOOKING_FIELD_NOT_PRESENT"
    BookingForRiderNotFound _ -> "BOOKING_NOT_FOUND"
    BookingInvalidStatus _ -> "BOOKING_INVALID_STATUS"
    BookingBppOrderIdNotFound -> "BOOKING_BPP_ORDER_ID_NOT_FOUND"
  toHttpCode = \case
    BookingNotFound _ -> E404
    BookingDoesNotExist _ -> E400
    BookingFieldNotPresent _ -> E500
    BookingForRiderNotFound _ -> E400
    BookingInvalidStatus _ -> E400
    BookingBppOrderIdNotFound -> E500

instance IsAPIError BookingError

data RideError
  = RideNotFound Text
  | RideDoesNotExist Text
  | RideFieldNotPresent Text
  | RideWithBookingIdNotFound Text
  | RideForDriverNotFound Text
  | RideInvalidStatus Text
  | DriverNotAtPickupLocation Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''RideError

instance IsBaseError RideError where
  toMessage = \case
    RideNotFound _ -> Just "Ride not found."
    RideDoesNotExist _ -> Just "Ride does not exist."
    RideFieldNotPresent field -> Just $ "Required field " <> field <> " is null for this ride."
    RideWithBookingIdNotFound bookingId -> Just $ "Ride with booking id \"" <> show bookingId <> "\"not found. "
    RideForDriverNotFound _ -> Just "Ride not found for this driver."
    RideInvalidStatus msg -> Just $ "Attempted to do some action in wrong ride status. " <> msg
    DriverNotAtPickupLocation _ -> Just "You have not reached the pickup location."

instance IsHTTPError RideError where
  toErrorCode = \case
    RideNotFound _ -> "RIDE_NOT_FOUND"
    RideDoesNotExist _ -> "RIDE_DOES_NOT_EXIST"
    RideFieldNotPresent _ -> "RIDE_FIELD_NOT_PRESENT"
    RideWithBookingIdNotFound _ -> "RIDE_NOT_FOUND"
    RideForDriverNotFound _ -> "RIDE_NOT_FOUND"
    RideInvalidStatus _ -> "RIDE_INVALID_STATUS"
    DriverNotAtPickupLocation _ -> "DRIVER_NOT_AT_PICKUP_LOCATION"

  toHttpCode = \case
    RideNotFound _ -> E404
    RideDoesNotExist _ -> E400
    RideFieldNotPresent _ -> E500
    RideWithBookingIdNotFound _ -> E500
    RideForDriverNotFound _ -> E422
    RideInvalidStatus _ -> E400
    DriverNotAtPickupLocation _ -> E400

instance IsAPIError RideError

data DatabaseError
  = SQLRequestError Text Text
  | SQLResultError Text
  | DBUnknownError Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''DatabaseError

instance IsBaseError DatabaseError where
  toMessage = \case
    SQLRequestError sqlErr desc -> Just $ "SQL request error: " <> sqlErr <> ". Description: " <> desc
    SQLResultError msg -> Just msg
    DBUnknownError msg -> Just msg

instance IsHTTPError DatabaseError where
  toErrorCode = \case
    SQLRequestError _ _ -> "DB_SQL_REQUEST_ERROR"
    SQLResultError _ -> "DB_SQL_RESULT_ERROR"
    DBUnknownError _ -> "DB_UNKNOWN_ERROR"
  toHttpCode _ = E500

instance IsAPIError DatabaseError

data ContextError
  = UnsupportedCoreVer
  | InvalidDomain
  | InvalidCountry
  | InvalidAction
  deriving (Eq, Show)

instanceExceptionWithParent 'HTTPException ''ContextError

instance IsBaseError ContextError

instance IsHTTPError ContextError where
  toErrorCode UnsupportedCoreVer = "UNSUPPORTED_CORE_VERSION"
  toErrorCode InvalidDomain = "INVALID_DOMAIN"
  toErrorCode InvalidCountry = "INVALID_COUNTRY"
  toErrorCode InvalidAction = "INVALID_ACTION"
  toHttpCode _ = E400

instance IsAPIError ContextError

instance IsBecknAPIError ContextError where
  toType _ = CONTEXT_ERROR

externalAPICallErrorMessage :: BaseUrl -> ClientError -> Maybe Text
externalAPICallErrorMessage baseUrl clientErr =
  Just $
    "Failure in the external API call to "
      <> showBaseUrlText baseUrl
      <> ": "
      <> redactSecrets (show clientErr)

data ExternalAPICallError = ExternalAPICallError
  { errCode :: Maybe Text,
    baseUrl :: BaseUrl,
    clientError :: ClientError
  }
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''ExternalAPICallError

instance IsBaseError ExternalAPICallError where
  toMessage (ExternalAPICallError _ url err) = externalAPICallErrorMessage url err

instance IsHTTPError ExternalAPICallError where
  toErrorCode (ExternalAPICallError codeMb _ _) = fromMaybe "EXTERNAL_API_CALL_ERROR" codeMb

instance IsAPIError ExternalAPICallError

data HealthCheckError
  = ServiceUnavailable
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''HealthCheckError

instance IsBaseError HealthCheckError

instance IsHTTPError HealthCheckError where
  toErrorCode ServiceUnavailable = "SERVICE_UNAVAILABLE"
  toHttpCode ServiceUnavailable = E503

instance IsAPIError HealthCheckError

data ServerError
  = ServerUnavailable
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''ServerError

instance IsBaseError ServerError where
  toMessage ServerUnavailable = Just "Server is working, but is not available."

instance IsHTTPError ServerError where
  toErrorCode ServerUnavailable = "SERVER_UNAVAILABLE"
  toHttpCode ServerUnavailable = E503

instance IsAPIError ServerError

newtype RedisError
  = RedisError KVDBReply
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''RedisError

instance IsBaseError RedisError where
  toMessage = \case
    RedisError err -> Just $ show err

instance IsHTTPError RedisError where
  toErrorCode = \case
    RedisError _ -> "REDIS_ERROR"
  toHttpCode _ = E500

instance IsAPIError RedisError

data SMSError
  = SMSError SubmitSmsRes
  | SMSInvalidNumber
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''SMSError

instance IsBaseError SMSError where
  toMessage = \case
    SMSError err -> Just $ submitSmsResToText err
    _ -> Nothing

instance IsHTTPError SMSError where
  toErrorCode = \case
    SMSError _ -> "SMS_NOT_SENT"
    SMSInvalidNumber -> "SMS_INVALID_NUMBER"

  toHttpCode = \case
    SMSError _ -> E500
    SMSInvalidNumber -> E400

instance IsAPIError SMSError

data SpecialZoneError
  = OtpNotFoundForSpecialZoneBooking Text
  | BookingNotFoundForSpecialZoneOtp Text
  | SpecialZoneNotFound
  | PointNotFound
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''SpecialZoneError

instance IsBaseError SpecialZoneError where
  toMessage = \case
    OtpNotFoundForSpecialZoneBooking _ -> Just "No OTP found for this special zone booking."
    BookingNotFoundForSpecialZoneOtp otp -> Just $ "No booking found for special zone otp with \"" <> otp <> "\"otp"
    SpecialZoneNotFound -> Just "Special Zone not found."
    PointNotFound -> Just "Point not found."

instance IsHTTPError SpecialZoneError where
  toErrorCode = \case
    OtpNotFoundForSpecialZoneBooking _ -> "OTP_NOT_FOUND_FOR_SPECIAL_ZONE_BOOKING"
    BookingNotFoundForSpecialZoneOtp _ -> "BOOKING_NOT_FOUND_FOR_SPECIAL_ZONE_OTP"
    SpecialZoneNotFound -> "SPECIAL_ZONE_NOT_FOUND"
    PointNotFound -> "POINT_NOT_FOUND"

  toHttpCode = \case
    OtpNotFoundForSpecialZoneBooking _ -> E400
    BookingNotFoundForSpecialZoneOtp _ -> E400
    SpecialZoneNotFound -> E400
    PointNotFound -> E400

instance IsAPIError SpecialZoneError

data GoogleMapsCallError = GoogleMapsInvalidRequest | GoogleMapsCallError Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''GoogleMapsCallError

instance IsBaseError GoogleMapsCallError where
  toMessage = \case
    GoogleMapsInvalidRequest -> Just "Invalid request to Google Maps."
    GoogleMapsCallError googleErrorCode -> Just googleErrorCode

instance IsHTTPError GoogleMapsCallError where
  toErrorCode = \case
    GoogleMapsInvalidRequest -> "GOOGLE_MAPS_INVALID_REQUEST"
    GoogleMapsCallError _ -> "GOOGLE_MAPS_CALL_ERROR"
  toHttpCode = \case
    GoogleMapsInvalidRequest -> E400
    GoogleMapsCallError _ -> E500

instance IsAPIError GoogleMapsCallError

data GoogleTranslateCallError = GoogleTranslateInvalidRequest
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''GoogleTranslateCallError

instance IsBaseError GoogleTranslateCallError where
  toMessage GoogleTranslateInvalidRequest = Just "Invalid request to Google Translate."

instance IsHTTPError GoogleTranslateCallError where
  toErrorCode GoogleTranslateInvalidRequest = "GOOGLE_TRANSLATE_INVALID_REQUEST"
  toHttpCode GoogleTranslateInvalidRequest = E400

instance IsAPIError GoogleTranslateCallError

data GupShupError
  = GupShupInvalidRequest
  | GupShupNotConfigured
  | GupShupUserIdNotFound
  | GupShupInvalidPhoneNumber
  | GupShupUnauthorized
  | GupShupWrongMethodService
  | GupShupInterNationalPhoneNumber
  | GupShupTooManyRequests
  | GupShupUnknownServerError
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''GupShupError

instance IsBaseError GupShupError where
  toMessage = \case
    GupShupInvalidRequest -> Just "Invalid request to GupShup."
    GupShupNotConfigured -> Just "GupShup env variables aren't properly set."
    GupShupUserIdNotFound -> Just "GupShup Authentication Failed as userid X does not exist."
    GupShupInvalidPhoneNumber -> Just "The phone number XXXXX is not a valid phone number."
    GupShupUnauthorized -> Just "Authentication failed due to invalid userId or password."
    GupShupWrongMethodService -> Just "The method is not supported."
    GupShupInterNationalPhoneNumber -> Just "The INTERNATIONAL_PHONE service is disabled for you. Kindly get the service enabled before using this action"
    GupShupTooManyRequests -> Just "The phone number has already been marked as requested"
    GupShupUnknownServerError -> Just "An unknown exception has occurred. Please retry the request after some time."

instance IsHTTPError GupShupError where
  toErrorCode = \case
    GupShupNotConfigured -> "GUPSHUP_NOT_CONFIGURED"
    GupShupInvalidRequest -> "GUPSHUP_INVALID_REQUEST"
    GupShupUserIdNotFound -> "GUPSHUP_USER_NOT_FOUND"
    GupShupInvalidPhoneNumber -> "GUPSHUP_INVALID_PHONE_NUMBER"
    GupShupUnauthorized -> "GUPSHUP_AUTHENTICATION_FAILED"
    GupShupWrongMethodService -> "GUPSHUP_WRONG_METHOD_SERVICE"
    GupShupInterNationalPhoneNumber -> "GUPSHUP_INTERNATIONAL_PHONE_DISABLED"
    GupShupTooManyRequests -> "GUPSHUP_TOO_MANY_REQUEST_FOR_SAME"
    GupShupUnknownServerError -> "GUPSHUP_UNKNOWN_ERROR"

instance FromResponse GupShupError where
  fromResponse resp = case statusCode $ responseStatusCode resp of
    400 -> Just GupShupInvalidRequest
    _ -> Just GupShupNotConfigured

instance IsAPIError GupShupError

data KarixSmsError
  = KarixSmsInternalError -- -999
  | KarixSmsApiVersionInvalid -- -101
  | KarixSmsInvalidJSON -- -102
  | KarixSmsInvalidIP -- -105
  | KarixSmsAccountExpired -- -106
  | KarixSmsAccountInactive -- -107
  | KarixSmsAccountInvalidCredentials -- -108
  | KarixSmsEncryptionOptionInvalid -- -109
  | KarixSmsScheduleOptionDisable -- -110
  | KarixSmsScheduleInvalidTime -- -111
  | KarixSmsScheduleTimeBeyondBound -- -112
  | KarixSmsDestinationEmpty -- -113
  | KarixSmsDestinationInvalid -- -114
  | KarixSmsMessageEmpty -- -115
  | KarixSmsInvalidMsgType -- -116
  | KarixSmsPortInvalid -- -117
  | KarixSmsDLRTypeInvalid -- -118
  | KarixSmsExpiryMinutesInvalid -- -119
  | KarixSmsExpiryMinutesBeyondBound -- -120
  | KarixSmsCountryCodeInvalidAppend -- -121
  | KarixSmsUrlTrackInvalidOption -- -122
  | KarixSmsCustReferenceIdInvalid -- -123
  | KarixSmsCustReferenceIdInvalidLength -- -124
  | KarixSmsTraiBlockoutTime -- -125
  | KarixSmsScheduleTraiBlockoutTime -- -126
  | KarixSmsDcsInvalid -- -127
  | KarixSmsUdhiInvalid -- -128
  | KarixSmsSenderIdEmpty -- -129
  | KarixSmsInvalidSenderId -- -130
  | KarixSmsInvalidTemplateId -- -131
  | KarixSmsTemplateValuesEmpty -- -132
  | KarixSmsAccessViolation -- -142
  | KarixSmsEmptyReportingKey -- -143
  | KarixSmsInvalidBatchNumber -- -144
  | KarixSmsServerError
  | KarixSmsNotConfigured
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''KarixSmsError

instance IsBaseError KarixSmsError where
  toMessage = \case
    KarixSmsInternalError -> Just "Internal error."
    KarixSmsApiVersionInvalid -> Just "Invalid API version."
    KarixSmsInvalidJSON -> Just "Invalid JSON."
    KarixSmsInvalidIP -> Just "IP restricted."
    KarixSmsAccountExpired -> Just "Account expired."
    KarixSmsAccountInactive -> Just "Account deactivated."
    KarixSmsAccountInvalidCredentials -> Just "Invalid credentials."
    KarixSmsEncryptionOptionInvalid -> Just "Invalid encryption option."
    KarixSmsScheduleOptionDisable -> Just "Scheduling feature disabled."
    KarixSmsScheduleInvalidTime -> Just "Invalid schedule time."
    KarixSmsScheduleTimeBeyondBound -> Just "Schedule time is beyond the time bound."
    KarixSmsDestinationEmpty -> Just "Empty mobile number."
    KarixSmsDestinationInvalid -> Just "Invalid mobile number."
    KarixSmsMessageEmpty -> Just "Empty message content."
    KarixSmsInvalidMsgType -> Just "Invalid message type."
    KarixSmsPortInvalid -> Just "Invalid port."
    KarixSmsDLRTypeInvalid -> Just "Invalid DLR type."
    KarixSmsExpiryMinutesInvalid -> Just "Invalid expiry minutes."
    KarixSmsExpiryMinutesBeyondBound -> Just "Expiry time is beyond allowed bound."
    KarixSmsCountryCodeInvalidAppend -> Just "Invalid append country code option."
    KarixSmsUrlTrackInvalidOption -> Just "Invalid URL tracking option."
    KarixSmsCustReferenceIdInvalid -> Just "Invalid customer reference id."
    KarixSmsCustReferenceIdInvalidLength -> Just "Invalid customer reference id length."
    KarixSmsTraiBlockoutTime -> Just "Cannot send message in TRAI blockout time."
    KarixSmsScheduleTraiBlockoutTime -> Just "Cannot schedule message delivery in TRAI blockout time."
    KarixSmsDcsInvalid -> Just "Invalid DCS value."
    KarixSmsUdhiInvalid -> Just "Invalid UDHI."
    KarixSmsSenderIdEmpty -> Just "Empty senderId."
    KarixSmsInvalidSenderId -> Just "Invalid senderId."
    KarixSmsInvalidTemplateId -> Just "Invalid template id."
    KarixSmsTemplateValuesEmpty -> Just "Empty template values."
    KarixSmsAccessViolation -> Just "Access violation."
    KarixSmsEmptyReportingKey -> Just "Empty reporting key."
    KarixSmsInvalidBatchNumber -> Just "Invalid batch number."
    KarixSmsServerError -> Just "Internal server error at Karix."
    KarixSmsNotConfigured -> Just "Karix SMS env variables aren't properly set."

instance IsHTTPError KarixSmsError where
  toErrorCode = \case
    KarixSmsServerError -> "KARIX_SMS_INTERNAL_SERVER_ERROR"
    KarixSmsNotConfigured -> "KARIX_SMS_NOT_CONFIGURED"
    KarixSmsInternalError -> "KARIX_SMS_INTERNAL_ERROR"
    KarixSmsApiVersionInvalid -> "KARIX_SMS_API_VERSION_INVALID"
    KarixSmsInvalidJSON -> "KARIX_SMS_INVALID_JSON"
    KarixSmsInvalidIP -> "KARIX_SMS_IP_RESTRICTED"
    KarixSmsAccountExpired -> "KARIX_SMS_ACCOUNT_EXPIRED"
    KarixSmsAccountInactive -> "KARIX_SMS_ACCOUNT_INACTIVE"
    KarixSmsAccountInvalidCredentials -> "KARIX_SMS_ACCOUNT_INVALID_CREDENTIALS"
    KarixSmsEncryptionOptionInvalid -> "KARIX_SMS_ENCRYPTION_OPTION_INVALID"
    KarixSmsScheduleOptionDisable -> "KARIX_SMS_SCHEDULE_OPTION_DISABLE"
    KarixSmsScheduleInvalidTime -> "KARIX_SMS_SCHEDULE_INVALID_TIME"
    KarixSmsScheduleTimeBeyondBound -> "KARIX_SMS_SCHEDULE_TIME_BEYOND_TIME_BOUND"
    KarixSmsDestinationEmpty -> "KARIX_SMS_DESTINATION_EMPTY"
    KarixSmsDestinationInvalid -> "KARIX_SMS_DESTINATION_INVALID"
    KarixSmsMessageEmpty -> "KARIX_SMS_MESSAGE_EMPTY"
    KarixSmsInvalidMsgType -> "KARIX_SMS_INVALID_MSGTYPE"
    KarixSmsPortInvalid -> "KARIX_SMS_PORT_INVALID"
    KarixSmsDLRTypeInvalid -> "KARIX_SMS_DLRTYPE_INVALID"
    KarixSmsExpiryMinutesInvalid -> "KARIX_SMS_EXPIRY_MINUTES_INVALID"
    KarixSmsExpiryMinutesBeyondBound -> "KARIX_SMS_EXPIRY_MINUTES_BEYOND_TIME_BOUND"
    KarixSmsCountryCodeInvalidAppend -> "KARIX_SMS_COUNTRY_CODE_INVALID_APPEND"
    KarixSmsUrlTrackInvalidOption -> "KARIX_SMS_URLTRACK_INVALID_OPTION"
    KarixSmsCustReferenceIdInvalid -> "KARIX_SMS_CUST_REFERENCE_ID_INVALID"
    KarixSmsCustReferenceIdInvalidLength -> "KARIX_SMS_CUST_REFERENCE_ID_INVALID_LENGTH"
    KarixSmsTraiBlockoutTime -> "KARIX_SMS_TRAI_BLOCKOUT_TIME"
    KarixSmsScheduleTraiBlockoutTime -> "KARIX_SMS_SCHEDULE_TRAI_BLOCKOUT_TIME"
    KarixSmsDcsInvalid -> "KARIX_SMS_DCS_INVALID"
    KarixSmsUdhiInvalid -> "KARIX_SMS_UDHI_INVALID"
    KarixSmsSenderIdEmpty -> "KARIX_SMS_SENDER_ID_EMPTY"
    KarixSmsInvalidSenderId -> "KARIX_SMS_INVALID_SENDERID"
    KarixSmsInvalidTemplateId -> "KARIX_SMS_INVALID_TEMPLATEID"
    KarixSmsTemplateValuesEmpty -> "KARIX_SMS_TEMPLATE_VALUES_EMPTY"
    KarixSmsAccessViolation -> "KARIX_SMS_ACCESS_VIOLATION"
    KarixSmsEmptyReportingKey -> "KARIX_SMS_EMPTY_REPORTING_KEY"
    KarixSmsInvalidBatchNumber -> "KARIX_SMS_INVALID_BATCH_NUMBER"

instance FromResponse KarixSmsError where
  fromResponse resp =
    case statusCode $ responseStatusCode resp of
      -999 -> Just KarixSmsInternalError
      -101 -> Just KarixSmsApiVersionInvalid
      -102 -> Just KarixSmsInvalidJSON
      -105 -> Just KarixSmsInvalidIP
      -106 -> Just KarixSmsAccountExpired
      -107 -> Just KarixSmsAccountInactive
      -108 -> Just KarixSmsAccountInvalidCredentials
      -109 -> Just KarixSmsEncryptionOptionInvalid
      -110 -> Just KarixSmsScheduleOptionDisable
      -111 -> Just KarixSmsScheduleInvalidTime
      -112 -> Just KarixSmsScheduleTimeBeyondBound
      -113 -> Just KarixSmsDestinationEmpty
      -114 -> Just KarixSmsDestinationInvalid
      -115 -> Just KarixSmsMessageEmpty
      -116 -> Just KarixSmsInvalidMsgType
      -117 -> Just KarixSmsPortInvalid
      -118 -> Just KarixSmsDLRTypeInvalid
      -119 -> Just KarixSmsExpiryMinutesInvalid
      -120 -> Just KarixSmsExpiryMinutesBeyondBound
      -121 -> Just KarixSmsCountryCodeInvalidAppend
      -122 -> Just KarixSmsUrlTrackInvalidOption
      -123 -> Just KarixSmsCustReferenceIdInvalid
      -124 -> Just KarixSmsCustReferenceIdInvalidLength
      -125 -> Just KarixSmsTraiBlockoutTime
      -126 -> Just KarixSmsScheduleTraiBlockoutTime
      -127 -> Just KarixSmsDcsInvalid
      -128 -> Just KarixSmsUdhiInvalid
      -129 -> Just KarixSmsSenderIdEmpty
      -130 -> Just KarixSmsInvalidSenderId
      -131 -> Just KarixSmsInvalidTemplateId
      -132 -> Just KarixSmsTemplateValuesEmpty
      -142 -> Just KarixSmsAccessViolation
      -143 -> Just KarixSmsEmptyReportingKey
      -144 -> Just KarixSmsInvalidBatchNumber
      _ -> Nothing

instance IsAPIError KarixSmsError

data PinbixSmsError = PinbixSmsError
  { pinbixStatus :: Text,
    pinbixStatusCode :: Maybe Text,
    pinbixReason :: Maybe Text
  }
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''PinbixSmsError

instance IsBaseError PinbixSmsError where
  toMessage err = pinbixReason err <|> Just "Pinbix SMS request failed."

instance IsHTTPError PinbixSmsError where
  toErrorCode _ = "PINBIX_SMS_API_ERROR"

instance IsAPIError PinbixSmsError

data CerfSmsError = CerfSmsError
  { cerfCode :: Text,
    cerfDesc :: Maybe Text
  }
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''CerfSmsError

instance IsBaseError CerfSmsError where
  toMessage err = cerfDesc err <|> Just ("CERF SMS request failed with code " <> cerfCode err <> ".")

instance IsHTTPError CerfSmsError where
  toErrorCode _ = "CERF_SMS_API_ERROR"

instance IsAPIError CerfSmsError

data TwillioError
  = TwillioBadRequest
  | TwillioForbidden
  | TwillioAPIDoesNotExist
  | TwillioAccountNotActive
  | TwillioTrialAccountFound
  | TwillioConcurrencyLimitExceeded
  | TwillioInvalidURLFormat
  | TwillioInternalServerError
  | TwillioUnknownError
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''TwillioError

instance IsBaseError TwillioError where
  toMessage = \case
    TwillioBadRequest -> Just "Invalid request to Twillio."
    TwillioForbidden -> Just "Forbidden request to Twillio."
    TwillioAPIDoesNotExist -> Just "API does not exist in Twillio."
    TwillioAccountNotActive -> Just "Account is not active in Twillio."
    TwillioTrialAccountFound -> Just "Trial account found in Twillio."
    TwillioConcurrencyLimitExceeded -> Just "Concurrency limit exceeded in Twillio."
    TwillioInvalidURLFormat -> Just "Invalid URL format in Twillio."
    TwillioInternalServerError -> Just "Internal server error in Twillio."
    TwillioUnknownError -> Just "Unknown error in Twillio."

instance IsHTTPError TwillioError where
  toErrorCode = \case
    TwillioBadRequest -> "TWILLIO_BAD_REQUEST"
    TwillioForbidden -> "TWILLIO_FORBIDDEN"
    TwillioAPIDoesNotExist -> "TWILLIO_API_DOES_NOT_EXIST"
    TwillioAccountNotActive -> "TWILLIO_ACCOUNT_NOT_ACTIVE"
    TwillioTrialAccountFound -> "TWILLIO_TRIAL_ACCOUNT_FOUND"
    TwillioConcurrencyLimitExceeded -> "TWILLIO_CONCURRENCY_LIMIT_EXCEEDED"
    TwillioInvalidURLFormat -> "TWILLIO_INVALID_URL_FORMAT"
    TwillioInternalServerError -> "TWILLIO_INTERNAL_SERVER_ERROR"
    TwillioUnknownError -> "TWILLIO_UNKNOWN_ERROR"

instance FromResponse TwillioError where
  fromResponse resp = case statusCode $ responseStatusCode resp of
    400 -> Just TwillioBadRequest
    403 -> Just TwillioForbidden
    410 -> Just TwillioUnknownError
    404 -> Just TwillioAPIDoesNotExist
    10001 -> Just TwillioAccountNotActive
    10002 -> Just TwillioTrialAccountFound
    10004 -> Just TwillioConcurrencyLimitExceeded
    11100 -> Just TwillioInvalidURLFormat
    503 -> Just TwillioInternalServerError
    _ -> Just TwillioUnknownError

instance IsAPIError TwillioError

data XyneError
  = XyneBadRequest
  | XyneUnauthorized
  | XyneAccessForbidden
  | XyneNotFound
  | XyneInternalServerError
  | XyneUnknownError
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''XyneError

instance IsBaseError XyneError where
  toMessage = \case
    XyneBadRequest -> Just "Invalid request to Xyne."
    XyneUnauthorized -> Just "Xyne rejected the app JWT — token missing or expired."
    XyneAccessForbidden -> Just "Xyne denied access — check the app JWT's tickets:read permission."
    XyneNotFound -> Just "Requested resource does not exist in Xyne."
    XyneInternalServerError -> Just "Internal server error in Xyne."
    XyneUnknownError -> Just "Unknown error in Xyne."

instance IsHTTPError XyneError where
  toErrorCode = \case
    XyneBadRequest -> "XYNE_BAD_REQUEST"
    XyneUnauthorized -> "XYNE_UNAUTHORIZED"
    XyneAccessForbidden -> "XYNE_ACCESS_FORBIDDEN"
    XyneNotFound -> "XYNE_NOT_FOUND"
    XyneInternalServerError -> "XYNE_INTERNAL_SERVER_ERROR"
    XyneUnknownError -> "XYNE_UNKNOWN_ERROR"

instance FromResponse XyneError where
  fromResponse resp = case statusCode $ responseStatusCode resp of
    400 -> Just XyneBadRequest
    401 -> Just XyneUnauthorized
    403 -> Just XyneAccessForbidden
    404 -> Just XyneNotFound
    500 -> Just XyneInternalServerError
    503 -> Just XyneInternalServerError
    _ -> Just XyneUnknownError

instance IsAPIError XyneError

newtype AgencyDisabled
  = AgencyDisabled Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''AgencyDisabled

instance IsBaseError AgencyDisabled where
  toMessage (AgencyDisabled _) = Just "Agency is disabled."

instance IsHTTPError AgencyDisabled where
  toErrorCode (AgencyDisabled _) = "AGENCY_DISABLED"
  toHttpCode (AgencyDisabled _) = E403

instance IsAPIError AgencyDisabled

data ExotelError
  = ExotelNotConfigured
  | ExotelBadRequest
  | ExotelUnauthorized
  | ExitelPaymentRequired
  | ExotelAccessDenied
  | ExotelNotFound
  | ExotelConflict
  | ExotelTooManyRequests
  | ExotelServerError
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''ExotelError

instance FromResponse ExotelError where
  fromResponse resp = case statusCode $ responseStatusCode resp of
    400 -> Just ExotelBadRequest
    401 -> Just ExotelUnauthorized
    402 -> Just ExitelPaymentRequired
    403 -> Just ExotelAccessDenied
    404 -> Just ExotelNotFound
    409 -> Just ExotelConflict
    429 -> Just ExotelTooManyRequests
    _ -> Just ExotelServerError

instance IsBaseError ExotelError where
  toMessage = \case
    ExotelNotConfigured -> Just "Exotel env variables aren't properly set."
    ExotelBadRequest -> Just "Something in your header or request body was malformed."
    ExotelUnauthorized -> Just "Necessary credentials were either missing or invalid."
    ExitelPaymentRequired -> Just "The action is not available on your plan, or you have exceeded usage limits for your current plan."
    ExotelAccessDenied -> Just "Your credentials are valid, but you don’t have access to the requested resource."
    ExotelNotFound -> Just "The object you’re requesting doesn’t exist."
    ExotelConflict -> Just "You might be trying to update the same resource concurrently."
    ExotelTooManyRequests -> Just "You are calling our APIs more frequently than we allow."
    ExotelServerError -> Just "Something went wrong on our end. Please try again."

instance IsHTTPError ExotelError where
  toErrorCode = \case
    ExotelNotConfigured -> "EXOTEL_NOT_CONFIGURED"
    ExotelBadRequest -> "EXOTEL_BAD_REQUEST"
    ExotelUnauthorized -> "EXOTEL_UNAUTHORIZED"
    ExitelPaymentRequired -> "EXOTEL_PAYMENT_REQUIRED"
    ExotelAccessDenied -> "EXOTEL_ACCESS_DENIED"
    ExotelNotFound -> "EXOTEL_NOT_FOUND"
    ExotelConflict -> "EXOTEL_CONFLICT"
    ExotelTooManyRequests -> "EXOTEL_TOO_MANY_REQUESTS"
    ExotelServerError -> "EXOTEL_SERVER_ERROR"

instance IsAPIError ExotelError

data OzonetelError
  = OzonetelNotConfigured
  | OzonetelBadRequest
  | OzonetelUnauthorized
  | OzonetelPaymentRequired
  | OzonetelAccessDenied
  | OzonetelNotFound
  | OzonetelConflict
  | OzonetelTooManyRequests
  | OzonetelServerError
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''OzonetelError

instance FromResponse OzonetelError where
  fromResponse resp = case statusCode $ responseStatusCode resp of
    400 -> Just OzonetelBadRequest
    401 -> Just OzonetelUnauthorized
    402 -> Just OzonetelPaymentRequired
    403 -> Just OzonetelAccessDenied
    404 -> Just OzonetelNotFound
    409 -> Just OzonetelConflict
    429 -> Just OzonetelTooManyRequests
    _ -> Just OzonetelServerError

instance IsBaseError OzonetelError where
  toMessage = \case
    OzonetelNotConfigured -> Just "Ozonetel env variables aren't properly set."
    OzonetelBadRequest -> Just "Something in your header or request body was malformed."
    OzonetelUnauthorized -> Just "Necessary credentials were either missing or invalid."
    OzonetelPaymentRequired -> Just "The action is not available on your plan, or you have exceeded usage limits for your current plan."
    OzonetelAccessDenied -> Just "Your credentials are valid, but you don't have access to the requested resource."
    OzonetelNotFound -> Just "The object you're requesting doesn't exist."
    OzonetelConflict -> Just "You might be trying to update the same resource concurrently."
    OzonetelTooManyRequests -> Just "You are calling our APIs more frequently than we allow."
    OzonetelServerError -> Just "Something went wrong on our end. Please try again."

instance IsHTTPError OzonetelError where
  toErrorCode = \case
    OzonetelNotConfigured -> "OZONETEL_NOT_CONFIGURED"
    OzonetelBadRequest -> "OZONETEL_BAD_REQUEST"
    OzonetelUnauthorized -> "OZONETEL_UNAUTHORIZED"
    OzonetelPaymentRequired -> "OZONETEL_PAYMENT_REQUIRED"
    OzonetelAccessDenied -> "OZONETEL_ACCESS_DENIED"
    OzonetelNotFound -> "OZONETEL_NOT_FOUND"
    OzonetelConflict -> "OZONETEL_CONFLICT"
    OzonetelTooManyRequests -> "OZONETEL_TOO_MANY_REQUESTS"
    OzonetelServerError -> "OZONETEL_SERVER_ERROR"
  toHttpCode = \case
    OzonetelNotConfigured -> E500
    OzonetelBadRequest -> E400
    OzonetelUnauthorized -> E401
    OzonetelPaymentRequired -> E402
    OzonetelAccessDenied -> E403
    OzonetelNotFound -> E404
    OzonetelConflict -> E409
    OzonetelTooManyRequests -> E429
    OzonetelServerError -> E500

instance IsAPIError OzonetelError

data KafkaError
  = KafkaUnableToBuildTools Kafka.KafkaError
  | KafkaUnableToReleaseTools Kafka.KafkaError
  | KafkaUnableToProduceMessage Kafka.KafkaError
  | KafkaUnableToConsumeMessage Kafka.KafkaError
  | KafkaUnableToParseValue
  | KafkaTopicIsEmptyString
  deriving (Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''KafkaError

instance IsBaseError KafkaError where
  toMessage = \case
    KafkaUnableToBuildTools err -> Just $ "Attemption to build Kafka tools ended with error: " <> show err
    KafkaUnableToReleaseTools err -> Just $ "Attemption to release Kafka tools ended with error: " <> show err
    KafkaUnableToProduceMessage err -> Just $ "Attemption to produce message ended with error: " <> show err
    KafkaUnableToConsumeMessage err -> Just $ "Attemption to consume message ended with error: " <> show err
    KafkaUnableToParseValue -> Just "Unable to parse value of received message."
    KafkaTopicIsEmptyString -> Just "Kafka topic is empty string."

instance IsHTTPError KafkaError where
  toErrorCode = \case
    KafkaUnableToBuildTools _ -> "KAFKA_UNABLE_TO_BUILD_TOOLS"
    KafkaUnableToReleaseTools _ -> "KAFKA_UNABLE_TO_RELEASE_TOOLS"
    KafkaUnableToProduceMessage _ -> "KAFKA_UNABLE_TO_PRODUCE_MESSAGE"
    KafkaUnableToConsumeMessage _ -> "KAFKA_UNABLE_TO_CONSUME_MESSAGE"
    KafkaUnableToParseValue -> "KAFKA_UNABLE_TO_PARSE_VALUE"
    KafkaTopicIsEmptyString -> "KAFKA_TOPIC_IS_EMPTY_STRING"

instance IsAPIError KafkaError

data CallStatusError
  = CallStatusDoesNotExist
  | CallStatusFieldNotPresent Text
  | CallIDDoesNotExist Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''CallStatusError

instance IsBaseError CallStatusError where
  toMessage CallStatusDoesNotExist = Just "No call callback received yet."
  toMessage (CallStatusFieldNotPresent field) = Just $ "Required field " <> field <> " is null for this call."
  toMessage (CallIDDoesNotExist _) = Just "Call does not exist."

instance IsHTTPError CallStatusError where
  toErrorCode CallStatusDoesNotExist = "CALL_DOES_NOT_EXIST"
  toErrorCode (CallStatusFieldNotPresent _) = "CALL_FIELD_NOT_PRESENT"
  toErrorCode (CallIDDoesNotExist _) = "CALL_ID_DOES_NOT_EXIST"
  toHttpCode CallStatusDoesNotExist = E400
  toHttpCode (CallStatusFieldNotPresent _) = E500
  toHttpCode (CallIDDoesNotExist _) = E400

instance IsAPIError CallStatusError

data ServiceabilityError
  = RideNotServiceable
  | RideNotServiceableInState Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''ServiceabilityError

instance IsBaseError ServiceabilityError where
  toMessage RideNotServiceable = Just "Requested ride is not serviceable due to georestrictions."
  toMessage (RideNotServiceableInState state_) = Just ("Selected state " <> state_ <> " is not serviceable since it does not fall within the state boundary.")

instance IsHTTPError ServiceabilityError where
  toErrorCode = \case
    RideNotServiceable -> "RIDE_NOT_SERVICEABLE"
    RideNotServiceableInState _ -> "RIDE_NOT_SERVICEABLE_IN_STATE"
  toHttpCode = \case
    RideNotServiceable -> E400
    RideNotServiceableInState _ -> E400

instance IsAPIError ServiceabilityError

data IdfyCallError
  = IdfyBadRequest
  | IdfyUnauthorized
  | IdfyAccessDenied
  | IdfyNotFound
  | IdfySizeLimit
  | IdfyUnprocessableEntity
  | IdfyTooManyRequests
  | IdfyServerError
  | IdfyCallError Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''IdfyCallError

instance FromResponse IdfyCallError where
  fromResponse resp = case statusCode $ responseStatusCode resp of
    400 -> Just IdfyBadRequest
    401 -> Just IdfyUnauthorized
    402 -> Just IdfyAccessDenied
    404 -> Just IdfyNotFound
    413 -> Just IdfySizeLimit
    422 -> Just IdfyUnprocessableEntity
    429 -> Just IdfyTooManyRequests
    _ -> Just IdfyServerError

instance IsBaseError IdfyCallError where
  toMessage = \case
    IdfyBadRequest -> Just "Something in your header or request body was malformed."
    IdfyUnauthorized -> Just "Necessary credentials were either missing or invalid."
    IdfyAccessDenied -> Just "Your credentials are valid, but you don’t have access to the requested resource."
    IdfyNotFound -> Just "The object you’re requesting doesn’t exist."
    IdfySizeLimit -> Just "You might be trying to update the same resource concurrently."
    IdfyUnprocessableEntity -> Just "Unprocessable Entity"
    IdfyTooManyRequests -> Just "You are calling our APIs more frequently than we allow."
    IdfyServerError -> Just "Something went wrong on our end. Please try again."
    IdfyCallError googleErrorCode -> Just googleErrorCode

instance IsHTTPError IdfyCallError where
  toErrorCode = \case
    IdfyBadRequest -> "IDFY_BAD_REQUEST"
    IdfyUnauthorized -> "IDFY_UNAUTHORIZED"
    IdfyAccessDenied -> "IDFY_ACCESS_DENIED"
    IdfyNotFound -> "IDFY_NOT_FOUND"
    IdfySizeLimit -> "IDFY_CONFLICT"
    IdfyTooManyRequests -> "IDFY_TOO_MANY_REQUESTS"
    IdfyServerError -> "IDFY_SERVER_ERROR"
    IdfyCallError _ -> "IDFY_CALL_ERROR"
    IdfyUnprocessableEntity -> "IDFY_UNPROCESSABLE_ENTITY"

instance IsAPIError IdfyCallError

data VersionError = VersionUnexpectedVersion Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''VersionError

instance IsBaseError VersionError where
  toMessage (VersionUnexpectedVersion err) = Just $ "Version can't be read. " <> err

instance IsHTTPError VersionError where
  toErrorCode (VersionUnexpectedVersion _) = "UNEXPECTED_VERSION"
  toHttpCode (VersionUnexpectedVersion _) = E400

instance IsAPIError VersionError

data MMIError
  = MMINotConfigured
  | MMIBadRequest
  | MMIUnauthorized
  | MMIForbidden
  | MMIServerError
  | MMIUnderMaintenance
  | MMIDBConnectionError
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''MMIError

instance FromResponse MMIError where
  fromResponse resp = case statusCode $ responseStatusCode resp of
    400 -> Just MMIBadRequest
    401 -> Just MMIUnauthorized
    403 -> Just MMIForbidden
    503 -> Just MMIUnderMaintenance
    204 -> Just MMIDBConnectionError
    _ -> Just MMIServerError

instance IsBaseError MMIError where
  toMessage = \case
    MMINotConfigured -> Just "MMI env variables aren't properly set."
    MMIBadRequest -> Just "Bad request; User made an error while creating a valid request."
    MMIUnauthorized -> Just "Unauthorized, either clientID doesn’t exist or an invalid clientSecret is provided."
    MMIForbidden -> Just "Forbidden."
    MMIUnderMaintenance -> Just "Maintenance break."
    MMIDBConnectionError -> Just "DB Connection error"
    MMIServerError -> Just "Something went wrong."

instance IsHTTPError MMIError where
  toErrorCode = \case
    MMINotConfigured -> "MMI_NOT_CONFIGURED"
    MMIBadRequest -> "MMI_BAD_REQUEST"
    MMIUnauthorized -> "MMI_UNAUTHORIZED"
    MMIForbidden -> "MMI_FORBIDDEN"
    MMIUnderMaintenance -> "MMI_UNDER_MAINTENANCE"
    MMIDBConnectionError -> "MMIDBConnectionError"
    MMIServerError -> "MMI_SERVER_ERROR"

instance IsAPIError MMIError

data MerchantMessageError
  = MerchantMessageNotFound Text Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''MerchantMessageError

instance IsBaseError MerchantMessageError where
  toMessage = \case
    MerchantMessageNotFound merchantOperatingCityId messageKey -> Just $ "MerchantMessage with merchantOperatingCityId \"" <> show merchantOperatingCityId <> " and message key" <> show messageKey <> "\" not found. "

instance IsHTTPError MerchantMessageError where
  toErrorCode = \case
    MerchantMessageNotFound _ _ -> "MERCHANT_MESSAGE_NOT_FOUND"
  toHttpCode = \case
    MerchantMessageNotFound _ _ -> E500

instance IsAPIError MerchantMessageError

newtype SosError = SosIdDoesNotExist Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''SosError

instance IsBaseError SosError where
  toMessage (SosIdDoesNotExist _) = Just "SOS not found."

instance IsHTTPError SosError where
  toErrorCode _ = "SOS_ID_DOES_NOT_EXITS"
  toHttpCode _ = E400

instance IsAPIError SosError

data PaymentOrderError
  = PaymentOrderNotFound Text
  | PaymentOrderDoesNotExist Text
  | PayoutOrderAlreadyExists Text
  | PayoutOrderDoesNotExist Text
  | PayoutOrderNotFound Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''PaymentOrderError

instance IsBaseError PaymentOrderError where
  toMessage = \case
    PaymentOrderNotFound _ -> Just "Payment order not found."
    PaymentOrderDoesNotExist _ -> Just "Payment order does not exist."
    PayoutOrderAlreadyExists _ -> Just "Payout order already exists."
    PayoutOrderDoesNotExist _ -> Just "Payout order does not exist."
    PayoutOrderNotFound orderId -> Just $ "Payout order with orderId \"" <> show orderId <> "\" not found."

instance IsHTTPError PaymentOrderError where
  toErrorCode = \case
    PaymentOrderNotFound _ -> "PAYMENT_ORDER_NOT_FOUND"
    PayoutOrderAlreadyExists _ -> "PAYOUT_ORDER_ALREADY_EXISTS"
    PayoutOrderDoesNotExist _ -> "PAYOUT_ORDER_DOES_NOT_EXIST"
    PayoutOrderNotFound _ -> "PAYOUT_ORDER_NOT_FOUND"
    PaymentOrderDoesNotExist _ -> "PAYMENT_ORDER_DOES_NOT_EXIST"

  toHttpCode = \case
    PaymentOrderNotFound _ -> E404
    PayoutOrderAlreadyExists _ -> E400
    PayoutOrderDoesNotExist _ -> E400
    PayoutOrderNotFound _ -> E500
    PaymentOrderDoesNotExist _ -> E400

instance IsAPIError PaymentOrderError

newtype PayoutNotSentError = PayoutNotSent Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''PayoutNotSentError

instance IsBaseError PayoutNotSentError where
  toMessage (PayoutNotSent reason) = Just $ "Payout not sent: " <> reason

instance IsHTTPError PayoutNotSentError where
  toErrorCode _ = "PAYOUT_NOT_SENT"
  toHttpCode _ = E400

instance IsAPIError PayoutNotSentError

data DriverFeeError
  = DriverFeeNotFound Text
  | DriverFeeAlreadySettled Text
  | DriverFeeNotInUse Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''DriverFeeError

instance IsBaseError DriverFeeError where
  toMessage = \case
    DriverFeeNotFound driverFeeId -> Just $ "DriverFee with id \"" <> show driverFeeId <> "\"not found. "
    DriverFeeAlreadySettled _ -> Just "Driver fee is already settled."
    DriverFeeNotInUse _ -> Just "Driver fee is either ongoing or inactive."

instance IsHTTPError DriverFeeError where
  toErrorCode = \case
    DriverFeeNotFound _ -> "DRIVER_FEE_NOT_FOUND"
    DriverFeeAlreadySettled _ -> "DRIVER_FEE_ALREADY_SETTLED"
    DriverFeeNotInUse _ -> "DRIVER_FEE_NOT_ACTIVE"

  toHttpCode = \case
    DriverFeeNotFound _ -> E500
    DriverFeeAlreadySettled _ -> E400
    DriverFeeNotInUse _ -> E400

instance IsAPIError DriverFeeError

newtype TicketError
  = TicketDoesNotExist Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''TicketError

instance IsBaseError TicketError where
  toMessage = \case
    TicketDoesNotExist _ -> Just "Ticket does not exist."

instance IsHTTPError TicketError where
  toErrorCode = \case
    TicketDoesNotExist _ -> "TICKET_DOES_NOT_EXIST"
  toHttpCode = \case
    TicketDoesNotExist _ -> E400

instance IsAPIError TicketError

data OsrmError
  = FailedToCallOsrmRouteAPI Text
  | FailedToCallOsrmTableAPI Text
  | FailedToCallOsrmMatchAPI Text
  | FailedToCallOsrmNearestAPI Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''OsrmError

instance IsBaseError OsrmError where
  toMessage = \case
    FailedToCallOsrmRouteAPI err -> Just $ "Failed to call osrm route API: " <> err
    FailedToCallOsrmTableAPI err -> Just $ "Failed to call osrm table API: " <> err
    FailedToCallOsrmMatchAPI err -> Just $ "Failed to call orsm match API: " <> err
    FailedToCallOsrmNearestAPI err -> Just $ "Failed to call osrm nearest API: " <> err

instance IsHTTPError OsrmError where
  toErrorCode = \case
    FailedToCallOsrmRouteAPI _ -> "FAILED_TO_CALL_OSRM_ROUTE_API"
    FailedToCallOsrmTableAPI _ -> "FAILED_TO_CALL_OSRM_TABLE_API"
    FailedToCallOsrmMatchAPI _ -> "FAILED_TO_CALL_OSRM_MATCH_API"
    FailedToCallOsrmNearestAPI _ -> "FAILED_TO_CALL_OSRM_NEAREST_API"
  toHttpCode = \case
    FailedToCallOsrmRouteAPI _ -> E400
    FailedToCallOsrmTableAPI _ -> E400
    FailedToCallOsrmMatchAPI _ -> E400
    FailedToCallOsrmNearestAPI _ -> E400

instance IsAPIError OsrmError

data EditLocationError
  = PickupOrDropLocationNotFound
  | EditPickupLocationNotServiceable
  | DriverAboutToReachAtInitialPickup Text
  | EditLocationAttemptsExhausted
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''EditLocationError

instance IsBaseError EditLocationError where
  toMessage = \case
    PickupOrDropLocationNotFound -> Just "Both pickup and/or drop location not found. Any one of them must be passed"
    EditPickupLocationNotServiceable -> Just "Editing Pickup Locaton is not serviceable due as the requested location in not within the allowed pickup location distance threshold"
    DriverAboutToReachAtInitialPickup x -> Just $ "Driver is \"" <> show x <> "\" meters away from your initial pickup location so editing pickup location is not possible"
    EditLocationAttemptsExhausted -> Just "Number of attempts for editing location have exhausted"

instance IsHTTPError EditLocationError where
  toErrorCode = \case
    PickupOrDropLocationNotFound -> "PICKUP_OR_DROP_LOCATION_NOT_FOUND"
    EditPickupLocationNotServiceable -> "EDIT_PICKUP_LOCATION_NOT_SERVICEABLE"
    DriverAboutToReachAtInitialPickup _ -> "DRIVER_ABOUT_TO_REACH_AT_INITIAL_PICKUP"
    EditLocationAttemptsExhausted -> "EDIT_LOCATION_ATTEMPTS_EXHAUSTED"

  toHttpCode = \case
    PickupOrDropLocationNotFound -> E400
    EditPickupLocationNotServiceable -> E400
    DriverAboutToReachAtInitialPickup _ -> E400
    EditLocationAttemptsExhausted -> E400

instance IsAPIError EditLocationError

data NextBillionError
  = FailedToCallNextBillionRouteAPI Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''NextBillionError

instance IsBaseError NextBillionError where
  toMessage = \case
    FailedToCallNextBillionRouteAPI err -> Just $ "Failed to call next billion route API: " <> err

instance IsHTTPError NextBillionError where
  toErrorCode = \case
    FailedToCallNextBillionRouteAPI _ -> "FAILED_TO_CALL_NEXT_BILLION_ROUTE_API"
  toHttpCode = \case
    FailedToCallNextBillionRouteAPI _ -> E400

instance IsAPIError NextBillionError

data RideRelatedNotificationError
  = RideRelatedNotificationConfigNotFound Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''RideRelatedNotificationError

instance IsBaseError RideRelatedNotificationError where
  toMessage (RideRelatedNotificationConfigNotFound merchantOperatingCityId) = Just $ "RideRelatedNotification with merchantOperatingCityId \"" <> show merchantOperatingCityId <> "\" not found."

instance IsHTTPError RideRelatedNotificationError where
  toErrorCode = \case
    RideRelatedNotificationConfigNotFound _ -> "RIDE_RELATED_NOTIFICATION_CONFIG_NOT_FOUND"
  toHttpCode = \case
    RideRelatedNotificationConfigNotFound _ -> E500

instance IsAPIError RideRelatedNotificationError

data MerchantPNError
  = MerchantPNNotFound Text Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''MerchantPNError

instance IsBaseError MerchantPNError where
  toMessage = \case
    MerchantPNNotFound merchantOperatingCityId messageKey -> Just $ "MerchantPushNotification with merchantOperatingCityId \"" <> show merchantOperatingCityId <> " and message key" <> show messageKey <> "\" not found. "

instance IsHTTPError MerchantPNError where
  toErrorCode = \case
    MerchantPNNotFound _ _ -> "MERCHANT_PN_NOT_FOUND"
  toHttpCode = \case
    MerchantPNNotFound _ _ -> E500

instance IsAPIError MerchantPNError

data PayoutConfigError
  = PayoutConfigNotFound Text Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''PayoutConfigError

instance IsBaseError PayoutConfigError where
  toMessage = \case
    PayoutConfigNotFound merchantOperatingCityId vehicleCategory -> Just $ "Payout for merchantOperatingCityId \"" <> show merchantOperatingCityId <> " and Vehicle category " <> show vehicleCategory <> "\" not found. "

instance IsHTTPError PayoutConfigError where
  toErrorCode = \case
    PayoutConfigNotFound _ _ -> "PAYOUT_CONFIG_NOT_FOUND"
  toHttpCode = \case
    PayoutConfigNotFound _ _ -> E500

instance IsAPIError PayoutConfigError

data CallFeedbackError
  = CallFeedbackOptionsDoesNotExist Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''CallFeedbackError

instance IsBaseError CallFeedbackError where
  toMessage (CallFeedbackOptionsDoesNotExist _) = Just "No call feedback options found."

instance IsHTTPError CallFeedbackError where
  toErrorCode = \case
    CallFeedbackOptionsDoesNotExist _ -> "CALL_FEEDBACK_OPTIONS_DOES_NOT_EXIST"
  toHttpCode = \case
    CallFeedbackOptionsDoesNotExist _ -> E400

instance IsAPIError CallFeedbackError

data ClickToCallError
  = ClickToCallNotConfigured
  | ClickToCallBadRequest
  | ClickToCallUnauthorized
  | ClickToCallPaymentRequired
  | ClickToCallAccessDenied
  | ClickToCallNotFound
  | ClickToCallConflict
  | ClickToCallTooManyRequests
  | ClickToCallServerError
  | ClickToCallGenericError Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''ClickToCallError

instance FromResponse ClickToCallError where
  fromResponse resp = case statusCode $ responseStatusCode resp of
    400 -> Just ClickToCallBadRequest
    401 -> Just ClickToCallUnauthorized
    402 -> Just ClickToCallPaymentRequired
    403 -> Just ClickToCallAccessDenied
    404 -> Just ClickToCallNotFound
    409 -> Just ClickToCallConflict
    429 -> Just ClickToCallTooManyRequests
    500 -> Just ClickToCallServerError
    _ -> Just (ClickToCallGenericError ("Unexpected status code: " <> T.pack (show $ statusCode $ responseStatusCode resp)))

instance IsBaseError ClickToCallError where
  toMessage = \case
    ClickToCallNotConfigured -> Just "Tata ClickToCall env variables aren't properly set."
    ClickToCallBadRequest -> Just "Something in your header or request body was malformed."
    ClickToCallUnauthorized -> Just "Necessary credentials were either missing or invalid."
    ClickToCallPaymentRequired -> Just "The action is not available on your plan, or you have exceeded usage limits for your current plan."
    ClickToCallAccessDenied -> Just "Your credentials are valid, but you don't have access to the requested resource."
    ClickToCallNotFound -> Just "The object you're requesting doesn't exist."
    ClickToCallConflict -> Just "You might be trying to update the same resource concurrently."
    ClickToCallTooManyRequests -> Just "You are calling our APIs more frequently than we allow."
    ClickToCallServerError -> Just "Something went wrong on our end. Please try again."
    ClickToCallGenericError msg -> Just ("ClickToCall encountered an unexpected error: " <> msg)

instance IsHTTPError ClickToCallError where
  toErrorCode = \case
    ClickToCallNotConfigured -> "CLICKTOCALL_NOT_CONFIGURED"
    ClickToCallBadRequest -> "CLICKTOCALL_BAD_REQUEST"
    ClickToCallUnauthorized -> "CLICKTOCALL_UNAUTHORIZED"
    ClickToCallPaymentRequired -> "CLICKTOCALL_PAYMENT_REQUIRED"
    ClickToCallAccessDenied -> "CLICKTOCALL_ACCESS_DENIED"
    ClickToCallNotFound -> "CLICKTOCALL_NOT_FOUND"
    ClickToCallConflict -> "CLICKTOCALL_CONFLICT"
    ClickToCallTooManyRequests -> "CLICKTOCALL_TOO_MANY_REQUESTS"
    ClickToCallServerError -> "CLICKTOCALL_SERVER_ERROR"
    ClickToCallGenericError msg -> "CLICKTOCALL_GENERIC_ERROR: " <> msg

instance IsAPIError ClickToCallError

data DigoEngageError
  = DigoEngageInvalidRequest
  | DigoEngageNotConfigured
  | DigoEngageUserIdNotFound
  | DigoEngageInvalidPhoneNumber
  | DigoEngageUnauthorized
  | DigoEngageWrongMethodService
  | DigoEngageInterNationalPhoneNumber
  | DigoEngageTooManyRequests
  | DigoEngageUnknownServerError
  | DigoEngageValidationError Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''DigoEngageError

instance IsBaseError DigoEngageError where
  toMessage = \case
    DigoEngageInvalidRequest -> Just "Invalid request to DigoEngage."
    DigoEngageNotConfigured -> Just "DigoEngage env variables aren't properly set."
    DigoEngageUserIdNotFound -> Just "DigoEngage Authentication Failed as userid X does not exist."
    DigoEngageInvalidPhoneNumber -> Just "The phone number XXXXX is not a valid phone number."
    DigoEngageUnauthorized -> Just "Authentication failed due to invalid userId or password."
    DigoEngageWrongMethodService -> Just "The method is not supported."
    DigoEngageInterNationalPhoneNumber -> Just "The INTERNATIONAL_PHONE service is disabled for you. Kindly get the service enabled before using this action"
    DigoEngageTooManyRequests -> Just "The phone number has already been marked as requested"
    DigoEngageUnknownServerError -> Just "An unknown exception has occurred. Please retry the request after some time."
    DigoEngageValidationError msg -> Just ("Error: " <> msg)

instance IsHTTPError DigoEngageError where
  toErrorCode = \case
    DigoEngageNotConfigured -> "DIGOENGAGE_NOT_CONFIGURED"
    DigoEngageInvalidRequest -> "DIGOENGAGE_INVALID_REQUEST"
    DigoEngageUserIdNotFound -> "DIGOENGAGE_USER_NOT_FOUND"
    DigoEngageInvalidPhoneNumber -> "DIGOENGAGE_INVALID_PHONE_NUMBER"
    DigoEngageUnauthorized -> "DIGOENGAGE_AUTHENTICATION_FAILED"
    DigoEngageWrongMethodService -> "DIGOENGAGE_WRONG_METHOD_SERVICE"
    DigoEngageInterNationalPhoneNumber -> "DIGOENGAGE_INTERNATIONAL_PHONE_DISABLED"
    DigoEngageTooManyRequests -> "DIGOENGAGE_TOO_MANY_REQUEST_FOR_SAME"
    DigoEngageUnknownServerError -> "DIGOENGAGE_UNKNOWN_ERROR"
    DigoEngageValidationError msg -> "DIGOENGAGE_ERROR: " <> msg

instance FromResponse DigoEngageError where
  fromResponse resp = case statusCode $ responseStatusCode resp of
    400 -> Just DigoEngageInvalidRequest
    401 -> Just DigoEngageUnauthorized
    500 -> Just DigoEngageUnknownServerError
    404 -> Just DigoEngageUserIdNotFound
    _ -> Just DigoEngageNotConfigured

instance IsAPIError DigoEngageError

data KaleyraSmsError
  = KaleyraInvalidRequest
  | KaleyraNotConfigured
  | KaleyraUnauthorized
  | KaleyraUnknownServerError Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''KaleyraSmsError

instance IsBaseError KaleyraSmsError where
  toMessage = \case
    KaleyraInvalidRequest -> Just "Invalid request to Kaleyra SMS API."
    KaleyraNotConfigured -> Just "Kaleyra SMS env variables aren't properly set."
    KaleyraUnauthorized -> Just "Authentication failed for Kaleyra SMS API."
    KaleyraUnknownServerError msg -> Just ("Kaleyra SMS error: " <> msg)

instance IsHTTPError KaleyraSmsError where
  toErrorCode = \case
    KaleyraInvalidRequest -> "KALEYRA_INVALID_REQUEST"
    KaleyraNotConfigured -> "KALEYRA_NOT_CONFIGURED"
    KaleyraUnauthorized -> "KALEYRA_AUTHENTICATION_FAILED"
    KaleyraUnknownServerError _ -> "KALEYRA_UNKNOWN_ERROR"

instance FromResponse KaleyraSmsError where
  fromResponse resp = case statusCode $ responseStatusCode resp of
    400 -> Just KaleyraInvalidRequest
    401 -> Just KaleyraUnauthorized
    403 -> Just KaleyraUnauthorized
    _ -> Just (KaleyraUnknownServerError "Unknown server error")

instance IsAPIError KaleyraSmsError

data VonageSmsError
  = VonageSmsInvalidRequest
  | VonageSmsNotConfigured
  | VonageSmsUnauthorized
  | VonageSmsForbidden
  | VonageSmsNotFound
  | VonageSmsMethodNotAllowed
  | VonageSmsRequestTimeout
  | VonageSmsUnsupportedMediaType
  | VonageSmsInputParameterValidationFailed
  | VonageSmsTooManyRequests
  | VonageSmsEntitlementCheckFailed
  | VonageSmsServerError
  | VonageSmsBadGateway
  | VonageSmsServiceUnavailable
  | VonageSmsValidationError Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''VonageSmsError

instance IsBaseError VonageSmsError where
  toMessage = \case
    VonageSmsInvalidRequest -> Just "Bad request to Vonage SMS API. For example, when JWT token is not included in HTTP request header."
    VonageSmsNotConfigured -> Just "Vonage SMS env variables aren't properly set."
    VonageSmsUnauthorized -> Just "Unauthorized access to Vonage SMS API. When the client application doesn't have access permission of the API or token expired."
    VonageSmsForbidden -> Just "Forbidden access to Vonage SMS API. Client is not allowed to access requested resource."
    VonageSmsNotFound -> Just "Resource not found. When requested URI doesn't exist for the Vonage SMS API."
    VonageSmsMethodNotAllowed -> Just "Method not allowed. For example, perform POST method on API where it only supports GET."
    VonageSmsRequestTimeout -> Just "Request timeout. For example, a client request that exceeds a specific time limit, or closing an unused connection."
    VonageSmsUnsupportedMediaType -> Just "Unsupported media type. For example, client sent data in plain text when API expects JSON format."
    VonageSmsInputParameterValidationFailed -> Just "Input parameter validation failed. For example, required IMSI not present or timestamp in incorrect format."
    VonageSmsTooManyRequests -> Just "Too many requests. Indicates the client has sent too many requests in a given amount of time (rate limiting)."
    VonageSmsEntitlementCheckFailed -> Just "Entitlement check failed. When the client application is not entitled to access the data for a requested device."
    VonageSmsServerError -> Just "Internal server error. When other uncaught incidents (errors) occur."
    VonageSmsBadGateway -> Just "Bad gateway. For example, when accessing the API external URL via HTTP rather than HTTPS."
    VonageSmsServiceUnavailable -> Just "Vonage SMS service is temporarily unavailable."
    VonageSmsValidationError msg -> Just ("Vonage SMS validation error: " <> msg)

instance IsHTTPError VonageSmsError where
  toErrorCode = \case
    VonageSmsNotConfigured -> "VONAGE_SMS_NOT_CONFIGURED"
    VonageSmsInvalidRequest -> "VONAGE_SMS_BAD_REQUEST"
    VonageSmsUnauthorized -> "VONAGE_SMS_UNAUTHORIZED"
    VonageSmsForbidden -> "VONAGE_SMS_FORBIDDEN"
    VonageSmsNotFound -> "VONAGE_SMS_NOT_FOUND"
    VonageSmsMethodNotAllowed -> "VONAGE_SMS_METHOD_NOT_ALLOWED"
    VonageSmsRequestTimeout -> "VONAGE_SMS_REQUEST_TIMEOUT"
    VonageSmsUnsupportedMediaType -> "VONAGE_SMS_UNSUPPORTED_MEDIA_TYPE"
    VonageSmsInputParameterValidationFailed -> "VONAGE_SMS_INPUT_PARAMETER_VALIDATION_FAILED"
    VonageSmsTooManyRequests -> "VONAGE_SMS_TOO_MANY_REQUESTS"
    VonageSmsEntitlementCheckFailed -> "VONAGE_SMS_ENTITLEMENT_CHECK_FAILED"
    VonageSmsServerError -> "VONAGE_SMS_INTERNAL_SERVER_ERROR"
    VonageSmsBadGateway -> "VONAGE_SMS_BAD_GATEWAY"
    VonageSmsServiceUnavailable -> "VONAGE_SMS_SERVICE_UNAVAILABLE"
    VonageSmsValidationError msg -> "VONAGE_SMS_VALIDATION_ERROR: " <> msg

instance FromResponse VonageSmsError where
  fromResponse resp = case statusCode $ responseStatusCode resp of
    400 -> Just VonageSmsInvalidRequest
    401 -> Just VonageSmsUnauthorized
    403 -> Just VonageSmsForbidden
    404 -> Just VonageSmsNotFound
    405 -> Just VonageSmsMethodNotAllowed
    408 -> Just VonageSmsRequestTimeout
    415 -> Just VonageSmsUnsupportedMediaType
    422 -> Just VonageSmsInputParameterValidationFailed
    429 -> Just VonageSmsTooManyRequests
    453 -> Just VonageSmsEntitlementCheckFailed
    500 -> Just VonageSmsServerError
    502 -> Just VonageSmsBadGateway
    503 -> Just VonageSmsServiceUnavailable
    _ -> Just VonageSmsNotConfigured

instance IsAPIError VonageSmsError

data TataCommunicationsWhatsappError
  = TataCommunicationsWhatsappInvalidRequest
  | TataCommunicationsWhatsappNotConfigured
  | TataCommunicationsWhatsappUserIdNotFound
  | TataCommunicationsWhatsappInvalidPhoneNumber
  | TataCommunicationsWhatsappUnauthorized
  | TataCommunicationsWhatsappWrongMethodService
  | TataCommunicationsWhatsappInterNationalPhoneNumber
  | TataCommunicationsWhatsappTooManyRequests
  | TataCommunicationsWhatsapPermissionDenied
  | TataCommunicationsWhatsapServiceUnavailable
  | TataCommunicationsWhatsappUnknownServerError
  | TataCommunicationsWhatsappGenericError Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''TataCommunicationsWhatsappError

instance IsBaseError TataCommunicationsWhatsappError where
  toMessage = \case
    TataCommunicationsWhatsappInvalidRequest -> Just "Invalid request to TataCommunicationsWhatsap."
    TataCommunicationsWhatsappNotConfigured -> Just "TataCommunicationsWhatsap env variables aren't properly set."
    TataCommunicationsWhatsappUserIdNotFound -> Just "TataCommunicationsWhatsap Authentication Failed as userid X does not exist."
    TataCommunicationsWhatsappInvalidPhoneNumber -> Just "The phone number XXXXX is not a valid phone number."
    TataCommunicationsWhatsappUnauthorized -> Just "Your access token has expired."
    TataCommunicationsWhatsappWrongMethodService -> Just "The method is not supported."
    TataCommunicationsWhatsappInterNationalPhoneNumber -> Just "The INTERNATIONAL_PHONE service is disabled for you. Kindly get the service enabled before using this action"
    TataCommunicationsWhatsappTooManyRequests -> Just "The phone number has already been marked as requested"
    TataCommunicationsWhatsapPermissionDenied -> Just "Permission is either not granted or has been removed."
    TataCommunicationsWhatsapServiceUnavailable -> Just "Temporary due to downtime or due to being overloaded."
    TataCommunicationsWhatsappUnknownServerError -> Just "An unknown exception has occurred. Please retry the request after some time."
    TataCommunicationsWhatsappGenericError msg -> Just ("Error: " <> msg)

instance IsHTTPError TataCommunicationsWhatsappError where
  toErrorCode = \case
    TataCommunicationsWhatsappNotConfigured -> "TATA_COMMUNICATIONS_WHATSAPP_NOT_CONFIGURED"
    TataCommunicationsWhatsappInvalidRequest -> "TATA_COMMUNICATIONS_WHATSAPP_INVALID_REQUEST"
    TataCommunicationsWhatsappUserIdNotFound -> "TATA_COMMUNICATIONS_WHATSAPP_USER_NOT_FOUND"
    TataCommunicationsWhatsappInvalidPhoneNumber -> "TATA_COMMUNICATIONS_WHATSAPP_INVALID_PHONE_NUMBER"
    TataCommunicationsWhatsappUnauthorized -> "TATA_COMMUNICATIONS_WHATSAPP_AUTHENTICATION_FAILED"
    TataCommunicationsWhatsappWrongMethodService -> "TATA_COMMUNICATIONS_WHATSAPP_WRONG_METHOD_SERVICE"
    TataCommunicationsWhatsappInterNationalPhoneNumber -> "TATA_COMMUNICATIONS_WHATSAPP_INTERNATIONAL_PHONE_DISABLED"
    TataCommunicationsWhatsappTooManyRequests -> "TATA_COMMUNICATIONS_WHATSAPP_TOO_MANY_REQUEST_FOR_SAME"
    TataCommunicationsWhatsapPermissionDenied -> "TATA_COMMUNICATIONS_WHATSAPP_PERMISSION_DENIED"
    TataCommunicationsWhatsapServiceUnavailable -> "TATA_COMMUNICATIONS_WHATSAPP_SERVICE_UNAVAILABLE"
    TataCommunicationsWhatsappUnknownServerError -> "TATA_COMMUNICATIONS_WHATSAPP_UNKNOWN_ERROR"
    TataCommunicationsWhatsappGenericError msg -> "TATA_COMMUNICATIONS_WHATSAPP_ERROR: " <> msg

instance FromResponse TataCommunicationsWhatsappError where
  fromResponse resp = case statusCode $ responseStatusCode resp of
    400 -> Just TataCommunicationsWhatsappInvalidRequest
    401 -> Just TataCommunicationsWhatsappUnauthorized
    403 -> Just TataCommunicationsWhatsapPermissionDenied
    500 -> Just TataCommunicationsWhatsappUnknownServerError
    503 -> Just TataCommunicationsWhatsapServiceUnavailable
    404 -> Just TataCommunicationsWhatsappUserIdNotFound
    _ -> Just TataCommunicationsWhatsappNotConfigured

instance IsAPIError TataCommunicationsWhatsappError

data KarixWhatsappError
  = KarixWhatsappInvalidRequest
  | KarixWhatsappNotConfigured
  | KarixWhatsappUserIdNotFound
  | KarixWhatsappInvalidPhoneNumber
  | KarixWhatsappUnauthorized
  | KarixWhatsappWrongMethodService
  | KarixWhatsappInterNationalPhoneNumber
  | KarixWhatsappTooManyRequests
  | KarixWhatsappPermissionDenied
  | KarixWhatsappServiceUnavailable
  | KarixWhatsappUnknownServerError
  | KarixWhatsappGenericError Text
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''KarixWhatsappError

instance IsBaseError KarixWhatsappError where
  toMessage = \case
    KarixWhatsappInvalidRequest -> Just "Invalid request to KarixWhatsapp."
    KarixWhatsappNotConfigured -> Just "KarixWhatsapp env variables aren't properly set."
    KarixWhatsappUserIdNotFound -> Just "KarixWhatsapp Authentication Failed as userid does not exist."
    KarixWhatsappInvalidPhoneNumber -> Just "The phone number is not a valid phone number."
    KarixWhatsappUnauthorized -> Just "Your access token has expired."
    KarixWhatsappWrongMethodService -> Just "The method is not supported."
    KarixWhatsappInterNationalPhoneNumber -> Just "The INTERNATIONAL_PHONE service is disabled for you. Kindly get the service enabled before using this action"
    KarixWhatsappTooManyRequests -> Just "The phone number has already been marked as requested"
    KarixWhatsappPermissionDenied -> Just "Permission is either not granted or has been removed."
    KarixWhatsappServiceUnavailable -> Just "Temporary due to downtime or due to being overloaded."
    KarixWhatsappUnknownServerError -> Just "An unknown exception has occurred. Please retry the request after some time."
    KarixWhatsappGenericError msg -> Just ("Error: " <> msg)

instance IsHTTPError KarixWhatsappError where
  toErrorCode = \case
    KarixWhatsappNotConfigured -> "KARIX_WHATSAPP_NOT_CONFIGURED"
    KarixWhatsappInvalidRequest -> "KARIX_WHATSAPP_INVALID_REQUEST"
    KarixWhatsappUserIdNotFound -> "KARIX_WHATSAPP_USER_NOT_FOUND"
    KarixWhatsappInvalidPhoneNumber -> "KARIX_WHATSAPP_INVALID_PHONE_NUMBER"
    KarixWhatsappUnauthorized -> "KARIX_WHATSAPP_AUTHENTICATION_FAILED"
    KarixWhatsappWrongMethodService -> "KARIX_WHATSAPP_WRONG_METHOD_SERVICE"
    KarixWhatsappInterNationalPhoneNumber -> "KARIX_WHATSAPP_INTERNATIONAL_PHONE_DISABLED"
    KarixWhatsappTooManyRequests -> "KARIX_WHATSAPP_TOO_MANY_REQUEST_FOR_SAME"
    KarixWhatsappPermissionDenied -> "KARIX_WHATSAPP_PERMISSION_DENIED"
    KarixWhatsappServiceUnavailable -> "KARIX_WHATSAPP_SERVICE_UNAVAILABLE"
    KarixWhatsappUnknownServerError -> "KARIX_WHATSAPP_UNKNOWN_ERROR"
    KarixWhatsappGenericError msg -> "KARIX_WHATSAPP_ERROR: " <> msg

instance FromResponse KarixWhatsappError where
  fromResponse resp = case statusCode $ responseStatusCode resp of
    400 -> Just KarixWhatsappInvalidRequest
    401 -> Just KarixWhatsappUnauthorized
    403 -> Just KarixWhatsappPermissionDenied
    500 -> Just KarixWhatsappUnknownServerError
    503 -> Just KarixWhatsappServiceUnavailable
    404 -> Just KarixWhatsappUserIdNotFound
    _ -> Just KarixWhatsappNotConfigured

instance IsAPIError KarixWhatsappError

data MorthError
  = MorthEngineNumberRequired
  | MorthChassisNumberRequired
  | MorthEngineAndChassisNumberRequired
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''MorthError

instance IsBaseError MorthError where
  toMessage = \case
    MorthEngineNumberRequired -> Just "engineNumber is required for MoRTH RC verification."
    MorthChassisNumberRequired -> Just "chassisNumber is required for MoRTH RC verification."
    MorthEngineAndChassisNumberRequired -> Just "engineNumber and chassisNumber are required for MoRTH RC verification."

instance IsHTTPError MorthError where
  toErrorCode = \case
    MorthEngineNumberRequired -> "ENGINE_NUMBER_REQUIRED"
    MorthChassisNumberRequired -> "CHASSIS_NUMBER_REQUIRED"
    MorthEngineAndChassisNumberRequired -> "ENGINE_NUMBER_AND_CHASSIS_NUMBER_REQUIRED"
  toHttpCode _ = E400

instance IsAPIError MorthError

-- | Error catalogue for the Parivahan ntrsearchservice (MoRTH v2.1) provider.
-- Mirrors the two error channels documented in section 4 of the API docs:
-- auth/envelope errors returned as plain JSON before decryption, and business
-- errors returned inside the encrypted envelope.
data MorthV2Error
  = MorthV2TokenMissing
  | MorthV2TokenExpired
  | MorthV2TokenInvalid Text
  | MorthV2MissingClientId
  | MorthV2InvalidClientId
  | MorthV2ClientIdMismatch
  | MorthV2ApiKeyExpired
  | MorthV2DecryptionFailed Text
  | MorthV2DataMappingFailed Text
  | MorthV2IpNotAuthorized Text
  | MorthV2AuditCertInvalid
  | MorthV2RateLimitExceeded
  | MorthV2UserRequestNotFound Text
  | MorthV2InternalServerError
  | MorthV2RequestProcessingFailed
  | MorthV2UnexpectedResponse Text Text
  | MorthV2UnknownError Text Text
  | MorthV2VehicleIdentifierRequired
  | MorthV2EngineNumberRequired
  | MorthV2ChassisNumberRequired
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''MorthV2Error

instance IsBaseError MorthV2Error where
  toMessage = \case
    MorthV2TokenMissing -> Just "MoRTH v2: JWT token is missing."
    MorthV2TokenExpired -> Just "MoRTH v2: JWT token has expired."
    MorthV2TokenInvalid m -> Just $ "MoRTH v2: JWT token invalid: " <> m
    MorthV2MissingClientId -> Just "MoRTH v2: clientId is missing."
    MorthV2InvalidClientId -> Just "MoRTH v2: clientId is not registered."
    MorthV2ClientIdMismatch -> Just "MoRTH v2: JWT subject does not match envelope clientId."
    MorthV2ApiKeyExpired -> Just "MoRTH v2: API key expired (6-month validity)."
    MorthV2DecryptionFailed m -> Just $ "MoRTH v2: decryption failed: " <> m
    MorthV2DataMappingFailed m -> Just $ "MoRTH v2: data mapping failed: " <> m
    MorthV2IpNotAuthorized m -> Just $ "MoRTH v2: " <> m
    MorthV2AuditCertInvalid -> Just "MoRTH v2: audit certificate is expired or invalid."
    MorthV2RateLimitExceeded -> Just "MoRTH v2: daily API limit exceeded."
    MorthV2UserRequestNotFound m -> Just $ "MoRTH v2: " <> m
    MorthV2InternalServerError -> Just "MoRTH v2: internal server error."
    MorthV2RequestProcessingFailed -> Just "MoRTH v2: request processing failed."
    MorthV2UnexpectedResponse label err -> Just $ "MoRTH v2 (" <> label <> "): unexpected response: " <> err
    MorthV2UnknownError status msg -> Just $ "MoRTH v2 (status " <> status <> "): " <> msg
    MorthV2VehicleIdentifierRequired -> Just "MoRTH v2: either regnNo or (chassisNumber + engineNumber) is required."
    MorthV2EngineNumberRequired -> Just "MoRTH v2: engineNumber is required alongside chassisNumber."
    MorthV2ChassisNumberRequired -> Just "MoRTH v2: chassisNumber is required alongside engineNumber."

instance IsHTTPError MorthV2Error where
  toErrorCode = \case
    MorthV2TokenMissing -> "MORTH_V2_TOKEN_MISSING"
    MorthV2TokenExpired -> "MORTH_V2_TOKEN_EXPIRED"
    MorthV2TokenInvalid _ -> "MORTH_V2_TOKEN_INVALID"
    MorthV2MissingClientId -> "MORTH_V2_MISSING_CLIENT_ID"
    MorthV2InvalidClientId -> "MORTH_V2_INVALID_CLIENT_ID"
    MorthV2ClientIdMismatch -> "MORTH_V2_CLIENT_ID_MISMATCH"
    MorthV2ApiKeyExpired -> "MORTH_V2_API_KEY_EXPIRED"
    MorthV2DecryptionFailed _ -> "MORTH_V2_DECRYPTION_FAILED"
    MorthV2DataMappingFailed _ -> "MORTH_V2_DATA_MAPPING_FAILED"
    MorthV2IpNotAuthorized _ -> "MORTH_V2_IP_NOT_AUTHORIZED"
    MorthV2AuditCertInvalid -> "MORTH_V2_AUDIT_CERT_INVALID"
    MorthV2RateLimitExceeded -> "MORTH_V2_RATE_LIMIT_EXCEEDED"
    MorthV2UserRequestNotFound _ -> "MORTH_V2_USER_REQUEST_NOT_FOUND"
    MorthV2InternalServerError -> "MORTH_V2_INTERNAL_SERVER_ERROR"
    MorthV2RequestProcessingFailed -> "MORTH_V2_REQUEST_PROCESSING_FAILED"
    MorthV2UnexpectedResponse {} -> "MORTH_V2_UNEXPECTED_RESPONSE"
    MorthV2UnknownError {} -> "MORTH_V2_UNKNOWN_ERROR"
    MorthV2VehicleIdentifierRequired -> "MORTH_V2_VEHICLE_IDENTIFIER_REQUIRED"
    MorthV2EngineNumberRequired -> "MORTH_V2_ENGINE_NUMBER_REQUIRED"
    MorthV2ChassisNumberRequired -> "MORTH_V2_CHASSIS_NUMBER_REQUIRED"
  toHttpCode = \case
    MorthV2TokenMissing -> E401
    MorthV2TokenExpired -> E401
    MorthV2TokenInvalid _ -> E401
    MorthV2MissingClientId -> E401
    MorthV2InvalidClientId -> E401
    MorthV2ClientIdMismatch -> E401
    MorthV2ApiKeyExpired -> E401
    MorthV2DecryptionFailed _ -> E400
    MorthV2DataMappingFailed _ -> E400
    MorthV2IpNotAuthorized _ -> E403
    MorthV2AuditCertInvalid -> E401
    MorthV2RateLimitExceeded -> E429
    MorthV2UserRequestNotFound _ -> E404
    MorthV2InternalServerError -> E500
    MorthV2RequestProcessingFailed -> E500
    MorthV2UnexpectedResponse {} -> E500
    MorthV2UnknownError {} -> E500
    MorthV2VehicleIdentifierRequired -> E400
    MorthV2EngineNumberRequired -> E400
    MorthV2ChassisNumberRequired -> E400

instance IsAPIError MorthV2Error

data SocialLoginError
  = SocialLoginProviderNotConfigured Text
  | SocialLoginInvalidToken Text
  | SocialLoginAppleClientSecretError Text
  | SocialLinkTokenInvalid
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''SocialLoginError

instance IsBaseError SocialLoginError where
  toMessage = \case
    SocialLoginProviderNotConfigured provider -> Just $ "Social login provider is not configured: " <> provider
    SocialLoginInvalidToken reason -> Just $ "Invalid social login token: " <> reason
    SocialLoginAppleClientSecretError reason -> Just $ "Failed to build Apple client secret: " <> reason
    SocialLinkTokenInvalid -> Just "Social link token is invalid or expired"

instance IsHTTPError SocialLoginError where
  toErrorCode = \case
    SocialLoginProviderNotConfigured _ -> "SOCIAL_LOGIN_PROVIDER_NOT_CONFIGURED"
    SocialLoginInvalidToken _ -> "SOCIAL_LOGIN_INVALID_TOKEN"
    SocialLoginAppleClientSecretError _ -> "SOCIAL_LOGIN_APPLE_CLIENT_SECRET_ERROR"
    SocialLinkTokenInvalid -> "SOCIAL_LINK_TOKEN_INVALID"
  toHttpCode = \case
    SocialLoginProviderNotConfigured _ -> E400
    SocialLoginInvalidToken _ -> E401
    SocialLoginAppleClientSecretError _ -> E500
    SocialLinkTokenInvalid -> E400

instance IsAPIError SocialLoginError

instance ToJSON ClientError where
  toJSON = DA.String . show
