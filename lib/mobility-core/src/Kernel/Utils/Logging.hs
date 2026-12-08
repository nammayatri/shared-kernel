{-
  Copyright 2022-23, Juspay India Pvt Ltd

  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program is

  distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS

  FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of the GNU Affero

  General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Kernel.Utils.Logging
  ( Log (..),
    LogLevel (..),
    log,
    logTagDebug,
    logTagInfo,
    logTagWarning,
    logTagError,
    logDebug,
    logInfo,
    logWarning,
    logError,
    withRandomId,
    withTransactionIdLogTag,
    withTransactionIdLogTag',
    withPersonIdLogTag,
    makeLogSomeException,
    hasLogDetail,
    logPretty,
    HasPrettyLogger,
  )
where

import EulerHS.Prelude hiding (id)
import GHC.Records
import Kernel.Types.Error.BaseError.HTTPError
import Kernel.Types.GuidLike (generateGUID)
import Kernel.Types.Id
import Kernel.Types.Logging
import Kernel.Types.MonadGuid
import Kernel.Utils.GenericPretty (PrettyShow, textPretty)

log :: Log m => LogLevel -> Text -> m ()
log = logOutput

logTagDebug :: Log m => Text -> Text -> m ()
logTagDebug tag = withLogTag tag . logOutput DEBUG

logTagInfo :: Log m => Text -> Text -> m ()
logTagInfo tag = withLogTag tag . logOutput INFO

logTagWarning :: Log m => Text -> Text -> m ()
logTagWarning tag = withLogTag tag . logOutput WARNING

logTagError :: Log m => Text -> Text -> m ()
logTagError tag = withLogTag tag . logOutput ERROR

logDebug :: Log m => Text -> m ()
logDebug = logOutput DEBUG

logInfo :: Log m => Text -> m ()
logInfo = logOutput INFO

logWarning :: Log m => Text -> m ()
logWarning = logOutput WARNING

logError :: Log m => Text -> m ()
logError = logOutput ERROR

withRandomId :: (MonadGuid m, Log m) => m b -> m b
withRandomId f = do
  id <- generateGUID
  withLogTag id f

withPersonIdLogTag :: Log m => Id b -> m a -> m a
withPersonIdLogTag personId = do
  withLogTag ("actor-" <> getId personId)

withTransactionIdLogTag :: (HasField "context" b c, HasField "transaction_id" c (Maybe Text), Log m) => b -> m a -> m a
withTransactionIdLogTag req =
  withTransactionIdLogTag' $ fromMaybe "Unknown" req.context.transaction_id

withTransactionIdLogTag' :: Log m => Text -> m a -> m a
withTransactionIdLogTag' txnId =
  withLogTag ("txnId-" <> txnId)

-- | Errors whose client-facing message omits the id. Their constructor and
-- argument are appended to the log line so they can still be debugged.
errorCodesWithLogDetail :: [Text]
errorCodesWithLogDetail =
  [ "VEHICLE_NOT_FOUND",
    "VEHICLE_DOES_NOT_EXIST",
    "PERSON_NOT_FOUND",
    "PERSON_DOES_NOT_EXIST",
    "PERSON_CITY_INFORMATION_DOES_NOT_EXIST",
    "PERSON_MOBILE_NUMBER_IS_NULL",
    "MERCHANT_DOES_NOT_EXIST",
    "MERCHANT_OPERATING_CITY_NOT_FOUND",
    "MERCHANT_OPERATING_CITY_DOES_NOT_EXIST",
    "SEARCH_REQUEST_NOT_FOUND",
    "SEARCH_REQUEST_DOES_NOT_EXIST",
    "QUOTE_NOT_FOUND",
    "QUOTE_DOES_NOT_EXIST",
    "QUOTE_EXPIRED",
    "BOOKING_NOT_FOUND",
    "BOOKING_DOES_NOT_EXIST",
    "RIDE_NOT_FOUND",
    "RIDE_DOES_NOT_EXIST",
    "DRIVER_NOT_AT_PICKUP_LOCATION",
    "OTP_NOT_FOUND_FOR_SPECIAL_ZONE_BOOKING",
    "AGENCY_DISABLED",
    "CALL_ID_DOES_NOT_EXIST",
    "SOS_ID_DOES_NOT_EXITS",
    "PAYMENT_ORDER_NOT_FOUND",
    "PAYMENT_ORDER_DOES_NOT_EXIST",
    "PAYOUT_ORDER_ALREADY_EXISTS",
    "PAYOUT_ORDER_DOES_NOT_EXIST",
    "DRIVER_FEE_ALREADY_SETTLED",
    "DRIVER_FEE_NOT_ACTIVE",
    "TICKET_DOES_NOT_EXIST",
    "CALL_FEEDBACK_OPTIONS_DOES_NOT_EXIST"
  ]

-- | True for errors whose log line carries the id (see 'errorCodesWithLogDetail').
-- Only error-level logs reach production, so 'throwError' logs these at error level.
hasLogDetail :: SomeException -> Bool
hasLogDetail someExc
  | Just (HTTPException err) <- fromException someExc = toErrorCode err `elem` errorCodesWithLogDetail
  | otherwise = False

makeLogSomeException :: SomeException -> Text
makeLogSomeException someExc
  | Just (HTTPException err) <- fromException someExc = logHTTPError err
  | Just (BaseException err) <- fromException someExc =
    fromMaybe (show err) $ toMessage err
  | otherwise = show someExc
  where
    logHTTPError err =
      show (toHttpCode err)
        <> " "
        <> toErrorCode err
        <> maybe "" (": " <>) (toMessage err)
        <> if toErrorCode err `elem` errorCodesWithLogDetail then " | " <> show err else ""

renderViaShow :: (Show a) => Text -> a -> Text
renderViaShow description val = description <> ": " <> show val

renderViaPrettyShow :: (PrettyShow a) => Text -> a -> Text
renderViaPrettyShow description val = description <> "\n" <> textPretty val

type HasPrettyLogger m env =
  ( Log m,
    MonadReader env m,
    HasField "loggerConfig" env LoggerConfig
  )

logPretty ::
  ( PrettyShow a,
    Show a,
    HasPrettyLogger m env
  ) =>
  LogLevel ->
  Text ->
  a ->
  m ()
logPretty logLevel description val = do
  loggerConfig :: LoggerConfig <- asks (.loggerConfig)
  let pretty = loggerConfig.prettyPrinting
  let render =
        if pretty
          then renderViaPrettyShow
          else renderViaShow
  logOutput logLevel $ render description val
