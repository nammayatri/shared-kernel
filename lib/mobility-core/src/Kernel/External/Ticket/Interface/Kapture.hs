{-
  Copyright 2022-23, Juspay India Pvt Ltd

  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program is

  distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS

  FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of the GNU Affero

  General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Kernel.External.Ticket.Interface.Kapture
  ( createTicket,
    updateTicket,
    addAndUpdateKaptureCustomer,
    kaptureEncryption,
    kapturePullTicket,
    kaptureGetTicket,
    getTicketStatus,
  )
where

import qualified Data.Aeson as A
import Kernel.External.Encryption
import qualified Kernel.External.Ticket.Interface.Types as IT
import Kernel.External.Ticket.Kapture.Config
import qualified Kernel.External.Ticket.Kapture.Flow as KF
import Kernel.External.Ticket.Kapture.Types as Kapture
import Kernel.Prelude
import qualified Kernel.Tools.Metrics.CoreMetrics as Metrics
import Kernel.Types.Error
import Kernel.Utils.Error.Throwing (throwError)
import Kernel.Utils.Logging (logDebug)
import Kernel.Utils.Servant.Client

resolveKaptureHeaders :: KaptureCfg -> Text -> KaptureHeaders
resolveKaptureHeaders config auth = case fromMaybe SharedAuthKapture config.flowVariant of
  SharedAuthKapture -> KaptureHeaders {apiKey = Just auth, apiType = Just "TICKET"}
  PerApiAuthKapture -> KaptureHeaders {apiKey = Nothing, apiType = Nothing}

getAuth ::
  (EncFlow m r) =>
  KaptureCfg ->
  Maybe (EncryptedField 'AsEncrypted Text) ->
  Text ->
  m Text
getAuth config mPerApiAuth fieldName = case fromMaybe SharedAuthKapture config.flowVariant of
  SharedAuthKapture -> decrypt config.auth
  PerApiAuthKapture -> case mPerApiAuth of
    Just perApiAuth -> ("Basic " <>) <$> decrypt perApiAuth
    Nothing -> throwError $ InternalError $ fieldName <> " is required for PerApiAuthKapture flow variant"

createTicket ::
  ( Metrics.CoreMetrics m,
    EncFlow m r,
    HasRequestId r,
    MonadReader r m
  ) =>
  KaptureCfg ->
  IT.CreateTicketReq ->
  m IT.CreateTicketResp
createTicket config req = do
  auth <- getAuth config config.addTicketAuth "addTicketAuth"
  logDebug $ "create ticket req body JSON: " <> show (A.encode (mkCreateTicketReq req))
  resp <- KF.createTicketAPI config.url config.version auth (mkCreateTicketReq req)
  pure IT.CreateTicketResp {ticketId = resp.ticketId, status = kaptureSubStatusToTicketStatus resp.ticket.subStatus, requesterId = Nothing, ticketDisplayId = Nothing}

mkCreateTicketReq :: IT.CreateTicketReq -> Kapture.CreateTicketReq
mkCreateTicketReq IT.CreateTicketReq {..} =
  Kapture.CreateTicketReq
    { title = category,
      ticketDetails = issueDescription,
      disposition,
      queue,
      customerId = personId,
      customerName = name,
      phone = phoneNo,
      issueDetails = mkIssueDetails,
      rideDetails = mkRideDescriptionDriver <$> rideDescription,
      classification = classification,
      customerCode = Just personId
    }
  where
    mkIssueDetails =
      Kapture.IssueDetails {..}

mkRideDescriptionDriver :: IT.RideInfo -> Kapture.RideInfo
mkRideDescriptionDriver IT.RideInfo {..} =
  Kapture.RideInfo
    { pickupLocationLat = Just pickupLocation.lat,
      pickupLocationLon = Just pickupLocation.lon,
      pickupLocationStreet = pickupLocation.street,
      pickupLocationCity = pickupLocation.city,
      pickupLocationState = pickupLocation.state,
      pickupLocationCountry = pickupLocation.country,
      pickupLocationBuilding = pickupLocation.building,
      pickupLocationArea = pickupLocation.area,
      dropLocationLat = (.lat) <$> dropLocation,
      dropLocationLon = (.lon) <$> dropLocation,
      dropLocationStreet = (.street) =<< dropLocation,
      dropLocationCity = (.city) =<< dropLocation,
      dropLocationState = (.state) =<< dropLocation,
      dropLocationCountry = (.country) =<< dropLocation,
      dropLocationBuilding = (.building) =<< dropLocation,
      dropLocationArea = (.area) =<< dropLocation,
      ..
    }

updateTicket ::
  ( Metrics.CoreMetrics m,
    EncFlow m r,
    HasRequestId r,
    MonadReader r m
  ) =>
  KaptureCfg ->
  IT.UpdateTicketReq ->
  m IT.UpdateTicketResp
updateTicket config req = do
  auth <- getAuth config config.updateTicketAuth "updateTicketAuth"
  let KaptureHeaders {..} = resolveKaptureHeaders config auth
  resp <- KF.updateTicketAPI config.url config.version auth apiKey apiType (mkUpdateTicketReq req)
  pure IT.UpdateTicketResp {ticketId = req.ticketId, status = req.status, message = resp.message}

ticketStatusToKaptureSubStatus :: IT.TicketStatus -> Text
ticketStatusToKaptureSubStatus IT.Open = "OP"
ticketStatusToKaptureSubStatus IT.Pending = "IN"
ticketStatusToKaptureSubStatus IT.Solved = "RS"
ticketStatusToKaptureSubStatus IT.Closed = "CL"
ticketStatusToKaptureSubStatus IT.Reopened = "CRS"

kaptureSubStatusToTicketStatus :: Text -> IT.TicketStatus
kaptureSubStatusToTicketStatus "OP" = IT.Open
kaptureSubStatusToTicketStatus "IN" = IT.Pending
kaptureSubStatusToTicketStatus "RS" = IT.Solved
kaptureSubStatusToTicketStatus "CL" = IT.Closed
kaptureSubStatusToTicketStatus "CRS" = IT.Reopened
kaptureSubStatusToTicketStatus _ = IT.Open

mkUpdateTicketReq :: IT.UpdateTicketReq -> Kapture.UpdateTicketReq
mkUpdateTicketReq IT.UpdateTicketReq {comment, ticketId, status, rideDescription, issueDetails} =
  Kapture.UpdateTicketReq
    { comment = comment,
      ticket_id = ticketId,
      sub_status = ticketStatusToKaptureSubStatus status,
      rideDetails = mkRideDescriptionDriver <$> rideDescription,
      issueDetails = mkUpdateIssueDetails <$> issueDetails
    }

mkUpdateIssueDetails :: IT.UpdateIssueDetails -> Kapture.UpdateIssueDetails
mkUpdateIssueDetails IT.UpdateIssueDetails {..} = Kapture.UpdateIssueDetails {..}

addAndUpdateKaptureCustomer ::
  ( Metrics.CoreMetrics m,
    EncFlow m r,
    HasRequestId r,
    MonadReader r m
  ) =>
  KaptureCfg ->
  IT.KaptureCustomerReq ->
  m Kapture.KaptureCustomerResp
addAndUpdateKaptureCustomer config req = do
  apiKey' <- decrypt config.auth
  KF.addAndUpdateKaptureCustomer config.url apiKey' req

kaptureEncryption ::
  (Metrics.CoreMetrics m, EncFlow m r, HasRequestId r, MonadReader r m) =>
  KaptureCfg ->
  IT.KaptureEncryptionReq ->
  m Kapture.KaptureEncryptionResp
kaptureEncryption config req = do
  let mKey = case req.ticketType of
        Kapture.RIDE_RELATED -> config.encryptionKey
        Kapture.APP_RELATED -> config.appEncryptionKey
  case mKey of
    Nothing -> throwError $ InternalError "Kapture encryption key is not configured"
    Just key -> do
      encryptionKey <- decrypt key
      case config.encryptionUrl of
        Nothing -> throwError $ InternalError "Kapture encryption URL is not configured"
        Just url -> KF.kaptureEncryption url req.customerCode encryptionKey

kapturePullTicket ::
  ( Metrics.CoreMetrics m,
    EncFlow m r,
    HasRequestId r,
    MonadReader r m
  ) =>
  KaptureCfg ->
  IT.KapturePullTicketReq ->
  m Kapture.KapturePullTicketResp
kapturePullTicket config req = do
  auth <- getAuth config config.pullTicketAuth "pullTicketAuth"
  let KaptureHeaders {..} = resolveKaptureHeaders config auth
  KF.kapturePullTicket config.url auth apiKey apiType req

kaptureGetTicket ::
  ( Metrics.CoreMetrics m,
    EncFlow m r,
    HasRequestId r,
    MonadReader r m
  ) =>
  KaptureCfg ->
  IT.GetTicketReq ->
  m [Kapture.GetTicketResp]
kaptureGetTicket config req = do
  auth <- getAuth config config.getTicketAuth "getTicketAuth"
  let KaptureHeaders {..} = resolveKaptureHeaders config auth
  KF.kaptureGetTicket config.url auth apiKey apiType req

getTicketStatus ::
  ( Metrics.CoreMetrics m,
    EncFlow m r,
    HasRequestId r,
    MonadReader r m
  ) =>
  KaptureCfg ->
  IT.SearchTicketByIdReq ->
  m [Kapture.GetTicketStatusResp]
getTicketStatus config (Kapture.SearchTicketByIdReq ticketIds) = do
  auth <- getAuth config config.getTicketAuth "getTicketAuth"
  let KaptureHeaders {..} = resolveKaptureHeaders config auth
  items <- KF.kaptureSearchTicketById config.url auth apiKey apiType (Kapture.SearchTicketByIdReq ticketIds)
  return $ map (\item -> Kapture.GetTicketStatusResp {subStatus = item.taskDetails.substatus}) items
