{-
  Copyright 2022-23, Juspay India Pvt Ltd

  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program is

  distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS

  FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of the GNU Affero

  General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Kernel.External.EventTracking.AppMonitor.Flow
  ( pushEvent,
    pushEvents,
  )
where

import qualified Data.Aeson as A
import Data.Either (partitionEithers)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import EulerHS.Types (client)
import Kernel.External.EventTracking.AppMonitor.API
import Kernel.External.EventTracking.AppMonitor.Config
import Kernel.External.EventTracking.AppMonitor.Types
import Kernel.External.EventTracking.Interface.Types (EventTrackingReq (..))
import Kernel.Prelude
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Types.Common
import Kernel.Types.Error
import Kernel.Utils.Common

pushEvent ::
  ( EncFlow m r,
    CoreMetrics m,
    MonadFlow m,
    HasRequestId r,
    MonadReader r m,
    HasField "sessionId" r (Maybe Text)
  ) =>
  AppMonitorCfg ->
  EventTrackingReq ->
  m ()
pushEvent cfg req = pushEvents cfg [req]

pushEvents ::
  ( EncFlow m r,
    CoreMetrics m,
    MonadFlow m,
    HasRequestId r,
    MonadReader r m,
    HasField "sessionId" r (Maybe Text)
  ) =>
  AppMonitorCfg ->
  [EventTrackingReq] ->
  m ()
pushEvents _ [] = pure ()
pushEvents cfg reqs = do
  now <- getCurrentTime
  mbSessionId <- asks (.sessionId)
  let (skipped, events) = partitionEithers $ map (\req -> maybe (Left req.eventName) Right $ toAppMonitorEvent cfg now mbSessionId req) reqs
      appMonitorClient = client (Proxy :: Proxy AppMonitorIngestAPI)
  unless (null skipped) $
    logWarning $ "AppMonitor: skipped events without os or package name: " <> show skipped
  unless (null events) $
    void $
      callAPI cfg.baseUrl (appMonitorClient events) "appMonitorIngestEvents" appMonitorIngestAPI
        >>= fromEitherM (\err -> InternalError $ "Failed to call app-monitor ingest: " <> show err)

toAppMonitorEvent :: AppMonitorCfg -> UTCTime -> Maybe Text -> EventTrackingReq -> Maybe AppMonitorEvent
toAppMonitorEvent cfg now mbSessionId req = do
  platform <- req.platform
  appPackageName <- req.appPackageName
  pure
    AppMonitorEvent
      { sessionId = fromMaybe "" mbSessionId,
        userId = Just req.customerId,
        timestamp = toMillis (fromMaybe now req.timestamp),
        event_type = cfg.eventType,
        event_name = req.eventName,
        event_payload = req.attributes,
        metadata = A.object ["source" A..= ("backend" :: Text)],
        os = show platform,
        packageName = appPackageName
      }

toMillis :: UTCTime -> Int64
toMillis = round . (* 1000) . utcTimeToPOSIXSeconds
