{-
  Copyright 2022-23, Juspay India Pvt Ltd

  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program is

  distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS

  FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of the GNU Affero

  General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Kernel.External.EventTracking.Interface
  ( pushEvent,
    module Reexport,
  )
where

import Kernel.External.Encryption
import qualified Kernel.External.EventTracking.AppMonitor.Config as Fields
import qualified Kernel.External.EventTracking.AppMonitor.Flow as AppMonitorFlow
import qualified Kernel.External.EventTracking.Breeze.Config as Fields
import qualified Kernel.External.EventTracking.Breeze.Flow as BreezeFlow
import qualified Kernel.External.EventTracking.Clevertap.Config as Fields
import qualified Kernel.External.EventTracking.Clevertap.Flow as ClevertapFlow
import qualified Kernel.External.EventTracking.FirebaseAnalytics.Config as Fields
import qualified Kernel.External.EventTracking.FirebaseAnalytics.Flow as FirebaseAnalyticsFlow
import Kernel.External.EventTracking.Interface.Types as Reexport
import qualified Kernel.External.EventTracking.Moengage.Config as Fields
import qualified Kernel.External.EventTracking.Moengage.Flow as MoengageFlow
import Kernel.Prelude
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Types.Common
import Kernel.Utils.Common (HasRequestId, logDebug)

-- | Push event to event tracking provider - dispatches to appropriate provider.
--
-- The per-provider @enabled@ kill switch is enforced here rather than inside
-- each provider's Flow, so a new provider cannot forget to honour it.
pushEvent ::
  ( EncFlow m r,
    CoreMetrics m,
    MonadFlow m,
    HasRequestId r,
    MonadReader r m,
    HasField "sessionId" r (Maybe Text)
  ) =>
  EventTrackingServiceConfig ->
  EventTrackingReq ->
  m ()
pushEvent config req
  | not (isEnabled config) =
    logDebug $ "EventTracking: " <> providerName config <> " is disabled, skipping event " <> req.eventName
  | otherwise = case config of
    MoengageConfig moengageCfg -> MoengageFlow.pushEvent moengageCfg req
    ClevertapConfig clevertapCfg -> ClevertapFlow.pushEvent clevertapCfg req
    FirebaseAnalyticsConfig firebaseCfg -> FirebaseAnalyticsFlow.pushEvent firebaseCfg req
    BreezeConfig breezeCfg -> BreezeFlow.pushEvent breezeCfg req
    AppMonitorConfig appMonitorCfg -> AppMonitorFlow.pushEvent appMonitorCfg req

isEnabled :: EventTrackingServiceConfig -> Bool
isEnabled = \case
  MoengageConfig cfg -> cfg.enabled
  ClevertapConfig cfg -> cfg.enabled
  FirebaseAnalyticsConfig cfg -> cfg.enabled
  BreezeConfig cfg -> cfg.enabled
  AppMonitorConfig cfg -> cfg.enabled

providerName :: EventTrackingServiceConfig -> Text
providerName = \case
  MoengageConfig _ -> "Moengage"
  ClevertapConfig _ -> "Clevertap"
  FirebaseAnalyticsConfig _ -> "FirebaseAnalytics"
  BreezeConfig _ -> "Breeze"
  AppMonitorConfig _ -> "AppMonitor"
