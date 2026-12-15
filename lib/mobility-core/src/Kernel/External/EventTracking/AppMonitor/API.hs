{-
  Copyright 2022-23, Juspay India Pvt Ltd

  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program is

  distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS

  FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of the GNU Affero

  General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Kernel.External.EventTracking.AppMonitor.API
  ( AppMonitorIngestAPI,
    appMonitorIngestAPI,
  )
where

import qualified Data.List.NonEmpty as NE
import Kernel.External.EventTracking.AppMonitor.Types
import Kernel.Prelude
import qualified Network.HTTP.Media as M
import Servant

data AppMonitorEmptyResponse deriving (Typeable)

instance Accept AppMonitorEmptyResponse where
  contentTypes _ = NE.fromList ["application" M.// "json", "*" M.// "*"]

instance MimeUnrender AppMonitorEmptyResponse AppMonitorResp where
  mimeUnrender _ _ = Right AppMonitorResp

type AppMonitorIngestAPI =
  "internal" :> "ingest" :> "events"
    :> ReqBody '[JSON] [AppMonitorEvent]
    :> Post '[AppMonitorEmptyResponse] AppMonitorResp

appMonitorIngestAPI :: Proxy AppMonitorIngestAPI
appMonitorIngestAPI = Proxy
