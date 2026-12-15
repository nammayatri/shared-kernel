{-
  Copyright 2022-23, Juspay India Pvt Ltd

  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program is

  distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS

  FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of the GNU Affero

  General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Kernel.External.EventTracking.AppMonitor.Types where

import Data.Aeson (Value)
import Kernel.Prelude

data AppMonitorEvent = AppMonitorEvent
  { sessionId :: Text,
    userId :: Maybe Text,
    timestamp :: Int64,
    event_type :: Text,
    event_name :: Text,
    event_payload :: Value,
    metadata :: Value,
    os :: Text,
    packageName :: Text
  }
  deriving (Show, Generic, ToJSON, FromJSON)

data AppMonitorResp = AppMonitorResp
  deriving (Show, Generic, ToJSON)
