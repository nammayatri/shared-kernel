{-
  Copyright 2022-23, Juspay India Pvt Ltd

  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program is

  distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS

  FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of the GNU Affero

  General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Kernel.Types.Logging where

import EulerHS.Prelude
import Kernel.Utils.Dhall (FromDhall)

data LogLevel = DEBUG | INFO | WARNING | ERROR
  deriving (Generic, Show, Eq, Ord, FromDhall, ToJSON, FromJSON)

-- | Per-API value stored in the @log_levels@ system config.
--
-- The JSON is backward- and forward-compatible with the previous bare-'LogLevel'
-- format:
--
--   * @"DEBUG"@         -> always apply DEBUG            (staggerPercentage = Nothing)
--   * @["DEBUG", "10"]@ -> apply DEBUG to ~10% of hits   (staggerPercentage = Just 10)
--
-- Entries without a stagger serialize back to a bare string, so an older release
-- (which decodes a plain 'LogLevel') keeps working if a revert leaves the new
-- config in the DB.
data DynamicLogLevel = DynamicLogLevel
  { logLevel :: LogLevel,
    staggerPercentage :: Maybe Int
  }
  deriving (Generic, Show, Eq)

instance FromJSON DynamicLogLevel where
  parseJSON v =
    (flip DynamicLogLevel Nothing <$> parseJSON v)
      <|> ( do
              (lvl, pct) <- parseJSON v
              pure $ DynamicLogLevel lvl (readMaybe (toString (pct :: Text)))
          )

instance ToJSON DynamicLogLevel where
  toJSON (DynamicLogLevel lvl Nothing) = toJSON lvl
  toJSON (DynamicLogLevel lvl (Just pct)) = toJSON (lvl, show pct :: Text)

class Log m where
  logOutput :: LogLevel -> Text -> m ()
  withLogTag :: Text -> m a -> m a

  -- | Per-request IO profiling hook: @withIOProfile kind op target action@ runs
  -- @action@ and, when the request has an IO profiler, records it as one event.
  -- The event is marked failed when @action@ throws. A no-op unless the monad
  -- provides a profiler (see "Kernel.Tools.IOProfiler").
  withIOProfile :: Text -> Text -> Text -> m a -> m a
  withIOProfile kind op target = withIOProfileChecked kind op target (const True)

  -- | Like 'withIOProfile', for an action that reports failure in its result
  -- (e.g. an 'Either'): @isOk@ says whether the result counts as a success.
  withIOProfileChecked :: Text -> Text -> Text -> (a -> Bool) -> m a -> m a
  withIOProfileChecked _ _ _ _ action = action

data LoggerConfig = LoggerConfig
  { level :: LogLevel,
    logToFile :: Bool,
    logFilePath :: FilePath,
    logToConsole :: Bool,
    logRawSql :: Bool,
    prettyPrinting :: Bool
  }
  deriving (Generic, FromDhall)

defaultLoggerConfig :: LoggerConfig
defaultLoggerConfig =
  LoggerConfig
    { level = DEBUG,
      logFilePath = "/tmp/default",
      logToFile = False,
      logToConsole = False,
      logRawSql = False,
      prettyPrinting = False
    }
