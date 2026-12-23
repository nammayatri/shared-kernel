module Kernel.Types.CloudTag
  ( cloudNameToCode,
    localCloudCode,
    kvCloudFallbackEnabledFor,
    kvMultiCloudReadEnabledFor,
    kvCloudDigitReadEnabledFor,
    tagLocalGuid,
    cloudCodeOfId,
    tagLocalShortId,
    cloudCodeOfShortId,
    taggedShortIdLength,
  )
where

import Data.Char (digitToInt, intToDigit, isDigit)
import qualified Data.Text as T
import EulerHS.KVConnector.CloudTag (cloudCodeOfGuid, cloudNameToCode, localCloudCode, tagGuidWithCloud)
import Kernel.Prelude

kvCloudFallbackEnabledFor :: Maybe [Text] -> Bool
kvCloudFallbackEnabledFor = maybe False localCloudListed

kvMultiCloudReadEnabledFor :: Maybe [Text] -> Bool
kvMultiCloudReadEnabledFor = maybe False localCloudListed

kvCloudDigitReadEnabledFor :: Maybe [Text] -> Bool
kvCloudDigitReadEnabledFor = maybe True localCloudListed

localCloudListed :: [Text] -> Bool
localCloudListed clouds = maybe False (`elem` mapMaybe (cloudNameToCode . T.unpack) clouds) localCloudCode

tagLocalGuid :: Text -> Text
tagLocalGuid guid = maybe guid (`tagGuidWithCloud` guid) localCloudCode

cloudCodeOfId :: Text -> Maybe Int
cloudCodeOfId = cloudCodeOfGuid

tagLocalShortId :: Text -> Text
tagLocalShortId shortId = maybe shortId (\code -> shortId <> T.singleton (intToDigit code)) localCloudCode

taggedShortIdLength :: Int
taggedShortIdLength = 11

cloudCodeOfShortId :: Text -> Maybe Int
cloudCodeOfShortId shortId
  | T.length shortId == taggedShortIdLength && isDigit (T.last shortId) = Just (digitToInt (T.last shortId))
  | otherwise = Nothing
