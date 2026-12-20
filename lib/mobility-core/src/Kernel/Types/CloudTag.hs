module Kernel.Types.CloudTag
  ( cloudNameToCode,
    localCloudCode,
    kvCloudFallbackEnabledFor,
    kvMultiCloudReadEnabledFor,
    tagLocalGuid,
    cloudCodeOfId,
    tagLocalShortId,
    cloudCodeOfShortId,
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

localCloudListed :: [Text] -> Bool
localCloudListed clouds = maybe False (`elem` mapMaybe (cloudNameToCode . T.unpack) clouds) localCloudCode

tagLocalGuid :: Text -> Text
tagLocalGuid guid = maybe guid (`tagGuidWithCloud` guid) localCloudCode

cloudCodeOfId :: Text -> Maybe Int
cloudCodeOfId = cloudCodeOfGuid

-- | A short id keeps its length: the last character becomes the local cloud's digit.
tagLocalShortId :: Text -> Text
tagLocalShortId shortId
  | T.null shortId = shortId
  | otherwise = maybe shortId (\code -> T.dropEnd 1 shortId <> T.singleton (intToDigit code)) localCloudCode

-- | The cloud digit a short id ends with. Short ids made before tagging end in any character,
-- so a digit here is only a hint for those.
cloudCodeOfShortId :: Text -> Maybe Int
cloudCodeOfShortId shortId
  | T.null shortId = Nothing
  | isDigit (T.last shortId) = Just (digitToInt (T.last shortId))
  | otherwise = Nothing
