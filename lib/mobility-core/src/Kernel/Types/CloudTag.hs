module Kernel.Types.CloudTag
  ( cloudNameToCode,
    localCloudCode,
    kvCloudFallbackEnabledFor,
    kvMultiCloudReadEnabledFor,
    tagLocalGuid,
    cloudCodeOfId,
  )
where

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
