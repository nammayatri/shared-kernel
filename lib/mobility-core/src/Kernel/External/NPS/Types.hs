{-# LANGUAGE TemplateHaskell #-}

module Kernel.External.NPS.Types where

import Data.Aeson.Types
import EulerHS.Prelude
import Kernel.Beam.Lib.UtilsTH (mkBeamInstancesForEnumAndList)
import Kernel.Storage.Esqueleto (derivePersistField)

-- | Central Recordkeeping Agencies we can register National Pension System subscribers with.
data NPSService = KFin
  deriving (Show, Read, Eq, Ord, Generic)

$(mkBeamInstancesForEnumAndList ''NPSService)
derivePersistField "NPSService"

-- Hand-written: a generically derived single-constructor enum encodes as @[]@.
instance FromJSON NPSService where
  parseJSON (String "KFin") = pure KFin
  parseJSON (String _) = parseFail "Expected \"KFin\""
  parseJSON e = typeMismatch "String" e

instance ToJSON NPSService where
  toJSON = String . show
