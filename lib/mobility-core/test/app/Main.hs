{-
  Copyright 2022-23, Juspay India Pvt Ltd

  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program is

  distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS

  FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of the GNU Affero

  General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Main where

import APIExceptions
import Centesimal
import ClickhouseValueTests (clickhouseValueTests)
import ComputeIntersectionTests
import DistanceCalculation
import EulerHS.Prelude
import HdfcCbxMapping (hdfcCbxMappingTests)
import HedisClusterPipeline (hedisClusterPipelineTests)
import IOProfilerTests (ioProfilerTests)
import Jose (joseTests)
import KmsSecrets (kmsSecretsTests)
import MorthV2CryptoTests (morthV2CryptoTests)
import MultiModalVehicleType
import OsrmNavigationRoute (osrmNavigationRouteTests)
import OsrmRoadTierTraffic (osrmRoadTierTrafficTests)
import PartialIndexTests
import Predicates
import SettlementEmail
import SignatureAuth
import SlidingWindowLimiter
import SnippetsCheck (snippetsCheckTests)
import Test.Tasty
import Version
import XyneSpacesTypes

main :: IO ()
main = defaultMain =<< specs

specs :: IO TestTree
specs = do
  redisClusterTests <- hedisClusterPipelineTests
  return $ testGroup "Tests" [unitTests, redisClusterTests]
  where
    unitTests =
      testGroup
        "Unit tests"
        [ joseTests,
          hdfcCbxMappingTests,
          computeIntersectionTests,
          centesimalTests,
          clickhouseValueTests,
          signatureAuthTests,
          httpExceptionTests,
          slidingWindowLimiterTests,
          distanceCalculation,
          readVersionTests,
          snippetsCheckTests,
          predicatesTests,
          settlementEmailTests,
          partialIndexTests,
          xyneSpacesTypeTests,
          morthV2CryptoTests,
          kmsSecretsTests,
          multiModalVehicleTypeTests,
          osrmNavigationRouteTests,
          osrmRoadTierTrafficTests,
          ioProfilerTests
        ]
