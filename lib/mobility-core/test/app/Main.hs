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
import InMemCache (inMemCacheTests)
import InMemCacheConcurrency (inMemCacheConcurrencyTests)
import InMemCacheEdgeCases (inMemCacheEdgeCaseTests)
import InMemCacheFinalRound (inMemCacheFinalRoundTests)
import InMemCacheResilience (inMemCacheResilienceTests)
import InMemCacheReviewFixes (inMemCacheReviewFixesTests)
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
import qualified System.Environment as Env
import Test.Tasty
import Version
import XyneSpacesTypes

main :: IO ()
main = defaultMain =<< specs

specs :: IO TestTree
specs = do
  redisClusterTests <- hedisClusterPipelineTests
  -- The in-memory cache tests are timing-heavy: storms, cancels, wait limits of tens of
  -- milliseconds. On a throttled or busy machine, such as a nix builder, their timing
  -- assumptions fail, so they run only when INMEM_CACHE_TESTS is set and a package build
  -- skips them. Each is capped at 2 minutes, so a starved run fails instead of hanging.
  runInMemTests <- isJust <$> Env.lookupEnv "INMEM_CACHE_TESTS"
  return $ testGroup "Tests" ([unitTests] <> [inMemTests | runInMemTests] <> [redisClusterTests])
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
          osrmRoadTierTrafficTests
        ]
    inMemTests =
      localOption (mkTimeout 120000000) $
        testGroup
          "In-memory cache (INMEM_CACHE_TESTS)"
          [ inMemCacheTests,
            inMemCacheConcurrencyTests,
            inMemCacheEdgeCaseTests,
            inMemCacheFinalRoundTests,
            inMemCacheResilienceTests,
            inMemCacheReviewFixesTests
          ]
