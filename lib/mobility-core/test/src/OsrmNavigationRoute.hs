{-
  Copyright 2022-23, Juspay India Pvt Ltd

  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program is

  distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS

  FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of the GNU Affero

  General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module OsrmNavigationRoute where

import Data.Aeson ((.=))
import qualified Data.Aeson as A
import qualified Data.Text as T
import EulerHS.Prelude
import Kernel.External.Maps.OSRM.RoadsClient
  ( Location (..),
    MatchedPoint (..),
    NavigationCoordinates (..),
    NavigationMatchRefusal (..),
    NavigationMatchResp (..),
    NavigationMatching (..),
    NavigationRoute,
    OsrmMatchedPointsResp (..),
    OsrmNavigationRouteResp,
    Polyline6Points (..),
    ViaPoint (..),
    firstAndLastIndex,
    guideFallbackReasonFromBody,
    guidePointSnapRadiusMeters,
    navigationCoordinates,
    navigationMatchRefusalFromBody,
    navigationRouteResp,
    noMatchReasonFromBody,
  )
import Kernel.External.Maps.Types (LatLong (..))
import Test.Tasty
import Test.Tasty.HUnit
import Web.HttpApiData (toUrlPiece)

origin, via1, via2, stop1, destination :: LatLong
origin = LatLong 12.94225 77.62204
via1 = LatLong 12.94253 77.62264
via2 = LatLong 12.94389 77.62110
stop1 = LatLong 12.94400 77.62000
destination = LatLong 12.94481 77.61974

-- | A guide point without a hint.
unhinted :: LatLong -> ViaPoint
unhinted point = ViaPoint point Nothing

withoutGuidePoints :: TestTree
withoutGuidePoints =
  testCase "without guide points every coordinate is a stop and no extra parameters are sent" $ do
    let coordinates = navigationCoordinates origin [] [destination] Nothing
    routeCoordinates coordinates @?= [origin, destination]
    stopIndices coordinates @?= Nothing
    radiusValues coordinates @?= Nothing
    bearingValues coordinates @?= Nothing
    hintValues coordinates @?= Nothing

guidePointsArePassThrough :: TestTree
guidePointsArePassThrough =
  testCase "guide points come between the origin and the destination and are not stops" $ do
    let coordinates = navigationCoordinates origin (map unhinted [via1, via2]) [destination] Nothing
    routeCoordinates coordinates @?= [origin, via1, via2, destination]
    stopIndices coordinates @?= Just "0;3"

guidePointsBeforeEveryStop :: TestTree
guidePointsBeforeEveryStop =
  testCase "every waypoint after the guide points stays a stop" $ do
    let coordinates = navigationCoordinates origin (map unhinted [via1, via2]) [stop1, destination] Nothing
    routeCoordinates coordinates @?= [origin, via1, via2, stop1, destination]
    stopIndices coordinates @?= Just "0;3;4"

guidePointsHaveBoundedRadius :: TestTree
guidePointsHaveBoundedRadius =
  testCase "only the guide points have a bounded snap radius" $ do
    let coordinates = navigationCoordinates origin (map unhinted [via1, via2]) [destination] Nothing
        radius = show guidePointSnapRadiusMeters
    radiusValues coordinates @?= Just ("unlimited;" <> radius <> ";" <> radius <> ";unlimited")

headingCoversEveryCoordinate :: TestTree
headingCoversEveryCoordinate =
  testCase "the heading is for the origin only, with an empty entry for each other coordinate" $ do
    bearingValues (navigationCoordinates origin [] [destination] (Just 90)) @?= Just "90,45;"
    bearingValues (navigationCoordinates origin (map unhinted [via1, via2]) [destination] (Just 90)) @?= Just "90,45;;;"

headingWrapsAround :: TestTree
headingWrapsAround =
  testCase "a heading past 360 degrees wraps around" $
    bearingValues (navigationCoordinates origin [] [destination] (Just 365))
      @?= Just "5,45;"

noHintsParameterWithoutHints :: TestTree
noHintsParameterWithoutHints =
  testCase "guide points without hints send no hints, as before hints existed" $
    hintValues (navigationCoordinates origin (map unhinted [via1, via2]) [destination] Nothing)
      @?= Nothing

hintsOnlyForGuidePoints :: TestTree
hintsOnlyForGuidePoints =
  testCase "hints are sent for the guide points that have one, empty for every other coordinate" $ do
    let viaPoints = [ViaPoint via1 (Just "hintA"), ViaPoint via2 Nothing]
        coordinates = navigationCoordinates origin viaPoints [stop1, destination] Nothing
    routeCoordinates coordinates @?= [origin, via1, via2, stop1, destination]
    hintValues coordinates @?= Just ";hintA;;;"

hintsForEveryGuidePoint :: TestTree
hintsForEveryGuidePoint =
  testCase "with a hint for every guide point, only the origin and the destination are empty" $
    hintValues (navigationCoordinates origin [ViaPoint via1 (Just "hintA"), ViaPoint via2 (Just "hintB")] [destination] Nothing)
      @?= Just ";hintA;hintB;"

readsMatchedPoints :: TestTree
readsMatchedPoints =
  testCase "a /match answer gives each point's road, distance and hint, and nothing for a point it could not place" $ do
    let body =
          A.object
            [ "code" .= ("Ok" :: Text),
              "matchings" .= [A.object ["confidence" .= (0.9 :: Double), "distance" .= (120.5 :: Double)]],
              "tracepoints"
                .= [ A.object
                       [ "location" .= [77.627954, 12.937884 :: Double],
                         "name" .= ("Inner Ring Road" :: Text),
                         "distance" .= (23.1 :: Double),
                         "hint" .= ("WPsAgP___38" :: Text),
                         "matchings_index" .= (0 :: Int),
                         "waypoint_index" .= (0 :: Int),
                         "alternatives_count" .= (2 :: Int)
                       ],
                     A.Null
                   ]
            ]
    (A.decode (A.encode body) :: Maybe OsrmMatchedPointsResp)
      @?= Just
        ( OsrmMatchedPointsResp
            [ Just (MatchedPoint (Location (LatLong 12.937884 77.627954)) (Just "Inner Ring Road") 23.1 "WPsAgP___38"),
              Nothing
            ]
        )

noMatchCarriesOn :: TestTree
noMatchCarriesOn =
  testCase "when /match places none of the points, or gets too many, the caller carries on without hints" $ do
    noMatchReasonFromBody "{\"code\":\"NoMatch\",\"message\":\"Could not match the trace.\"}" @?= Just "NoMatch"
    noMatchReasonFromBody "{\"code\":\"TooBig\",\"message\":\"Too many trace coordinates\"}" @?= Just "TooBig"
    noMatchReasonFromBody "{\"code\":\"InvalidUrl\",\"message\":\"URL string malformed\"}" @?= Nothing
    noMatchReasonFromBody "<html>502 Bad Gateway</html>" @?= Nothing

fallsBackWhenPointsDontFitTheRoads :: TestTree
fallsBackWhenPointsDontFitTheRoads =
  testCase "guide points are dropped when OSRM finds no road for one or cannot connect them" $ do
    guideFallbackReasonFromBody "{\"code\":\"NoSegment\",\"message\":\"Could not find a matching segment for coordinate 1\"}" @?= Just "NoSegment"
    guideFallbackReasonFromBody "{\"code\":\"NoRoute\",\"message\":\"Impossible route between points\"}" @?= Just "NoRoute"

doesNotFallBackOnOtherFailures :: TestTree
doesNotFallBackOnOtherFailures =
  testCase "other OSRM errors and unreadable bodies do not drop the guide points" $ do
    guideFallbackReasonFromBody "{\"code\":\"InvalidValue\",\"message\":\"Exclude flag combination is not supported.\"}" @?= Nothing
    guideFallbackReasonFromBody "<html>502 Bad Gateway</html>" @?= Nothing
    guideFallbackReasonFromBody "" @?= Nothing

-- | An OSRM route response with one step, carrying fields navigation doesn't read next to the ones it does.
osrmResponse :: [A.Value] -> A.Value
osrmResponse intersections =
  A.object
    [ "code" .= ("Ok" :: Text),
      "waypoints" .= [A.object ["hint" .= ("f8ydjf" :: Text), "location" .= startPoint]],
      "routes"
        .= [ A.object
               [ "geometry" .= stepGeometry,
                 "distance" .= (154.9 :: Double),
                 "duration" .= (25.3 :: Double),
                 "weight" .= (25.3 :: Double),
                 "weight_name" .= ("routability" :: Text),
                 "legs"
                   .= [ A.object
                          [ "distance" .= (154.9 :: Double),
                            "duration" .= (25.3 :: Double),
                            "weight" .= (25.3 :: Double),
                            "summary" .= ("Mahatma Gandhi Road" :: Text),
                            "annotation" .= annotation,
                            "steps"
                              .= [ A.object
                                     [ "geometry" .= stepGeometry,
                                       "distance" .= (154.9 :: Double),
                                       "duration" .= (25.3 :: Double),
                                       "weight" .= (25.3 :: Double),
                                       "mode" .= ("driving" :: Text),
                                       "driving_side" .= ("right" :: Text),
                                       "name" .= ("Mahatma Gandhi Road" :: Text),
                                       "maneuver" .= A.object (maneuver <> ["bearing_before" .= (0 :: Double)]),
                                       "intersections" .= intersections
                                     ]
                                 ]
                          ]
                      ]
               ]
           ]
    ]

-- | What the navigation route keeps of 'osrmResponse'.
trimmedResponse :: A.Value
trimmedResponse =
  A.object
    [ "code" .= ("Ok" :: Text),
      "tollsAvoided" .= False,
      "followsSearchRoute" .= True,
      "routes"
        .= [ A.object
               [ "geometry" .= stepGeometry,
                 "distance" .= (154.9 :: Double),
                 "duration" .= (25.3 :: Double),
                 "legs"
                   .= [ A.object
                          [ "distance" .= (154.9 :: Double),
                            "duration" .= (25.3 :: Double),
                            "annotation" .= annotation,
                            "steps"
                              .= [ A.object
                                     [ "geometry" .= stepGeometry,
                                       "distance" .= (154.9 :: Double),
                                       "duration" .= (25.3 :: Double),
                                       "name" .= ("Mahatma Gandhi Road" :: Text),
                                       "maneuver" .= A.object (maneuver <> ["bearing_before" .= (0 :: Double)]),
                                       "intersections" .= [A.object ["location" .= startPoint]]
                                     ]
                                 ]
                          ]
                      ]
               ]
           ]
    ]

startPoint :: [Double]
startPoint = [77.60658, 12.975523]

stepGeometry :: Text
stepGeometry = "ey}vWgjv_sCdL}t@fDoTVyA|@iG"

maneuver :: [(A.Key, A.Value)]
maneuver = ["location" .= startPoint, "bearing_after" .= (104 :: Double), "type" .= ("depart" :: Text), "modifier" .= ("left" :: Text)]

annotation :: A.Value
annotation =
  A.object
    [ "distance" .= [96.5, 58.4 :: Double],
      "duration" .= [14.5, 10.8 :: Double],
      "speed" .= [6.7, 5.4 :: Double],
      "nodes" .= [245618233, 1336721086, 9124871110 :: Integer]
    ]

fullIntersection :: A.Value
fullIntersection = A.object ["location" .= startPoint, "bearings" .= [104 :: Int], "entry" .= [True], "out" .= (0 :: Int)]

keepsOnlyNavigationFields :: TestTree
keepsOnlyNavigationFields =
  testCase "the route keeps only the fields navigation reads, under OSRM's names, plus the two flags" $ do
    let decoded = A.decode (A.encode (osrmResponse [fullIntersection])) :: Maybe OsrmNavigationRouteResp
    A.toJSON . navigationRouteResp False True <$> decoded @?= Just trimmedResponse

refusesStepWithoutIntersections :: TestTree
refusesStepWithoutIntersections =
  testCase "a step without intersections is refused, as the navigation engine would crash on it" $
    (A.decode (A.encode (osrmResponse [])) :: Maybe OsrmNavigationRouteResp)
      @?= Nothing

-- | An OSRM route along two points, asked without node ids.
routeWithoutNodes :: [(A.Key, A.Value)]
routeWithoutNodes =
  [ "geometry" .= stepGeometry,
    "distance" .= (154.9 :: Double),
    "duration" .= (25.3 :: Double),
    "legs"
      .= [ A.object
             [ "distance" .= (154.9 :: Double),
               "duration" .= (25.3 :: Double),
               "annotation" .= A.object ["distance" .= [96.5, 58.4 :: Double], "duration" .= [14.5, 10.8 :: Double], "speed" .= [6.7, 5.4 :: Double]],
               "steps"
                 .= [ A.object
                        [ "geometry" .= stepGeometry,
                          "distance" .= (154.9 :: Double),
                          "duration" .= (25.3 :: Double),
                          "name" .= ("Mahatma Gandhi Road" :: Text),
                          "maneuver" .= A.object (maneuver <> ["bearing_before" .= (0 :: Double)]),
                          "intersections" .= [fullIntersection]
                        ]
                    ]
             ]
         ]
  ]

readsNavigationMatch :: TestTree
readsNavigationMatch =
  testCase "a navigation match is read as a route with its confidence, and where each point landed" $ do
    let matchedPoint = A.object ["location" .= startPoint, "name" .= ("" :: Text), "distance" .= (4.2 :: Double), "hint" .= ("f8ydjf" :: Text), "matchings_index" .= (0 :: Int)]
        body =
          A.object
            [ "code" .= ("Ok" :: Text),
              "matchings" .= [A.object (("confidence" .= (0.97 :: Double)) : routeWithoutNodes)],
              "tracepoints" .= [matchedPoint, A.Null]
            ]
        expectedRoute = A.decode (A.encode (A.object routeWithoutNodes)) :: Maybe NavigationRoute
    case A.decode (A.encode body) of
      Just (NavigationMatchResp [NavigationMatching matchConfidence matchedRoute] [Just (MatchedPoint _ _ movedMeters _), Nothing]) -> do
        matchConfidence @?= 0.97
        Just matchedRoute @?= expectedRoute
        movedMeters @?= 4.2
      other -> assertFailure $ "unexpected match: " <> show other

navigationMatchStopsOnlyAtTheEnds :: TestTree
navigationMatchStopsOnlyAtTheEnds =
  testCase "only the first and the last matched point are stops" $ do
    firstAndLastIndex 2 @?= "0;1"
    firstAndLastIndex 120 @?= "0;119"

navigationMatchRefusals :: TestTree
navigationMatchRefusals =
  testCase "a navigation match OSRM cannot make is refused with the reason, and any other failure is not a refusal" $ do
    navigationMatchRefusalFromBody "{\"code\":\"NoMatch\",\"message\":\"Could not match the trace.\"}" @?= Just (NavigationMatchRefusal "NoMatch" Nothing)
    navigationMatchRefusalFromBody "{\"code\":\"TooBig\",\"message\":\"Too many trace coordinates\"}" @?= Just (NavigationMatchRefusal "TooBig" Nothing)
    navigationMatchRefusalFromBody "{\"code\":\"NoSegment\",\"message\":\"Could not find a matching segment for coordinate 17\"}" @?= Just (NavigationMatchRefusal "NoSegment" (Just 17))
    navigationMatchRefusalFromBody "{\"code\":\"NoSegment\"}" @?= Just (NavigationMatchRefusal "NoSegment" Nothing)
    navigationMatchRefusalFromBody "{\"code\":\"InvalidUrl\",\"message\":\"URL string malformed\"}" @?= Nothing
    navigationMatchRefusalFromBody "<html>502 Bad Gateway</html>" @?= Nothing

navigationMatchSendsPolyline6 :: TestTree
navigationMatchSendsPolyline6 =
  testCase "points sent to a navigation match are written as one polyline6 line, with 6 decimals" $ do
    toUrlPiece (Polyline6Points [LatLong 38.5 (-120.2), LatLong 40.7 (-120.95), LatLong 43.252 (-126.453)])
      @?= "polyline6(_izlhA~rlgdF_{geC~ywl@_kwzCn`{nI)"
    toUrlPiece (Polyline6Points [LatLong 12.971599 77.594563, LatLong 12.9716 77.594564])
      @?= "polyline6(}cvvWe{~~rCAA)"

-- | 400 points of a long trip, with the float noise the quote's thinned points carry (e.g. 12.936340000000001), as
-- both the navigation match and the matched-points call send them.
longTripPoints :: [LatLong]
longTripPoints = [LatLong (12.93538 + fromIntegral i * 0.000661 + 1.0e-15) (77.61337 + fromIntegral i * 0.000253 - 1.0e-14) | i <- [0 .. 399 :: Int]]

polyline6FitsTheUrlLimit :: TestTree
polyline6FitsTheUrlLimit =
  testCase "400 points as polyline6, with one radius each, stay well under the OSRM proxy's 8 KB request line" $ do
    let coordinates = toUrlPiece (Polyline6Points longTripPoints)
        radiuses = T.intercalate "%3B" (replicate (length longTripPoints) "20")
    assertBool ("polyline6 coordinates take " <> show (T.length coordinates) <> " characters") (T.length coordinates < 4000)
    assertBool "coordinates and radiuses together are under 8 KB" (T.length coordinates + T.length radiuses < 8192)

osrmNavigationRouteTests :: TestTree
osrmNavigationRouteTests =
  testGroup
    "OSRM navigation route"
    [ withoutGuidePoints,
      guidePointsArePassThrough,
      guidePointsBeforeEveryStop,
      guidePointsHaveBoundedRadius,
      headingCoversEveryCoordinate,
      headingWrapsAround,
      noHintsParameterWithoutHints,
      hintsOnlyForGuidePoints,
      hintsForEveryGuidePoint,
      readsMatchedPoints,
      noMatchCarriesOn,
      fallsBackWhenPointsDontFitTheRoads,
      doesNotFallBackOnOtherFailures,
      keepsOnlyNavigationFields,
      refusesStepWithoutIntersections,
      readsNavigationMatch,
      navigationMatchStopsOnlyAtTheEnds,
      navigationMatchRefusals,
      navigationMatchSendsPolyline6,
      polyline6FitsTheUrlLimit
    ]
