{-
  Copyright 2022-23, Juspay India Pvt Ltd

  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program is

  distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS

  FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of the GNU Affero

  General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# LANGUAGE DerivingVia #-}

module Kernel.External.Maps.OSRM.RoadsClient where

import Data.Aeson
import qualified Data.Aeson as A
import qualified Data.ByteString.Lazy as LBS
import Data.Char (isDigit)
import qualified Data.List.NonEmpty as NE
import Data.OpenApi (NamedSchema (..), ToSchema (..), declareSchema, fromAesonOptions, genericDeclareNamedSchema)
import qualified Data.Text as T
import qualified Data.Vector as V
import EulerHS.Prelude ((...))
import qualified EulerHS.Types as Euler
import qualified Kernel.External.Maps.Google.PolyLinePoints as PolyLine
import qualified Kernel.External.Maps.Interface.Types as GetDistancesReq (GetDistancesReq (..))
import qualified Kernel.External.Maps.Interface.Types as GetRoutesReq (GetRoutesReq (..))
import qualified Kernel.External.Maps.Interface.Types as Maps
import qualified Kernel.External.Maps.Types as Maps
import Kernel.Prelude hiding (unlines)
import Kernel.Streaming.Kafka.Producer.Types (HasKafkaProducer)
import qualified Kernel.Tools.Metrics.CoreMetrics as Metrics
import Kernel.Types.App
import Kernel.Types.Error
import Kernel.Utils.Common
import qualified Kernel.Utils.ExternalAPICallLogging as ApiCallLogger
import Kernel.Utils.GenericPretty
import Kernel.Utils.JSON (camelToSnakeCase, removeNullFields)
import Servant hiding (throwError)
import Servant.Client (ClientError (..), ResponseF (..))

-- types

data OSRMProfile = Driving | Walking | Bicycling
  deriving (Show, Eq)

instance ToHttpApiData OSRMProfile where
  toUrlPiece Driving = "driving"
  toUrlPiece Walking = "foot"
  toUrlPiece Bicycling = "bicycle"

-- Convert from Maps.TravelMode to OSRMProfile
toOSRMProfile :: Maps.TravelMode -> OSRMProfile
toOSRMProfile = \case
  Maps.CAR -> Driving
  Maps.MOTORCYCLE -> Driving
  Maps.BICYCLE -> Bicycling
  Maps.FOOT -> Walking

-- Helper functions for updating travel mode in requests
updateModeForGetDistancesReq :: Maps.TravelMode -> GetDistancesReq.GetDistancesReq a b -> GetDistancesReq.GetDistancesReq a b
updateModeForGetDistancesReq mode req = req {GetDistancesReq.travelMode = Just mode}

updateModeForGetRoutesReq :: Maps.TravelMode -> GetRoutesReq.GetRoutesReq -> GetRoutesReq.GetRoutesReq
updateModeForGetRoutesReq mode req = req {GetRoutesReq.mode = Just mode}

type MatchAPI =
  "match"
    :> "v1"
    :> Capture "profile" OSRMProfile
    :> Capture "coordinates" PointsList
    :> MandatoryQueryParam "overview" Text
    :> MandatoryQueryParam "steps" AlwaysTrue
    :> QueryParam "radiuses" RadiusesList
    :> MandatoryQueryParam "geometries" GeometryRespType
    :> Get '[JSON] MatchResp

type TableAPI =
  "table"
    :> "v1"
    :> Capture "profile" OSRMProfile
    :> Capture "coordinates" PointsList
    :> MandatoryQueryParam "annotations" String
    :> MandatoryQueryParam "sources" SourcesList
    :> MandatoryQueryParam "destinations" DestinationsList
    :> QueryParam "source_destination_mapping" Maps.SourceDestinationMapping
    :> Get '[JSON] OSRMTableResponse

type RouteAPI =
  "route"
    :> "v1"
    :> Capture "profile" OSRMProfile
    :> Capture "coordinates" PointsList
    :> MandatoryQueryParam "geometries" GeometryRespType
    :> MandatoryQueryParam "alternatives" Bool
    :> MandatoryQueryParam "steps" Bool
    :> QueryParam "overview" OverviewType
    :> QueryParam "annotations" AnnotationsList
    :> Get '[JSON] OSRMRouteResponse

type NearestAPI =
  "nearest"
    :> "v1"
    :> Capture "profile" OSRMProfile
    :> Capture "coordinates" PointsList
    :> QueryParam "number" Int
    :> Get '[JSON] OSRMNearestResponse

newtype PointsList = PointsList {getPointsList :: [Maps.LatLong]}

newtype SourcesList = SourcesList {getSourcesList :: [Int]}

newtype DestinationsList = DestinationsList {getDestinationsList :: [Int]}

instance ToHttpApiData PointsList where
  toUrlPiece (PointsList lst) = T.intercalate ";" $ map convertPoint lst

convertPoint :: Maps.LatLong -> Text
convertPoint (Maps.LatLong lat lon) = show lon <> "," <> show lat

data AlwaysTrue = AlwaysTrue

instance ToHttpApiData AlwaysTrue where
  toUrlPiece _ = "true"

newtype RadiusesList = RadiusesList {getRadiusesList :: [Int]}

instance ToHttpApiData RadiusesList where
  toUrlPiece (RadiusesList lst) = T.intercalate ";" $ map show lst

instance ToHttpApiData DestinationsList where
  toUrlPiece (DestinationsList lst) = T.intercalate ";" $ map show lst

instance ToHttpApiData SourcesList where
  toUrlPiece (SourcesList lst) = T.intercalate ";" $ map show lst

data GeometryRespType = GeoJson

instance ToHttpApiData GeometryRespType where
  toUrlPiece GeoJson = "geojson"

data OverviewType = OverviewFull | OverviewSimplified

instance ToHttpApiData OverviewType where
  toUrlPiece OverviewFull = "full"
  toUrlPiece OverviewSimplified = "simplified"

newtype AnnotationsList = AnnotationsList {getAnnotationsList :: [Text]}

instance ToHttpApiData AnnotationsList where
  toUrlPiece (AnnotationsList lst) = T.intercalate "," lst

data OSRMTableResponse = OSRMTableResponse
  { distances :: [[Double]],
    code :: String,
    durations :: [[Double]]
  }
  deriving stock (Generic, Show, Eq)
  deriving anyclass (FromJSON, ToJSON)

data MatchResp = MatchResp
  { matchings :: NonEmpty Route,
    tracepoints :: [Maybe Waypoint]
  }
  deriving stock (Generic, Show, Eq)
  deriving anyclass (FromJSON, ToJSON, PrettyShow)

data Route = Route
  { distance :: Double, -- meters
    duration :: Double, -- seconds
    legs :: [RouteLeg],
    confidence :: Double, -- from 0 to 1, 1 is very confident
    geometry :: RouteGeometry
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON, PrettyShow)

newtype RouteGeometry = RouteGeometry
  { coordinates :: [Location]
  }
  deriving stock (Generic, Show, Eq)
  deriving anyclass (FromJSON, ToJSON, PrettyShow)

data RouteLeg = RouteLeg
  { distance :: Double, -- meters
    duration :: Double -- seconds
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON, PrettyShow)

data Waypoint = Waypoint
  { alternatives_count :: Int,
    waypoint_index :: Int,
    matchings_index :: Int,
    location :: Location
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON, PrettyShow)

newtype Location = Location {getLatLong :: Maps.LatLong}
  deriving stock (Generic, Show, Eq)
  deriving (PrettyShow) via (Showable Location)

data OSRMRouteResponse = OSRMRouteResponse
  { routes :: [OSRMRouteRoutes],
    waypoints :: [OSRMRouteWaypoint]
  }
  deriving stock (Generic, Show, Eq)
  deriving anyclass (FromJSON, ToJSON)

data OSRMRouteRoutes = OSRMRouteRoutes
  { geometry :: RouteGeometry,
    legs :: [RouteResponseLeg],
    distance :: Double, -- meters
    duration :: Double, -- seconds
    weight :: Double
  }
  deriving stock (Generic, Show, Eq)
  deriving anyclass (FromJSON, ToJSON)

data RouteResponseLeg = RouteResponseLeg
  { steps :: [Steps],
    distance :: Double,
    duration :: Double,
    weight :: Double,
    annotation :: Maybe RouteAnnotation
  }
  deriving stock (Generic, Show, Eq)
  deriving anyclass (FromJSON, ToJSON)

-- | Per-segment measurements for one leg.
data RouteAnnotation = RouteAnnotation
  { speed :: Maybe [Double],
    distance :: Maybe [Double],
    duration :: Maybe [Double]
  }
  deriving stock (Generic, Show, Eq)
  deriving anyclass (FromJSON, ToJSON)

data Steps = Steps
  { geometry :: RouteGeometry,
    maneuver :: Maneuver,
    intersections :: Maybe [Intersection] -- Only when steps = true
  }
  deriving stock (Generic, Show, Eq)
  deriving anyclass (FromJSON, ToJSON)

-- | A junction within a step.
data Intersection = Intersection
  { location :: Location,
    classes :: Maybe [Text]
  }
  deriving stock (Generic, Show, Eq)
  deriving anyclass (FromJSON, ToJSON)

newtype Maneuver = Maneuver
  { location :: Location
  }
  deriving stock (Generic, Show, Eq)
  deriving anyclass (FromJSON, ToJSON)

data OSRMRouteWaypoint = OSRMRouteWaypoint
  { distance :: Double,
    location :: Location
  }
  deriving stock (Generic, Show, Eq)
  deriving anyclass (FromJSON, ToJSON)

data OSRMNearestResponse = OSRMNearestResponse
  { code :: Text,
    waypoints :: [OSRMNearestWaypoint]
  }
  deriving stock (Generic, Show, Eq)
  deriving anyclass (FromJSON, ToJSON)

data OSRMNearestWaypoint = OSRMNearestWaypoint
  { name :: Maybe Text,
    distance :: Double,
    location :: Location
  }
  deriving stock (Generic, Show, Eq)
  deriving anyclass (FromJSON, ToJSON)

instance FromJSON Location where
  parseJSON = withArray "array [lon, lat]" $ \arr_ -> case toList arr_ of
    [lonVal, latVal] -> Location ... Maps.LatLong <$> parseJSON latVal <*> parseJSON lonVal
    _ -> fail "expected array [lon, lat]"

instance ToJSON Location where
  toJSON (Location Maps.LatLong {..}) = Array $ V.fromList $ map toJSON [lon, lat]

-- | @[longitude, latitude]@, as OSRM writes a point.
instance ToSchema Location where
  declareNamedSchema _ = NamedSchema (Just "OSRMLocation") <$> declareSchema (Proxy @[Double])

-- call
callOsrmMatchAPI ::
  ( HasCallStack,
    Metrics.CoreMetrics m,
    MonadFlow m,
    MonadReader r m,
    HasKafkaProducer r,
    HasRequestId r
  ) =>
  Maybe Text ->
  Maybe Text ->
  Maps.SnapToRoadReq ->
  BaseUrl ->
  Maybe Int ->
  Maps.TravelMode -> -- Changed from Text to TravelMode
  PointsList ->
  m MatchResp
callOsrmMatchAPI entityId merchantCityId req osrmUrl mbRadius travelMode pointsList = do
  let pointsNum = length pointsList.getPointsList
      radiuses = flip fmap mbRadius $ \r -> RadiusesList $ replicate pointsNum r
      profile = toOSRMProfile travelMode
  let eulerClient = Euler.client (Proxy @MatchAPI)
  rsp <- callAPI osrmUrl (eulerClient profile pointsList "full" AlwaysTrue radiuses GeoJson) "osrm-match" (Proxy @MatchAPI)
  fork ("Logging external API Call of OsrmMatchAPI OSRM ") $
    ApiCallLogger.pushExternalApiCallDataToKafka "OsrmMatchAPI" "OSRM" entityId merchantCityId (Just req) rsp
  fromEitherM (FailedToCallOsrmMatchAPI . show) rsp

getResultOneRouteExpected :: (Log m, MonadThrow m) => MatchResp -> m (HighPrecMeters, Double, [Maps.LatLong])
getResultOneRouteExpected resp = do
  logDebug $ T.pack $ defaultPretty resp
  route_ <- case NE.tail resp.matchings of
    [] -> pure $ NE.head resp.matchings
    (_ : _) -> throwError $ InternalError "OSRM failed to consider waypoints as part of one route, th result contains splitted routes"
  let points = map (.getLatLong) $ route_.geometry.coordinates
  pure (realToFrac route_.distance, route_.confidence, points)

callOsrmGetDistancesAPI ::
  ( HasCallStack,
    Metrics.CoreMetrics m,
    MonadFlow m,
    MonadReader r m,
    HasKafkaProducer r,
    ToJSON a,
    ToJSON b,
    HasRequestId r,
    MonadReader r m
  ) =>
  Maybe Text ->
  Maybe Text ->
  Maps.GetDistancesReq a b ->
  BaseUrl ->
  Maps.TravelMode -> -- Changed from Text to TravelMode
  PointsList ->
  SourcesList ->
  DestinationsList ->
  Maybe Maps.SourceDestinationMapping ->
  m OSRMTableResponse
callOsrmGetDistancesAPI entityId merchantCityId req osrmUrl travelMode pointsList sourcesList destinationsList mbSourceDestinationMapping =
  do
    let eulerClient = Euler.client (Proxy @TableAPI)
        profile = toOSRMProfile travelMode
        updatedReq = updateModeForGetDistancesReq travelMode req
    rsp <- callAPI osrmUrl (eulerClient profile pointsList "distance,duration" sourcesList destinationsList mbSourceDestinationMapping) "osrm-table" (Proxy @TableAPI)
    fork ("Logging external API Call of OsrmGetDistancesAPI OSRM ") $
      ApiCallLogger.pushExternalApiCallDataToKafka "OsrmGetDistancesAPI" "OSRM" entityId merchantCityId (Just updatedReq) rsp
    fromEitherM (FailedToCallOsrmTableAPI . show) rsp

callOsrmRouteAPI ::
  ( HasCallStack,
    Metrics.CoreMetrics m,
    MonadFlow m,
    MonadReader r m,
    HasKafkaProducer r,
    HasRequestId r,
    MonadReader r m
  ) =>
  Maybe Text ->
  Maybe Text ->
  Maps.GetRoutesReq ->
  BaseUrl ->
  Maps.TravelMode -> -- Changed from Text to TravelMode
  PointsList ->
  Bool ->
  m OSRMRouteResponse
callOsrmRouteAPI entityId merchantCityId req osrmUrl travelMode pointsList withTrafficAnnotations = do
  let eulerClient = Euler.client (Proxy @RouteAPI)
      profile = toOSRMProfile travelMode
      updatedReq = updateModeForGetRoutesReq travelMode req
      (mbOverview, mbAnnotations) =
        if withTrafficAnnotations
          then (Just OverviewFull, Just $ AnnotationsList ["speed", "distance"])
          else (Nothing, Nothing)
  rsp <- callAPI osrmUrl (eulerClient profile pointsList GeoJson True True mbOverview mbAnnotations) "osrm-route" (Proxy @RouteAPI)
  fork ("Logging external API Call of OsrmRouteAPI OSRM ") $
    ApiCallLogger.pushExternalApiCallDataToKafka "OsrmRouteAPI" "OSRM" entityId merchantCityId (Just updatedReq) rsp
  fromEitherM (FailedToCallOsrmRouteAPI . show) rsp

callOsrmNearestAPI ::
  ( HasCallStack,
    Metrics.CoreMetrics m,
    MonadFlow m,
    MonadReader r m,
    HasKafkaProducer r,
    HasRequestId r
  ) =>
  Maybe Text ->
  Maybe Text ->
  Maps.GetNearestPointsReq ->
  BaseUrl ->
  Maps.TravelMode ->
  PointsList ->
  Maybe Int ->
  m OSRMNearestResponse
callOsrmNearestAPI entityId merchantCityId req osrmUrl travelMode pointsList mbNumber = do
  let eulerClient = Euler.client (Proxy @NearestAPI)
      profile = toOSRMProfile travelMode
  rsp <- callAPI osrmUrl (eulerClient profile pointsList mbNumber) "osrm-nearest" (Proxy @NearestAPI)
  fork ("Logging external API Call of OsrmNearestAPI OSRM ") $
    ApiCallLogger.pushExternalApiCallDataToKafka "OsrmNearestAPI" "OSRM" entityId merchantCityId (Just req) rsp
  fromEitherM (FailedToCallOsrmNearestAPI . show) rsp

-- navigation

-- OSRM routes for turn-by-turn navigation. 'callOsrmRouteAPI' parses OSRM's answer into
-- 'OSRMRouteResponse', which keeps only each step's location: the turn type, direction and road
-- name that a navigation engine needs are dropped. 'getOsrmNavigationRoute' asks OSRM for every
-- step, the full polyline6 geometry and per-segment annotations, and returns them as
-- 'NavigationRouteResp': only the fields a navigation engine (e.g. MapLibre Navigation) reads, under
-- OSRM's own names, so the engine can read the response as is.

-- | OSRM's route endpoint with every option navigation needs.
type NavigationRouteAPI =
  "route"
    :> "v1"
    :> Capture "profile" OSRMProfile
    :> Capture "coordinates" PointsList
    :> MandatoryQueryParam "steps" Text
    :> MandatoryQueryParam "overview" Text
    :> MandatoryQueryParam "geometries" Text
    :> MandatoryQueryParam "annotations" Text
    :> MandatoryQueryParam "alternatives" Text
    :> MandatoryQueryParam "continue_straight" Text
    :> QueryParam "bearings" Text
    :> QueryParam "exclude" Text
    :> QueryParam "waypoints" Text
    :> QueryParam "radiuses" Text
    :> QueryParam "hints" Text
    :> Get '[JSON] OsrmNavigationRouteResp

-- | A route for turn-by-turn navigation: OSRM's route with only the fields a navigation engine reads,
-- plus @tollsAvoided@, true only when the route was computed with tolls excluded, and
-- @followsSearchRoute@, true only when the route was computed through the 'viaPoints'.
data NavigationRouteResp = NavigationRouteResp
  { code :: Text,
    routes :: [NavigationRoute],
    tollsAvoided :: Bool,
    followsSearchRoute :: Bool
  }
  deriving stock (Generic, Show, Eq)
  deriving anyclass (FromJSON, ToJSON, ToSchema)

-- | OSRM's answer to 'NavigationRouteAPI'. Fields the navigation types don't declare (weights,
-- intersection bearings, waypoint hints, ...) are dropped while decoding.
data OsrmNavigationRouteResp = OsrmNavigationRouteResp
  { code :: Text,
    routes :: [NavigationRoute]
  }
  deriving stock (Generic, Show, Eq)
  deriving anyclass (FromJSON, ToJSON)

data NavigationRoute = NavigationRoute
  { -- | The whole route as a polyline6 line.
    geometry :: Text,
    distance :: Double, -- meters
    duration :: Double, -- seconds

    -- | One leg per stretch between two stops.
    legs :: [NavigationRouteLeg]
  }
  deriving stock (Generic, Show, Eq)
  deriving anyclass (FromJSON, ToJSON, ToSchema)

data NavigationRouteLeg = NavigationRouteLeg
  { distance :: Double, -- meters
    duration :: Double, -- seconds
    steps :: [NavigationStep],
    annotation :: Maybe NavigationAnnotation
  }
  deriving stock (Generic, Show, Eq)
  deriving anyclass (FromJSON)

instance ToJSON NavigationRouteLeg where
  toJSON = genericToJSON removeNullFields

instance ToSchema NavigationRouteLeg where
  declareNamedSchema = genericDeclareNamedSchema (fromAesonOptions removeNullFields)

-- | Values for each segment of a leg (the line between two consecutive points of its geometry), in
-- travel order. @nodes@ has one entry more than the others: segment @i@ runs from OSM node @nodes[i]@
-- to @nodes[i + 1]@.
data NavigationAnnotation = NavigationAnnotation
  { distance :: Maybe [Double], -- meters
    duration :: Maybe [Double], -- seconds
    speed :: Maybe [Double], -- meters per second
    nodes :: Maybe [Integer]
  }
  deriving stock (Generic, Show, Eq)
  deriving anyclass (FromJSON)

instance ToJSON NavigationAnnotation where
  toJSON = genericToJSON removeNullFields

instance ToSchema NavigationAnnotation where
  declareNamedSchema = genericDeclareNamedSchema (fromAesonOptions removeNullFields)

-- | One manoeuvre and the road up to the next one.
data NavigationStep = NavigationStep
  { -- | This step's part of the route as a polyline6 line.
    geometry :: Text,
    distance :: Double, -- meters
    duration :: Double, -- seconds

    -- | The road the step is on.
    name :: Maybe Text,
    maneuver :: NavigationManeuver,
    -- | Never empty: the navigation engine reads the first intersection of every step.
    intersections :: NonEmpty NavigationIntersection
  }
  deriving stock (Generic, Show, Eq)
  deriving anyclass (FromJSON)

instance ToJSON NavigationStep where
  toJSON = genericToJSON removeNullFields

instance ToSchema NavigationStep where
  declareNamedSchema = genericDeclareNamedSchema (fromAesonOptions removeNullFields)

data NavigationManeuver = NavigationManeuver
  { location :: Location,
    bearingBefore :: Double, -- degrees
    bearingAfter :: Double, -- degrees

    -- | OSRM's @type@, e.g. @turn@, @roundabout@, @arrive@.
    maneuverType :: Text,
    -- | e.g. @left@, @slight right@, @uturn@.
    modifier :: Maybe Text,
    -- | The exit to take, on roundabouts.
    exit :: Maybe Int
  }
  deriving stock (Generic, Show, Eq)

-- | OSRM's names: @bearing_before@, @bearing_after@ and @type@.
maneuverJsonOptions :: Options
maneuverJsonOptions =
  removeNullFields
    { fieldLabelModifier = \case
        "maneuverType" -> "type"
        field -> camelToSnakeCase field
    }

instance FromJSON NavigationManeuver where
  parseJSON = genericParseJSON maneuverJsonOptions

instance ToJSON NavigationManeuver where
  toJSON = genericToJSON maneuverJsonOptions

instance ToSchema NavigationManeuver where
  declareNamedSchema = genericDeclareNamedSchema (fromAesonOptions maneuverJsonOptions)

data NavigationIntersection = NavigationIntersection
  { location :: Location,
    -- | OSRM's classes of the road leaving this junction, e.g. @main@ or @toll@: the road tier traffic colours go by.
    classes :: Maybe [Text]
  }
  deriving stock (Generic, Show, Eq)
  deriving anyclass (FromJSON)

instance ToJSON NavigationIntersection where
  toJSON = genericToJSON removeNullFields

instance ToSchema NavigationIntersection where
  declareNamedSchema = genericDeclareNamedSchema (fromAesonOptions removeNullFields)

data NavigationRouteOptions = NavigationRouteOptions
  { -- | The vehicle's heading in degrees, when known. OSRM then starts the route in that direction,
    -- which avoids a route that begins with a U-turn behind the vehicle after a reroute.
    originBearing :: Maybe Double,
    -- | Prefer a route without toll roads.
    avoidTolls :: Bool,
    -- | Points to drive through on the way to the destination, in travel order (for example some points
    -- of a route quoted earlier, so the vehicle takes the same roads). OSRM passes through them without
    -- treating them as stops; when they don't fit the road network the route is made without them.
    viaPoints :: [ViaPoint]
  }
  deriving (Generic, Show, ToJSON)

-- | A point for the route to drive through (see 'viaPoints'), with the OSRM hint that puts it on a particular
-- road when one is known (from 'getOsrmMatchedPoints'). With a hint OSRM uses that exact piece of road instead
-- of snapping the point to the nearest one, which may be a service road, the other carriageway or a cross
-- street. OSRM accepts a hint only for the map data it was made with and for exactly the coordinate it was
-- made for, so @viaLocation@ must be the point as sent to /match; otherwise OSRM snaps the point itself.
data ViaPoint = ViaPoint
  { viaLocation :: Maps.LatLong,
    viaHint :: Maybe Text
  }
  deriving (Generic, Show, Eq, ToJSON)

type NavigationRouteFlow m r =
  ( HasCallStack,
    Metrics.CoreMetrics m,
    MonadFlow m,
    MonadReader r m,
    HasKafkaProducer r,
    HasRequestId r
  )

-- | OSRM's route from @origin@ through the 'viaPoints' and @waypoints@ (the last waypoint is the
-- destination), with every step (see 'NavigationRouteResp').
--
-- When tolls are to be avoided, the route is fetched again without the exclusion in two cases only:
-- no toll-free route exists, or the OSRM profile has no toll class. The route then carries
-- @tollsAvoided: false@, so the app can tell the driver it uses tolls instead of giving them a toll
-- route silently.
--
-- When OSRM refuses the 'viaPoints' because they don't fit the road network (a point with no road
-- nearby, or points that can't be connected), the route is fetched again without them and carries
-- @followsSearchRoute: false@. Any other failure (timeout, server error) is thrown without a retry.
getOsrmNavigationRoute ::
  (NavigationRouteFlow m r) =>
  Maybe Text ->
  Maybe Text ->
  BaseUrl ->
  Maps.TravelMode ->
  Maps.LatLong ->
  [Maps.LatLong] ->
  NavigationRouteOptions ->
  m NavigationRouteResp
getOsrmNavigationRoute entityId merchantCityId osrmUrl travelMode origin waypoints options = do
  let callOsrm viaPoints = callOsrmNavigationRouteAPI entityId merchantCityId osrmUrl travelMode origin viaPoints waypoints options.originBearing
      routeAvoidingTolls viaPoints = do
        firstTry <- callOsrm viaPoints options.avoidTolls
        case firstTry of
          Left err
            | options.avoidTolls,
              Just reason <- tollFallbackReason err -> do
              logInfo $ "OSRM navigation route fetched without excluding tolls: " <> reason
              (,False) <$> callOsrm viaPoints False
          _ -> pure (firstTry, options.avoidTolls)
  guided <- case options.viaPoints of
    [] -> pure Nothing
    viaPoints ->
      routeAvoidingTolls viaPoints >>= \case
        (Left err, _)
          | Just reason <- guideFallbackReason err -> do
            logInfo $ "OSRM navigation route fetched without its guide points: " <> reason
            pure Nothing
        result -> pure (Just result)
  (rsp, tollsAvoided) <- maybe (routeAvoidingTolls []) pure guided
  navigationRouteResp tollsAvoided (isJust guided) <$> fromEitherM (FailedToCallOsrmRouteAPI . show) rsp

-- | What is logged to Kafka for each call.
data NavigationRouteLog = NavigationRouteLog
  { origin :: Maps.LatLong,
    waypoints :: [Maps.LatLong],
    viaPointCount :: Int,
    hintedViaPointCount :: Int,
    originBearing :: Maybe Double,
    excludeTolls :: Bool
  }
  deriving (Generic, Show, ToJSON)

-- | One call to OSRM, logged to Kafka; the result is returned so the caller can inspect a refusal.
callOsrmNavigationRouteAPI ::
  (NavigationRouteFlow m r) =>
  Maybe Text ->
  Maybe Text ->
  BaseUrl ->
  Maps.TravelMode ->
  Maps.LatLong ->
  [ViaPoint] ->
  [Maps.LatLong] ->
  Maybe Double ->
  Bool ->
  m (Either ClientError OsrmNavigationRouteResp)
callOsrmNavigationRouteAPI entityId merchantCityId osrmUrl travelMode origin viaPoints waypoints originBearing excludeTolls = do
  let eulerClient = Euler.client (Proxy @NavigationRouteAPI)
      profile = toOSRMProfile travelMode
      coordinates = navigationCoordinates origin viaPoints waypoints originBearing
      exclude = if excludeTolls then Just "toll" else Nothing
      viaPointCount = length viaPoints
      hintedViaPointCount = length (filter (isJust . (.viaHint)) viaPoints)
  rsp <-
    callAPI
      osrmUrl
      (eulerClient profile (PointsList coordinates.routeCoordinates) "true" "full" "polyline6" "distance,duration,speed,nodes" "false" "true" coordinates.bearingValues exclude coordinates.stopIndices coordinates.radiusValues coordinates.hintValues)
      "osrm-navigation-route"
      (Proxy @NavigationRouteAPI)
  fork "Logging external API Call of OsrmNavigationRouteAPI OSRM" $
    ApiCallLogger.pushExternalApiCallDataToKafka "OsrmNavigationRouteAPI" "OSRM" entityId merchantCityId (Just NavigationRouteLog {..}) rsp
  pure rsp

-- | The coordinates OSRM is asked to route through, with the query parameters that depend on them.
data NavigationCoordinates = NavigationCoordinates
  { -- | The origin, the guide points, then the waypoints.
    routeCoordinates :: [Maps.LatLong],
    -- | Which coordinates are stops (the origin and the waypoints): OSRM treats every coordinate as a
    -- stop unless told otherwise, and would announce an arrival at each guide point. Absent without guide points.
    stopIndices :: Maybe Text,
    bearingValues :: Maybe Text,
    -- | How far from its coordinate OSRM may look for a road: bounded for the guide points, so a point
    -- with no road nearby is refused instead of snapped to a distant road. Absent without guide points.
    radiusValues :: Maybe Text,
    -- | The guide points' hints (see 'ViaPoint'), empty for the origin, the waypoints and any guide point
    -- without one. Absent when no guide point has a hint, so such a request is the same as before hints.
    hintValues :: Maybe Text
  }
  deriving (Show, Eq)

navigationCoordinates :: Maps.LatLong -> [ViaPoint] -> [Maps.LatLong] -> Maybe Double -> NavigationCoordinates
navigationCoordinates origin viaPoints waypoints originBearing =
  NavigationCoordinates
    { routeCoordinates = origin : map (.viaLocation) viaPoints <> waypoints,
      stopIndices = onlyWithGuidePoints $ T.intercalate ";" $ map show $ 0 : [viaCount + 1 .. viaCount + length waypoints],
      bearingValues = bearingsParam (viaCount + length waypoints) <$> originBearing,
      radiusValues = onlyWithGuidePoints $ T.intercalate ";" $ "unlimited" : replicate viaCount (show guidePointSnapRadiusMeters) <> replicate (length waypoints) "unlimited",
      hintValues =
        if any (isJust . (.viaHint)) viaPoints
          then Just $ T.intercalate ";" $ "" : map (fromMaybe "" . (.viaHint)) viaPoints <> replicate (length waypoints) ""
          else Nothing
    }
  where
    viaCount = length viaPoints
    onlyWithGuidePoints value = if viaCount == 0 then Nothing else Just value

-- | How far from a guide point (in metres) OSRM may look for a road: a little more than the gap between
-- two routing providers' versions of the same road, but not enough to reach a different road.
guidePointSnapRadiusMeters :: Int
guidePointSnapRadiusMeters = 30

-- | OSRM's @bearings@ value: the heading (with a tolerance) for the origin, none for the other coordinates.
bearingsParam :: Int -> Double -> Text
bearingsParam otherCoordinateCount heading =
  T.intercalate ";" $ (show (round heading `mod` 360 :: Int) <> "," <> show bearingToleranceDegrees) : replicate otherCoordinateCount ""

-- | How far (in degrees) OSRM may deviate from the heading when choosing the start road.
bearingToleranceDegrees :: Int
bearingToleranceDegrees = 45

-- | OSRM's error body, e.g. @{"code": "NoRoute", "message": "Impossible route between points"}@.
data OsrmErrorBody = OsrmErrorBody Text (Maybe Text)

instance A.FromJSON OsrmErrorBody where
  parseJSON = A.withObject "OsrmErrorBody" $ \o -> OsrmErrorBody <$> o A..: "code" <*> o A..:? "message"

-- | Why a route with tolls excluded failed, when fetching it again with tolls allowed is the right
-- fallback; 'Nothing' for any other failure. OSRM answers every error with HTTP 400, so the body's
-- code tells them apart: @NoRoute@ when no toll-free route exists, and @InvalidValue@ with an
-- "Exclude flag combination is not supported." message when the profile has no toll class.
tollFallbackReason :: ClientError -> Maybe Text
tollFallbackReason = \case
  FailureResponse _ Response {responseBody} -> case A.decode responseBody of
    Just (OsrmErrorBody "NoRoute" _) -> Just "no toll-free route exists"
    Just (OsrmErrorBody "InvalidValue" (Just message))
      | "Exclude" `T.isInfixOf` message -> Just "the OSRM profile has no toll class"
    _ -> Nothing
  _ -> Nothing

-- | The OSRM error code when OSRM refused a route through guide points because they don't fit the road
-- network, so that fetching the route again without them is the right fallback; 'Nothing' for any other
-- failure. @NoSegment@: a guide point has no road within its snap radius. @NoRoute@: the points can't be connected.
guideFallbackReason :: ClientError -> Maybe Text
guideFallbackReason = \case
  FailureResponse _ Response {responseBody} -> guideFallbackReasonFromBody responseBody
  _ -> Nothing

-- | 'guideFallbackReason' for an OSRM error response body.
guideFallbackReasonFromBody :: LBS.ByteString -> Maybe Text
guideFallbackReasonFromBody body = case A.decode body of
  Just (OsrmErrorBody code _) | code `elem` ["NoSegment", "NoRoute"] -> Just code
  _ -> Nothing

-- | OSRM's route with @tollsAvoided@ and @followsSearchRoute@ added.
navigationRouteResp :: Bool -> Bool -> OsrmNavigationRouteResp -> NavigationRouteResp
navigationRouteResp tollsAvoided followsSearchRoute OsrmNavigationRouteResp {code, routes} = NavigationRouteResp {..}

-- Map matching for guide points: where on the road network a sequence of points lies, and the hint for each.
-- Separate from 'MatchAPI', which snap-to-road uses to measure a trip and asks for the matched route itself.

-- | OSRM's match endpoint, asked only where each point landed (no route geometry or steps). The points go as
-- 'Polyline6Points', as for 'NavigationMatchAPI': it is called with the same points, up to 400 of them.
type MatchedPointsAPI =
  "match"
    :> "v1"
    :> Capture "profile" OSRMProfile
    :> Capture "coordinates" Polyline6Points
    :> MandatoryQueryParam "overview" Text
    :> MandatoryQueryParam "gaps" Text
    :> MandatoryQueryParam "radiuses" Text
    :> Get '[JSON] OsrmMatchedPointsResp

-- | OSRM's answer to 'MatchedPointsAPI': one tracepoint per point sent, null for a point it could not match.
-- The matched route itself is not read.
newtype OsrmMatchedPointsResp = OsrmMatchedPointsResp
  { tracepoints :: [Maybe MatchedPoint]
  }
  deriving stock (Generic, Show, Eq)
  deriving anyclass (FromJSON, ToJSON)

-- | Where map matching put one point: on which road, how far it had to move, and the hint that puts a route
-- coordinate on exactly that piece of road (see 'ViaPoint').
data MatchedPoint = MatchedPoint
  { -- | The point on the road.
    location :: Location,
    -- | The road's name; empty or absent for an unnamed road.
    name :: Maybe Text,
    -- | Metres from the point sent to 'location'.
    distance :: Double,
    hint :: Text
  }
  deriving stock (Generic, Show, Eq)
  deriving anyclass (FromJSON, ToJSON)

-- | What is logged to Kafka for each call.
data MatchedPointsLog = MatchedPointsLog
  { pointCount :: Int,
    matchRadiusMeters :: Int
  }
  deriving (Generic, Show, ToJSON)

-- | Where OSRM's map matching puts each of @points@, read as one trip in order: one entry per point, 'Nothing'
-- for a point it could not place. Unlike snapping one point to its nearest road, matching chooses the road that
-- fits the whole sequence, so a point beside a service road, at a junction or under a flyover lands on the road
-- the sequence actually follows, in the direction it is travelled.
--
-- @radiusMeters@ is how far from its road a point may be (OSRM treats it like a GPS accuracy). OSRM matches at
-- most its @--max-matching-size@ points (400 on the Namma Yatri servers) in one call. When it matches none of
-- the points, or there are too many, every entry is 'Nothing' (and the reason is logged), so the caller can
-- carry on without hints; any other failure is thrown.
getOsrmMatchedPoints ::
  (NavigationRouteFlow m r) =>
  Maybe Text ->
  Maybe Text ->
  BaseUrl ->
  Maps.TravelMode ->
  Int ->
  [Maps.LatLong] ->
  m [Maybe MatchedPoint]
getOsrmMatchedPoints _ _ _ _ _ [] = pure []
getOsrmMatchedPoints entityId merchantCityId osrmUrl travelMode radiusMeters points = do
  let eulerClient = Euler.client (Proxy @MatchedPointsAPI)
      radiuses = T.intercalate ";" (replicate (length points) (show radiusMeters))
  rsp <-
    callAPI
      osrmUrl
      (eulerClient (toOSRMProfile travelMode) (Polyline6Points points) "false" "ignore" radiuses)
      "osrm-matched-points"
      (Proxy @MatchedPointsAPI)
  fork "Logging external API Call of OsrmMatchedPointsAPI OSRM" $
    ApiCallLogger.pushExternalApiCallDataToKafka "OsrmMatchedPointsAPI" "OSRM" entityId merchantCityId (Just MatchedPointsLog {pointCount = length points, matchRadiusMeters = radiusMeters}) rsp
  case rsp of
    Right resp -> pure $ take (length points) (resp.tracepoints <> repeat Nothing)
    Left err
      | Just reason <- noMatchReason err -> do
        logInfo $ "OSRM matched none of the points: " <> reason
        pure (Nothing <$ points)
    Left err -> throwError $ FailedToCallOsrmMatchAPI (show err)

-- | The OSRM error code when it placed none of the points, so that carrying on without them is right: @NoMatch@
-- (no road fits the points) or @TooBig@ (more points than the server matches in one call). 'Nothing' for any
-- other failure.
noMatchReason :: ClientError -> Maybe Text
noMatchReason = \case
  FailureResponse _ Response {responseBody} -> noMatchReasonFromBody responseBody
  _ -> Nothing

-- | 'noMatchReason' for an OSRM error response body.
noMatchReasonFromBody :: LBS.ByteString -> Maybe Text
noMatchReasonFromBody body = case A.decode body of
  Just (OsrmErrorBody code _) | code `elem` ["NoMatch", "TooBig"] -> Just code
  _ -> Nothing

-- Map matching for navigation: the route along a sequence of points, with every turn. Separate from 'MatchAPI',
-- which snap-to-road uses, and from 'MatchedPointsAPI', which doesn't return the route.

-- | OSRM's match endpoint with every option navigation needs.
type NavigationMatchAPI =
  "match"
    :> "v1"
    :> Capture "profile" OSRMProfile
    :> Capture "coordinates" Polyline6Points
    :> MandatoryQueryParam "steps" Text
    :> MandatoryQueryParam "overview" Text
    :> MandatoryQueryParam "geometries" Text
    :> MandatoryQueryParam "annotations" Text
    :> MandatoryQueryParam "gaps" Text
    :> MandatoryQueryParam "tidy" Text
    :> MandatoryQueryParam "waypoints" Text
    :> MandatoryQueryParam "radiuses" Text
    :> Get '[JSON] NavigationMatchResp

-- | Points as one polyline6 line, @polyline6(...)@, which OSRM reads like a list of coordinates. It takes a few
-- characters a point instead of over twenty, so 400 points stay well within the 8 KB a URL may have; above that
-- OSRM answers 414 URI Too Long. Coordinates keep 6 decimals (about 0.1 m).
newtype Polyline6Points = Polyline6Points [Maps.LatLong]

-- | The Google encoder writes 5 decimals, so each coordinate is given to it as its 6-decimal value scaled by 10. It
-- is rounded first because the encoder rounds the differences between points, which would otherwise add up.
instance ToHttpApiData Polyline6Points where
  toUrlPiece (Polyline6Points points) = "polyline6(" <> PolyLine.encode (map (\(Maps.LatLong lat lon) -> Maps.LatLong (scaled lat) (scaled lon)) points) <> ")"
    where
      scaled degrees = fromIntegral (round (degrees * 1e6) :: Int) / 1e5

-- | Where a sequence of points goes on the road network: the route along them, and where each point landed.
data NavigationMatchResp = NavigationMatchResp
  { -- | The route, in travel order. More than one piece when no single route fits all the points; there is then
    -- a gap between each piece and the next.
    matchings :: [NavigationMatching],
    -- | One entry per point sent, 'Nothing' for a point OSRM could not match.
    tracepoints :: [Maybe MatchedPoint]
  }
  deriving stock (Generic, Show, Eq)
  deriving anyclass (FromJSON, ToJSON)

data NavigationMatching = NavigationMatching
  { confidence :: Double, -- from 0 to 1, 1 is very confident
    route :: NavigationRoute
  }
  deriving stock (Generic, Show, Eq)
  deriving anyclass (ToJSON)

-- | OSRM gives a matching the fields of a route, with the confidence next to them.
instance FromJSON NavigationMatching where
  parseJSON = A.withObject "NavigationMatching" $ \o -> NavigationMatching <$> o A..: "confidence" <*> A.parseJSON (A.Object o)

-- | Why OSRM could not match the points.
data NavigationMatchRefusal = NavigationMatchRefusal
  { -- | OSRM's error code: @NoMatch@ (no road fits the points), @NoSegment@ (a point has no road within its
    -- radius) or @TooBig@ (more points than the server matches in one call).
    reason :: Text,
    -- | For @NoSegment@, the index of the point without a road, when OSRM names it.
    unplacedPoint :: Maybe Int
  }
  deriving (Generic, Show, Eq)

-- | OSRM's route along @points@, read as one trip in order, with every step. Only the first and the last point
-- are stops; the others only shape the route.
--
-- @radiusMeters@ is how far from its road a point may be. The route carries no OSM node ids.
--
-- 'Left' when OSRM could not match the points, so the caller can try other points or another route; any other
-- failure (timeout, server error) is thrown.
getOsrmNavigationMatch ::
  (NavigationRouteFlow m r) =>
  Maybe Text ->
  Maybe Text ->
  BaseUrl ->
  Maps.TravelMode ->
  Int ->
  [Maps.LatLong] ->
  m (Either NavigationMatchRefusal NavigationMatchResp)
getOsrmNavigationMatch entityId merchantCityId osrmUrl travelMode radiusMeters points
  | pointCount < 2 = pure $ Left noMatch
  | otherwise = do
    let eulerClient = Euler.client (Proxy @NavigationMatchAPI)
        radiuses = T.intercalate ";" (replicate pointCount (show radiusMeters))
    rsp <-
      callAPI
        osrmUrl
        (eulerClient (toOSRMProfile travelMode) (Polyline6Points points) "true" "full" "polyline6" "distance,duration,speed" "ignore" "false" (firstAndLastIndex pointCount) radiuses)
        "osrm-navigation-match"
        (Proxy @NavigationMatchAPI)
    fork "Logging external API Call of OsrmNavigationMatchAPI OSRM" $
      ApiCallLogger.pushExternalApiCallDataToKafka "OsrmNavigationMatchAPI" "OSRM" entityId merchantCityId (Just MatchedPointsLog {pointCount = pointCount, matchRadiusMeters = radiusMeters}) rsp
    case rsp of
      Right resp
        | null resp.matchings -> pure $ Left noMatch
        | otherwise -> pure $ Right resp
      Left err
        | Just refusal <- navigationMatchRefusal err -> do
          logInfo $ "OSRM navigation match refused: " <> refusal.reason <> maybe "" ((" at point " <>) . show) refusal.unplacedPoint
          pure $ Left refusal
      Left err -> throwError $ FailedToCallOsrmMatchAPI (show err)
  where
    pointCount = length points
    noMatch = NavigationMatchRefusal {reason = "NoMatch", unplacedPoint = Nothing}

-- | OSRM's @waypoints@ value naming the first and the last of @count@ coordinates. Without it OSRM makes every
-- coordinate a stop, and navigation would announce an arrival at each one.
firstAndLastIndex :: Int -> Text
firstAndLastIndex count = "0;" <> show (count - 1)

-- | Why OSRM could not match the points; 'Nothing' for any other failure.
navigationMatchRefusal :: ClientError -> Maybe NavigationMatchRefusal
navigationMatchRefusal = \case
  FailureResponse _ Response {responseBody} -> navigationMatchRefusalFromBody responseBody
  _ -> Nothing

-- | 'navigationMatchRefusal' for an OSRM error response body.
navigationMatchRefusalFromBody :: LBS.ByteString -> Maybe NavigationMatchRefusal
navigationMatchRefusalFromBody body = case A.decode body of
  Just (OsrmErrorBody code mbMessage)
    | code == "NoSegment" -> Just NavigationMatchRefusal {reason = code, unplacedPoint = mbMessage >>= coordinateInMessage}
    | code `elem` ["NoMatch", "TooBig"] -> Just NavigationMatchRefusal {reason = code, unplacedPoint = Nothing}
  _ -> Nothing

-- | The coordinate an OSRM message names, e.g. 7 in "Could not find a matching segment for coordinate 7".
coordinateInMessage :: Text -> Maybe Int
coordinateInMessage = readMaybe . T.unpack . T.takeWhile isDigit . snd . T.breakOnEnd "coordinate "
