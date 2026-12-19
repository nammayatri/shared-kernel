module Kernel.Utils.Geometry where

import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT)
import Data.Aeson (decodeFileStrict', encode)
import qualified Data.Bifunctor as Bifunctor
import qualified Data.ByteString.Lazy as BL
import qualified EulerHS.Language as L
import Kernel.Prelude
import Kernel.Types.Error
import Kernel.Utils.Common
import Kernel.Utils.JSON
import System.FilePath ((</>))
import System.IO.Error (catchIOError, tryIOError)
import System.Process (readProcess)
import Text.Regex
import UnliftIO.Temporary (withSystemTempDirectory)

data Geometry = Geometry
  { _type :: String,
    coordinates :: [[[Double]]]
  }
  deriving (Generic, Show)

instance FromJSON Geometry where
  parseJSON = genericParseJSON stripPrefixUnderscoreIfAny

instance ToJSON Geometry where
  toJSON = genericToJSON stripPrefixUnderscoreIfAny

data Feature = Feature
  { _type :: String,
    geometry :: Geometry
  }
  deriving (Generic, Show)

instance FromJSON Feature where
  parseJSON = genericParseJSON stripPrefixUnderscoreIfAny

instance ToJSON Feature where
  toJSON = genericToJSON stripPrefixUnderscoreIfAny

data GeoJSON = GeoJSON
  { _type :: String,
    features :: [Feature]
  }
  deriving (Generic, Show)

instance FromJSON GeoJSON where
  parseJSON = genericParseJSON stripPrefixUnderscoreIfAny

instance ToJSON GeoJSON where
  toJSON = genericToJSON stripPrefixUnderscoreIfAny

data GeometryError
  = InvalidGeoJSON
  | NoPolygonFound
  | InvalidCoordinates
  | KMLToGeoJSONFailed
  | GeoJSONToShapefileFailed
  | ShapefileToPostGISFailed
  | GeometryExtractionFailed
  | GeometryIOError
  deriving (Eq, Show)

-- Reject the whole upload if any position is missing longitude or latitude.
convertTo2D :: GeoJSON -> Either GeometryError GeoJSON
convertTo2D geoJSON = do
  when (null $ features geoJSON) $ Left NoPolygonFound
  features2D <- traverse convertFeature2D (features geoJSON)
  pure geoJSON {features = features2D}
  where
    convertFeature2D feature = do
      let geom = geometry feature
          rings = coordinates geom
      when (null rings || any null rings) $ Left InvalidCoordinates
      rings2D <- traverse (traverse convertCoordinate2D) rings
      pure feature {geometry = geom {coordinates = rings2D}}

    convertCoordinate2D (lon : lat : _) = Right [lon, lat]
    convertCoordinate2D _ = Left InvalidCoordinates

extractGeometry :: String -> Maybe String
extractGeometry shapeData =
  case matchRegex geometryPattern shapeData of
    Just [value] | not (null value) -> Just value
    _ -> Nothing
  where
    geometryPattern = mkRegex "INSERT INTO .* VALUES \\(.*'(.*)'\\);"

convertKML :: FilePath -> IO (Either GeometryError String)
convertKML = convertKMLWith $ \tool args -> readProcess tool args ""

-- Only the command runner is substituted in tests. File handling and validation
-- follow the same path as a real conversion.
convertKMLWith :: (FilePath -> [String] -> IO String) -> FilePath -> IO (Either GeometryError String)
convertKMLWith runTool kmlFilePath =
  -- Keep the intermediate GeoJSON and all shapefile sidecars private to this upload.
  catchIOError (withSystemTempDirectory "kml-geometry" convert) (const $ pure $ Left GeometryIOError)
  where
    runStage failure tool args =
      ExceptT $ Bifunctor.first (const failure) <$> tryIOError (runTool tool args)

    convert dir = runExceptT $ do
      let geoJson3DFilePath = dir </> "output_3d.json"
          geoJson2DFilePath = dir </> "output_2d.json"
          shpFilePath = dir </> "output.shp"
      _ <- runStage KMLToGeoJSONFailed "ogr2ogr" ["-f", "GeoJSON", geoJson3DFilePath, kmlFilePath]
      mbGeoJson <- liftIO $ decodeFileStrict' geoJson3DFilePath
      geoJson2D <- except $ maybe (Left InvalidGeoJSON) convertTo2D mbGeoJson
      liftIO $ BL.writeFile geoJson2DFilePath (encode geoJson2D)
      _ <- runStage GeoJSONToShapefileFailed "ogr2ogr" ["-f", "ESRI Shapefile", shpFilePath, geoJson2DFilePath]
      sql <- runStage ShapefileToPostGISFailed "shp2pgsql" ["-g", "geom", shpFilePath]
      except $ maybe (Left GeometryExtractionFailed) Right (extractGeometry sql)

-- Existing dashboard callers turn missing geometry into an InvalidRequest.
-- Keep infrastructure failures distinct from invalid user input.
getGeomFromKML :: (MonadFlow m) => FilePath -> m (Maybe String)
getGeomFromKML kmlFilePath = do
  result <- L.runIO $ convertKML kmlFilePath
  case result of
    Right value -> pure $ Just value
    Left InvalidCoordinates -> pure Nothing
    Left NoPolygonFound -> pure Nothing
    Left GeometryExtractionFailed -> pure Nothing
    Left failure -> throwError $ InternalError $ "KML conversion failed: " <> show failure
