{-# OPTIONS_GHC -Wwarn=x-partial #-}

module Kernel.Utils.Geometry where

import Data.Aeson (decodeFileStrict', encode)
import qualified Data.ByteString.Lazy as BL
import qualified EulerHS.Language as L
import Kernel.Prelude
import Kernel.Types.Error
import Kernel.Utils.Common
import Kernel.Utils.JSON
import System.FilePath ((</>))
import System.Process (callProcess, readProcess)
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

convertTo2D :: GeoJSON -> GeoJSON
convertTo2D geoJSON =
  geoJSON {features = map convertFeature2D $ features geoJSON}
  where
    convertFeature2D :: Feature -> Feature
    convertFeature2D feature =
      feature {geometry = convertGeometry2D $ geometry feature}

    convertGeometry2D :: Geometry -> Geometry
    convertGeometry2D geometry =
      geometry {coordinates = map (map convertCoordinate2D) $ coordinates geometry}

    convertCoordinate2D :: [Double] -> [Double]
    convertCoordinate2D coordinate = [head coordinate, head $ tail coordinate]

extractGeometry :: String -> Maybe String
extractGeometry shapeData =
  case matchRegex geometryPattern shapeData of
    Just [geometry] -> Just geometry
    _ -> Nothing
  where
    geometryPattern = mkRegex "INSERT INTO .* VALUES \\(.*'(.*)'\\);"

getGeomFromKML :: (MonadFlow m) => FilePath -> m (Maybe String)
getGeomFromKML kmlFilePath = do
  -- Keep the intermediate GeoJSON and all shapefile sidecars private to this upload.
  mbSql <- L.runIO $
    withSystemTempDirectory "kml-geometry" $ \dir -> do
      let geoJson3DFilePath = dir </> "output_3d.json"
          geoJson2DFilePath = dir </> "output_2d.json"
          shpFilePath = dir </> "output.shp"
      callProcess "ogr2ogr" ["-f", "GeoJSON", geoJson3DFilePath, kmlFilePath]
      mbGeoJson <- decodeFileStrict' geoJson3DFilePath
      forM mbGeoJson $ \geoJson -> do
        BL.writeFile geoJson2DFilePath (encode $ convertTo2D geoJson)
        callProcess "ogr2ogr" ["-f", "ESRI Shapefile", shpFilePath, geoJson2DFilePath]
        readProcess "shp2pgsql" ["-g", "geom", shpFilePath] ""
  sql <- fromMaybeM (InternalError "Cannot Convert 3D to 2D GeoJSON.") mbSql
  pure $ extractGeometry sql
