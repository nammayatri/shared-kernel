module GeometryTests (geometryTests) where

import Data.Aeson (Value, decodeFileStrict', encode, object, (.=))
import qualified Data.ByteString.Lazy as BL
import Data.IORef (newIORef, readIORef, writeIORef)
import Kernel.Prelude
import Kernel.Utils.Geometry
import System.Directory (doesDirectoryExist)
import System.FilePath (takeDirectory)
import Test.Tasty
import Test.Tasty.HUnit

geometryTests :: TestTree
geometryTests =
  testGroup
    "KML geometry"
    [ testCase "drops altitude before creating the shapefile" $ do
        let run "ogr2ogr" ["-f", "GeoJSON", out, _] = do
              BL.writeFile out $ encode $ collection [polygon [100]]
              pure ""
            run "ogr2ogr" ["-f", "ESRI Shapefile", _, input] = do
              decodeFileStrict' input >>= (@?= Just (collection [polygon []]))
              pure ""
            run "shp2pgsql" _ = pure "INSERT INTO zones VALUES (1,'010203');"
            run tool args = assertFailure $ unwords (tool : args)
        convertKMLWith run "input.kml" >>= (@?= Right "010203"),
      testCase "point only" $ reject [point] NoPolygonFound,
      testCase "mixed point and polygon" $ reject [point, polygon []] UnsupportedGeometry,
      testCase "missing latitude" $ reject [toJSON $ Geometry "Polygon" [[[77, 12], [78]]]] InvalidCoordinates,
      testCase "missing coordinates" $ reject [object ["type" .= ("Point" :: Text)]] InvalidGeoJSON,
      testCase "empty geometry in SQL" $ extractGeometry "INSERT INTO zones VALUES (1,'');" @?= Nothing,
      testCase "cleans up after ogr2ogr fails" $ do
        directory <- newIORef Nothing
        let run "ogr2ogr" ["-f", "GeoJSON", path, _] = do
              writeIORef directory (Just $ takeDirectory path)
              ioError $ userError "ogr2ogr failed"
            run tool args = assertFailure $ unwords (tool : args)
        convertKMLWith run "input.kml" >>= (@?= Left KMLToGeoJSONFailed)
        readIORef directory >>= \case
          Just path -> doesDirectoryExist path >>= (@?= False)
          Nothing -> assertFailure "ogr2ogr was never called"
    ]
  where
    point = object ["type" .= ("Point" :: Text), "coordinates" .= ([77, 12] :: [Int])]
    polygon z = toJSON $ Geometry "Polygon" [[xy ++ z | xy <- [[77, 12], [78, 12], [78, 13], [77, 12]]]]
    collection :: [Value] -> Value
    collection shapes =
      let feature geom = object ["type" .= ("Feature" :: Text), "geometry" .= geom]
       in object ["type" .= ("FeatureCollection" :: Text), "features" .= map feature shapes]
    reject shapes expected = void (decodeKMLGeometry $ collection shapes) @?= Left expected
