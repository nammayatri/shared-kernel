module GeometryTests (geometryTests) where

import Data.Aeson (Value, encode, object, (.=))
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
    [ testCase "preserves 2D positions and drops altitude in every ring"
        $ (encode <$> convertTo2D input)
        @?= Right (encode expected),
      testCase "rejects an empty feature collection"
        $ (encode <$> convertTo2D (GeoJSON "FeatureCollection" []))
        @?= Left NoPolygonFound,
      testCase "rejects a polygon without rings" $ invalid [],
      testCase "rejects an empty ring" $ invalid [[]],
      testCase "rejects an empty position" $ invalid [[[]]],
      testCase "rejects a short position even after valid positions" $ invalid [[[77, 12], [78]]],
      testCase "extracts the geometry after both conversions succeed"
        $ simulate validOutput check2D validSQL
        >>= (@?= Right "010203"),
      testCase "rejects malformed GeoJSON before running the next tool"
        $ simulate (pure "bad JSON") (const unexpected) unexpected
        >>= (@?= Left InvalidGeoJSON),
      testCase "a Point from ogr2ogr is valid GeoJSON with no polygon"
        $ reject [point] NoPolygonFound,
      testCase "a LineString has no polygon"
        $ reject [shape "LineString" [[77, 12], [78, 13]]] NoPolygonFound,
      testCase "a MultiLineString has polygon-shaped coordinates but no polygon"
        $ reject [toJSON $ Geometry "MultiLineString" [[[77, 12], [78, 13]]]] NoPolygonFound,
      testCase "rejects a mixed upload instead of silently dropping the Point"
        $ reject [point, toJSON $ Geometry "Polygon" [[[77, 12], [78, 12], [78, 13], [77, 12]]]] UnsupportedGeometry,
      testCase "a missing geometry type is malformed converter output"
        $ reject [object ["coordinates" .= ([77, 12] :: [Int])]] InvalidGeoJSON,
      testCase "a Point missing its coordinates is malformed converter output"
        $ reject [object ["type" .= ("Point" :: Text)]] InvalidGeoJSON,
      testCase "an unknown geometry tag is malformed converter output"
        $ reject [shape "Unknown" []] InvalidGeoJSON,
      testCase "a malformed Polygon does not become a missing polygon"
        $ reject [shape "Polygon" [[77, 12]]] InvalidGeoJSON,
      testCase "invalid coordinates stop the conversion before shapefile creation"
        $ simulate (pure $ encode $ polygon [[[77]]]) (const unexpected) unexpected
        >>= (@?= Left InvalidCoordinates),
      testCase "reports failure of the KML converter"
        $ simulate toolFailure (const unexpected) unexpected
        >>= (@?= Left KMLToGeoJSONFailed),
      testCase "reports failure of the shapefile converter"
        $ simulate validOutput (const toolFailure) unexpected
        >>= (@?= Left GeoJSONToShapefileFailed),
      testCase "reports failure of shp2pgsql"
        $ simulate validOutput check2D toolFailure
        >>= (@?= Left ShapefileToPostGISFailed),
      testCase "rejects SQL without geometry"
        $ simulate validOutput check2D (pure "COMMIT;")
        >>= (@?= Left GeometryExtractionFailed),
      testCase "rejects an empty geometry literal"
        $ simulate validOutput check2D (pure "INSERT INTO zones VALUES (1,'');")
        >>= (@?= Left GeometryExtractionFailed),
      testCase "reports missing output and cleans up the directory" $ do
        directory <- newIORef Nothing
        let noOutput "ogr2ogr" ["-f", "GeoJSON", path, _] = writeIORef directory (Just $ takeDirectory path) >> pure ""
            noOutput _ _ = unexpected
        convertKMLWith noOutput "input.kml" >>= (@?= Left GeometryIOError)
        readIORef directory >>= \case
          Just path -> doesDirectoryExist path >>= (@?= False)
          Nothing -> assertFailure "expected the converter to run"
    ]
  where
    point = object ["type" .= ("Point" :: Text), "coordinates" .= ([77, 12] :: [Int])]
    shape :: Text -> [[Int]] -> Value
    shape kind coords = object ["type" .= kind, "coordinates" .= coords]
    reject :: [Value] -> GeometryError -> Assertion
    reject shapes failure = do
      let feature geom = object ["type" .= ("Feature" :: Text), "geometry" .= geom]
          collection = object ["type" .= ("FeatureCollection" :: Text), "features" .= map feature shapes]
      simulate (pure $ encode collection) (const unexpected) unexpected >>= (@?= Left failure)
    polygon rings = GeoJSON "FeatureCollection" [Feature "Feature" (Geometry "Polygon" rings)]
    sample altitude =
      polygon
        [ [[77, 12] ++ altitude, [78, 12], [78, 13], [77, 12] ++ altitude],
          [[77.7, 12.2], [77.8, 12.3] ++ altitude, [77.8, 12.2], [77.7, 12.2]]
        ]
    input = sample [100]
    expected = sample []
    invalid rings = (encode <$> convertTo2D (polygon rings)) @?= Left InvalidCoordinates
    validOutput = pure $ encode input
    validSQL = pure "INSERT INTO zones VALUES (1,'010203');"
    check2D path = BL.readFile path >>= (@?= encode expected)
    toolFailure :: IO a
    toolFailure = ioError $ userError "converter exited unsuccessfully"
    unexpected :: IO a
    unexpected = assertFailure "unexpected converter invocation"

simulate :: IO BL.ByteString -> (FilePath -> IO ()) -> IO String -> IO (Either GeometryError String)
simulate geoJSON makeShape sql = convertKMLWith run "input.kml"
  where
    run "ogr2ogr" ["-f", "GeoJSON", out, "input.kml"] = geoJSON >>= BL.writeFile out >> pure ""
    run "ogr2ogr" ["-f", "ESRI Shapefile", _, input] = makeShape input >> pure ""
    run "shp2pgsql" ["-g", "geom", _] = sql
    run tool args = assertFailure $ "Unexpected command: " ++ unwords (tool : args)
