module ClickhouseValueTests (clickhouseValueTests) where

import qualified Data.ByteString as BS
import EulerHS.Prelude
import Kernel.External.Encryption (DbHash (..))
import Kernel.Storage.ClickhouseV2.ClickhouseValue (clickhouseUnescape, toClickhouseValue, valToString)
import Test.Tasty
import Test.Tasty.HUnit

clickhouseValueTests :: TestTree
clickhouseValueTests =
  testGroup
    "ClickHouse DbHash literals"
    [ testCase "bytes 0..255 read the same before and after escaping" $ do
        let bytes = BS.pack [0 .. 255]
        clickhouseUnescape (newLiteral bytes) @?= clickhouseUnescape (oldLiteral bytes),
      testCase "quote byte is escaped and still reads as a quote" $ do
        let bytes = BS.singleton quoteByte
            sql = newLiteral bytes
            shown = oldLiteral bytes
        -- shown = "'\"'\"'" . The bare apostrophe closed the SQL string because it was not escaped.
        shown @?= "'\"'\"'"
        sql @?= "'\"\\'\"'"
        clickhouseUnescape sql @?= clickhouseUnescape (oldLiteral bytes)
    ]

quoteByte :: Word8
quoteByte = 39

-- Wrapper quotes only. The body stays show, so ' and \ inside it are not escaped.
legacyAddQuotes :: String -> String
legacyAddQuotes rq = "'" <> rq <> "'"

oldLiteral :: BS.ByteString -> String
oldLiteral = legacyAddQuotes . show

newLiteral :: BS.ByteString -> String
newLiteral = valToString . toClickhouseValue . DbHash
