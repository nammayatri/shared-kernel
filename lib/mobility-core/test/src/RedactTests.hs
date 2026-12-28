module RedactTests (redactTests) where

import qualified Data.Aeson as A
import qualified Data.Aeson.Key as AK
import qualified Data.Bits as B
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Char as C
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import EulerHS.Prelude
import Kernel.Utils.Redact
import Test.Tasty
import Test.Tasty.HUnit

-- All values below are made up. 234123412346 only has a valid Aadhaar check digit.

redactTests :: TestTree
redactTests =
  testGroup
    "Kernel.Utils.Redact"
    [ everySpellingTests,
      trickyNameTests,
      findingTests,
      valueTests,
      unchangedTests,
      phoneTests,
      showPersonalDataTests,
      robustnessTests
    ]

hide :: Text -> Text
hide = redactWith HideAll

-- | None of the given values may be left in the output.
gone :: TestName -> [Text] -> Text -> TestTree
gone name values input = testCase name $ do
  let out = hide input
  forM_ values $ \v -> assertBool ("still there: " <> T.unpack v <> "\n in: " <> T.unpack out) (not (v `T.isInfixOf` out))

becomes :: Text -> Text -> TestTree
becomes input expected = testCase (T.unpack (T.take 70 input)) $ hide input @?= expected

unchanged :: Text -> TestTree
unchanged input = input `becomes` input

-- | Every sensitive word, in every spelling, in every format.
everySpellingTests :: TestTree
everySpellingTests =
  testGroup "every spelling in every format" $
    [ testCase (T.unpack (T.intercalate " " wordParts)) $
        forM_ (spellings wordParts) $ \name ->
          forM_ (formats name) $ \(format, input) ->
            let out = hide input
             in assertBool (format <> ": " <> T.unpack out) (not ("Zq7Value99" `T.isInfixOf` out) && "after = 1" `T.isInfixOf` out)
      | wordParts <- sensitive
    ]
  where
    sensitive =
      [["otp"], ["totp"], ["pin"], ["pwd"], ["password"], ["passcode"], ["secret"], ["token"], ["credential"], ["authorization"], ["cookie"], ["api", "key"], ["merchant", "key"], ["service", "key"], ["consumer", "key"], ["signature", "key"], ["private", "key"], ["cvv"], ["pan"], ["aadhaar"], ["aadhar"], ["phone"], ["mobile", "number"], ["email"], ["dob"], ["date", "of", "birth"], ["account", "number"], ["ifsc"], ["vpa"], ["upi"], ["license", "number"], ["licence", "no"], ["gstin"]]
    spellings w =
      [ joinWith style (pre <> w <> post)
        | (pre, post) <- [([], []), (["bank"], []), (["ride", "end"], []), ([], ["value"]), (["acc"], ["new"])],
          style <- [camel, T.intercalate "_", T.toUpper . T.intercalate "_", T.intercalate "-", pascal]
      ]
    joinWith style = style
    pascal = T.concat . map cap
    camel [] = ""
    camel (w : ws) = w <> pascal ws
    cap w = T.toUpper (T.take 1 w) <> T.drop 1 w
    formats name =
      [ ("record", "Req {" <> name <> " = \"Zq7Value99\", after = 1}"),
        ("record, Just", "Req {" <> name <> " = Just \"Zq7Value99\", after = 1}"),
        ("record, nested", "Req {" <> name <> " = Just (Enc {encrypted = \"Zq7Value99\", hash = [\"Zq7Value99)\"]}), after = 1}"),
        ("json", json <> " after = 1"),
        ("json, spaces", "{\"" <> name <> "\" : \"Zq7Value99\"} after = 1"),
        ("json, shown", show json <> " after = 1"),
        ("json, shown twice", show (show json :: Text) <> " after = 1"),
        ("json, nested", "{\"" <> name <> "\":{\"value\":\"Zq7Value99\",\"l\":[\"Zq7Value99\"]}} after = 1"),
        ("aeson value", show (A.object [AK.fromText name A..= ("Zq7Value99" :: Text)]) <> " after = 1"),
        ("header", "[(\"" <> name <> "\",\"Zq7Value99\")] after = 1"),
        ("query item", "[(\"" <> name <> "\",Just \"Zq7Value99\")] after = 1"),
        ("url", "https://x.in/a?b=1&" <> name <> "=Zq7Value99&c=2 after = 1"),
        ("form", name <> "=Zq7Value99&c=2 after = 1"),
        ("xml", "<a><" <> name <> ">Zq7Value99</" <> name <> "></a> after = 1")
      ]
      where
        json = TE.decodeUtf8 . LBS.toStrict . A.encode $ A.object [AK.fromText name A..= ("Zq7Value99" :: Text)] :: Text

trickyNameTests :: TestTree
trickyNameTests =
  testGroup
    "tricky names"
    $ [ gone (T.unpack name) ["Zq7"] ("R {" <> name <> " = \"Zq7\"}")
        | name <- ["rideOtp2", "ride_otp_2", "OTP2", "rideotp2", "pan1", "driverPan2", "PAN_2", "password2", "driverdob1", "driverpan", "userpan", "upipin", "upiPin1"]
      ]
      <> [ unchanged ("R {" <> name <> " = \"Zq7\"}")
           | name <- ["depotPersonId", "hotspotProduct", "rootPem", "uploadObject", "japan2", "span1", "company2", "pinCode2", "authToken2Expiry", "s3Key"]
         ]

-- | What the logs of the audit print, by finding number.
findingTests :: TestTree
findingTests =
  testGroup
    "logs from the audit"
    [ gone "2 merchant key" ["k3y@Zq7"] "PaytmEDCCfg {baseUrl = x, merchantKey = \"k3y@Zq7\", paytmMid = \"M1\"}",
      gone "3 sftp arguments" ["hunter2"] ("SFTP command: sshpass with arguments: " <> show ["-p" :: Text, "hunter2", "sftp", "-P", "22", "u@host"]),
      gone "3 sftp error" ["hunter2"] "SFTP upload failed: callProcess: sshpass \"-p\" \"hunter2\" \"sftp\" \"-P\" \"22\" (exit 1): failed",
      gone "3 sftp password with quotes" ["hun", "ter2"] ("sshpass with arguments: " <> show ["-p" :: Text, "hun\"ter2", "sftp"]),
      gone "4 otp in var1" ["482913", "98765"] "SendOtpApiReq {sendTo = \"+919876543210\", var1 = \"482913\", templateId = Nothing}",
      gone "4 karix" ["482913", "98765"] "KarixMediaTemplate {autoTemplate = \"*482913* is your OTP for login\", buttons = Just (KarixButtons {actions = [KarixAction {type_ = \"url\", index = \"0\", payload = \"482913\"}]})}, recipient = KarixRecipient {to = \"919876543210\"}",
      gone "5 digilocker client secret and code" ["s3cr3t", "a1b2c3d4", "ver1fier"] "TokenReq {grant_type = \"authorization_code\", code = \"a1b2c3d4e5f6a7b8c9d0e1f2\", client_id = \"C1\", client_secret = \"s3cr3t\", code_verifier = \"ver1fier\"}",
      gone "6 digilocker tokens" ["at0k", "rt0k", "01011990", "98765"] "TokenRes {access_token = \"at0k\", token_type = Just \"Bearer\", expires_in = Just 3600, dob = Just \"01011990\", mobile = Just \"9876543210\", refresh_token = Just \"rt0k\"}",
      gone "7 first 20 characters of the token" ["a1b2c3d4e5"] "DigiLocker callback - Before encryption, accessToken (plain, first 20 chars): a1b2c3d4e5f6a7b8c9d0...",
      gone "8 vendor token" ["eyJhb"] "Resp {data_ = Just (TokenInfo {access_token = \"eyJhb\", expires_at = \"x\"})}",
      gone "12 aadhaar" ["234123412346"] "triggerPanAadhaarLinkageWhenPanAndAadhaarExist: Just \"234123412346\"",
      gone "14 pan" ["ABCPE1234F"] "verifyPanFlow: \"ABCPE1234F\"",
      gone "15 pan extraction" ["ABCPE1234F", "1990"] "PanExtraction {id_number = Just \"ABCPE1234F\", date_of_birth = Just \"1990-01-01\"}",
      gone "17 licence" ["KA0120110012345"] "PullDocument - Extracted DL data: DL=KA0120110012345, Expiry=x",
      gone "20 morth" ["KA01 2011", "98765", "1990"] "Req {drivingLicense = \"KA01 20110012345\", applicantMobile = \"9876543210\", dob = \"01-01-1990\"}",
      gone "20 hyperverge" ["1990"] "{\"details\":{\"dateOfBirth\":{\"value\":\"01-01-1990\",\"confidence\":\"high\"}}}",
      gone "23 bank account" ["123456789012345", "HDFC0001"] "Resp {accountNumber = Just \"123456789012345\", ifscCode = \"HDFC0001234\"}",
      gone "24 gstin" ["29ABCPE1234F1Z5"] "verifyGstFlow: \"29ABCPE1234F1Z5\"",
      gone "27 document link" ["KA0120110012345", "ABCPE1234F"] "with uri: in.gov.transport-DRVLC-KA0120110012345, URI: in.gov.pan-PANCR-ABCPE1234F",
      gone "45 upi id" ["ravi", "okaxis"] "Payment Status: CHARGED Payer Vpa: Just \"ravi.k@okaxis\" OrderId: o1",
      gone "45 upi id, plain" ["ravi", "okaxis"] "Captured payer VPA ravi.k@okaxis for registration order o1",
      gone "50 card auth token" ["cl13nt"] "PaymentCustomer {customerId = \"c1\", clientAuthToken = Just \"cl13nt\", clientAuthTokenExpiry = Just 2026-01-01 00:00:00 UTC}",
      gone "62 query and headers" ["98765", "abc-def"] "RequestInfo {rawQueryString = \"?mobileNumber=9876543210&countryCode=%2B91\", requestHeaders = [(\"token\",\"abc-def\"),(\"x-package\",\"in.x\")]}"
    ]

valueTests :: TestTree
valueTests =
  testGroup
    "values with a known shape"
    [ "calling with Bearer abcdef123456" `becomes` "calling with Bearer [REDACTED]",
      "Authorization: Basic dXNlcjpwYXNz ok" `becomes` "Authorization: [REDACTED] ok",
      "sent eyJhbGciOiJIUzI1NiJ9.eyJzdWIiOiIxMjM0In0.abc-DEF_123 ok" `becomes` "sent [REDACTED] ok",
      "login password=ab,cd done" `becomes` "login password=[REDACTED] done",
      "https://x.in/a?token=ab,cd,ef&page=2" `becomes` "https://x.in/a?token=[REDACTED]&page=2",
      "password=ab,cd==" `becomes` "password=[REDACTED]",
      "password=ab,userId=7" `becomes` "password=[REDACTED],userId=7",
      "token: ab, page: 2" `becomes` "token: [REDACTED], page: 2",
      "{\"otp\":1234,\"page\":2}" `becomes` "{\"otp\":\"[REDACTED]\",\"page\":2}",
      "url https://x.in/?q=1&key=AIzaSyA1234567890abcdefghijk" `becomes` "url https://x.in/?q=1&key=[REDACTED]",
      "db postgres://nyuser:pa55@db:5432/x" `becomes` "db postgres://nyuser:[REDACTED]@db:5432/x",
      "selfieURL = \"https://b1.s3.ap-south-1.amazonaws.com/d/selfie.jpg?X-Amz-Signature=ab&X-Amz-Date=1\", n = 1" `becomes` "selfieURL = \"https://b1.s3.ap-south-1.amazonaws.com/[REDACTED]\", n = 1",
      "got https://s3.ap-south-1.amazonaws.com/b1/a.jpg, next" `becomes` "got https://s3.ap-south-1.amazonaws.com/[REDACTED], next",
      "{\\\"u\\\":\\\"https://storage.googleapis.com/b1/a.jpg?X-Goog-Signature=ab\\\"}" `becomes` "{\\\"u\\\":\\\"https://storage.googleapis.com/[REDACTED]\\\"}",
      "https://x.in/?password=;hunter2&n=1" `becomes` "https://x.in/?password=[REDACTED]&n=1",
      "?n=1&password=ab;c)d]e}f<g,h=i now" `becomes` "?n=1&password=[REDACTED] now",
      "{\\\"url\\\":\\\"/a?token=ab;cd\\\",\\\"n\\\":1}" `becomes` "{\\\"url\\\":\\\"/a?token=[REDACTED]\\\",\\\"n\\\":1}",
      "(GET /a?var1=1234) f(password=ab)" `becomes` "(GET /a?var1=[REDACTED]) f(password=[REDACTED])",
      ("postgres://u:" <> T.replicate 400 "x" <> "@host/db") `becomes` "postgres://u:[REDACTED]@host/db",
      "from s3://b1/a/b.pdf ok" `becomes` "from s3://[REDACTED] ok",
      "from gs://b1/a/b.pdf ok" `becomes` "from gs://[REDACTED] ok",
      "https://cdn.x.in/a.jpg?X-Amz-Signature=ab12&b=1" `becomes` "https://cdn.x.in/a.jpg?X-Amz-Signature=[REDACTED]&b=1",
      "4821 is your OTP" `becomes` "**** is your OTP",
      "msg=4821%20is%20your%20OTP" `becomes` "msg=****%20is%20your%20OTP",
      "Your OTP is 4821." `becomes` "Your OTP is ****.",
      "OTP for login: 4821 sent" `becomes` "OTP for login: **** sent",
      "phone number: 9876543210" `becomes` "phone number: ******3210",
      "pay ravi.k@okaxis, now" `becomes` "pay [REDACTED], now",
      "{\\\"to\\\":\\\"ravi@ybl\\\"}" `becomes` "{\\\"to\\\":\\\"[REDACTED]\\\"}",
      "mail to a.b@example.com." `becomes` "mail to [REDACTED].",
      "id 2341 2341 2346 seen" `becomes` "id [REDACTED] seen",
      "line\\npassword=abc def" `becomes` "line\\npassword=[REDACTED] def"
    ]

unchangedTests :: TestTree
unchangedTests =
  testGroup
    "ordinary logs are unchanged"
    $ map
      unchanged
      [ "Ride 3f2c1a5e-8b1d-4c2e-9f3a-123412341234 started for booking 0a1b2c3d-1111-2222-3333-444455556666",
        "Req {companyName = \"x\", shippingCity = \"Kochi\", footprint = 12, panel = \"left\", japan = 1, laptop = 2, timespan = 1234}",
        "Cfg {authTokenExpiry = 86400, clientAuthTokenExpiry = 5, otpAttempts = 3, maxOtpVerifyAttempts = 4, tokenType = \"Bearer\"}",
        "Req {enableOtpLessRide = True, deviceToken = Nothing, email = null, \"token\":null, mobileCountryCode = \"+91\", \"pinCode\":\"560001\"}",
        "{\"errorCode\":\"TOKEN_EXPIRED\",\"code\":\"DRIVER_NOT_FOUND\",\"payload\":\"ACCEPT\"}",
        "TokenNotFound: person has no entry",
        "distance 1234.234123412346 lat = 12.9715987, lon = 77.5945627, amount = 919876543210.50",
        "at 2026-12-28 10:15:30.123456 UTC, epoch 1766900000, ms 1766900000123",
        "Uploading file x.csv to SFTP server sftp.x.in:/in, host @pod-1",
        "basic authentication is used, token is invalid",
        "SELECT * FROM person WHERE id = ? AND status IN ('A','B')",
        "Sanitized URL is https://api.x.in/v1/:id/status",
        "calling https://sns.ap-south-1.amazonaws.com/topic and https://s3-docs.x.in/page",
        "bucket https://b1.s3.amazonaws.com is up",
        "",
        "\\",
        "\""
      ]

phoneTests :: TestTree
phoneTests =
  testGroup
    "phone numbers keep the last 4 digits"
    [ "P {mobileNumber = Just \"9876543210\"}" `becomes` "P {mobileNumber = Just \"******3210\"}",
      "Customer 9876543210 says" `becomes` "Customer ******3210 says",
      "call +91-9876543210 or 98765-43210." `becomes` "call +******3210 or ******3210.",
      "rawPathInfo = \"/driver/9876543210/info\"" `becomes` "rawPathInfo = \"/driver/******3210/info\"",
      "fromList [(\"comment\",String \"call 9876543210\")]" `becomes` "fromList [(\"comment\",String \"call ******3210\")]",
      -- Road point IDs in map replies: masking them would break the JSON
      unchanged "{\"nodes\":[9876543210,6123456789],\"id\":7123456789}",
      unchanged "{\"nodes\": [ 9876543210, 6123456789 ], \"at\":[[77.59,-12.97],[77.6,12.98]]}",
      "{\"id\":234123412346,\"ids\":[1, 234123412346],\"n\":1}" `becomes` "{\"id\":\"[REDACTED]\",\"ids\":[1, \"[REDACTED]\"],\"n\":1}",
      "{\\\"id\\\":234123412346}" `becomes` "{\\\"id\\\":\\\"[REDACTED]\\\"}",
      "{\"id\":\"234123412346\"} R {n = 234123412346}" `becomes` "{\"id\":\"[REDACTED]\"} R {n = [REDACTED]}",
      "\"id\": 2341 2341 2346, \"a\": 29ABCPE1234F1Z5, \"b\": 5 phone: 9876543210" `becomes` "\"id\": [REDACTED], \"a\": [REDACTED], \"b\": 5 phone: ******3210",
      unchanged "{\"id\": 7123456789, \"ref\" : 919876543210}",
      unchanged "at 1766900000, ref-9876543210, txn_9876543210, 5876543210, 9876543210.25",
      "to 919876543210 now" `becomes` "to ******3210 now",
      "P {phone = Enc {encrypted = \"abc\", hash = \"9876543210\"}}" `becomes` "P {phone = [REDACTED]}"
    ]

showPersonalDataTests :: TestTree
showPersonalDataTests =
  testGroup
    "with personal data shown"
    [ testCase "personal data is shown" $ do
        let input = "P {mobileNumber = \"9876543210\", email = \"a@x.in\", pan = \"ABCPE1234F\", aadhaar = \"234123412346\"}"
        redactWith ShowPersonalData input @?= input,
      testCase "secrets stay hidden, also inside personal data" $
        redactWith ShowPersonalData "P {email = E {value = \"a@x.in\", accessToken = \"abc\"}, otp = \"1234\", var1 = \"1234\"} Bearer abcdef123456"
          @?= "P {email = E {value = \"a@x.in\", accessToken = \"[REDACTED]\"}, otp = \"[REDACTED]\", var1 = \"[REDACTED]\"} Bearer [REDACTED]",
      testCase "everything is hidden unless the variable is true" $ do
        map parseRedactionMode [Nothing, Just "", Just "false", Just "1"] @?= replicate 4 HideAll
        map parseRedactionMode [Just "true", Just " True "] @?= replicate 2 ShowPersonalData
    ]

robustnessTests :: TestTree
robustnessTests =
  testGroup
    "robustness"
    [ testCase "a value that was cut off is hidden to the end" $ hide "{\"token\":\"abc" @?= "{\"token\":\"[REDACTED]\"",
      testCase "quotes and backslashes in the value" $
        forM_ ["a\"b", "a\\", "a\\\"b", "\\\\\"", "}\",("] $ \v -> do
          hide ("R {otp = " <> show (v :: Text) <> ", n = 1}") @?= "R {otp = \"[REDACTED]\", n = 1}"
          let nested = "R {body = " <> show ("{\"otp\":" <> show v <> "}" :: Text) <> ", n = 1}" :: Text
          hide nested @?= "R {body = \"{\\\"otp\\\":\\\"[REDACTED]\\\"}\", n = 1}",
      testCase "json stays valid" $ do
        let input = "{\"otp\":1234,\"token\":{\"a\":[1,\"x\"]},\"mobile\":9876543210,\"n\":1}"
        (A.decodeStrict (TE.encodeUtf8 (hide input)) :: Maybe A.Value)
          @?= Just (A.object ["otp" A..= marker, "token" A..= marker, "mobile" A..= ("******3210" :: Text), "n" A..= (1 :: Int)]),
      testCase "filtering twice changes nothing more" $
        forM_ ["{\"mobile\":\"9876543210\",\"token\":\"x\"}", "Your OTP is 4821", "Bearer abcdef123456", "phone: 9876543210", "a?otp=1234&key=x", "password = Just (X \"a\")", "u@okaxis", "postgres://u:p@h/x"] $ \input ->
          hide (hide input) @?= hide input,
      -- The dashboard draws ride routes from stored map replies that went through this filter
      testCase "encoded polylines are unchanged" $
        forM_ (take 3000 (chunks (randoms 7))) $ \deltas -> do
          let json = TE.decodeUtf8 . LBS.toStrict . A.encode $ A.object ["points" A..= polyline deltas, "n" A..= (1 :: Int)]
          hide json @?= json,
      localOption (mkTimeout 5000000) . testCase "nested and long groups take linear time" $ do
        let nested name = T.replicate 20000 (name <> "[") <> "x" <> T.replicate 20000 "]"
        hide (nested "TokenNotFound: ") @?= nested "TokenNotFound: "
        hide (nested "payload = ") @?= nested "payload = "
        hide ("token = [" <> T.intercalate "," (replicate 100000 "\"abcdefgh\"") <> "], n = 1") @?= "token = [REDACTED], n = 1",
      localOption (mkTimeout 5000000) . testCase "large input" $
        forM_ [T.replicate 100000 "a.", T.replicate 200000 "\"", T.replicate 100000 "([", T.replicate 200000 "\\", T.replicate 40000 "a: b ", T.replicate 20000 "{\"a\":\"x\"},", T.replicate 200000 "9", T.replicate 40000 "a@b "] $ \input ->
          assertBool "no output" (T.length (hide input) > 0)
    ]
  where
    marker = "[REDACTED]" :: Text
    randoms = iterate (\x -> (x * 1103515245 + 12345) `mod` 2147483648) :: Int -> [Int]
    -- Routes of 1 to 40 points: a full first coordinate, then small steps
    chunks (n : rest) =
      let (now, later) = splitAt (2 * (1 + (n `div` 1000) `mod` 40)) rest
       in zipWith (\i r -> (r `div` 1000) `mod` (if i < (2 :: Int) then 2000000 else 200) - 60) [0 ..] now : chunks later
    chunks [] = []
    polyline = T.pack . concatMap (\d -> encodeStep (if d < 0 then B.complement (2 * d) else 2 * d)) :: [Int] -> Text
    encodeStep v
      | v >= 32 = C.chr ((32 B..|. (v B..&. 31)) + 63) : encodeStep (v `B.shiftR` 5)
      | otherwise = [C.chr (v + 63)]
