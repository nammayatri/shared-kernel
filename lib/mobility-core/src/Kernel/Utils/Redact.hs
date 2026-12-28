-- | Hides secrets and personal data in text that is about to be logged.
--
-- A value is hidden for one of two reasons:
--
--   1. The /name/ next to it is sensitive. A name is split into words first, so one entry
--      in the lists below covers every spelling: @otp@, @OTP@, @rideOtp@, @ride_otp@.
--      Names are recognised in Haskell records (@otp = Just "1234"@), JSON (also when it is
--      escaped inside a string), header and query pairs, URLs, XML tags and plain
--      @name: value@ text.
--   2. The /value/ itself has a known shape: a PAN, an Aadhaar number, a JWT, an email, ...
--
-- To cover a new kind of data, add its word to the lists. Don't list whole field names.
--
-- This is a safety net: a secret under a neutral name (@data = "..."@), people's names,
-- addresses and free text are not recognised. Don't log those in the first place.
module Kernel.Utils.Redact
  ( RedactionMode (..),
    redactSecrets,
    redactWith,
    redactionMode,
    parseRedactionMode,
    showPersonalDataEnv,
  )
where

import qualified Data.Char as C
import qualified Data.Text as T
import EulerHS.Prelude
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)

data RedactionMode
  = -- | Hide secrets and personal data. The default.
    HideAll
  | -- | Show personal data. Passwords, tokens and OTPs stay hidden.
    ShowPersonalData
  deriving (Eq, Show)

-- | Set this environment variable to @true@ to run a service with 'ShowPersonalData'.
showPersonalDataEnv :: String
showPersonalDataEnv = "LOG_SHOW_PERSONAL_DATA"

-- | Read once per process: 'redactSecrets' is pure because many of its callers are.
redactionMode :: RedactionMode
redactionMode = unsafePerformIO $ parseRedactionMode <$> lookupEnv showPersonalDataEnv
{-# NOINLINE redactionMode #-}

parseRedactionMode :: Maybe String -> RedactionMode
parseRedactionMode value
  | (T.toLower . T.strip . T.pack <$> value) == Just "true" = ShowPersonalData
  | otherwise = HideAll

redactSecrets :: Text -> Text
redactSecrets = redactWith redactionMode

------------------------------------------------------------------------------------------
-- Sensitive names

data Kind
  = Secret
  | Personal
  | -- | Personal, but the last 4 digits stay visible
    Phone
  | -- | Neutral name that carries an OTP in WhatsApp requests: hidden if it is 4-8 digits
    MaybeOtp
  | -- | Neutral name that carries an OAuth code: hidden if it looks random
    MaybeOAuthCode
  deriving (Eq)

-- | Matched anywhere in the name, also when the words are joined (@userpassword@). Only
-- for words that are not part of ordinary ones.
secretParts, personalParts, phoneParts :: [Text]
secretParts =
  ["password", "passwd", "passcode", "secret", "token", "credential", "authorization", "cookie", "apikey", "appkey", "merchantkey", "privatekey", "signingkey", "accesskey", "encryptionkey", "sharedkey", "authkey", "servicekey", "consumerkey", "cipherkey", "googlekey", "translatekey", "signaturekey", "apioldkey", "serviceoldkey", "authcode", "codeverifier", "amzsignature", "googsignature", "cardnumber", "cardno", "cvv"]
personalParts =
  ["aadhaar", "aadhar", "adhaar", "pannumber", "panno", "pancard", "email", "birth", "accountnumber", "accountno", "acctnumber", "acctno", "bankaccount", "beneficiaryaccount", "ifsc", "vpa", "virtualpaymentaddress", "licensenumber", "licencenumber", "licenseno", "licenceno", "drivinglicense", "drivinglicence", "driverlicense", "driverlicence", "dlnumber", "dlno", "documentnumber", "idnumber", "gstin", "gstnumber", "gstno", "passport", "voterid"]
phoneParts = ["phone", "mobile", "msisdn", "contactno", "contactnumber", "whatsappno", "whatsappnumber", "sendto"]

-- | Short words, matched only as a whole word: @pan@ must not match @company@.
secretWords, personalWords :: [Text]
secretWords = ["otp", "otps", "totp", "pwd", "pin", "mpin", "upipin", "cvc", "jwt"]
personalWords = ["pan", "driverpan", "userpan", "dob", "upi"]

-- | After a sensitive word these say the value is about it, not the thing itself:
-- @tokenExpiry@, @otpAttempts@, @mobileCountryCode@.
harmlessSuffixes :: [Text]
harmlessSuffixes =
  ["expiry", "expires", "ttl", "count", "limit", "attempt", "attempts", "type", "length", "status", "enabled", "required", "verified", "present", "country", "domain", "channel"]

classify :: Text -> Maybe Kind
classify name
  | T.null name || T.compareLength name 100 == GT = Nothing
  | joined == "var1" || joined == "payload" = Just MaybeOtp
  | joined == "code" = Just MaybeOAuthCode
  | sensitive secretParts secretWords || affixed "otp" = Just Secret
  | sensitive phoneParts [] = Just Phone
  | sensitive personalParts personalWords || affixed "dob" || joined == "dl" = Just Personal
  | otherwise = Nothing
  where
    ws = nameWords name
    joined = T.concat ws
    sensitive parts wholeWords = any partHit parts || any wordHit wholeWords
    partHit part =
      let (upTo, after) = T.breakOnEnd part joined
       in not (T.null upTo) && not (harmless after (wordsAfter (T.length upTo) ws))
    wordHit word = case break (== word) (reverse ws) of
      (_, []) -> False
      (laterReversed, _) ->
        let later = reverse laterReversed
         in not (harmless (T.concat later) later) && not (word == "pin" && take 1 later == ["code"])
    -- A name written without any word boundary: "rideotp", "otpcode"
    affixed word = case filter (T.any C.isAlpha) ws of
      [single] -> word `T.isSuffixOf` single || maybe False (\after -> not (harmless after [])) (T.stripPrefix word single)
      _ -> False
    harmless after later = any (`T.isPrefixOf` after) harmlessSuffixes || any (`elem` harmlessSuffixes) later
    wordsAfter _ [] = []
    wordsAfter n (w : rest)
      | n <= 0 = w : rest
      | otherwise = wordsAfter (n - T.length w) rest

-- | "bankPassword", "bank_password" and "BANK-PASSWORD" all give ["bank", "password"].
-- Numbers are words too: "rideOtp2" gives ["ride", "otp", "2"].
nameWords :: Text -> [Text]
nameWords = concatMap (map T.toLower . camel) . concatMap (T.groupBy ((==) `on` C.isDigit)) . T.split (not . isAlphaNumAscii)
  where
    camel t
      | T.null t = []
      | otherwise =
        let (uppers, rest) = T.span C.isUpper t
            (lowers, rest') = T.break C.isUpper rest
         in if T.compareLength uppers 1 == GT && not (T.null lowers) && C.isLower (T.head lowers) && lowers /= "s"
              then T.init uppers : (T.takeEnd 1 uppers <> lowers) : camel rest'
              else (uppers <> lowers) : camel rest'

------------------------------------------------------------------------------------------
-- Scanner

-- | How a name was attached to its value.
data Context
  = -- | Number of backslashes in front of each quote
    Json Int
  | Pair
  | Record
  | -- | @name=value@, in a URL, form or plain text
    Assign
  | -- | @name: value@ in plain text
    Colon
  | Xml
  deriving (Eq)

redactWith :: RedactionMode -> Text -> Text
redactWith mode = T.concat . go ' ' ""
  where
    hides kind = mode == HideAll || kind `elem` [Secret, MaybeOtp, MaybeOAuthCode]

    -- prev: the character before the current position.
    -- prevWord: the word before it if only one space is between them ("phone" in "phone number: 1").
    go :: Char -> Text -> Text -> [Text]
    go prev prevWord t = case T.uncons t of
      Nothing -> []
      Just (c, rest)
        | c == '"' || c == '\\' -> quoteOrEscape prev t
        | isAlphaNumAscii c || c == '_' -> word prev prevWord t
        | c == ':', Just authority <- T.stripPrefix "://" t -> urlAuthority prevWord authority
        | c == ' ' && isAlphaNumAscii prev -> " " : go ' ' prevWord rest
        | otherwise ->
          let (plain, rest') = T.span isPlain t
           in if T.null plain then T.singleton c : go c "" rest else plain : go (T.last plain) "" rest'

    quoteOrEscape prev t =
      let (slashes, afterSlashes) = T.span (== '\\') t
          k = T.length slashes
          quote = slashes <> "\""
       in case T.uncons afterSlashes of
            Just ('"', inside)
              | Just (name, afterName) <- quotedName quote inside ->
                let (sep, value) = T.span (\c -> c == ' ' || c == ':' || c == ',') afterName
                    context = case T.uncons (T.stripStart sep) of
                      Just (':', _) -> Just (Json k)
                      Just (',', _) | prev == '(' -> Just Pair
                      _ -> Nothing
                 in case context of
                      Just ctx
                        | Just kind <- classifyIn ctx name,
                          Just (hidden, after) <- hideValue ctx kind value ->
                          quote : name : quote : sep : hidden : go '"' "" after
                        | mode == HideAll, Json depth <- ctx, Just (numbers, after) <- jsonNumbers depth value -> quote : name : quote : sep : numbers : go (T.last numbers) "" after
                        | otherwise -> quote : name : quote : sep : go ':' "" value
                      Nothing -> quote : go '"' "" inside
              | otherwise -> quote : go '"' "" inside
            -- "\n" and "\t" of shown text must not become part of the next name
            Just (c, rest) | odd k && c `elem` ("ntr" :: String) -> slashes : T.singleton c : go ' ' "" rest
            _ -> slashes : go '\\' "" afterSlashes

    quotedName quote inside =
      let (name, after) = T.span (\c -> isNameChar c || c == ' ' || c == '.') (T.take 80 inside)
       in if T.null name || not (quote `T.isPrefixOf` after)
            then Nothing
            else Just (name, T.drop (T.length name + T.length quote) inside)

    word prev prevWord t
      | Just (hidden, after) <- knownSecret t = hidden : go ']' "" after
      | mode == HideAll, Just after <- emailOrUpi t = marker : go ']' "" after
      | Just out <- namedValue = out
      | Just (hidden, after) <- otpBeforeText prev name rest = hidden : go '*' "" after
      | mode == HideAll, Just (hidden, after) <- knownPersonal prev name rest = hidden : go '*' "" after
      | otherwise = name : go (T.last name) name rest
      where
        (name, rest) = T.span isNameChar t
        fullName = if T.null prevWord then name else prevWord <> " " <> name

        namedValue
          | T.compareLength name 7 /= GT && T.toLower name == "sshpass" = sshpass
          | T.compareLength name 6 /= GT && T.toLower name `elem` ["bearer", "basic"] = authScheme
          | Just (ctx, sep, value) <- attached =
            let candidate = if ctx `elem` [Assign, Colon] then classifyIn ctx fullName else classifyIn ctx name
             in do
                  kind <- candidate
                  guard $ ctx /= Colon || namesTheValue fullName || digitCount (T.take 60 value) >= 4
                  let inQuery = ctx == Assign && sep == "=" && prev `elem` ("?&" :: String)
                  (hidden, after) <- if inQuery && kind `elem` [Secret, Personal] then hideQueryValue kind value else hideValue ctx kind value
                  pure $ name : sep : hidden : go ']' "" after
          | otherwise = sentence

        -- Most words of a log have nothing attached. Rule them out before the slower checks.
        attached = case T.unpack (T.take 2 rest) of
          (c : _) | c `elem` ("=:>" :: String) -> attachedBy
          [' ', c] | c `elem` ("=:( " :: String) -> attachedBy
          _ -> Nothing
        attachedBy
          | prev == '<', Just value <- T.stripPrefix ">" rest = Just (Xml, ">", value)
          | (sep, value) <- T.span (\c -> c == ' ' || c == '=') rest,
            T.count "=" sep `elem` [1, 2] =
            Just (if " = " `T.isPrefixOf` sep then Record else Assign, sep, value)
          | (sep, value) <- T.span (\c -> c == ' ' || c == ':') rest,
            T.any (== ':') sep,
            not ("//" `T.isPrefixOf` value) =
            Just (Colon, sep, value)
          -- "accessToken (first 20 chars): abc"
          | Just remark <- T.stripPrefix " (" rest,
            (inside, after) <- T.breakOn "): " (T.take 80 remark),
            not (T.null after),
            not (T.any (`elem` ("\"(){}=" :: String)) inside) =
            let n = T.length inside + 5 in Just (Colon, T.take n rest, T.drop n rest)
          | otherwise = Nothing

        -- "token is abc123", "Your OTP for login is 1234"
        sentence = do
          guard $ " is " `T.isPrefixOf` rest || (T.compareLength name 20 /= GT && "otp" `T.isInfixOf` T.toLower name)
          kind <- classify fullName
          guard $ hides kind && kind `notElem` [MaybeOtp, MaybeOAuthCode]
          let isOtp = "otp" `elem` nameWords name
              (filler, value) = T.break C.isDigit (T.replace "%20" "   " (T.take 60 rest))
              directSep = T.takeWhile (\c -> c == ' ' || c == ':') <$> T.stripPrefix " is " rest
          if isOtp && isFiller filler && isOtpDigits (T.takeWhile isAlphaNumAscii value)
            then
              let n = T.length filler
               in Just $ name : T.take n rest : "****" : go '*' "" (T.dropWhile C.isDigit (T.drop n rest))
            else do
              sep <- (" is " <>) <$> directSep
              let value' = T.drop (T.length sep) rest
              guard $ digitCount (T.takeWhile (/= ' ') (T.take 60 value')) >= 4
              (hidden, after) <- hideValue Colon kind value'
              Just $ name : sep : hidden : go ']' "" after
        isFiller filler =
          T.all (\c -> C.isAlpha c || c `elem` (" +:-*" :: String)) filler
            && (T.any (== ':') filler || any (`elem` ["is", "code", "otp"]) (nameWords filler))

        -- "Bearer abc", "Basic dXNlcjpwYXNz". Not "basic authentication".
        authScheme = do
          credential <- T.stripPrefix " " rest
          let (raw, after) = T.span (\c -> isAlphaNumAscii c || c `elem` ("._~+/=-" :: String)) credential
          guard $ T.compareLength raw 8 /= LT && (T.toLower name == "bearer" || T.any (\c -> C.isDigit c || c == '=' || C.isUpper c) (T.drop 1 raw))
          Just $ name : " " : marker : go ']' "" after

        -- sshpass takes the password after -p: as a list of arguments, or as a command line
        sshpass = do
          let (before, found) = T.breakOn "-p" (T.take 80 rest)
          guard . not $ T.null found
          let n = T.length before + 2
              glue = T.takeWhile (\c -> c `elem` ("\\\", " :: String)) (T.drop n rest)
              openingQuote = T.takeWhileEnd (\c -> c == '\\' || c == '"') glue
              sep = T.take (T.length glue - T.length openingQuote) glue
          -- With one quote only (-p "pw") it is already in openingQuote
          (hidden, after) <- hideValue Assign Secret (T.drop (n + T.length sep) rest)
          Just $ name : T.take (n + T.length sep) rest : hidden : go ']' "" after

    -- "https://bucket.s3.amazonaws.com/file" and "postgres://user:password@host"
    urlAuthority scheme t =
      let authority = T.takeWhile (\c -> isAlphaNumAscii c || c `notElem` ("/?# \"\\,)" :: String)) t
          (credentials, host) = T.breakOnEnd "@" authority
          (user, password) = T.breakOn ":" (T.dropEnd 1 credentials)
       in if
              | Just (shown, after) <- storageLink scheme authority t -> "://" : shown : marker : go ']' "" after
              | T.null credentials || T.null password -> "://" : go '/' "" t
              | otherwise -> "://" : user : ":" : marker : "@" : go '@' "" (T.drop (T.length authority - T.length host) t)

    classifyIn ctx name
      | ctx `elem` [Json 0, Pair, Assign] || isJson ctx, T.toLower name == "key" = Just Secret
      | ctx == Pair, "session" `T.isInfixOf` T.toLower name = Just Secret
      | otherwise = classify name
    isJson = \case Json _ -> True; _ -> False

    -- Nothing: leave the value to the normal scan, it is harmless or not ours to hide.
    hideValue :: Context -> Kind -> Text -> Maybe (Text, Text)
    hideValue ctx kind t = do
      guard $ hides kind
      Value {..} <- if ctx == Xml then xmlValue t else parseValue t
      -- Checked first: it doesn't look for the end of the group
      guard $ case body of
        Group _ -> kind `notElem` [MaybeOtp, MaybeOAuthCode]
        _ -> True
      guard . not $ isHarmless body
      guard $ case kind of
        MaybeOtp -> isOtpDigits (bodyText body)
        MaybeOAuthCode -> looksRandom (bodyText body)
        _ -> True
      let shown = if kind == Phone then maskPhone (bodyText body) else marker
          hidden = case (body, ctx) of
            (Quoted k _, _) -> quoted k shown
            (_, Json k) -> quoted k shown
            _ -> shown
      pure (prefix <> hidden, if kind == Secret && ctx `elem` [Assign, Colon] then dropCommaParts body after else after)
    -- "?password=ab;c)d&n=1": in a URL only "&" ends the value
    hideQueryValue kind t
      | T.take 1 t `elem` ["\"", "\\"] = hideValue Assign kind t
      | otherwise = do
        let raw = T.dropWhileEnd (== '\\') $ T.takeWhile (\c -> not (C.isSpace c) && c /= '&' && c /= '"') t
        guard $ hides kind && not (isHarmless (Bare raw))
        Just (marker, T.drop (T.length raw) t)
    quoted k shown = let quote = T.replicate k "\\" <> "\"" in quote <> shown <> quote
    xmlValue t =
      let (raw, after) = T.break (== '<') t in if T.null raw then Nothing else Just (Value "" (Bare raw) after)

marker :: Text
marker = "[REDACTED]"

-- | In plain text, "TokenNotFound: details" is about a token, but details is not one. The
-- sensitive word has to end the name, or be followed by one of these.
namesTheValue :: Text -> Bool
namesTheValue name = case reverse (nameWords name) of
  [] -> False
  (lastWord : before) -> isJust (classify lastWord) || (lastWord `elem` valueWords && any (isJust . classify) (take 1 before)) || isJust (classify joinedTail)
    where
      joinedTail = T.concat (reverse (take 2 (lastWord : before)))
  where
    valueWords = ["number", "no", "num", "value", "id", "code", "key", "plain", "encrypted", "hash"]

------------------------------------------------------------------------------------------
-- Values

data Value = Value
  { -- | Constructors in front of it: "Just "
    prefix :: Text,
    body :: Body,
    after :: Text
  }

data Body
  = -- | Number of backslashes in front of each quote, and the content
    Quoted Int Text
  | -- | Record, list, object or parenthesised value
    Group Text
  | Bare Text

bodyText :: Body -> Text
bodyText = \case
  Quoted _ t -> t
  Group t -> t
  Bare t -> t

isHarmless :: Body -> Bool
isHarmless body =
  T.toLower (bodyText body) `elem` ["", "true", "false", "nothing", "null", "[]", "{}", "()", T.toLower marker]
    || isMaskedPhone (bodyText body)

parseValue :: Text -> Maybe Value
parseValue t = do
  (c, _) <- T.uncons t
  let (slashes, afterSlashes) = T.span (== '\\') t
      k = T.length slashes
  case T.uncons afterSlashes of
    Just ('"', inside) ->
      let (content, rest) = closeQuote k inside in Just $ Value "" (Quoted k content) rest
    _
      | c `elem` ("([{" :: String) -> let (raw, rest) = closeGroup t in Just $ Value "" (Group raw) rest
      | otherwise -> do
        let (raw, rest) = T.span isBareChar t
        guard . not $ T.null raw
        case T.stripPrefix " " rest of
          Just next
            | continues raw next,
              Just (Value inner innerBody innerRest) <- parseValue next ->
              Just $ Value (if raw `elem` ["Just", "String"] then raw <> " " <> inner else inner) innerBody innerRest
          _ -> Just $ Value "" (Bare raw) rest
  where
    -- A constructor or an auth scheme: the value is what comes after it.
    continues raw next =
      T.toLower raw `elem` ["bearer", "basic"]
        || ( C.isUpper (T.head raw) && T.all isNameChar raw
               && raw `notElem` ["True", "False", "Nothing"]
               && maybe False (\(c, _) -> c `elem` ("\"\\([{" :: String) || C.isDigit c || C.isUpper c) (T.uncons next)
           )

-- | In "password=ab,cd" the comma is part of the password. In "password=ab,userId=7" and
-- "password=ab, next" it isn't.
dropCommaParts :: Body -> Text -> Text
dropCommaParts body after = case body of
  Bare _
    | Just next <- T.stripPrefix "," after,
      (part, rest) <- T.span isBareChar next,
      not (T.null part),
      not (startsField part) ->
      dropCommaParts body rest
  _ -> after
  where
    startsField part =
      let afterName = T.dropWhile isNameChar part
       in T.any (`elem` ("=:" :: String)) (T.take 1 afterName) && not (T.all (== '=') afterName)

-- | The quote that closes a string has the same backslashes as the one that opened it. More
-- backslashes belong to a nested quote. Text without a closing quote was cut off: it is all
-- part of the value.
closeQuote :: Int -> Text -> (Text, Text)
closeQuote k t = case findQuoteEnd k t of
  Just (n, after) -> (T.take (n - k - 1) t, after)
  Nothing -> (t, "")

-- | How many characters there are up to and including the closing quote, and the text after it
findQuoteEnd :: Int -> Text -> Maybe (Int, Text)
findQuoteEnd k = findEnd 0
  where
    findEnd n rest =
      let (plain, atQuote) = T.break (== '"') rest
          slashes = T.length (T.takeWhileEnd (== '\\') plain)
          end = n + T.length plain + 1
       in if
              | T.null atQuote -> Nothing
              | slashes `mod` (2 * (k + 1)) == k -> Just (end, T.drop 1 atQuote)
              | otherwise -> findEnd end (T.drop 1 atQuote)

-- | Up to the bracket that closes the first one. Brackets inside strings don't count.
closeGroup :: Text -> (Text, Text)
closeGroup t = let n = findEnd (0 :: Int) 0 t in T.splitAt n t
  where
    findEnd depth n rest = case T.uncons rest of
      Nothing -> n
      Just (c, more)
        | c `elem` ("([{" :: String) -> findEnd (depth + 1) (n + 1) more
        | c `elem` (")]}" :: String) -> if depth <= 1 then n + 1 else findEnd (depth - 1) (n + 1) more
        | c == '"' || c == '\\' ->
          let (slashes, afterSlashes) = T.span (== '\\') rest
              k = T.length slashes
           in case T.uncons afterSlashes of
                Just ('"', inside) -> case findQuoteEnd k inside of
                  Just (m, after) -> findEnd depth (n + k + 1 + m) after
                  Nothing -> n + T.length rest
                _ -> findEnd depth (n + k) afterSlashes
        | otherwise ->
          let (plain, more') = T.break (`elem` ("([{)]}\"\\" :: String)) rest
           in findEnd depth (n + T.length plain) more'

-- | "9876543210" gives "******3210". Anything that isn't a plain number is hidden fully.
maskPhone :: Text -> Text
maskPhone t
  | T.all (\c -> C.isDigit c || c `elem` ("+- " :: String)) t && T.compareLength digits 8 /= LT = "******" <> T.takeEnd 4 digits
  | otherwise = marker
  where
    digits = T.filter C.isDigit t

-- | A number, or a list of numbers, as a JSON value. An Aadhaar number is replaced by a
-- string, so that the JSON stays valid. Other numbers are IDs, amounts and coordinates.
jsonNumbers :: Int -> Text -> Maybe (Text, Text)
jsonNumbers k t = do
  let (run, next) = T.span (\c -> C.isDigit c || c `elem` (" \n\r\t,.-[]" :: String)) t
      -- "29ABCPE1234F1Z5" is not a number
      numbers = if T.any isNameChar (T.take 1 next) then T.dropWhileEnd (`notElem` (",[]" :: String)) run else run
      items = T.splitOn "," numbers
  guard $ T.any C.isDigit numbers && all (T.all (not . isGap) . T.dropAround isGap) items
  Just (T.intercalate "," (map hideItem items), T.drop (T.length numbers) t)
  where
    isGap c = C.isSpace c || c == '[' || c == ']'
    hideItem item =
      let number = T.dropAround isGap item
          quote = T.replicate k "\\" <> "\""
       in if isAadhaar number then T.replace number (quote <> marker <> quote) item else item

isMaskedPhone :: Text -> Bool
isMaskedPhone t = case T.stripPrefix "******" t of
  Just digits -> T.all C.isDigit digits && T.compareLength digits 4 /= GT
  Nothing -> False

looksRandom :: Text -> Bool
looksRandom t = T.compareLength t 20 /= LT && T.all isNameChar t && T.any C.isDigit t && T.any C.isLower t

------------------------------------------------------------------------------------------
-- Values recognised by their shape

-- | JWTs, Google API keys, Stripe keys.
knownSecret :: Text -> Maybe (Text, Text)
knownSecret t
  | "eyJ" `T.isPrefixOf` t && T.count "." token >= 2 && T.compareLength token 30 == GT = Just (marker, after)
  | "AIza" `T.isPrefixOf` t && T.compareLength key 24 /= LT = Just (marker, afterKey)
  | any (`T.isPrefixOf` t) ["sk_live_", "sk_test_", "rk_live_", "rk_test_", "whsec_"] = Just (marker, afterKey)
  | otherwise = Nothing
  where
    (token, after) = T.span (\c -> isNameChar c || c == '.') t
    (key, afterKey) = T.span isNameChar t

-- | "name@example.com", "name%40example.com", "name@okaxis"
emailOrUpi :: Text -> Maybe Text
emailOrUpi t = do
  let localPart = T.takeWhile (\c -> isNameChar c || c `elem` (".%+" :: String)) (T.take 100 t)
      afterLocal = T.drop (T.length localPart) t
      domainOf = T.span (\c -> isNameChar c || c == '.')
  (domain, after) <-
    case T.stripPrefix "@" afterLocal of
      Just rest -> Just (domainOf rest)
      Nothing -> do
        guard $ T.any (== '%') localPart
        let (before, found) = T.breakOn "%40" localPart
        guard $ not (T.null found) && not (T.null before)
        Just . domainOf $ T.drop (T.length before + 3) t
  (c, _) <- T.uncons domain
  guard $ C.isAlpha c && T.compareLength domain 2 /= LT
  guard $ T.any (== '.') (T.dropWhileEnd (== '.') domain) || isUpiHandle (T.dropWhileEnd (== '.') domain) after
  -- The full stop of a sentence is not part of the address
  Just $ T.takeWhileEnd (== '.') domain <> after

-- | Encoded polylines are full of "ulL\@nnqC". They have no dots, so they never look like an
-- email, and their last character is never a lowercase letter or a digit. So a UPI handle has
-- to be lowercase and has to end the text it is in.
isUpiHandle :: Text -> Text -> Bool
isUpiHandle handle after = T.all (\c -> C.isAsciiLower c || C.isDigit c) handle && ends
  where
    (slashes, afterSlashes) = T.span (== '\\') after
    ends = case T.uncons afterSlashes of
      -- An even number of backslashes is an escaped backslash of the text itself
      _ | not (T.null slashes) && even (T.length slashes) -> False
      Nothing -> True
      Just (c, _)
        | T.null slashes -> C.isSpace c || c `elem` ("\"',;)&<" :: String)
        | otherwise -> c `elem` ("\"ntr" :: String)

-- | A link to a file in S3 or Google Cloud Storage: photos and documents of drivers and
-- riders, and anyone with a signed link can open it. Only the host stays visible.
storageLink :: Text -> Text -> Text -> Maybe (Text, Text)
storageLink scheme host t
  | T.toLower scheme `elem` ["s3", "gs"] = hidePath "" t
  | isStorageHost, Just path <- T.stripPrefix "/" (T.drop (T.length host) t) = hidePath (host <> "/") path
  | otherwise = Nothing
  where
    labels = T.splitOn "." (T.toLower host)
    isStorageHost =
      T.toLower host == "storage.googleapis.com"
        || ("amazonaws" `elem` labels && any (\label -> label == "s3" || "s3-" `T.isPrefixOf` label) labels)
    hidePath shown path = do
      let link = T.takeWhile (\c -> not (C.isSpace c) && c `notElem` ("\"'\\<>" :: String)) path
          trimmed = T.dropWhileEnd (`elem` (",;.)]}" :: String)) link
      guard . not $ T.null trimmed
      Just (shown, T.drop (T.length trimmed) path)

-- | "4821 is your OTP", also URL encoded
otpBeforeText :: Char -> Text -> Text -> Maybe (Text, Text)
otpBeforeText prev name rest = do
  guard $ isOtpDigits name && not (isAlphaNumAscii prev)
  let text = T.toLower . T.replace "%20" " " . T.replace "+" " " . T.replace "*" "" $ T.take 60 rest
      ws = nameWords (T.takeWhile (`notElem` ("\"{},;=" :: String)) text)
  guard $ take 1 ws == ["is"] && any (`elem` ["otp", "code", "password", "pin"]) (take 8 ws)
  Just ("****", rest)

isOtpDigits :: Text -> Bool
isOtpDigits t = T.all C.isDigit t && T.compareLength t 4 /= LT && T.compareLength t 8 /= GT

-- | PAN, GSTIN, driving licence, Aadhaar, and phone numbers with or without 91.
knownPersonal :: Char -> Text -> Text -> Maybe (Text, Text)
knownPersonal prev name rest
  | T.compareLength name 4 == LT || T.compareLength name 100 == GT || not (T.any C.isDigit name) = Nothing
  | any hasIdShape pieces = Just (T.concat (map hidePiece (T.groupBy (\a b -> isAlphaNumAscii a == isAlphaNumAscii b) name)), rest)
  -- Part of a longer number or ID
  | prev `elem` ("._-" :: String) = Nothing
  -- An unquoted number in JSON or a list is an ID, such as the road points of a map reply.
  -- Masking it would also make the JSON invalid.
  | isIndianPhone noDashes && not (beforeDecimals rest) && prev `notElem` ("[:," :: String) = Just ("******" <> T.takeEnd 4 noDashes, rest)
  | isAadhaar name && not (beforeDecimals rest) = Just (marker, rest)
  | isLicence noDashes = Just (marker, rest)
  -- "KA01 20110012345"
  | T.compareLength name 4 == EQ,
    Just next <- T.stripPrefix " " rest,
    (digits, rest') <- T.span isAlphaNumAscii next,
    isLicence (name <> digits) =
    Just (marker, rest')
  -- "1234 5678 9012"
  | isFourDigits name,
    Just (b, r1) <- fourDigits rest,
    Just (c, r2) <- fourDigits r1,
    isAadhaar (T.concat [name, b, c]) =
    Just (marker, r2)
  | otherwise = Nothing
  where
    noDashes = T.filter (/= '-') name
    pieces = T.split (not . isAlphaNumAscii) name
    hasIdShape piece = isPan piece || isGstin piece || isLicence piece
    hidePiece piece = if hasIdShape piece then marker else piece
    beforeDecimals = maybe False (\(c, more) -> c == '.' && maybe False (C.isDigit . fst) (T.uncons more)) . T.uncons
    isFourDigits t = T.compareLength t 4 == EQ && T.all C.isDigit t
    fourDigits t = do
      next <- T.stripPrefix " " t
      let (digits, after) = T.span isNameChar next
      guard $ isFourDigits digits
      Just (digits, after)

isIndianPhone :: Text -> Bool
isIndianPhone t = T.all C.isDigit t && (isMobile t || maybe False isMobile (T.stripPrefix "91" t))
  where
    isMobile number = T.compareLength number 10 == EQ && T.head number `elem` ("6789" :: String)

-- | ABCPE1234F: the 4th letter is the holder type
isPan :: Text -> Bool
isPan t =
  T.compareLength t 10 == EQ && T.all isUpperAscii (T.take 5 t) && T.all C.isDigit (T.take 4 (T.drop 5 t)) && T.all isUpperAscii (T.drop 9 t)
    && T.index t 3 `elem` ("ABCEFGHJLPTK" :: String)

-- | State code, PAN, entity number, Z, check character
isGstin :: Text -> Bool
isGstin t = T.compareLength t 15 == EQ && T.all C.isDigit (T.take 2 t) && isPan (T.take 10 (T.drop 2 t)) && T.index t 13 == 'Z'

-- | State, RTO, year of issue, 7 digits
isLicence :: Text -> Bool
isLicence t =
  T.compareLength t 15 == EQ && T.all isUpperAscii (T.take 2 t) && T.all C.isDigit (T.drop 2 t)
    && T.take 2 (T.drop 4 t) `elem` ["19", "20"]

-- | 12 digits, not starting with 0 or 1, with a valid Verhoeff check digit. Other 12 digit
-- numbers pass the check one time in ten.
isAadhaar :: Text -> Bool
isAadhaar t =
  T.compareLength t 12 == EQ && T.all C.isDigit t && T.head t `notElem` ("01" :: String)
    && foldl' step 0 (zip [0 ..] (map C.digitToInt (T.unpack (T.reverse t)))) == 0
  where
    step c (i, n) = d5 c (permute (i `mod` 8 :: Int) n)
    -- Multiplication in the dihedral group D5
    d5 :: Int -> Int -> Int
    d5 a b
      | a < 5 && b < 5 = (a + b) `mod` 5
      | a < 5 = (a + b) `mod` 5 + 5
      | b < 5 = (a - b) `mod` 5 + 5
      | otherwise = (a - b) `mod` 5
    permute :: Int -> Int -> Int
    permute 0 n = n
    permute i n = permute (i - 1) (C.digitToInt (T.index "1576283094" n))

------------------------------------------------------------------------------------------
-- Characters

isAlphaNumAscii, isUpperAscii, isNameChar, isBareChar, isPlain :: Char -> Bool
isAlphaNumAscii c = C.isAscii c && C.isAlphaNum c
isUpperAscii = C.isAsciiUpper
isNameChar c = isAlphaNumAscii c || c == '_' || c == '-'
isBareChar c = not (C.isSpace c) && c `notElem` (",)]}\"&;<\\" :: String)
isPlain c = not (isAlphaNumAscii c) && c `notElem` ("_\"\\: " :: String)

digitCount :: Text -> Int
digitCount = T.length . T.filter C.isDigit
