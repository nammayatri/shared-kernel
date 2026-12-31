{-
  Copyright 2022-23, Juspay India Pvt Ltd

  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program is

  distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS

  FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of the GNU Affero

  General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# LANGUAGE DerivingStrategies #-}

-- | JOSE: JWS signing and JWE encryption, in the nested arrangement banks commonly require --
-- sign the plaintext, then encrypt the signature envelope.
--
-- Deliberately not placed under any one partner: this is standard JOSE and more than one
-- integration uses it.
--
-- Supports a small, closed set of algorithms, and never negotiates: the caller names the
-- algorithm it expects and anything else in a header is refused, because algorithm
-- negotiation is how @alg: none@ gets accepted:
--
--   * JWS: @RS256@ (RSASSA-PKCS1-v1_5 with SHA-256)
--   * JWE key wrapping: @RSA-OAEP-256@
--   * JWE content encryption: @A256GCM@ (the default) or @A128CBC-HS256@
--
-- 'encryptJWE' / 'decryptJWE' use @RSA-OAEP-256@ + @A256GCM@. Partners that mandate
-- @A128CBC-HS256@ encrypt with 'encryptJWEWith'; decryption supports only @A256GCM@.
module Kernel.Utils.Jose
  ( JoseError (..),
    JweContentEnc (..),
    signJWS,
    verifyJWS,
    encryptJWE,
    decryptJWE,
    encryptJWEWith,
    encryptNestedJWT,
    kidOf,
    parseRsaPublicKeyPem,
    parseRsaPrivateKeyPem,
    publicOf,
    RSA.PublicKey,
    RSA.PrivateKey,
  )
where

import qualified Crypto.Cipher.AES as Cipher
import qualified Crypto.Cipher.Types as Cipher
import qualified Crypto.Data.Padding as Padding
import qualified Crypto.Error as CE
import Crypto.Hash (Digest, hashWith)
import Crypto.Hash.Algorithms (SHA256 (..))
import qualified Crypto.MAC.HMAC as HMAC
import qualified Crypto.PubKey.RSA as RSA
import qualified Crypto.PubKey.RSA.OAEP as OAEP
import qualified Crypto.PubKey.RSA.PKCS15 as PKCS15
import Crypto.Random.Types (MonadRandom (..))
import qualified Data.ASN1.BinaryEncoding as ASN1
import qualified Data.ASN1.Encoding as ASN1
import qualified Data.ASN1.Types as ASN1
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as AK
import qualified Data.Aeson.KeyMap as AKM
import qualified Data.ByteArray as BA
import Data.ByteArray.Encoding (Base (Base64URLUnpadded), convertFromBase, convertToBase)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Lazy as BL
import qualified Data.PEM as PEM
import qualified Data.Text as T
import qualified Data.X509 as X509
import Kernel.Prelude

data JoseError
  = MalformedCompact Text
  | UnsupportedAlgorithm Text
  | SignatureVerificationFailed
  | EncryptionFailed Text
  | DecryptionFailed Text
  | KeyParseFailed Text
  | Base64DecodeFailed Text
  deriving stock (Show, Eq, Generic)

-- | JWE content encryption algorithm. The content key is always wrapped with @RSA-OAEP-256@.
data JweContentEnc
  = -- | AES-256 in GCM mode, 96-bit IV, 128-bit tag.
    A256GCM
  | -- | AES-128-CBC with HMAC-SHA-256 truncated to 128 bits (RFC 7518 §5.2.3).
    A128CBC_HS256
  deriving stock (Show, Eq, Generic)

jweContentEncName :: JweContentEnc -> Text
jweContentEncName = \case
  A256GCM -> "A256GCM"
  A128CBC_HS256 -> "A128CBC-HS256"

--------------------------------------------------------------------------------
-- base64url, no padding
--------------------------------------------------------------------------------

mapLeft :: (a -> b) -> Either a c -> Either b c
mapLeft f = either (Left . f) Right

b64u :: BS.ByteString -> BS.ByteString
b64u = convertToBase Base64URLUnpadded

unb64u :: Text -> BS.ByteString -> Either JoseError BS.ByteString
unb64u what bs = case convertFromBase Base64URLUnpadded bs of
  Left (_ :: String) -> Left $ Base64DecodeFailed what
  Right out -> Right out

--------------------------------------------------------------------------------
-- key id
--------------------------------------------------------------------------------

-- | @BASE64URL_NOPAD(SHA256(SubjectPublicKeyInfo DER))@.
--
-- The DER here is the full X.509 SubjectPublicKeyInfo structure -- what Java's
-- @PublicKey.getEncoded()@ returns. Hashing the modulus, or the certificate, produces a
-- plausible-looking key id that the counterparty will reject.
kidOf :: RSA.PublicKey -> Text
kidOf pub =
  decodeUtf8 . b64u . BA.convert $ (hashWith SHA256 (spkiDer pub) :: Digest SHA256)

spkiDer :: RSA.PublicKey -> BS.ByteString
spkiDer pub =
  ASN1.encodeASN1' ASN1.DER $ ASN1.toASN1 (X509.PubKeyRSA pub) []

-- | The public half of a private key. Signing needs the private key; deriving the @kid@
-- needs the public one, and they must be the same pair or the counterparty cannot verify.
publicOf :: RSA.PrivateKey -> RSA.PublicKey
publicOf = RSA.private_pub

--------------------------------------------------------------------------------
-- PEM
--------------------------------------------------------------------------------

parseRsaPublicKeyPem :: Text -> Either JoseError RSA.PublicKey
parseRsaPublicKeyPem txt = do
  der <- pemContent txt
  asn1 <- mapLeft (const $ KeyParseFailed "public key ASN.1") $ ASN1.decodeASN1' ASN1.DER der
  case ASN1.fromASN1 asn1 of
    Right (X509.PubKeyRSA pub, _) -> Right pub
    Right (_, _) -> Left $ KeyParseFailed "public key is not RSA"
    Left _ -> Left $ KeyParseFailed "public key structure"

parseRsaPrivateKeyPem :: Text -> Either JoseError RSA.PrivateKey
parseRsaPrivateKeyPem txt = do
  der <- pemContent txt
  asn1 <- mapLeft (const $ KeyParseFailed "private key ASN.1") $ ASN1.decodeASN1' ASN1.DER der
  case ASN1.fromASN1 asn1 of
    Right (X509.PrivKeyRSA priv, _) -> Right priv
    Right (_, _) -> Left $ KeyParseFailed "private key is not RSA"
    Left _ -> Left $ KeyParseFailed "private key structure"

pemContent :: Text -> Either JoseError BS.ByteString
pemContent txt =
  case PEM.pemParseBS (encodeUtf8 txt) of
    Right (p : _) -> Right (PEM.pemContent p)
    Right [] -> Left $ KeyParseFailed "empty PEM"
    Left err -> Left . KeyParseFailed $ T.pack err

--------------------------------------------------------------------------------
-- JWS (RS256)
--------------------------------------------------------------------------------

-- | Sign a payload, producing a compact JWS: @header.payload.signature@. Signed with RSA blinding
--   (a fresh random blinder per signature), so its timing says nothing about the private key.
signJWS :: (MonadRandom m) => RSA.PrivateKey -> Text -> BS.ByteString -> m (Either JoseError Text)
signJWS priv kid payload = do
  let header = b64u . BL.toStrict . A.encode $ jwsHeader kid
      body = b64u payload
      signingInput = header <> "." <> body
  eSig <- PKCS15.signSafer (Just SHA256) priv signingInput
  pure $ do
    sig <- mapLeft (const $ KeyParseFailed "signing") eSig
    pure . decodeUtf8 $ signingInput <> "." <> b64u sig

-- | Verify a compact JWS and return its payload.
verifyJWS :: RSA.PublicKey -> Text -> Either JoseError BS.ByteString
verifyJWS pub compact =
  case C8.split '.' (encodeUtf8 compact) of
    [header, body, sig] -> do
      hdr <- unb64u "jws header" header
      assertAlg "RS256" hdr
      sigRaw <- unb64u "jws signature" sig
      let signingInput = header <> "." <> body
      if PKCS15.verify (Just SHA256) pub signingInput sigRaw
        then unb64u "jws payload" body
        else Left SignatureVerificationFailed
    _ -> Left $ MalformedCompact "expected three dot-separated JWS parts"

jwsHeader :: Text -> A.Value
jwsHeader kid = A.object ["typ" A..= ("JWT" :: Text), "alg" A..= ("RS256" :: Text), "kid" A..= kid]

--------------------------------------------------------------------------------
-- JWE
--------------------------------------------------------------------------------

-- | Encrypt a payload with the default algorithms (@RSA-OAEP-256@ + @A256GCM@).
encryptJWE :: (MonadRandom m) => RSA.PublicKey -> Text -> BS.ByteString -> m (Either JoseError Text)
encryptJWE = encryptJWEWith A256GCM

-- | Decrypt a compact JWE. The key is unwrapped with RSA blinding, like signing in 'signJWS'.
decryptJWE :: (MonadRandom m) => RSA.PrivateKey -> Text -> m (Either JoseError BS.ByteString)
decryptJWE priv compact =
  case C8.split '.' (encodeUtf8 compact) of
    [header, encKey, iv, ct, tag] -> do
      let parts = do
            hdrRaw <- unb64u "jwe header" header
            assertAlg "RSA-OAEP-256" hdrRaw
            assertEnc "A256GCM" hdrRaw
            (,,,) <$> unb64u "jwe key" encKey <*> unb64u "jwe iv" iv <*> unb64u "jwe ciphertext" ct <*> unb64u "jwe tag" tag
      case parts of
        Left err -> pure (Left err)
        Right (wrapped, ivRaw, ctRaw, tagRaw) -> do
          eCek <- OAEP.decryptSafer oaepParams priv wrapped
          pure $ do
            cek <- mapLeft (const $ DecryptionFailed "key unwrap") eCek
            gcmDecrypt cek ivRaw header ctRaw tagRaw
    _ -> pure . Left $ MalformedCompact "expected five dot-separated JWE parts"

-- | Encrypt a payload, producing a compact JWE of five parts:
-- @header.encryptedKey.iv.ciphertext.tag@.
--
-- The AAD is the ASCII of the base64url protected header, per RFC 7516 -- not the decoded
-- header, which is the usual way this is got wrong.
encryptJWEWith :: (MonadRandom m) => JweContentEnc -> RSA.PublicKey -> Text -> BS.ByteString -> m (Either JoseError Text)
encryptJWEWith enc pub kid = encryptWithHeader enc pub (jweHeader enc kid)

-- | Encrypt an already signed JWT (@RSA-OAEP-256@ + @A256GCM@), marking the envelope with
-- @cty: JWT@, which RFC 7519 §5.2 requires for nested JWTs.
encryptNestedJWT :: (MonadRandom m) => RSA.PublicKey -> Text -> Text -> m (Either JoseError Text)
encryptNestedJWT pub kid jws = encryptWithHeader A256GCM pub header (encodeUtf8 jws)
  where
    header = A.object ["alg" A..= ("RSA-OAEP-256" :: Text), "enc" A..= jweContentEncName A256GCM, "cty" A..= ("JWT" :: Text), "kid" A..= kid]

encryptWithHeader :: (MonadRandom m) => JweContentEnc -> RSA.PublicKey -> A.Value -> BS.ByteString -> m (Either JoseError Text)
encryptWithHeader enc pub headerJson plaintext = do
  cek <- getRandomBytes (cekLength enc) :: (MonadRandom m) => m BS.ByteString
  iv <- getRandomBytes (ivLength enc) :: (MonadRandom m) => m BS.ByteString
  eWrapped <- wrapKey pub cek
  pure $ do
    wrapped <- eWrapped
    let header = b64u . BL.toStrict . A.encode $ headerJson
    (ct, tag) <- contentEncrypt enc cek iv header plaintext
    pure . decodeUtf8 $
      header <> "." <> b64u wrapped <> "." <> b64u iv <> "." <> b64u ct <> "." <> b64u tag

jweHeader :: JweContentEnc -> Text -> A.Value
jweHeader enc kid = A.object ["alg" A..= ("RSA-OAEP-256" :: Text), "enc" A..= jweContentEncName enc, "kid" A..= kid]

--------------------------------------------------------------------------------
-- key wrapping
--------------------------------------------------------------------------------

-- | @RSA-OAEP-256@: RSAES-OAEP with SHA-256 and MGF1-SHA-256.
wrapKey :: (MonadRandom m) => RSA.PublicKey -> BS.ByteString -> m (Either JoseError BS.ByteString)
wrapKey pub cek = mapLeft (const $ EncryptionFailed "key wrap") <$> OAEP.encrypt oaepParams pub cek

oaepParams :: OAEP.OAEPParams SHA256 BS.ByteString BS.ByteString
oaepParams = OAEP.defaultOAEPParams SHA256

--------------------------------------------------------------------------------
-- content encryption
--------------------------------------------------------------------------------

-- | Content key length in bytes: 32 for both. For @A128CBC-HS256@ that is the 16-byte MAC key
-- and the 16-byte AES key concatenated.
cekLength :: JweContentEnc -> Int
cekLength = \case
  A256GCM -> 32
  A128CBC_HS256 -> 32

ivLength :: JweContentEnc -> Int
ivLength = \case
  A256GCM -> 12
  A128CBC_HS256 -> 16

contentEncrypt :: JweContentEnc -> BS.ByteString -> BS.ByteString -> BS.ByteString -> BS.ByteString -> Either JoseError (BS.ByteString, BS.ByteString)
contentEncrypt = \case
  A256GCM -> gcmEncrypt
  A128CBC_HS256 -> cbcHsEncrypt

gcmEncrypt :: BS.ByteString -> BS.ByteString -> BS.ByteString -> BS.ByteString -> Either JoseError (BS.ByteString, BS.ByteString)
gcmEncrypt cek iv aad plaintext = do
  -- initGcm labels its failures for the decrypt side; on this side they are encryption failures.
  aead <- mapLeft asEncryptionError (initGcm cek iv)
  let (ct, aeadFinal) = Cipher.aeadEncrypt (Cipher.aeadAppendHeader aead aad) plaintext
      tag = Cipher.aeadFinalize aeadFinal 16
  pure (ct, BA.convert tag)
  where
    asEncryptionError = \case
      DecryptionFailed what -> EncryptionFailed what
      other -> other

gcmDecrypt :: BS.ByteString -> BS.ByteString -> BS.ByteString -> BS.ByteString -> BS.ByteString -> Either JoseError BS.ByteString
gcmDecrypt cek iv aad ct expectedTag = do
  aead <- initGcm cek iv
  let (pt, aeadFinal) = Cipher.aeadDecrypt (Cipher.aeadAppendHeader aead aad) ct
      tag = BA.convert (Cipher.aeadFinalize aeadFinal 16) :: BS.ByteString
  if BA.constEq tag expectedTag
    then Right pt
    else Left $ DecryptionFailed "authentication tag mismatch"

initGcm :: BS.ByteString -> BS.ByteString -> Either JoseError (Cipher.AEAD Cipher.AES256)
initGcm cek iv = do
  cipher <- toJose "cipher init" (Cipher.cipherInit cek :: CE.CryptoFailable Cipher.AES256)
  toJose "gcm init" (Cipher.aeadInit Cipher.AEAD_GCM cipher iv)

toJose :: Text -> CE.CryptoFailable a -> Either JoseError a
toJose what = CE.onCryptoFailure (const . Left $ DecryptionFailed what) Right

-- | @A128CBC-HS256@, RFC 7518 §5.2.2.1 / §5.2.3: the first 16 bytes of the CEK are the
-- HMAC-SHA-256 key, the last 16 the AES-128 key; the tag is the first 16 bytes of
-- @HMAC(AAD || IV || ciphertext || AL)@, where @AL@ is the AAD length in /bits/ as a 64-bit
-- big-endian integer.
cbcHsEncrypt :: BS.ByteString -> BS.ByteString -> BS.ByteString -> BS.ByteString -> Either JoseError (BS.ByteString, BS.ByteString)
cbcHsEncrypt cek iv aad plaintext = do
  let (macKey, encKey) = BS.splitAt 16 cek
  ct <- mapLeft asEncryptionError (aesCbcEncrypt encKey iv (Padding.pad (Padding.PKCS7 16) plaintext))
  pure (ct, cbcHsTag macKey aad iv ct)
  where
    asEncryptionError = \case
      DecryptionFailed what -> EncryptionFailed what
      other -> other

cbcHsTag :: BS.ByteString -> BS.ByteString -> BS.ByteString -> BS.ByteString -> BS.ByteString
cbcHsTag macKey aad iv ct = BS.take 16 $ BA.convert (HMAC.hmac macKey macInput :: HMAC.HMAC SHA256)
  where
    macInput = aad <> iv <> ct <> al
    al = BL.toStrict . BB.toLazyByteString . BB.word64BE . fromIntegral $ BS.length aad * 8

-- | AES-128-CBC encryption of already padded input.
aesCbcEncrypt :: BS.ByteString -> BS.ByteString -> BS.ByteString -> Either JoseError BS.ByteString
aesCbcEncrypt encKey iv input = do
  cipher <- toJose "cipher init" (Cipher.cipherInit encKey :: CE.CryptoFailable Cipher.AES128)
  ivT <- maybe (Left $ DecryptionFailed "iv length") Right (Cipher.makeIV iv)
  pure $ Cipher.cbcEncrypt cipher ivT input

--------------------------------------------------------------------------------
-- header assertions
--------------------------------------------------------------------------------

-- | Refuse anything we did not ask for. In particular this rejects @alg: none@, which is
-- the reason the check exists at all rather than trusting the header.
assertAlg :: Text -> BS.ByteString -> Either JoseError ()
assertAlg expected = assertHeaderField "alg" expected

assertEnc :: Text -> BS.ByteString -> Either JoseError ()
assertEnc expected = assertHeaderField "enc" expected

assertHeaderField :: Text -> Text -> BS.ByteString -> Either JoseError ()
assertHeaderField field expected raw =
  case A.decodeStrict raw :: Maybe A.Object of
    Nothing -> Left $ MalformedCompact "header is not a JSON object"
    Just obj -> case AKM.lookup (AK.fromText field) obj of
      Just (A.String actual)
        | actual == expected -> Right ()
        | otherwise -> Left $ UnsupportedAlgorithm (field <> "=" <> actual)
      _ -> Left $ UnsupportedAlgorithm (field <> " absent or not a string")
