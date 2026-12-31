{-# LANGUAGE DerivingStrategies #-}

-- | KFintech CRA field encryption: AES-256-GCM, no AAD, emitted as
-- upper-case hex of @ciphertext ‖ tag (16 B)@.
--
-- The nonce is always 12 zero bytes. KFintech's documents never state this; it was derived
-- from the worked example in their Portfolio API document. The nonce is
-- not ours to change: KFintech cannot decrypt anything else.
--
-- A fixed nonce means every field is encrypted with the same keystream, so anyone holding a
-- request body can recover the license key from the known start of its JSON. Treat encrypted
-- bodies as secrets: never log or persist them.
module Kernel.External.NPS.KFin.Crypto
  ( KFinCryptoError (..),
    encryptField,
    decryptField,
  )
where

import qualified Crypto.Cipher.AES as AES
import qualified Crypto.Cipher.Types as CT
import qualified Crypto.Error as CE
import qualified Data.ByteArray as BA
import Data.ByteArray.Encoding (Base (Base16), convertFromBase, convertToBase)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Kernel.Prelude

data KFinCryptoError
  = InvalidKeyLength Int
  | CipherInitFailed Text
  | InvalidHex
  | CiphertextTooShort Int
  | AuthenticationFailed
  deriving stock (Show, Eq)

encryptField :: Text -> ByteString -> Either KFinCryptoError Text
encryptField encryptionKey plaintext = do
  aead <- initAead encryptionKey
  let (tag, ciphertext) = CT.aeadSimpleEncrypt aead BS.empty plaintext tagLength
  pure . T.toUpper . TE.decodeUtf8 $ convertToBase Base16 (ciphertext <> BA.convert tag :: ByteString)

decryptField :: Text -> Text -> Either KFinCryptoError ByteString
decryptField encryptionKey hexText = do
  aead <- initAead encryptionKey
  raw <- either (const $ Left InvalidHex) Right $ convertFromBase Base16 (TE.encodeUtf8 (T.strip hexText))
  when (BS.length raw < tagLength) $ Left (CiphertextTooShort (BS.length raw))
  let (ciphertext, tag) = BS.splitAt (BS.length raw - tagLength) raw
  maybe (Left AuthenticationFailed) Right $
    CT.aeadSimpleDecrypt aead BS.empty ciphertext (CT.AuthTag (BA.convert tag))

initAead :: Text -> Either KFinCryptoError (CT.AEAD AES.AES256)
initAead encryptionKey = do
  let key = TE.encodeUtf8 encryptionKey
  when (BS.length key /= 32) $ Left (InvalidKeyLength (BS.length key))
  CE.onCryptoFailure (Left . CipherInitFailed . show) Right $ do
    cipher <- CT.cipherInit key
    CT.aeadInit CT.AEAD_GCM cipher (BS.replicate 12 0)

tagLength :: Int
tagLength = 16
