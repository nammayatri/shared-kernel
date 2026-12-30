module Kernel.External.NPS.KFin.Config where

import Kernel.External.Encryption
import Kernel.Prelude

data KFinCfg = KFinCfg
  { url :: BaseUrl,
    popCode :: Text,
    popSpCode :: Text,
    userId :: Text,
    cboRegistrationNumber :: Text,
    licenseKey :: EncryptedField 'AsEncrypted Text,
    encryptionKey :: EncryptedField 'AsEncrypted Text
  }
  deriving (Show, Generic, ToJSON, FromJSON)
