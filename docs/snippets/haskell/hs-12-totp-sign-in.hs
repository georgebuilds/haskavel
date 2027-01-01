module Snippet_hs_12_totp_sign_in where

import Data.Bifunctor (first)
import Data.Text (Text)
import Data.Time (UTCTime)
import Haskavel.Auth.Totp
import Haskavel.Crypto.FieldAead (
  EncryptedField,
  FieldAeadAad,
  FieldAeadKeyring,
  FieldAeadPurpose,
  decryptFieldText,
  renderFieldAeadError,
 )

-- @SNIPPET_BODY@
