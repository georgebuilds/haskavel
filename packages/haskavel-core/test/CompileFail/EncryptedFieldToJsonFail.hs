{-# LANGUAGE OverloadedStrings #-}

module EncryptedFieldToJsonFail (forbiddenEncode) where

import Data.Aeson (encode)
import Data.ByteString.Lazy (LazyByteString)
import Haskavel.Crypto.FieldAead (EncryptedField)

-- Intentional compile-failure fixture:
-- Encoding an EncryptedField via ToJSON must be rejected at compile time with TypeError.
forbiddenEncode :: EncryptedField -> LazyByteString
forbiddenEncode = encode
