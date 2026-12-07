{-# LANGUAGE OverloadedStrings #-}

module EncryptedFieldContractFail (forbiddenContractEncode) where

import Data.ByteString.Lazy (LazyByteString)
import Haskavel.Contract (encodeContract)
import Haskavel.Crypto.FieldAead (EncryptedField)

-- Intentional compile-failure fixture:
-- Using EncryptedField as a HasContract payload must be rejected at compile time with TypeError.
forbiddenContractEncode :: EncryptedField -> LazyByteString
forbiddenContractEncode = encodeContract
