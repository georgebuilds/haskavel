{-# LANGUAGE OverloadedStrings #-}

module TotpSecretContractFail (forbiddenContractEncode) where

import Data.ByteString.Lazy (LazyByteString)
import Haskavel.Auth.Totp (TotpSecret)
import Haskavel.Contract (encodeContract)

-- Intentional compile-failure fixture:
-- Using TotpSecret as a HasContract payload must be rejected at compile time with TypeError.
forbiddenContractEncode :: TotpSecret -> LazyByteString
forbiddenContractEncode = encodeContract
