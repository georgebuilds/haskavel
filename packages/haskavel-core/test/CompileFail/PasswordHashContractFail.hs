{-# LANGUAGE OverloadedStrings #-}

module PasswordHashContractFail (forbiddenContractEncode) where

import Data.ByteString.Lazy (LazyByteString)
import Haskavel.Auth.Password (PasswordHash, emptyPasswordHash)
import Haskavel.Contract (encodeContract)

-- Intentional compile-failure fixture (AU-02):
-- Using PasswordHash as a HasContract payload must be rejected at compile time with TypeError.
forbiddenContractEncode :: LazyByteString
forbiddenContractEncode = encodeContract (emptyPasswordHash :: PasswordHash)
