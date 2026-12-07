{-# LANGUAGE OverloadedStrings #-}

module TotpSecretToJsonFail (forbiddenEncode) where

import Data.Aeson (encode)
import Data.ByteString.Lazy (LazyByteString)
import Haskavel.Auth.Totp (TotpSecret)

-- Intentional compile-failure fixture:
-- Encoding a TotpSecret via ToJSON must be rejected at compile time with TypeError.
forbiddenEncode :: TotpSecret -> LazyByteString
forbiddenEncode = encode
