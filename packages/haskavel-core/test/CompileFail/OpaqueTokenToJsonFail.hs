{-# LANGUAGE OverloadedStrings #-}

module OpaqueTokenToJsonFail (forbiddenEncode) where

import Data.Aeson (encode)
import Data.ByteString.Lazy (LazyByteString)
import Haskavel.Auth.Tokens (OpaqueToken, mkOpaqueToken)

-- Intentional compile-failure fixture (AU-02):
-- Encoding OpaqueToken via ToJSON must be rejected at compile time with TypeError.
forbiddenEncode :: LazyByteString
forbiddenEncode = encode (mkOpaqueToken "raw-secret-token" :: OpaqueToken)
