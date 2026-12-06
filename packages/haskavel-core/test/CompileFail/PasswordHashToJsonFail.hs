{-# LANGUAGE OverloadedStrings #-}

module PasswordHashToJsonFail (forbiddenEncode) where

import Data.Aeson (encode)
import Data.ByteString.Lazy (LazyByteString)
import Haskavel.Auth.Password (PasswordHash, emptyPasswordHash)

-- Intentional compile-failure fixture (AU-02):
-- Encoding PasswordHash via ToJSON must be rejected at compile time with TypeError.
forbiddenEncode :: LazyByteString
forbiddenEncode = encode (emptyPasswordHash :: PasswordHash)
