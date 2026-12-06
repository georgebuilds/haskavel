{-# LANGUAGE OverloadedStrings #-}

module SecretToJsonFail (forbiddenEncode) where

import Data.Aeson (encode)
import Data.ByteString.Lazy (LazyByteString)
import Data.Text (Text)
import Haskavel.Config.Secret (mkSecret)

-- Intentional compile-failure fixture (C-08):
-- Encoding a Secret via ToJSON must be rejected at compile time with TypeError.
forbiddenEncode :: LazyByteString
forbiddenEncode = encode (mkSecret ("top-secret-value" :: Text))
