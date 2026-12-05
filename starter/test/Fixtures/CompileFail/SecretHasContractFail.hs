{-# LANGUAGE OverloadedStrings #-}

module SecretHasContractFail where

import Data.ByteString.Lazy (LazyByteString)
import Data.Text (Text)
import Laravel.Config.Secret (Secret, mkSecret)
import Laravel.Contract (encodeContract)

badEncode :: LazyByteString
badEncode = encodeContract (mkSecret ("top-secret" :: Text))
