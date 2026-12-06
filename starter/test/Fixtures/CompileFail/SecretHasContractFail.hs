{-# LANGUAGE OverloadedStrings #-}

module SecretHasContractFail where

import Data.ByteString.Lazy (LazyByteString)
import Data.Text (Text)
import Haskavel.Config.Secret (Secret, mkSecret)
import Haskavel.Contract (encodeContract)

badEncode :: LazyByteString
badEncode = encodeContract (mkSecret ("top-secret" :: Text))
