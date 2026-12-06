{-# LANGUAGE OverloadedStrings #-}

module DatabaseUrlHasContractFail where

import Data.ByteString.Lazy (LazyByteString)
import Haskavel.Config.Secret (mkDatabaseUrl)
import Haskavel.Contract (encodeContract)

badEncode :: LazyByteString
badEncode = encodeContract (mkDatabaseUrl "postgresql://postgres:secret@127.0.0.1:5432/app")
