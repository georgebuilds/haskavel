{-# LANGUAGE OverloadedStrings #-}

module DatabaseUrlHasContractFail where

import Data.ByteString.Lazy (LazyByteString)
import Laravel.Config.Secret (mkDatabaseUrl)
import Laravel.Contract (encodeContract)

badEncode :: LazyByteString
badEncode = encodeContract (mkDatabaseUrl "postgresql://postgres:secret@127.0.0.1:5432/app")
