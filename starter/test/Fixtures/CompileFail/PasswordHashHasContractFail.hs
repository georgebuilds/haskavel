{-# LANGUAGE OverloadedStrings #-}

module PasswordHashHasContractFail where

import Data.ByteString.Lazy (LazyByteString)
import Laravel.Auth.Password (emptyPasswordHash)
import Laravel.Contract (encodeContract)

badEncode :: LazyByteString
badEncode = encodeContract emptyPasswordHash
