{-# LANGUAGE OverloadedStrings #-}

module PasswordHashHasContractFail where

import Data.ByteString.Lazy (LazyByteString)
import Haskavel.Auth.Password (emptyPasswordHash)
import Haskavel.Contract (encodeContract)

badEncode :: LazyByteString
badEncode = encodeContract emptyPasswordHash
