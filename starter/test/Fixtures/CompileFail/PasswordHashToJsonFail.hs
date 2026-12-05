{-# LANGUAGE OverloadedStrings #-}

module PasswordHashToJsonFail where

import Data.Aeson (encode)
import Data.ByteString.Lazy (LazyByteString)
import Laravel.Auth.Password (emptyPasswordHash)

badJson :: LazyByteString
badJson = encode emptyPasswordHash
