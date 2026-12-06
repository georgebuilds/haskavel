module Haskavel.Cli.JsonSpec (spec) where

import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy.Char8 qualified as BL8
import Haskavel.Cli.Json (
  CliJsonError (..),
  encodeCanonicalJson,
  schemaVersion,
 )
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "Haskavel.Cli.Json" $ do
  it "uses schemaVersion 1" $ do
    schemaVersion `shouldBe` 1

  it "encodes nested JSON objects with deterministic lexicographically sorted keys" $ do
    let payload =
          Aeson.object
            [ "zKey" .= Aeson.object ["b" .= (2 :: Int), "a" .= (1 :: Int)]
            , "aKey" .= ("first" :: String)
            , "mKey" .= [Aeson.object ["y" .= True, "x" .= False]]
            ]
        encoded = BL8.unpack (encodeCanonicalJson payload)
    encoded
      `shouldBe` "{\"aKey\":\"first\",\"mKey\":[{\"x\":false,\"y\":true}],\"zKey\":{\"a\":1,\"b\":2}}"

  it "serializes the unified CliJsonError envelope with sorted keys and schemaVersion 1" $ do
    let err =
          CliJsonError
            { cliErrorCode = "TargetAlreadyExists"
            , cliErrorDetails =
                Aeson.object
                  [ "path" .= ("app/Http/Controllers/Posts.hs" :: String)
                  , "message" .= ("Target file already exists" :: String)
                  ]
            }
        encoded = BL8.unpack (encodeCanonicalJson err)
    encoded
      `shouldBe` "{\"details\":{\"message\":\"Target file already exists\",\"path\":\"app/Http/Controllers/Posts.hs\"},\"error\":\"TargetAlreadyExists\",\"schemaVersion\":1}"
