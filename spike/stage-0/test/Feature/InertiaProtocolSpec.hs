module Feature.InertiaProtocolSpec (spec) where

import Application (mkTestApplication)
import Data.ByteString.Lazy qualified as LBS
import Data.Text.Encoding qualified as TE
import Framework.Web.Inertia (escapeJsonForScriptTag)
import Network.HTTP.Types (methodGet)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Wai (get, request, shouldRespondWith, with)

spec :: Spec
spec =
  describe "Feature.InertiaProtocolSpec (baseline)" $ do
    it "escapes script-closing sequences inside embedded JSON payloads" $ do
      let raw = LBS.fromStrict (TE.encodeUtf8 "{\"xss\":\"</script>&<!--\"}")
          escaped = escapeJsonForScriptTag raw
      escaped `shouldBe` LBS.fromStrict (TE.encodeUtf8 "{\"xss\":\"\\u003c/script\\u003e\\u0026\\u003c!--\"}")

    with mkTestApplication $ do
      it "serves /healthz with HTTP 200" $ do
        get "/healthz" `shouldRespondWith` 200

      it "serves initial HTML document for GET /posts/1/edit" $ do
        get "/posts/1/edit" `shouldRespondWith` 200

      it "returns 409 Conflict when X-Inertia-Version mismatches server asset version" $ do
        request
          methodGet
          "/posts/1/edit"
          [ ("X-Inertia", "true")
          , ("X-Inertia-Version", "stale-bundle-v0")
          ]
          ""
          `shouldRespondWith` 409
