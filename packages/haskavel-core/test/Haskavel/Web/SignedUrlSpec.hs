module Haskavel.Web.SignedUrlSpec (spec) where

import Data.ByteString (ByteString)
import Data.Either (isLeft)
import Data.Int (Int64)
import Data.Text (Text)
import Data.Text qualified as T
import Haskavel.Config.Secret (Secret, mkSecret)
import Haskavel.Web.SignedUrl (
  SignedUrlError (..),
  SignedUrlSpec (..),
  renderSignedUrlError,
  signSignedUrl,
  temporarySignedUrl,
  verifySignedUrl,
  verifySignedUrlRequest,
 )
import Network.HTTP.Types (methodGet, methodPost)
import Network.Wai qualified as Wai
import Network.Wai.Test (defaultRequest)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

secret :: Secret ByteString
secret = mkSecret "0123456789abcdef0123456789abcdef"

otherSecret :: Secret ByteString
otherSecret = mkSecret "ffffffffffffffffffffffffffffffff"

vectorExpires :: Int64
vectorExpires = 1_700_000_000

vectorSpec :: SignedUrlSpec
vectorSpec =
  SignedUrlSpec
    { signedUrlMethod = methodGet
    , signedUrlPath = "/files/report.pdf"
    , signedUrlQuery = [("b", "x y"), ("a", "1")]
    , signedUrlExpiresAt = vectorExpires
    }

vectorUrl :: Text
vectorUrl =
  "/files/report.pdf?a=1&b=x%20y&expires=1700000000&signature=6y8SE1xzrtq1L0HmYV5bM_iKUKa0xWs0IAVxJlBnOUw"

signed :: SignedUrlSpec -> Text
signed urlSpec =
  either (error . T.unpack . renderSignedUrlError) id (signSignedUrl secret Nothing urlSpec)

verifyAt :: Int64 -> Text -> Either SignedUrlError ()
verifyAt now target = verifySignedUrl secret methodGet now target

spec :: Spec
spec = describe "Haskavel.Web.SignedUrl (SU-01..SU-14)" $ do
  it "reproduces an independently computed signing vector" $ do
    signed vectorSpec `shouldBe` vectorUrl
    verifyAt 1_699_999_999 vectorUrl `shouldBe` Right ()

  it "signs and verifies an origin-relative URL without query parameters" $ do
    let url =
          signed
            SignedUrlSpec
              { signedUrlMethod = methodGet
              , signedUrlPath = "/downloads/private.txt"
              , signedUrlQuery = []
              , signedUrlExpiresAt = vectorExpires
              }
    url `shouldSatisfy` T.isPrefixOf "/downloads/private.txt?expires=1700000000&signature="
    verifyAt 1_699_999_999 url `shouldBe` Right ()

  it "includes an HTTP(S) base origin when supplied" $ do
    url <-
      either (error . show) pure $
        signSignedUrl secret (Just "https://app.example.test/") vectorSpec
    url `shouldBe` ("https://app.example.test" <> vectorUrl)

  it "accepts reordered and equivalently encoded query parameters" $ do
    let reordered =
          "/files/report.pdf?b=x+y&a=1&expires=1700000000&signature=6y8SE1xzrtq1L0HmYV5bM_iKUKa0xWs0IAVxJlBnOUw"
        absolute =
          "https://elsewhere.example.test/files/report.pdf?a=1&b=x%20y&expires=1700000000&signature=6y8SE1xzrtq1L0HmYV5bM_iKUKa0xWs0IAVxJlBnOUw"
    verifyAt 1_699_999_999 reordered `shouldBe` Right ()
    verifyAt 1_699_999_999 absolute `shouldBe` Right ()

  it "rejects tampered paths, methods, queries, and expiry values" $ do
    verifySignedUrl secret methodPost 1_699_999_999 vectorUrl
      `shouldBe` Left SignedUrlInvalidSignature
    verifyAt
      1_699_999_999
      "/files/other.pdf?a=1&b=x%20y&expires=1700000000&signature=6y8SE1xzrtq1L0HmYV5bM_iKUKa0xWs0IAVxJlBnOUw"
      `shouldBe` Left SignedUrlInvalidSignature
    verifyAt
      1_699_999_999
      "/files/report.pdf?a=2&b=x%20y&expires=1700000000&signature=6y8SE1xzrtq1L0HmYV5bM_iKUKa0xWs0IAVxJlBnOUw"
      `shouldBe` Left SignedUrlInvalidSignature
    verifyAt
      1_699_999_999
      "/files/report.pdf?a=1&b=x%20y&expires=1700000001&signature=6y8SE1xzrtq1L0HmYV5bM_iKUKa0xWs0IAVxJlBnOUw"
      `shouldBe` Left SignedUrlInvalidSignature
    verifySignedUrl otherSecret methodGet 1_699_999_999 vectorUrl
      `shouldBe` Left SignedUrlInvalidSignature

  it "reports expiry only after the signature verifies" $ do
    verifyAt vectorExpires vectorUrl `shouldBe` Left SignedUrlExpired
    verifyAt (vectorExpires + 1) vectorUrl `shouldBe` Left SignedUrlExpired
    verifyAt (vectorExpires - 1) vectorUrl `shouldBe` Right ()

  it "rejects missing, duplicate, and non-canonical reserved parameters" $ do
    verifyAt 1_699_999_999 "/files/report.pdf?a=1&b=x%20y&expires=1700000000"
      `shouldBe` Left SignedUrlMalformed
    verifyAt
      1_699_999_999
      "/files/report.pdf?a=1&b=x%20y&signature=6y8SE1xzrtq1L0HmYV5bM_iKUKa0xWs0IAVxJlBnOUw"
      `shouldBe` Left SignedUrlMalformed
    verifyAt
      1_699_999_999
      "/files/report.pdf?a=1&b=x%20y&expires=01700000000&signature=6y8SE1xzrtq1L0HmYV5bM_iKUKa0xWs0IAVxJlBnOUw"
      `shouldBe` Left SignedUrlMalformed
    verifyAt
      1_699_999_999
      "/files/report.pdf?a=1&b=x%20y&expires=1700000000&expires=1700000001&signature=6y8SE1xzrtq1L0HmYV5bM_iKUKa0xWs0IAVxJlBnOUw"
      `shouldBe` Left SignedUrlMalformed
    verifyAt 1_699_999_999 "/files/report.pdf?expires=1700000000&signature=abc"
      `shouldBe` Left SignedUrlMalformed

  it "rejects fragments, malformed escapes, and invalid absolute targets" $ do
    verifyAt 1_699_999_999 (vectorUrl <> "#fragment") `shouldBe` Left SignedUrlMalformed
    verifyAt
      1_699_999_999
      "/files/report.pdf?a=%zz&expires=1700000000&signature=6y8SE1xzrtq1L0HmYV5bM_iKUKa0xWs0IAVxJlBnOUw"
      `shouldBe` Left SignedUrlMalformed
    verifyAt
      1_699_999_999
      "ftp://example.test/files/report.pdf?expires=1700000000&signature=6y8SE1xzrtq1L0HmYV5bM_iKUKa0xWs0IAVxJlBnOUw"
      `shouldBe` Left SignedUrlMalformed
    verifyAt
      1_699_999_999
      "files/report.pdf?expires=1700000000&signature=6y8SE1xzrtq1L0HmYV5bM_iKUKa0xWs0IAVxJlBnOUw"
      `shouldBe` Left SignedUrlMalformed

  it "validates signing inputs" $ do
    signSignedUrl (mkSecret "") Nothing vectorSpec `shouldSatisfy` isLeft
    signSignedUrl secret Nothing vectorSpec {signedUrlExpiresAt = -1} `shouldSatisfy` isLeft
    signSignedUrl secret Nothing vectorSpec {signedUrlPath = "files/x"} `shouldSatisfy` isLeft
    signSignedUrl secret Nothing vectorSpec {signedUrlPath = "//evil.test/x"} `shouldSatisfy` isLeft
    signSignedUrl secret Nothing vectorSpec {signedUrlPath = "/x?y=1"} `shouldSatisfy` isLeft
    signSignedUrl secret Nothing vectorSpec {signedUrlQuery = [("expires", "1")]} `shouldSatisfy` isLeft
    signSignedUrl secret Nothing vectorSpec {signedUrlQuery = [("signature", "1")]}
      `shouldSatisfy` isLeft
    signSignedUrl secret (Just "https://user:pass@example.test") vectorSpec `shouldSatisfy` isLeft
    signSignedUrl secret (Just "https://example.test/path") vectorSpec `shouldSatisfy` isLeft
    signSignedUrl secret (Just "ftp://example.test") vectorSpec `shouldSatisfy` isLeft

  it "builds temporary URLs with positive TTLs and overflow checks" $ do
    temporarySignedUrl secret Nothing methodGet "/x" [] 100 60
      `shouldSatisfy` \result -> either (const False) (T.isInfixOf "expires=160") result
    temporarySignedUrl secret Nothing methodGet "/x" [] 100 0 `shouldSatisfy` isLeft
    temporarySignedUrl secret Nothing methodGet "/x" [] (-1) 60 `shouldSatisfy` isLeft
    temporarySignedUrl secret Nothing methodGet "/x" [] (maxBound - 1) 2 `shouldSatisfy` isLeft

  it "verifies a WAI request from raw path and query bytes" $ do
    let req =
          defaultRequest
            { Wai.requestMethod = methodGet
            , Wai.rawPathInfo = "/files/report.pdf"
            , Wai.rawQueryString =
                "?a=1&b=x%20y&expires=1700000000&signature=6y8SE1xzrtq1L0HmYV5bM_iKUKa0xWs0IAVxJlBnOUw"
            }
    verifySignedUrlRequest secret 1_699_999_999 req `shouldBe` Right ()
    verifySignedUrlRequest
      secret
      1_699_999_999
      req
        { Wai.rawQueryString =
            "?a=2&b=x%20y&expires=1700000000&signature=6y8SE1xzrtq1L0HmYV5bM_iKUKa0xWs0IAVxJlBnOUw"
        }
      `shouldBe` Left SignedUrlInvalidSignature

  it "renders stable non-secret error text" $ do
    renderSignedUrlError SignedUrlMalformed `shouldBe` "Signed URL is malformed."
    renderSignedUrlError SignedUrlInvalidSignature `shouldBe` "Signed URL signature is invalid."
    renderSignedUrlError SignedUrlExpired `shouldBe` "Signed URL has expired."
    renderSignedUrlError (SignedUrlInvalidInput "bad") `shouldBe` "Signed URL input is invalid: bad"
