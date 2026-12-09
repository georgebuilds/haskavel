module Haskavel.WebhookSpec (spec) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.Either (isLeft)
import Data.Int (Int64)
import Haskavel.Config.Secret (Secret, mkSecret)
import Haskavel.Web.Webhook (
  WebhookSignature (..),
  WebhookSignatureConfig (..),
  WebhookSignatureError (..),
  defaultWebhookSignatureConfig,
  parseWebhookSignatureHeader,
  renderWebhookSignatureError,
  signWebhookPayload,
  verifyWebhookSignature,
 )
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

secret :: ByteString -> Secret ByteString
secret = mkSecret

appSecret :: Secret ByteString
appSecret = secret "0123456789abcdef0123456789abcdef"

otherSecret :: Secret ByteString
otherSecret = secret "ffffffffffffffffffffffffffffffff"

body :: ByteString
body = "{\"event\":\"ping\"}"

timestamp :: Int64
timestamp = 1_700_000_000

vectorHeader :: ByteString
vectorHeader =
  "t=1700000000,v1=72b0ea5c142a9213c98a8c07956e687eac92fb7475fa08dc2d1a8d04b1ef9e70"

verifyAt :: Int64 -> ByteString -> Either WebhookSignatureError ()
verifyAt now headerBytes =
  verifyWebhookSignature appSecret defaultWebhookSignatureConfig now body headerBytes

spec :: Spec
spec = describe "Haskavel.Web.Webhook (WH-01..WH-12)" $ do
  it "verifies an independently computed HMAC vector" $ do
    verifyAt timestamp vectorHeader `shouldBe` Right ()
    case parseWebhookSignatureHeader vectorHeader of
      Left err -> fail (show err)
      Right parsed -> do
        parsed.webhookSignatureTimestamp `shouldBe` timestamp
        case parsed.webhookSignatureCandidates of
          [candidate] -> BS.length candidate `shouldBe` 32
          _ -> fail "expected exactly one v1 candidate"

  it "round-trips a signed payload and renders a complete header" $ do
    let header = either (error . show) id (signWebhookPayload appSecret timestamp body)
    verifyAt timestamp header `shouldBe` Right ()
    parseWebhookSignatureHeader header
      `shouldSatisfy` either
        (const False)
        (\parsed -> parsed.webhookSignatureTimestamp == timestamp)

  it "rejects a wrong secret" $ do
    let header = "t=1700000000,v1=72b0ea5c142a9213c98a8c07956e687eac92fb7475fa08dc2d1a8d04b1ef9e70"
    verifyWebhookSignature otherSecret defaultWebhookSignatureConfig timestamp body header
      `shouldBe` Left WebhookSignatureMismatch

  it "rejects a tampered body" $ do
    verifyWebhookSignature
      appSecret
      defaultWebhookSignatureConfig
      timestamp
      "{\"event\":\"pong\"}"
      vectorHeader
      `shouldBe` Left WebhookSignatureMismatch

  it "enforces the replay window in both directions and accepts the boundary" $ do
    verifyAt (timestamp + 300) vectorHeader `shouldBe` Right ()
    verifyAt (timestamp - 300) vectorHeader `shouldBe` Right ()
    verifyAt (timestamp + 301) vectorHeader
      `shouldBe` Left (WebhookSignatureTimestampOutOfWindow timestamp 300)
    verifyAt (timestamp - 301) vectorHeader
      `shouldBe` Left (WebhookSignatureTimestampOutOfWindow timestamp 300)

  it "checks the signature before reporting timestamp errors" $ do
    verifyWebhookSignature
      appSecret
      defaultWebhookSignatureConfig
      (timestamp + 10_000)
      body
      "t=1700000000,v1=0000000000000000000000000000000000000000000000000000000000000000"
      `shouldBe` Left WebhookSignatureMismatch

  it "accepts multiple v1 candidates when any one matches" $ do
    let header =
          "t=1700000000,v1="
            <> BS8.replicate 64 '0'
            <> ",v1=72B0EA5C142A9213C98A8C07956E687EAC92FB7475FA08DC2D1A8D04B1EF9E70"
    verifyAt timestamp header `shouldBe` Right ()

  it "ignores unknown fields for forward compatibility" $ do
    let header =
          "v0=ignored,t=1700000000,foo=bar,"
            <> "v1=72b0ea5c142a9213c98a8c07956e687eac92fb7475fa08dc2d1a8d04b1ef9e70"
    verifyAt timestamp header `shouldBe` Right ()

  it "rejects malformed or missing header fields" $ do
    verifyAt timestamp "t=1700000000" `shouldBe` Left WebhookSignatureMissingSignature
    verifyAt timestamp "v1=72b0ea5c142a9213c98a8c07956e687eac92fb7475fa08dc2d1a8d04b1ef9e70"
      `shouldBe` Left WebhookSignatureMissingTimestamp
    verifyAt
      timestamp
      "t=1700000000,t=1700000001,v1=72b0ea5c142a9213c98a8c07956e687eac92fb7475fa08dc2d1a8d04b1ef9e70"
      `shouldBe` Left WebhookSignatureMalformed
    verifyAt timestamp "t=1700000000,v1=abc" `shouldBe` Left WebhookSignatureMalformed
    verifyAt timestamp "t=1700000000,v1=" `shouldBe` Left WebhookSignatureMalformed
    verifyAt timestamp "t=,v1=72b0ea5c142a9213c98a8c07956e687eac92fb7475fa08dc2d1a8d04b1ef9e70"
      `shouldBe` Left WebhookSignatureMalformed
    verifyAt timestamp "t=1700000000,v1=72b0ea5c142a9213c98a8c07956e687eac92fb7475fa08dc2d1a8d04b1ef9e7"
      `shouldBe` Left WebhookSignatureMalformed
    verifyAt timestamp "t=1700000000," `shouldBe` Left WebhookSignatureMalformed

  it "rejects non-canonical or out-of-range timestamps" $ do
    verifyAt
      timestamp
      "t=01700000000,v1=72b0ea5c142a9213c98a8c07956e687eac92fb7475fa08dc2d1a8d04b1ef9e70"
      `shouldBe` Left WebhookSignatureMalformed
    verifyAt
      timestamp
      "t=9223372036854775808,v1=72b0ea5c142a9213c98a8c07956e687eac92fb7475fa08dc2d1a8d04b1ef9e70"
      `shouldBe` Left WebhookSignatureMalformed
    verifyAt timestamp "t=-1,v1=72b0ea5c142a9213c98a8c07956e687eac92fb7475fa08dc2d1a8d04b1ef9e70"
      `shouldBe` Left WebhookSignatureMalformed

  it "rejects negative tolerances and negative signing timestamps" $ do
    verifyWebhookSignature
      appSecret
      defaultWebhookSignatureConfig {webhookToleranceSeconds = -1}
      timestamp
      body
      vectorHeader
      `shouldBe` Left WebhookSignatureInvalidTolerance
    signWebhookPayload appSecret (-1) body `shouldSatisfy` isLeft

  it "rejects an empty signing secret" $ do
    signWebhookPayload (secret BS.empty) timestamp body
      `shouldBe` Left WebhookSignatureInvalidSecret
    verifyWebhookSignature
      (secret BS.empty)
      defaultWebhookSignatureConfig
      timestamp
      body
      vectorHeader
      `shouldBe` Left WebhookSignatureInvalidSecret

  it "renders stable non-secret error text" $ do
    renderWebhookSignatureError WebhookSignatureMismatch
      `shouldBe` "Webhook signature is invalid."
    renderWebhookSignatureError WebhookSignatureMalformed
      `shouldBe` "Webhook signature header is malformed."
    renderWebhookSignatureError WebhookSignatureInvalidSecret
      `shouldBe` "Webhook signing secret must not be empty."
    renderWebhookSignatureError (WebhookSignatureTimestampOutOfWindow 1 2)
      `shouldBe` "Webhook timestamp is outside the accepted replay window."
