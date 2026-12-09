{- |
Module      : Haskavel.Web.Webhook
Description : Timestamped HMAC-SHA256 webhook signature verification with replay windows.
License     : MIT

Verifies inbound webhook requests signed with a Stripe-style header:

> t=1700000000,v1=<64 lowercase hex HMAC-SHA256>

The authenticated payload is @timestamp <> "." <> rawBody@. Signatures are
derived from a dedicated HMAC subkey (@haskavel.webhook.v1@), compared in
constant time, and accepted only inside a configurable replay window. Multiple
@v1@ candidates are supported so a receiver can rotate secrets without dropping
in-flight deliveries. Unknown header fields are ignored for forward
compatibility; duplicate timestamps, malformed hex, non-canonical decimal
timestamps, and missing fields are rejected.
-}
module Haskavel.Web.Webhook (
  WebhookSignatureConfig (..),
  defaultWebhookSignatureConfig,
  WebhookSignature (..),
  WebhookSignatureError (..),
  renderWebhookSignatureError,
  parseWebhookSignatureHeader,
  signWebhookPayload,
  verifyWebhookSignature,
) where

import Crypto.Hash (SHA256 (..))
import Crypto.MAC.HMAC (HMAC, hmac, hmacGetDigest)
import Data.ByteArray (constEq, convert)
import Data.ByteArray.Encoding (Base (Base16), convertFromBase, convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.Int (Int64)
import Data.Text (Text)
import Haskavel.Config.Secret (Secret, exposeSecret)
import Network.HTTP.Types (HeaderName)
import Text.Read (readMaybe)

-- | Replay-window and header configuration for inbound webhook verification.
data WebhookSignatureConfig = WebhookSignatureConfig
  { webhookToleranceSeconds :: !Int64
  , webhookSignatureHeader :: !HeaderName
  }
  deriving stock (Eq, Show)

-- | Five-minute tolerance on the default @X-Haskavel-Signature@ header.
defaultWebhookSignatureConfig :: WebhookSignatureConfig
defaultWebhookSignatureConfig =
  WebhookSignatureConfig
    { webhookToleranceSeconds = 300
    , webhookSignatureHeader = "X-Haskavel-Signature"
    }

-- | Parsed signature header with one timestamp and one or more signature candidates.
data WebhookSignature = WebhookSignature
  { webhookSignatureTimestamp :: !Int64
  , webhookSignatureCandidates :: ![ByteString]
  }
  deriving stock (Eq, Show)

-- | Structured verification failures.
data WebhookSignatureError
  = WebhookSignatureMalformed
  | WebhookSignatureMissingTimestamp
  | WebhookSignatureMissingSignature
  | WebhookSignatureInvalidTolerance
  | WebhookSignatureInvalidSecret
  | -- | received timestamp, configured tolerance
    WebhookSignatureTimestampOutOfWindow !Int64 !Int64
  | WebhookSignatureMismatch
  deriving stock (Eq, Show)

-- | Human-readable failure text that never echoes secret or signature bytes.
renderWebhookSignatureError :: WebhookSignatureError -> Text
renderWebhookSignatureError err =
  case err of
    WebhookSignatureMalformed -> "Webhook signature header is malformed."
    WebhookSignatureMissingTimestamp -> "Webhook signature header has no timestamp."
    WebhookSignatureMissingSignature -> "Webhook signature header has no v1 signature."
    WebhookSignatureInvalidTolerance -> "Webhook replay tolerance must be non-negative."
    WebhookSignatureInvalidSecret -> "Webhook signing secret must not be empty."
    WebhookSignatureTimestampOutOfWindow _ _ ->
      "Webhook timestamp is outside the accepted replay window."
    WebhookSignatureMismatch -> "Webhook signature is invalid."

{- | Parses @t=UNIX,v1=HEX@ (case-insensitive field names). Exactly one
canonical non-negative decimal timestamp and at least one 64-character hex
@v1@ candidate are required.
-}
parseWebhookSignatureHeader :: ByteString -> Either WebhookSignatureError WebhookSignature
parseWebhookSignatureHeader raw = do
  fields <- traverse parseField (BS8.split ',' raw)
  let timestamps = [ts | SignatureTimestamp ts <- fields]
      candidates = concat [sigs | SignatureCandidate sigs <- fields]
  timestamp <-
    case timestamps of
      [] -> Left WebhookSignatureMissingTimestamp
      [ts] -> Right ts
      _ -> Left WebhookSignatureMalformed
  if null candidates
    then Left WebhookSignatureMissingSignature
    else
      Right
        WebhookSignature
          { webhookSignatureTimestamp = timestamp
          , webhookSignatureCandidates = candidates
          }
  where
    parseField field
      | BS.null trimmed = Left WebhookSignatureMalformed
      | otherwise =
          case BS8.break (== '=') trimmed of
            (rawKey, afterEq)
              | BS.null afterEq -> Left WebhookSignatureMalformed
              | otherwise ->
                  let key = BS8.map asciiLower (trim rawKey)
                      value = trim (BS.drop 1 afterEq)
                   in case key of
                        "t" ->
                          case parseCanonicalTimestamp value of
                            Just ts -> Right (SignatureTimestamp ts)
                            Nothing -> Left WebhookSignatureMalformed
                        "v1" ->
                          case decodeSignature value of
                            Just sig -> Right (SignatureCandidate [sig])
                            Nothing -> Left WebhookSignatureMalformed
                        _ -> Right SignatureUnknown
      where
        trimmed = trim field

    asciiLower c
      | c >= 'A' && c <= 'Z' = toEnum (fromEnum c + 32)
      | otherwise = c

    trim = BS8.dropWhileEnd isSpaceByte . BS8.dropWhile isSpaceByte

    isSpaceByte c = c == ' ' || c == '\t'

data ParsedField
  = SignatureTimestamp !Int64
  | SignatureCandidate ![ByteString]
  | SignatureUnknown

parseCanonicalTimestamp :: ByteString -> Maybe Int64
parseCanonicalTimestamp raw
  | BS.null raw = Nothing
  | not (BS.all isDigitByte raw) = Nothing
  | otherwise = do
      value <- readMaybe (BS8.unpack raw)
      if value >= 0 && BS8.pack (show value) == raw then Just value else Nothing
  where
    isDigitByte b = b >= 0x30 && b <= 0x39

decodeSignature :: ByteString -> Maybe ByteString
decodeSignature raw
  | BS.length raw /= 64 = Nothing
  | not (BS.all isHexByte raw) = Nothing
  | otherwise =
      case convertFromBase Base16 raw :: Either String ByteString of
        Right bytes
          | BS.length bytes == 32 -> Just bytes
        _ -> Nothing
  where
    isHexByte b =
      (b >= 0x30 && b <= 0x39)
        || (b >= 0x41 && b <= 0x46)
        || (b >= 0x61 && b <= 0x66)

webhookKeyContext :: ByteString
webhookKeyContext = "haskavel.webhook.v1"

deriveWebhookKey :: Secret ByteString -> ByteString
deriveWebhookKey secret =
  convert (hmacGetDigest (hmac (exposeSecret secret) webhookKeyContext :: HMAC SHA256))

expectedSignature :: Secret ByteString -> Int64 -> ByteString -> ByteString
expectedSignature secret timestamp body =
  let payload = BS8.pack (show timestamp) <> "." <> body
      mac = hmac (deriveWebhookKey secret) payload :: HMAC SHA256
   in convert (hmacGetDigest mac)

{- | Signs an outbound payload and renders the complete header value. Returns
'Left' for a negative timestamp.
-}
signWebhookPayload ::
  Secret ByteString ->
  Int64 ->
  ByteString ->
  Either WebhookSignatureError ByteString
signWebhookPayload secret timestamp body
  | BS.null (exposeSecret secret) = Left WebhookSignatureInvalidSecret
  | timestamp < 0 = Left WebhookSignatureMalformed
  | otherwise =
      Right
        ( "t="
            <> BS8.pack (show timestamp)
            <> ",v1="
            <> convertToBase Base16 (expectedSignature secret timestamp body)
        )

{- | Verifies a signed payload. The HMAC is checked in constant time before the
replay window so callers cannot use timestamp errors as a signature oracle.
-}
verifyWebhookSignature ::
  Secret ByteString ->
  WebhookSignatureConfig ->
  Int64 ->
  ByteString ->
  ByteString ->
  Either WebhookSignatureError ()
verifyWebhookSignature secret cfg now body headerBytes = do
  if BS.null (exposeSecret secret)
    then Left WebhookSignatureInvalidSecret
    else Right ()
  if cfg.webhookToleranceSeconds < 0
    then Left WebhookSignatureInvalidTolerance
    else Right ()
  parsed <- parseWebhookSignatureHeader headerBytes
  let expected = expectedSignature secret parsed.webhookSignatureTimestamp body
      matches =
        foldl'
          (\acc candidate -> constEq expected candidate || acc)
          False
          parsed.webhookSignatureCandidates
  if not matches
    then Left WebhookSignatureMismatch
    else do
      let received = toInteger parsed.webhookSignatureTimestamp
          current = toInteger now
          tolerance = toInteger cfg.webhookToleranceSeconds
      if abs (current - received) > tolerance
        then
          Left
            ( WebhookSignatureTimestampOutOfWindow
                parsed.webhookSignatureTimestamp
                cfg.webhookToleranceSeconds
            )
        else Right ()
