{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

{- |
Module      : Haskavel.Auth.Totp
Description : Pure-Haskell RFC 6238 TOTP (HMAC-SHA1/256/512), RFC 4648 Base32, otpauth URIs, and single-use hashed recovery codes.
License     : MIT

Implements time-based one-time passwords (RFC 6238 / RFC 4226) and single-use
recovery codes using frozen @crypton@ and @ram@ dependencies with zero external
OTP packages:

* Supports HMAC-SHA1, HMAC-SHA256, and HMAC-SHA512 with configurable digit
  count (6 to 8), period, and clock-skew window.
* Encodes and decodes shared secrets in canonical RFC 4648 Base32 and formats
  percent-encoded @otpauth:\/\/totp\/...@ enrollment URIs.
* Evaluates every time-step in the skew window without short-circuiting using
  constant-time byte comparisons, and returns the matched 'TotpTimeStep' so
  callers can persist it and reject replayed codes.
* Generates 80-bit CSPRNG recovery codes formatted as @XXXX-XXXX-XXXX-XXXX@ and
  reuses "Haskavel.Auth.Tokens" ('TokenHash', 'hashTokenSha256',
  'verifyTokenHash') for domain-separated single-use hashed storage.
* Pairs directly with "Haskavel.Crypto.FieldAead" for encrypting 'TotpSecret'
  seeds at rest in PostgreSQL or SQLite.
-}
module Haskavel.Auth.Totp (
  -- * Configuration and algorithm
  TotpAlgorithm (..),
  TotpConfig (..),
  defaultTotpConfig,
  legacyTotpConfig,
  validateTotpConfig,

  -- * Shared TOTP secret
  TotpSecret,
  minimumTotpSecretBytes,
  defaultTotpSecretBytes,
  mkTotpSecret,
  generateTotpSecret,
  generateTotpSecretBytes,
  exposeTotpSecretBytes,
  totpSecretToBase32,
  totpSecretFromBase32,

  -- * RFC 4648 Base32 helpers
  encodeBase32NoPad,
  decodeBase32,

  -- * HOTP / TOTP generation, verification, and enrollment URI
  TotpTimeStep (..),
  totpTimeStepAt,
  generateHotp,
  generateTotpAt,
  verifyTotpAt,
  buildOtpAuthUri,

  -- * Enrolments that record their algorithm
  TotpEnrolment,
  mkTotpEnrolment,
  totpEnrolmentConfig,
  totpEnrolmentSecret,
  totpEnrolmentToText,
  totpEnrolmentFromText,
  verifyTotpEnrolmentAt,
  confirmTotpEnrolmentAt,
  TotpEnrolmentError (..),
  renderTotpEnrolmentError,

  -- * Single-use hashed recovery codes
  RecoveryCode,
  defaultRecoveryCodeCount,
  exposeRecoveryCode,
  mkRecoveryCode,
  normalizeRecoveryCode,
  hashRecoveryCode,
  generateRecoveryCodes,
  consumeRecoveryCode,

  -- * Errors
  TotpError (..),
  renderTotpError,
) where

import Crypto.Hash (SHA1, SHA256, SHA512)
import Crypto.MAC.HMAC (HMAC, hmac)
import Crypto.Random (getRandomBytes)
import Data.Aeson (ToJSON (..))
import Data.Bifunctor (first)
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.ByteArray (constEq, convert)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Char (digitToInt, isAlphaNum, isAscii, isControl, isDigit, isSpace, toUpper)
import Data.Int (Int64)
import Data.List (find)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Data.Word (Word32, Word64, Word8)
import GHC.TypeLits (ErrorMessage (..), TypeError)
import Haskavel.Auth.Tokens (TokenHash, hashTokenSha256, verifyTokenHash)
import Haskavel.Config.Secret (Secret, eqSecretBytes, exposeSecret, mkSecret)
import Haskavel.Contract (HasContract (..))

-- | Minimum shared secret length (128 bits) required by RFC 4226 Section 4.
minimumTotpSecretBytes :: Int
minimumTotpSecretBytes = 16

-- | Recommended default shared secret length (160 bits) from RFC 4226 Section 4.
defaultTotpSecretBytes :: Int
defaultTotpSecretBytes = 20

-- | Default number of single-use recovery codes issued on enrollment.
defaultRecoveryCodeCount :: Int
defaultRecoveryCodeCount = 10

recoveryCodeEntropyBytes :: Int
recoveryCodeEntropyBytes = 10

recoveryCodeHashPrefix :: Text
recoveryCodeHashPrefix = "haskavel.totp.recovery.v1:"

-- | HMAC digest algorithm for RFC 6238 TOTP.
data TotpAlgorithm
  = TotpSha1
  | TotpSha256
  | TotpSha512
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | TOTP parameters controlling digest algorithm, code length, time step, and skew tolerance.
data TotpConfig = TotpConfig
  { algorithm :: !TotpAlgorithm
  , digits :: !Int
  , periodSeconds :: !Int
  , skewSteps :: !Int
  }
  deriving stock (Eq, Show)

{- | Standard authenticator baseline: HMAC-SHA1, 6 digits, 30-second period,
and +/- 1 time step skew window (90-second total acceptance span).

These values do not change, because applications that store only a secret use them
when they verify a code.
-}
defaultTotpConfig :: TotpConfig
defaultTotpConfig =
  TotpConfig
    { algorithm = TotpSha1
    , digits = 6
    , periodSeconds = 30
    , skewSteps = 1
    }

{- | The configuration of a stored secret that does not record one: HMAC-SHA1, 6
digits, 30 seconds, and a skew of 1 step. These values are permanent. They are
written out here and do not follow 'defaultTotpConfig'.
-}
legacyTotpConfig :: TotpConfig
legacyTotpConfig =
  TotpConfig
    { algorithm = TotpSha1
    , digits = 6
    , periodSeconds = 30
    , skewSteps = 1
    }

-- | The name in an @otpauth@ URI and in a stored enrolment.
totpAlgorithmName :: TotpAlgorithm -> Text
totpAlgorithmName = \case
  TotpSha1 -> "SHA1"
  TotpSha256 -> "SHA256"
  TotpSha512 -> "SHA512"

-- | Structured errors returned by TOTP and recovery-code operations.
data TotpError
  = TotpInvalidConfig !Text
  | TotpSecretTooShort !Int
  | TotpInvalidBase32 !Text
  | TotpInvalidTimestamp !Text
  | TotpInvalidUriField !Text
  | TotpInvalidCode
  | TotpCodeReplayed !TotpTimeStep
  | TotpInvalidRecoveryCode !Text
  deriving stock (Eq, Show)

-- | Render a 'TotpError' as a safe diagnostic message without secret material.
renderTotpError :: TotpError -> Text
renderTotpError err = case err of
  TotpInvalidConfig msg -> "Invalid TOTP configuration: " <> msg
  TotpSecretTooShort n ->
    "TOTP secret must be at least "
      <> T.pack (show minimumTotpSecretBytes)
      <> " bytes (got "
      <> T.pack (show n)
      <> ")"
  TotpInvalidBase32 msg -> "Invalid Base32 encoding: " <> msg
  TotpInvalidTimestamp msg -> "Invalid TOTP timestamp: " <> msg
  TotpInvalidUriField msg -> "Invalid otpauth URI field: " <> msg
  TotpInvalidCode -> "TOTP verification code did not match"
  TotpCodeReplayed step ->
    "TOTP verification code was already used at or before step "
      <> T.pack (show step.unTotpTimeStep)
  TotpInvalidRecoveryCode msg -> "Invalid recovery code: " <> msg

-- | Validate 'TotpConfig' bounds before generating or verifying codes.
validateTotpConfig :: TotpConfig -> Either TotpError ()
validateTotpConfig cfg
  | cfg.digits < 6 || cfg.digits > 8 =
      Left (TotpInvalidConfig "digits must be between 6 and 8")
  | cfg.periodSeconds < 1 || cfg.periodSeconds > 3600 =
      Left (TotpInvalidConfig "periodSeconds must be between 1 and 3600")
  | cfg.skewSteps < 0 || cfg.skewSteps > 10 =
      Left (TotpInvalidConfig "skewSteps must be between 0 and 10")
  | otherwise = Right ()

{- | Shared TOTP secret key wrapper with hidden constructor, constant-time
equality, redacted 'Show', and compile-time 'ToJSON' / 'HasContract' guards.
-}
newtype TotpSecret = TotpSecret {unTotpSecret :: Secret ByteString}

instance Eq TotpSecret where
  TotpSecret a == TotpSecret b = eqSecretBytes a b

instance Show TotpSecret where
  showsPrec _ _ = showString "<REDACTED:TotpSecret>"

instance
  TypeError
    ( 'Text "TotpSecret values cannot be serialized via ToJSON."
        ':$$: 'Text "Encrypt TOTP seeds with Haskavel.Crypto.FieldAead and keep them out of DTOs and JSON logs."
    ) =>
  ToJSON TotpSecret
  where
  toJSON = error "unreachable: ToJSON TotpSecret is rejected at compile time"

instance
  {-# OVERLAPPING #-}
  TypeError
    ( 'Text
        "TotpSecret values cannot be used in a Haskavel contract (`HasContract TotpSecret` is forbidden)."
        ':$$: 'Text "Keep TOTP seeds on the server; project only explicit enrollment setup data when enrolling."
    ) =>
  HasContract TotpSecret
  where
  contract = error "unreachable: HasContract TotpSecret is rejected at compile time"

-- | Construct a 'TotpSecret' from raw key bytes (minimum 16 bytes / 128 bits).
mkTotpSecret :: ByteString -> Either TotpError TotpSecret
mkTotpSecret raw
  | BS.length raw < minimumTotpSecretBytes = Left (TotpSecretTooShort (BS.length raw))
  | otherwise = Right (TotpSecret (mkSecret raw))

-- | Generate a 20-byte (160-bit) OS CSPRNG 'TotpSecret'.
generateTotpSecret :: IO TotpSecret
generateTotpSecret = do
  raw <- getRandomBytes defaultTotpSecretBytes :: IO ByteString
  pure (TotpSecret (mkSecret raw))

-- | Generate an OS CSPRNG 'TotpSecret' with an explicit byte length (>= 16).
generateTotpSecretBytes :: Int -> IO (Either TotpError TotpSecret)
generateTotpSecretBytes byteLen
  | byteLen < minimumTotpSecretBytes = pure (Left (TotpSecretTooShort byteLen))
  | otherwise = do
      raw <- getRandomBytes byteLen :: IO ByteString
      pure (Right (TotpSecret (mkSecret raw)))

-- | Expose raw secret bytes (for example when sealing with "Haskavel.Crypto.FieldAead").
exposeTotpSecretBytes :: TotpSecret -> ByteString
exposeTotpSecretBytes s = exposeSecret s.unTotpSecret

-- | Encode a 'TotpSecret' as canonical uppercase unpadded RFC 4648 Base32.
totpSecretToBase32 :: TotpSecret -> Text
totpSecretToBase32 = encodeBase32NoPad . exposeTotpSecretBytes

{- | Decode a user- or storage-provided RFC 4648 Base32 secret (case-insensitive,
ignoring ASCII spaces and hyphens, accepting optional @=@ padding) and validate
its minimum byte length.
-}
totpSecretFromBase32 :: Text -> Either TotpError TotpSecret
totpSecretFromBase32 rawTxt = do
  let cleaned = T.filter (\c -> not (isSpace c) && c /= '-') rawTxt
  bytes <- decodeBase32 cleaned
  mkTotpSecret bytes

base32Alphabet :: ByteString
base32Alphabet = "ABCDEFGHIJKLMNOPQRSTUVWXYZ234567"

-- | Encode arbitrary bytes as uppercase unpadded RFC 4648 Base32.
encodeBase32NoPad :: ByteString -> Text
encodeBase32NoPad input =
  TE.decodeUtf8Lenient (BS.pack (go 0 (0 :: Word32) (0 :: Int) []))
  where
    len = BS.length input

    go !idx !acc !bits !revOut
      | idx < len =
          let b = fromIntegral (BS.index input idx) :: Word32
              acc' = (acc `shiftL` 8) .|. b
              bits' = bits + 8
              (accAfter, bitsAfter, revAfter) = emit5 acc' bits' revOut
           in go (idx + 1) accAfter bitsAfter revAfter
      | bits > 0 =
          let symIdx = fromIntegral ((acc `shiftL` (5 - bits)) .&. 0x1f)
              ch = BS.index base32Alphabet symIdx
           in reverse (ch : revOut)
      | otherwise = reverse revOut

    emit5 !acc !bits !revOut
      | bits >= 5 =
          let shiftAmt = bits - 5
              symIdx = fromIntegral ((acc `shiftR` shiftAmt) .&. 0x1f)
              ch = BS.index base32Alphabet symIdx
              remMask = (1 `shiftL` shiftAmt) - 1
           in emit5 (acc .&. remMask) shiftAmt (ch : revOut)
      | otherwise = (acc, bits, revOut)

{- | Decode RFC 4648 Base32 (case-insensitive, with or without @=@ padding).
Rejects invalid characters, invalid padding lengths, impossible quantum lengths,
and non-zero trailing padding bits per RFC 4648 Section 3.5.
-}
decodeBase32 :: Text -> Either TotpError ByteString
decodeBase32 rawTxt
  | T.null rawTxt = Right BS.empty
  | otherwise = do
      let upper = T.map toUpper rawTxt
          (payload, padPart) = T.span (/= '=') upper
      if not (T.all (== '=') padPart)
        then Left (TotpInvalidBase32 "Padding character '=' may only appear at the end")
        else do
          let padLen = T.length padPart
              payloadLen = T.length payload
              totalLen = payloadLen + padLen
          if padLen > 0 && (totalLen `mod` 8 /= 0 || padLen `notElem` [1, 3, 4, 6])
            then Left (TotpInvalidBase32 "Invalid RFC 4648 Base32 padding length")
            else
              if payloadLen `mod` 8 `elem` [1, 3, 6]
                then Left (TotpInvalidBase32 "Invalid RFC 4648 Base32 payload length")
                else decodeSymbols (TE.encodeUtf8 payload)
  where
    decodeSymbols :: ByteString -> Either TotpError ByteString
    decodeSymbols bs = go 0 (0 :: Word32) (0 :: Int) []
      where
        len = BS.length bs

        go !idx !acc !bits !revOut
          | idx < len =
              case base32Value (BS.index bs idx) of
                Nothing -> Left (TotpInvalidBase32 "Input contains non-Base32 character")
                Just val ->
                  let acc' = (acc `shiftL` 5) .|. fromIntegral val
                      bits' = bits + 5
                   in if bits' >= 8
                        then
                          let shiftAmt = bits' - 8
                              outByte = fromIntegral ((acc' `shiftR` shiftAmt) .&. 0xff) :: Word8
                              remMask = (1 `shiftL` shiftAmt) - 1
                           in go (idx + 1) (acc' .&. remMask) shiftAmt (outByte : revOut)
                        else go (idx + 1) acc' bits' revOut
          | acc /= 0 =
              Left (TotpInvalidBase32 "Non-zero trailing padding bits in Base32 input")
          | otherwise = Right (BS.pack (reverse revOut))

    base32Value :: Word8 -> Maybe Word8
    base32Value w
      | w >= 65 && w <= 90 = Just (w - 65) -- 'A'..'Z' -> 0..25
      | w >= 50 && w <= 55 = Just (w - 50 + 26) -- '2'..'7' -> 26..31
      | otherwise = Nothing

-- | Discrete TOTP counter @floor(unixTime / periodSeconds)@ returned for replay prevention.
newtype TotpTimeStep = TotpTimeStep {unTotpTimeStep :: Int64}
  deriving stock (Eq, Ord, Show)

-- | Compute the discrete TOTP time step for a given UTC timestamp.
totpTimeStepAt :: TotpConfig -> UTCTime -> Either TotpError TotpTimeStep
totpTimeStepAt cfg now = do
  validateTotpConfig cfg
  let posixSeconds = floor (utcTimeToPOSIXSeconds now) :: Integer
  if posixSeconds < 0
    then Left (TotpInvalidTimestamp "Timestamp must be at or after Unix epoch")
    else
      let stepInt = posixSeconds `div` fromIntegral cfg.periodSeconds
       in if stepInt > fromIntegral (maxBound :: Int64)
            then Left (TotpInvalidTimestamp "Timestamp exceeds Int64 time-step range")
            else Right (TotpTimeStep (fromIntegral stepInt))

encodeWord64BE :: Word64 -> ByteString
encodeWord64BE w =
  BS.pack
    [ byteAt 56
    , byteAt 48
    , byteAt 40
    , byteAt 32
    , byteAt 24
    , byteAt 16
    , byteAt 8
    , byteAt 0
    ]
  where
    byteAt :: Int -> Word8
    byteAt shiftBits = fromIntegral ((w `shiftR` shiftBits) .&. 0xff)

computeHmac :: TotpAlgorithm -> ByteString -> ByteString -> ByteString
computeHmac alg secretBytes msgBytes =
  case alg of
    TotpSha1 -> convert (hmac secretBytes msgBytes :: HMAC SHA1)
    TotpSha256 -> convert (hmac secretBytes msgBytes :: HMAC SHA256)
    TotpSha512 -> convert (hmac secretBytes msgBytes :: HMAC SHA512)

generateHotpUnchecked :: TotpConfig -> TotpSecret -> Word64 -> Text
generateHotpUnchecked cfg secret counter =
  let mac = computeHmac cfg.algorithm (exposeTotpSecretBytes secret) (encodeWord64BE counter)
      offset = fromIntegral (BS.index mac (BS.length mac - 1) .&. 0x0f)
      b0 = fromIntegral (BS.index mac offset .&. 0x7f) :: Word32
      b1 = fromIntegral (BS.index mac (offset + 1)) :: Word32
      b2 = fromIntegral (BS.index mac (offset + 2)) :: Word32
      b3 = fromIntegral (BS.index mac (offset + 3)) :: Word32
      binaryCode = (b0 `shiftL` 24) .|. (b1 `shiftL` 16) .|. (b2 `shiftL` 8) .|. b3
      modulus = (10 :: Word32) ^ cfg.digits
      rawDigits = T.pack (show (binaryCode `mod` modulus))
   in T.justifyRight cfg.digits '0' rawDigits

-- | Generate an RFC 4226 HOTP code for an explicit 64-bit counter value.
generateHotp :: TotpConfig -> TotpSecret -> Word64 -> Either TotpError Text
generateHotp cfg secret counter = do
  validateTotpConfig cfg
  Right (generateHotpUnchecked cfg secret counter)

-- | Generate an RFC 6238 TOTP code for the given UTC timestamp.
generateTotpAt :: TotpConfig -> TotpSecret -> UTCTime -> Either TotpError Text
generateTotpAt cfg secret now = do
  TotpTimeStep step <- totpTimeStepAt cfg now
  Right (generateHotpUnchecked cfg secret (fromIntegral step))

{- | Verify a submitted TOTP code across @[currentStep - skewSteps .. currentStep + skewSteps]@
using constant-time byte comparisons without short-circuiting.

Pass the account's previously accepted 'TotpTimeStep' (if any) as @lastAcceptedStep@
to reject both exact replays and backwards clock-skew replays. On success, returns
the matched 'TotpTimeStep' so the caller can persist it atomically.

A code can be the same in several steps of the window. It is refused if any of them is
not later than @lastAcceptedStep@. Otherwise the result is the latest of them. When you
persist it, every step up to it is no longer accepted, which includes all matching steps
of the window that was checked. A later window can contain the same code again in a new
step, and that code is valid.

Persist the step with one atomic update that accepts an absent stored step or a smaller
one, and sign the user in only after that update changed the row.
-}
verifyTotpAt ::
  TotpConfig ->
  TotpSecret ->
  UTCTime ->
  Maybe TotpTimeStep ->
  Text ->
  Either TotpError TotpTimeStep
verifyTotpAt cfg secret now mLastAcceptedStep rawSubmitted = do
  TotpTimeStep currentStep <- totpTimeStepAt cfg now
  let cleaned = T.filter (\c -> not (isSpace c) && c /= '-') rawSubmitted
  if T.length cleaned /= cfg.digits || not (T.all isAsciiDigit cleaned)
    then Left TotpInvalidCode
    else
      let submittedBytes = TE.encodeUtf8 cleaned
          skew = fromIntegral cfg.skewSteps :: Int64
          candidateSteps =
            [ s
            | delta <- [-skew .. skew]
            , let s = currentStep + delta
            , s >= 0
            ]
          -- The steps ascend, so this keeps the earliest and the latest match.
          checkStep !acc step =
            let !expected = generateHotpUnchecked cfg secret (fromIntegral step)
                !matched = constEq (TE.encodeUtf8 expected) submittedBytes
             in if matched
                  then Just (maybe step fst acc, step)
                  else acc
       in case foldl' checkStep Nothing candidateSteps of
            Nothing -> Left TotpInvalidCode
            Just (earliest, latest) ->
              case mLastAcceptedStep of
                Just lastStep
                  | TotpTimeStep earliest <= lastStep -> Left (TotpCodeReplayed (TotpTimeStep earliest))
                _ -> Right (TotpTimeStep latest)
  where
    isAsciiDigit c = isAscii c && isDigit c

{- | Build a standards-compliant @otpauth:\/\/totp\/...@ enrollment URI for QR
code rendering in authenticator apps.
-}
buildOtpAuthUri ::
  TotpConfig ->
  Text ->
  Text ->
  TotpSecret ->
  Either TotpError Text
buildOtpAuthUri cfg rawIssuer rawAccount secret = do
  validateTotpConfig cfg
  let issuer = T.strip rawIssuer
      account = T.strip rawAccount
  if T.null issuer || T.any isControl rawIssuer || T.isInfixOf ":" issuer
    then
      Left
        ( TotpInvalidUriField
            "issuer must be non-empty, printable, and must not contain ':'"
        )
    else
      if T.null account || T.any isControl rawAccount
        then Left (TotpInvalidUriField "accountName must be non-empty and printable")
        else
          let encIssuer = percentEncodeRfc3986 issuer
              encAccount = percentEncodeRfc3986 account
           in Right $
                "otpauth://totp/"
                  <> encIssuer
                  <> ":"
                  <> encAccount
                  <> "?secret="
                  <> totpSecretToBase32 secret
                  <> "&issuer="
                  <> encIssuer
                  <> "&algorithm="
                  <> totpAlgorithmName cfg.algorithm
                  <> "&digits="
                  <> T.pack (show cfg.digits)
                  <> "&period="
                  <> T.pack (show cfg.periodSeconds)

percentEncodeRfc3986 :: Text -> Text
percentEncodeRfc3986 =
  TE.decodeUtf8Lenient . BS.concatMap escapeByte . TE.encodeUtf8
  where
    escapeByte :: Word8 -> ByteString
    escapeByte b
      | isUnreserved b = BS.singleton b
      | otherwise = BS.pack [37, hexDigit (b `shiftR` 4), hexDigit (b .&. 0x0f)]

    isUnreserved :: Word8 -> Bool
    isUnreserved b =
      (b >= 65 && b <= 90) -- A-Z
        || (b >= 97 && b <= 122) -- a-z
        || (b >= 48 && b <= 57) -- 0-9
        || b == 45 -- '-'
        || b == 46 -- '.'
        || b == 95 -- '_'
        || b == 126 -- '~'
    hexDigit :: Word8 -> Word8
    hexDigit n
      | n < 10 = 48 + n
      | otherwise = 65 + (n - 10)

{- | A secret together with the algorithm, digits, and period that the user's
authenticator app uses. Store this instead of the secret alone, so that sign-in does
not depend on a default. 'Show' does not print the secret.
-}
data TotpEnrolment = TotpEnrolment
  { enrolmentConfig :: !TotpConfig
  , enrolmentSecret :: !TotpSecret
  }
  deriving stock (Eq, Show)

{- | Combines a secret with the algorithm, digits, and period of the configuration.
Use 'defaultTotpConfig' unless you have a reason to offer another algorithm, and then
use 'confirmTotpEnrolmentAt'. The @skewSteps@ are checked but not kept, because the
server chooses them each time it verifies a code.
-}
mkTotpEnrolment :: TotpConfig -> TotpSecret -> Either TotpError TotpEnrolment
mkTotpEnrolment cfg secret = do
  validateTotpConfig cfg
  Right (TotpEnrolment cfg {skewSteps = legacyTotpConfig.skewSteps} secret)

{- | The recorded algorithm, digits, and period, for example for 'buildOtpAuthUri'. The
@skewSteps@ are not recorded and are always 1 here.
-}
totpEnrolmentConfig :: TotpEnrolment -> TotpConfig
totpEnrolmentConfig enrolment = enrolment.enrolmentConfig

-- | The shared secret of the enrolment.
totpEnrolmentSecret :: TotpEnrolment -> TotpSecret
totpEnrolmentSecret enrolment = enrolment.enrolmentSecret

{- | The stored form, @v1:\<algorithm\>:\<digits\>:\<period\>:\<Base32 secret\>@. It contains
the secret, so encrypt it with "Haskavel.Crypto.FieldAead" before you store it.
-}
totpEnrolmentToText :: TotpEnrolment -> Text
totpEnrolmentToText enrolment =
  T.intercalate
    ":"
    [ "v1"
    , totpAlgorithmName enrolment.enrolmentConfig.algorithm
    , T.pack (show enrolment.enrolmentConfig.digits)
    , T.pack (show enrolment.enrolmentConfig.periodSeconds)
    , totpSecretToBase32 enrolment.enrolmentSecret
    ]

-- | Why a stored enrolment cannot be read. It does not contain any stored content.
data TotpEnrolmentError
  = -- | Neither a recorded enrolment nor a Base32 secret of at least 16 bytes.
    TotpEnrolmentMalformed
  | -- | Written by a later format, such as @v2:...@.
    TotpEnrolmentUnknownVersion
  | -- | Not @SHA1@, @SHA256@, or @SHA512@.
    TotpEnrolmentUnsupportedAlgorithm
  | -- | The digits or the period are outside the limits of 'validateTotpConfig'.
    TotpEnrolmentOutOfRange
  deriving stock (Eq, Show)

-- | A fixed message for each error, which is safe to log.
renderTotpEnrolmentError :: TotpEnrolmentError -> Text
renderTotpEnrolmentError = \case
  TotpEnrolmentMalformed -> "The stored TOTP enrolment is malformed"
  TotpEnrolmentUnknownVersion ->
    "The stored TOTP enrolment has a version that this release does not support"
  TotpEnrolmentUnsupportedAlgorithm -> "The stored TOTP enrolment names an unsupported algorithm"
  TotpEnrolmentOutOfRange ->
    "The stored TOTP enrolment has a digit count or a period that is out of range"

{- | Reads the exact text that 'totpEnrolmentToText' writes. A Base32 secret alone, as
earlier applications stored it, is read with 'legacyTotpConfig'.

A secret alone does not show which settings it belongs to. If your application used
another algorithm, digits, or period for it, this function cannot detect that, and the
user's codes would fail. Read such a secret with 'totpSecretFromBase32' and
'mkTotpEnrolment' instead. Raw secret bytes are not text: read them with 'mkTotpSecret'.
-}
totpEnrolmentFromText :: Text -> Either TotpEnrolmentError TotpEnrolment
totpEnrolmentFromText stored =
  case T.splitOn ":" stored of
    [secretText] -> TotpEnrolment legacyTotpConfig <$> readSecret secretText
    ["v1", algorithmText, digitsText, periodText, secretText] -> do
      algorithm <-
        maybe (Left TotpEnrolmentUnsupportedAlgorithm) Right $
          find ((== algorithmText) . totpAlgorithmName) [minBound .. maxBound]
      digits <- readNumber digitsText
      periodSeconds <- readNumber periodText
      secret <- readSecret secretText
      enrolment <-
        first (const TotpEnrolmentOutOfRange) $
          mkTotpEnrolment legacyTotpConfig {algorithm, digits, periodSeconds} secret
      -- The readers accept other spellings of the same value, such as lowercase Base32.
      if totpEnrolmentToText enrolment == stored
        then Right enrolment
        else Left TotpEnrolmentMalformed
    (version : _)
      | Just number <- T.stripPrefix "v" version
      , isDecimal number
      , number /= "1" ->
          Left TotpEnrolmentUnknownVersion
    _ -> Left TotpEnrolmentMalformed
  where
    isDecimal text = not (T.null text) && T.all (\c -> isAscii c && isDigit c) text
    readSecret = first (const TotpEnrolmentMalformed) . totpSecretFromBase32
    -- Every number with more than four digits is out of range. Converting it could overflow.
    readNumber text
      | not (isDecimal text) || (T.length text > 1 && T.isPrefixOf "0" text) =
          Left TotpEnrolmentMalformed
      | T.length text > 4 = Left TotpEnrolmentOutOfRange
      | otherwise = Right (T.foldl' (\acc c -> acc * 10 + digitToInt c) 0 text)

{- | Checks a sign-in code with the recorded algorithm, digits, and period only. The first
argument is the number of skew steps, usually @defaultTotpConfig.skewSteps@. Otherwise
this is the same as 'verifyTotpAt'.
-}
verifyTotpEnrolmentAt ::
  Int ->
  TotpEnrolment ->
  UTCTime ->
  Maybe TotpTimeStep ->
  Text ->
  Either TotpError TotpTimeStep
verifyTotpEnrolmentAt skew enrolment =
  verifyTotpAt enrolment.enrolmentConfig {skewSteps = skew} enrolment.enrolmentSecret

{- | Checks the first code of a new enrolment. Gives the enrolment to store, and the time
step to store as the last accepted step, so that the code cannot also sign in with any of
the steps that were checked here. Use up the pending offer and save both in one transaction.

Some authenticator apps ignore the algorithm in the QR code and use HMAC-SHA1. When the
offered algorithm is another one, the code is therefore also checked with HMAC-SHA1, and
the result records the algorithm that matched. Store the result and not the offer. A code
that fits both algorithms does not show which one the app uses, so it gives
'TotpInvalidCode', and the user needs to enter a later code. Other digits or periods are
not tried.

With one skew step, up to six different codes are accepted, compared with up to three for
one algorithm.
Limit the attempts for each user. Use this only to enrol, and 'verifyTotpEnrolmentAt' to
sign in.
-}
confirmTotpEnrolmentAt ::
  Int ->
  TotpEnrolment ->
  UTCTime ->
  Text ->
  Either TotpError (TotpEnrolment, TotpTimeStep)
confirmTotpEnrolmentAt skew offered now code
  | offered.enrolmentConfig.algorithm == TotpSha1 = attempt offered
  | otherwise =
      case (attempt offered, attempt withSha1) of
        (Right _, Right _) -> Left TotpInvalidCode
        (Left TotpInvalidCode, sha1Result) -> sha1Result
        (offeredResult, _) -> offeredResult
  where
    withSha1 = offered {enrolmentConfig = offered.enrolmentConfig {algorithm = TotpSha1}}
    attempt enrolment = (enrolment,) <$> verifyTotpEnrolmentAt skew enrolment now Nothing code

{- | Single-use TOTP recovery code wrapper (formatted as @XXXX-XXXX-XXXX-XXXX@
with 80 bits of CSPRNG entropy). Redacted in 'Show' and forbidden in 'ToJSON'
and 'HasContract' at compile time.
-}
newtype RecoveryCode = RecoveryCode {unRecoveryCode :: Secret Text}

instance Eq RecoveryCode where
  RecoveryCode a == RecoveryCode b =
    constEq
      (TE.encodeUtf8 (normalizeRecoveryCode (exposeSecret a)))
      (TE.encodeUtf8 (normalizeRecoveryCode (exposeSecret b)))

instance Show RecoveryCode where
  showsPrec _ _ = showString "<REDACTED:RecoveryCode>"

instance
  TypeError
    ( 'Text "RecoveryCode values cannot be serialized via ToJSON."
        ':$$: 'Text
                "Only display plaintext recovery codes once during explicit 2FA enrollment, and store TokenHash digests."
    ) =>
  ToJSON RecoveryCode
  where
  toJSON = error "unreachable: ToJSON RecoveryCode is rejected at compile time"

instance
  {-# OVERLAPPING #-}
  TypeError
    ( 'Text
        "RecoveryCode values cannot be used in a Haskavel contract (`HasContract RecoveryCode` is forbidden)."
        ':$$: 'Text
                "Do not embed RecoveryCode values directly in shared contracts; persist TokenHash values instead."
    ) =>
  HasContract RecoveryCode
  where
  contract = error "unreachable: HasContract RecoveryCode is rejected at compile time"

-- | Expose a newly generated recovery code for one-time user display at enrollment.
exposeRecoveryCode :: RecoveryCode -> Text
exposeRecoveryCode code = exposeSecret code.unRecoveryCode

-- | Normalize recovery code text by stripping whitespace and hyphens and uppercasing ASCII letters.
normalizeRecoveryCode :: Text -> Text
normalizeRecoveryCode =
  T.map toUpper . T.filter (\c -> not (isSpace c) && c /= '-')

-- | Construct a 'RecoveryCode' from non-empty alphanumeric text.
mkRecoveryCode :: Text -> Either TotpError RecoveryCode
mkRecoveryCode raw =
  let norm = normalizeRecoveryCode raw
   in if T.length norm < 8 || not (T.all (\c -> isAscii c && isAlphaNum c) norm)
        then
          Left
            ( TotpInvalidRecoveryCode
                "Recovery code must contain at least 8 ASCII alphanumeric characters"
            )
        else Right (RecoveryCode (mkSecret (T.strip raw)))

hashNormalizedRecoveryCode :: Text -> TokenHash
hashNormalizedRecoveryCode normalized =
  hashTokenSha256 (recoveryCodeHashPrefix <> normalized)

{- | Hash a 'RecoveryCode' into a domain-separated SHA-256 'TokenHash' suitable
for database persistence alongside user 2FA metadata.
-}
hashRecoveryCode :: RecoveryCode -> TokenHash
hashRecoveryCode = hashNormalizedRecoveryCode . normalizeRecoveryCode . exposeRecoveryCode

{- | Generate @count@ (1 to 32) fresh single-use recovery codes paired with
their SHA-256 'TokenHash' digests. Each code carries 80 bits of OS CSPRNG
entropy formatted as @XXXX-XXXX-XXXX-XXXX@ in the unambiguous RFC 4648 Base32
alphabet.
-}
generateRecoveryCodes :: Int -> IO (Either TotpError [(RecoveryCode, TokenHash)])
generateRecoveryCodes count
  | count < 1 || count > 32 =
      pure (Left (TotpInvalidRecoveryCode "Recovery code count must be between 1 and 32"))
  | otherwise = Right <$> traverse (const generateOne) [1 .. count]
  where
    generateOne = do
      rawBytes <- getRandomBytes recoveryCodeEntropyBytes :: IO ByteString
      let b32 = encodeBase32NoPad rawBytes
          formatted = T.intercalate "-" (T.chunksOf 4 b32)
          code = RecoveryCode (mkSecret formatted)
      pure (code, hashRecoveryCode code)

{- | Verify a user-submitted recovery code against a list of remaining unused
'TokenHash' digests in constant time across the entire list (no short-circuit).

When a match is found, returns @Just (matchedHash, remainingHashes)@ with the
consumed hash removed so the caller can persist the updated set or delete the
consumed row atomically.
-}
consumeRecoveryCode :: Text -> [TokenHash] -> Maybe (TokenHash, [TokenHash])
consumeRecoveryCode rawInput storedHashes =
  let normalized = normalizeRecoveryCode rawInput
   in if T.null normalized
        then Nothing
        else
          let candidate = hashNormalizedRecoveryCode normalized
              step (!found, !revRemaining) storedHash =
                let !matched = verifyTokenHash storedHash candidate
                 in case found of
                      Nothing | matched -> (Just storedHash, revRemaining)
                      _ -> (found, storedHash : revRemaining)
              (mFound, revRest) = foldl' step (Nothing, []) storedHashes
           in fmap (\matchedHash -> (matchedHash, reverse revRest)) mFound
