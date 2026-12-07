module Haskavel.AuthTotpSpec (spec) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Either (isLeft)
import Data.Foldable (for_)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Haskavel.Auth.Tokens (TokenHash (..), hashTokenSha256)
import Haskavel.Auth.Totp (
  TotpAlgorithm (..),
  TotpConfig (..),
  TotpError (..),
  TotpTimeStep (..),
  buildOtpAuthUri,
  consumeRecoveryCode,
  decodeBase32,
  defaultRecoveryCodeCount,
  defaultTotpConfig,
  encodeBase32NoPad,
  exposeRecoveryCode,
  exposeTotpSecretBytes,
  generateHotp,
  generateRecoveryCodes,
  generateTotpAt,
  generateTotpSecret,
  generateTotpSecretBytes,
  hashRecoveryCode,
  mkRecoveryCode,
  mkTotpSecret,
  normalizeRecoveryCode,
  totpSecretFromBase32,
  totpSecretToBase32,
  totpTimeStepAt,
  validateTotpConfig,
  verifyTotpAt,
 )
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldNotBe, shouldSatisfy)
import Test.Hspec.QuickCheck (prop)

mustRight :: Show e => Either e a -> a
mustRight = either (\e -> error ("Unexpected Left: " <> show e)) id

utcAt :: Integer -> UTCTime
utcAt secs = posixSecondsToUTCTime (fromIntegral secs)

spec :: Spec
spec = describe "Haskavel.Auth.Totp (RFC 6238, RFC 4226, RFC 4648, Recovery Codes)" $ do
  it "matches all 18 RFC 6238 Appendix B test vectors (SHA1, SHA256, SHA512)" $ do
    let sha1Secret = mustRight (mkTotpSecret "12345678901234567890")
        sha256Secret = mustRight (mkTotpSecret "12345678901234567890123456789012")
        sha512Secret =
          mustRight
            ( mkTotpSecret
                "1234567890123456789012345678901234567890123456789012345678901234"
            )
        cfg alg =
          TotpConfig
            { algorithm = alg
            , digits = 8
            , periodSeconds = 30
            , skewSteps = 0
            }
        vectors :: [(Integer, Text, Text, Text)]
        vectors =
          [ (59, "94287082", "46119246", "90693936")
          , (1111111109, "07081804", "68084774", "25091201")
          , (1111111111, "14050471", "67062674", "99943326")
          , (1234567890, "89005924", "91819424", "93441116")
          , (2000000000, "69279037", "90698825", "38618901")
          , (20000000000, "65353130", "77737706", "47863826")
          ]
    for_ vectors $ \(ts, expSha1, expSha256, expSha512) -> do
      let now = utcAt ts
      generateTotpAt (cfg TotpSha1) sha1Secret now `shouldBe` Right expSha1
      generateTotpAt (cfg TotpSha256) sha256Secret now `shouldBe` Right expSha256
      generateTotpAt (cfg TotpSha512) sha512Secret now `shouldBe` Right expSha512

  it "matches all 10 RFC 4226 Appendix D HOTP test vectors" $ do
    let secret = mustRight (mkTotpSecret "12345678901234567890")
        expected =
          [ (0, "755224")
          , (1, "287082")
          , (2, "359152")
          , (3, "969429")
          , (4, "338314")
          , (5, "254676")
          , (6, "287922")
          , (7, "162583")
          , (8, "399871")
          , (9, "520489")
          ]
    for_ expected $ \(counter, code) ->
      generateHotp defaultTotpConfig secret counter `shouldBe` Right code

  it "implements RFC 4648 Section 10 Base32 encoding and strict canonical decoding" $ do
    let vectors :: [(ByteString, Text, Text)]
        vectors =
          [ ("", "", "")
          , ("f", "MY", "MY======")
          , ("fo", "MZXQ", "MZXQ====")
          , ("foo", "MZXW6", "MZXW6===")
          , ("foob", "MZXW6YQ", "MZXW6YQ=")
          , ("fooba", "MZXW6YTB", "MZXW6YTB")
          , ("foobar", "MZXW6YTBOI", "MZXW6YTBOI======")
          ]
    for_ vectors $ \(raw, noPad, padded) -> do
      encodeBase32NoPad raw `shouldBe` noPad
      decodeBase32 noPad `shouldBe` Right raw
      decodeBase32 padded `shouldBe` Right raw
      decodeBase32 (T.toLower padded) `shouldBe` Right raw

    -- Rejects invalid characters, impossible payload lengths, bad padding, and non-zero trailing bits
    decodeBase32 "MZXW6018" `shouldSatisfy` isLeft
    decodeBase32 "M" `shouldSatisfy` isLeft
    decodeBase32 "MZX" `shouldSatisfy` isLeft
    decodeBase32 "MZXW6Y" `shouldSatisfy` isLeft
    decodeBase32 "MY==" `shouldSatisfy` isLeft
    decodeBase32 "M=YW6===" `shouldSatisfy` isLeft
    -- 'M' (01100) + 'Z' (11001) has non-zero trailing 2 bits (01)
    decodeBase32 "MZ" `shouldSatisfy` isLeft

  prop "round-trips arbitrary ByteStrings through RFC 4648 Base32" $ \(ws :: [Int]) ->
    let bs = BS.pack (map fromIntegral ws)
     in decodeBase32 (encodeBase32NoPad bs) == Right bs

  it "validates secrets, config bounds, Show redaction, and otpauth:// URIs" $ do
    mkTotpSecret "short-15-bytes!" `shouldBe` Left (TotpSecretTooShort 15)
    generateTotpSecretBytes 12 >>= (`shouldBe` Left (TotpSecretTooShort 12))

    validateTotpConfig defaultTotpConfig `shouldBe` Right ()
    validateTotpConfig (defaultTotpConfig {digits = 5}) `shouldSatisfy` isLeft
    validateTotpConfig (defaultTotpConfig {digits = 9}) `shouldSatisfy` isLeft
    validateTotpConfig (defaultTotpConfig {periodSeconds = 0}) `shouldSatisfy` isLeft
    validateTotpConfig (defaultTotpConfig {skewSteps = -1}) `shouldSatisfy` isLeft

    secret <- generateTotpSecret
    BS.length (exposeTotpSecretBytes secret) `shouldBe` 20
    show secret `shouldBe` "<REDACTED:TotpSecret>"

    -- Base32 secret round-trip with whitespace, hyphens, and lowercase
    let b32 = totpSecretToBase32 secret
        spaced = T.intercalate " - " (T.chunksOf 4 (T.toLower b32))
    totpSecretFromBase32 spaced `shouldBe` Right secret

    -- Standard otpauth:// URI formatting and RFC 3986 percent-encoding
    let knownSecret = mustRight (mkTotpSecret "12345678901234567890")
    buildOtpAuthUri defaultTotpConfig "Acme Corp" "alice+2fa@example.com" knownSecret
      `shouldBe` Right
        "otpauth://totp/Acme%20Corp:alice%2B2fa%40example.com?secret=GEZDGNBVGY3TQOJQGEZDGNBVGY3TQOJQ&issuer=Acme%20Corp&algorithm=SHA1&digits=6&period=30"

    let sha256Cfg = defaultTotpConfig {algorithm = TotpSha256, digits = 8, periodSeconds = 60}
    buildOtpAuthUri sha256Cfg "Haskavel" "user@example.com" knownSecret
      `shouldSatisfy` either
        (const False)
        (\uri -> "&algorithm=SHA256&digits=8&period=60" `T.isSuffixOf` uri)

    -- Rejects ':' and control characters in issuer / empty account
    buildOtpAuthUri defaultTotpConfig "Bad:Issuer" "alice@example.com" knownSecret
      `shouldSatisfy` isLeft
    buildOtpAuthUri defaultTotpConfig "" "alice@example.com" knownSecret
      `shouldSatisfy` isLeft
    buildOtpAuthUri defaultTotpConfig "Issuer\r\n" "alice@example.com" knownSecret
      `shouldSatisfy` isLeft
    buildOtpAuthUri defaultTotpConfig "Issuer" "   " knownSecret
      `shouldSatisfy` isLeft

  it "verifies TOTP codes within skew window and prevents exact and backwards replays" $ do
    let secret = mustRight (mkTotpSecret "12345678901234567890")
        tNow = utcAt 1700000010 -- step 56666667
        stepNow = mustRight (totpTimeStepAt defaultTotpConfig tNow)
        codePrev = mustRight (generateTotpAt defaultTotpConfig secret (utcAt (1700000010 - 30)))
        codeCurr = mustRight (generateTotpAt defaultTotpConfig secret tNow)
        codeNext = mustRight (generateTotpAt defaultTotpConfig secret (utcAt (1700000010 + 30)))
        codeTooOld = mustRight (generateTotpAt defaultTotpConfig secret (utcAt (1700000010 - 60)))
        codeTooNew = mustRight (generateTotpAt defaultTotpConfig secret (utcAt (1700000010 + 60)))

    stepNow `shouldBe` TotpTimeStep 56666667

    -- Accepts current, -1, and +1 steps with exact matched step returned
    verifyTotpAt defaultTotpConfig secret tNow Nothing codeCurr `shouldBe` Right stepNow
    verifyTotpAt defaultTotpConfig secret tNow Nothing (T.take 3 codeCurr <> " " <> T.drop 3 codeCurr)
      `shouldBe` Right stepNow
    verifyTotpAt defaultTotpConfig secret tNow Nothing codePrev
      `shouldBe` Right (TotpTimeStep (stepNow.unTotpTimeStep - 1))
    verifyTotpAt defaultTotpConfig secret tNow Nothing codeNext
      `shouldBe` Right (TotpTimeStep (stepNow.unTotpTimeStep + 1))

    -- Rejects codes outside skew window and malformed inputs
    verifyTotpAt defaultTotpConfig secret tNow Nothing codeTooOld `shouldBe` Left TotpInvalidCode
    verifyTotpAt defaultTotpConfig secret tNow Nothing codeTooNew `shouldBe` Left TotpInvalidCode
    verifyTotpAt defaultTotpConfig secret tNow Nothing "12345" `shouldBe` Left TotpInvalidCode
    verifyTotpAt defaultTotpConfig secret tNow Nothing "abcdef" `shouldBe` Left TotpInvalidCode
    verifyTotpAt defaultTotpConfig secret (utcAt (-5)) Nothing codeCurr `shouldSatisfy` isLeft

    -- Replay prevention: exact step and older step are rejected once stepNow is persisted
    verifyTotpAt defaultTotpConfig secret tNow (Just stepNow) codeCurr
      `shouldBe` Left (TotpCodeReplayed stepNow)
    verifyTotpAt defaultTotpConfig secret tNow (Just stepNow) codePrev
      `shouldBe` Left (TotpCodeReplayed (TotpTimeStep (stepNow.unTotpTimeStep - 1)))
    -- Next step strictly greater than stepNow succeeds
    verifyTotpAt defaultTotpConfig secret tNow (Just stepNow) codeNext
      `shouldBe` Right (TotpTimeStep (stepNow.unTotpTimeStep + 1))

  it "generates and consumes single-use hashed recovery codes via Haskavel.Auth.Tokens" $ do
    generateRecoveryCodes 0 >>= (`shouldSatisfy` isLeft)
    generateRecoveryCodes 33 >>= (`shouldSatisfy` isLeft)
    mkRecoveryCode "short" `shouldSatisfy` isLeft

    pairs <- mustRight <$> generateRecoveryCodes defaultRecoveryCodeCount
    length pairs `shouldBe` 10
    let codes = map fst pairs
        hashes = map snd pairs

    -- All generated codes and SHA-256 hashes are distinct and formatted XXXX-XXXX-XXXX-XXXX
    Set.size (Set.fromList (map exposeRecoveryCode codes)) `shouldBe` 10
    Set.size (Set.fromList hashes) `shouldBe` 10
    for_ pairs $ \(code, h) -> do
      show code `shouldBe` "<REDACTED:RecoveryCode>"
      T.length (exposeRecoveryCode code) `shouldBe` 19
      length (T.splitOn "-" (exposeRecoveryCode code)) `shouldBe` 4
      T.length h.unTokenHash `shouldBe` 64
      -- Domain separation from raw TokenHash
      hashRecoveryCode code `shouldNotBe` hashTokenSha256 (exposeRecoveryCode code)

    case pairs of
      ((firstCode, firstHash) : (secondCode, secondHash) : _) -> do
        -- Matches case-insensitively without hyphens or with extra spaces
        let messyInput = "  " <> T.toLower (normalizeRecoveryCode (exposeRecoveryCode firstCode)) <> "  "
        case consumeRecoveryCode messyInput hashes of
          Nothing -> expectationFailure "Expected recovery code to match"
          Just (matchedHash, remaining) -> do
            matchedHash `shouldBe` firstHash
            length remaining `shouldBe` 9
            (firstHash `elem` remaining) `shouldBe` False
            (secondHash `elem` remaining) `shouldBe` True

            -- Replaying the consumed recovery code fails
            consumeRecoveryCode (exposeRecoveryCode firstCode) remaining `shouldBe` Nothing

            -- Remaining unused codes still verify cleanly
            case consumeRecoveryCode (exposeRecoveryCode secondCode) remaining of
              Nothing -> expectationFailure "Expected second unused recovery code to match"
              Just (matched2, remaining2) -> do
                matched2 `shouldBe` secondHash
                length remaining2 `shouldBe` 8

        -- Unknown or empty code returns Nothing
        consumeRecoveryCode "" hashes `shouldBe` Nothing
        consumeRecoveryCode "AAAA-BBBB-CCCC-DDDD" hashes `shouldBe` Nothing
      _ -> expectationFailure "Expected at least 2 recovery codes"
