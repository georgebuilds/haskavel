module Haskavel.AuthTotpSpec (spec) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Either (isLeft)
import Data.Foldable (for_)
import Data.Int (Int64)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Haskavel.Auth.Tokens (TokenHash (..), hashTokenSha256)
import Haskavel.Auth.Totp (
  TotpAlgorithm (..),
  TotpConfig (..),
  TotpEnrolment,
  TotpEnrolmentError (..),
  TotpError (..),
  TotpSecret,
  TotpTimeStep (..),
  buildOtpAuthUri,
  confirmTotpEnrolmentAt,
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
  legacyTotpConfig,
  mkRecoveryCode,
  mkTotpEnrolment,
  mkTotpSecret,
  normalizeRecoveryCode,
  renderTotpEnrolmentError,
  totpEnrolmentConfig,
  totpEnrolmentFromText,
  totpEnrolmentSecret,
  totpEnrolmentToText,
  totpSecretFromBase32,
  totpSecretToBase32,
  totpTimeStepAt,
  validateTotpConfig,
  verifyTotpAt,
  verifyTotpEnrolmentAt,
 )
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldNotBe, shouldSatisfy)
import Test.Hspec.QuickCheck (prop)

mustRight :: Show e => Either e a -> a
mustRight = either (\e -> error ("Unexpected Left: " <> show e)) id

utcAt :: Integer -> UTCTime
utcAt secs = posixSecondsToUTCTime (fromIntegral secs)

stepTime :: Int64 -> UTCTime
stepTime step = utcAt (fromIntegral step * 30)

rfcSha1Secret :: TotpSecret
rfcSha1Secret = mustRight (mkTotpSecret "12345678901234567890")

rfcSha1Base32 :: Text
rfcSha1Base32 = "GEZDGNBVGY3TQOJQGEZDGNBVGY3TQOJQ"

sha256Config :: TotpConfig
sha256Config = defaultTotpConfig {algorithm = TotpSha256}

enrolmentWith :: TotpConfig -> TotpSecret -> TotpEnrolment
enrolmentWith config = mustRight . mkTotpEnrolment config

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

  it
    "gives the latest matching step when a code repeats in the window, and accepts the same codes as before"
    $
    -- Real codes of this secret that are the same in both steps.
    for_
      [ (TotpSha1, 153567, 153569, "468457")
      , (TotpSha1, 910737, 910738, "911617")
      , (TotpSha256, 172319, 172321, "387387")
      , (TotpSha256, 137690, 137691, "261994")
      ]
    $ \(alg, early, late, code) -> do
      let config = defaultTotpConfig {algorithm = alg}
          recorded = enrolmentWith config rfcSha1Secret
          verifyAt step lastStep = verifyTotpAt config rfcSha1Secret (stepTime step) lastStep code
      for_ [early, late] $ \step ->
        generateTotpAt config rfcSha1Secret (stepTime step) `shouldBe` Right code
      -- Both steps are in this window.
      verifyAt (late - 1) Nothing `shouldBe` Right (TotpTimeStep late)
      verifyAt (late - 1) (Just (TotpTimeStep (early - 1))) `shouldBe` Right (TotpTimeStep late)
      -- A step that an earlier release stored still blocks the code in this window.
      verifyAt (late - 1) (Just (TotpTimeStep early))
        `shouldBe` Left (TotpCodeReplayed (TotpTimeStep early))
      verifyAt (early + 1) (Just (TotpTimeStep early))
        `shouldBe` Left (TotpCodeReplayed (TotpTimeStep early))
      -- The stored step blocks the code in every later window.
      for_ [late - 1 .. late + 2] $ \step -> do
        verifyAt step (Just (TotpTimeStep late)) `shouldSatisfy` isLeft
        verifyTotpEnrolmentAt 1 recorded (stepTime step) (Just (TotpTimeStep late)) code
          `shouldSatisfy` isLeft
      -- Confirmation uses the same rule.
      confirmTotpEnrolmentAt 1 (enrolmentWith sha256Config rfcSha1Secret) (stepTime (late - 1)) code
        `shouldBe` Right (recorded, TotpTimeStep late)

  it "keeps the default and legacy configurations, which stored secrets depend on" $ do
    let frozen = TotpConfig {algorithm = TotpSha1, digits = 6, periodSeconds = 30, skewSteps = 1}
    defaultTotpConfig `shouldBe` frozen
    legacyTotpConfig `shouldBe` frozen

  it "verifies and confirms the RFC 6238 vectors after a round trip through the stored form"
    $ for_
      [ (TotpSha1, 20, ["94287082", "07081804", "14050471", "89005924", "69279037", "65353130"])
      , (TotpSha256, 32, ["46119246", "68084774", "67062674", "91819424", "90698825", "77737706"])
      , (TotpSha512, 64, ["90693936", "25091201", "99943326", "93441116", "38618901", "47863826"])
      ]
    $ \(alg, size, codes) -> do
      let secret = mustRight (mkTotpSecret (BS.take size (BS.concat (replicate 7 "1234567890"))))
          enrolment = enrolmentWith defaultTotpConfig {algorithm = alg, digits = 8} secret
          stored = mustRight (totpEnrolmentFromText (totpEnrolmentToText enrolment))
      stored `shouldBe` enrolment
      for_ (zip [59, 1111111109, 1111111111, 1234567890, 2000000000, 20000000000] codes) $ \(ts, code) -> do
        let step = TotpTimeStep (fromIntegral ts `div` 30)
        for_ [0, 1] $ \skew -> do
          verifyTotpEnrolmentAt skew stored (utcAt ts) Nothing code `shouldBe` Right step
          confirmTotpEnrolmentAt skew stored (utcAt ts) code `shouldBe` Right (stored, step)

  it "stores the algorithm, digits, and period, and reads a secret alone with the legacy settings" $ do
    for_
      [ (TotpSha1, 6, 30, "v1:SHA1:6:30:")
      , (TotpSha256, 8, 60, "v1:SHA256:8:60:")
      , (TotpSha512, 7, 1, "v1:SHA512:7:1:")
      , (TotpSha1, 6, 3600, "v1:SHA1:6:3600:")
      ]
      $ \(alg, count, period, prefix) -> do
        let config = TotpConfig {algorithm = alg, digits = count, periodSeconds = period, skewSteps = 1}
            enrolment = enrolmentWith config {skewSteps = 4} rfcSha1Secret
            stored = mustRight (totpEnrolmentFromText (prefix <> rfcSha1Base32))
        totpEnrolmentToText enrolment `shouldBe` prefix <> rfcSha1Base32
        stored `shouldBe` enrolment
        totpEnrolmentConfig stored `shouldBe` config
        totpEnrolmentSecret stored `shouldBe` rfcSha1Secret
        show stored `shouldSatisfy` not . T.isInfixOf "GEZD" . T.pack
    for_
      [ rfcSha1Base32
      , T.toLower rfcSha1Base32
      , T.unwords (T.chunksOf 4 rfcSha1Base32)
      , T.intercalate "-" (T.chunksOf 8 rfcSha1Base32)
      ]
      $ \stored -> totpEnrolmentFromText stored `shouldBe` Right (enrolmentWith legacyTotpConfig rfcSha1Secret)
    for_ [(5, 30), (9, 30), (6, 0), (6, 3601)] $ \(count, period) ->
      mkTotpEnrolment defaultTotpConfig {digits = count, periodSeconds = period} rfcSha1Secret
        `shouldSatisfy` isLeft
    mkTotpEnrolment defaultTotpConfig {skewSteps = 11} rfcSha1Secret `shouldSatisfy` isLeft

  it "refuses every other stored text, and does not repeat any of it in the error" $ do
    let b32 = rfcSha1Base32
        messages =
          map
            renderTotpEnrolmentError
            [ TotpEnrolmentMalformed
            , TotpEnrolmentUnknownVersion
            , TotpEnrolmentUnsupportedAlgorithm
            , TotpEnrolmentOutOfRange
            ]
    Set.size (Set.fromList messages) `shouldBe` 4
    for_
      [ ("", TotpEnrolmentMalformed)
      , (" - ", TotpEnrolmentMalformed)
      , ("0189", TotpEnrolmentMalformed)
      , ("GEZDGNBV", TotpEnrolmentMalformed)
      , (b32 <> ":", TotpEnrolmentMalformed)
      , (":" <> b32, TotpEnrolmentMalformed)
      , ("otpauth://totp/Acme:ada?secret=" <> b32, TotpEnrolmentMalformed)
      , ("v1", TotpEnrolmentMalformed)
      , ("v1:" <> b32, TotpEnrolmentMalformed)
      , ("v1:SHA1:6:30:", TotpEnrolmentMalformed)
      , ("v1:SHA1:6:30:GEZDGNBV", TotpEnrolmentMalformed)
      , ("v1:SHA1:6:30:" <> b32 <> ":", TotpEnrolmentMalformed)
      , ("v1:SHA1:6:30:" <> b32 <> "\n", TotpEnrolmentMalformed)
      , ("v1:SHA1:6:30:" <> T.toLower b32, TotpEnrolmentMalformed)
      , (" v1:SHA1:6:30:" <> b32, TotpEnrolmentMalformed)
      , ("v1:SHA1:06:30:" <> b32, TotpEnrolmentMalformed)
      , ("v1:SHA1:00006:30:" <> b32, TotpEnrolmentMalformed)
      , ("v1:SHA1:6:030:" <> b32, TotpEnrolmentMalformed)
      , ("v1:SHA1:6:00030:" <> b32, TotpEnrolmentMalformed)
      , ("v1:SHA1:00:30:" <> b32, TotpEnrolmentMalformed)
      , ("v1:SHA1:+6:30:" <> b32, TotpEnrolmentMalformed)
      , ("v1:SHA1:-6:30:" <> b32, TotpEnrolmentMalformed)
      , ("v1:SHA1:6: 30:" <> b32, TotpEnrolmentMalformed)
      , ("v1:SHA1:\1638:30:" <> b32, TotpEnrolmentMalformed)
      , ("v1:SHA1:six:30:" <> b32, TotpEnrolmentMalformed)
      , ("v1:SHA1::30:" <> b32, TotpEnrolmentMalformed)
      , ("V1:SHA1:6:30:" <> b32, TotpEnrolmentMalformed)
      , ("v:SHA1:6:30:" <> b32, TotpEnrolmentMalformed)
      , ("vx:SHA1:6:30:" <> b32, TotpEnrolmentMalformed)
      , ("v2:SHA1:6:30:" <> b32, TotpEnrolmentUnknownVersion)
      , ("v10:" <> b32, TotpEnrolmentUnknownVersion)
      , ("v1:MD5:6:30:" <> b32, TotpEnrolmentUnsupportedAlgorithm)
      , ("v1:sha1:6:30:" <> b32, TotpEnrolmentUnsupportedAlgorithm)
      , ("v1:SHA1:5:30:" <> b32, TotpEnrolmentOutOfRange)
      , ("v1:SHA1:9:30:" <> b32, TotpEnrolmentOutOfRange)
      , ("v1:SHA1:6:0:" <> b32, TotpEnrolmentOutOfRange)
      , ("v1:SHA1:6:3601:" <> b32, TotpEnrolmentOutOfRange)
      , -- 2 ^ 64 + 6, which is 6 after an overflow.
        ("v1:SHA1:18446744073709551622:30:" <> b32, TotpEnrolmentOutOfRange)
      ]
      $ \(stored, expected) -> case totpEnrolmentFromText stored of
        Right _ -> expectationFailure ("accepted " <> show stored)
        Left err -> do
          (stored, err) `shouldBe` (stored, expected)
          renderTotpEnrolmentError err `shouldSatisfy` not . T.isInfixOf "GEZD"

  it "records the algorithm that the first code proves, and refuses a code that fits both" $ do
    let now = utcAt 1234567890
        step = 41152263
        offer = enrolmentWith sha256Config rfcSha1Secret
        code alg offset =
          mustRight
            (generateTotpAt defaultTotpConfig {algorithm = alg} rfcSha1Secret (stepTime (step + offset)))
        confirm skew offered submitted =
          (\(t, used) -> ((totpEnrolmentConfig t).algorithm, used.unTotpTimeStep))
            <$> confirmTotpEnrolmentAt skew offered now submitted
    confirm 1 offer (code TotpSha256 0) `shouldBe` Right (TotpSha256, step)
    confirm 1 offer (code TotpSha1 0) `shouldBe` Right (TotpSha1, step)
    confirm 1 offer (code TotpSha1 (-1)) `shouldBe` Right (TotpSha1, step - 1)
    confirm 1 offer (code TotpSha1 2) `shouldBe` Left TotpInvalidCode
    confirm 2 offer (code TotpSha1 2) `shouldBe` Right (TotpSha1, step + 2)
    confirm 1 offer (code TotpSha512 0) `shouldBe` Left TotpInvalidCode
    confirm 1 offer "12345" `shouldBe` Left TotpInvalidCode
    confirm 11 offer (code TotpSha256 0) `shouldSatisfy` either (/= TotpInvalidCode) (const False)
    let sha1Offer = enrolmentWith defaultTotpConfig rfcSha1Secret
    confirm 1 sha1Offer (code TotpSha1 0) `shouldBe` Right (TotpSha1, step)
    confirm 1 sha1Offer (code TotpSha256 0) `shouldBe` Left TotpInvalidCode
    -- Real codes that fit both algorithms: in the same step, and two steps apart.
    for_ [(1759331, 1759331, "958889"), (1197990, 1197992, "907387")] $ \(sha256Step, sha1Step, shared) -> do
      generateTotpAt sha256Config rfcSha1Secret (stepTime sha256Step) `shouldBe` Right shared
      generateTotpAt defaultTotpConfig rfcSha1Secret (stepTime sha1Step) `shouldBe` Right shared
      confirmTotpEnrolmentAt 1 offer (stepTime ((sha256Step + sha1Step) `div` 2)) shared
        `shouldBe` Left TotpInvalidCode

  it "signs in with the recorded algorithm only, and not with the confirmation code again" $ do
    let now = utcAt 1234567890
        offer = enrolmentWith sha256Config rfcSha1Secret
        code alg seconds =
          mustRight
            (generateTotpAt defaultTotpConfig {algorithm = alg} rfcSha1Secret (utcAt (1234567890 + seconds)))
    for_ [(TotpSha256, TotpSha1), (TotpSha1, TotpSha256)] $ \(used, other) -> do
      let (confirmed, step) = mustRight (confirmTotpEnrolmentAt 1 offer now (code used 0))
          recorded = mustRight (totpEnrolmentFromText (totpEnrolmentToText confirmed))
          verify = verifyTotpEnrolmentAt 1 recorded now
      verify Nothing (code used 0) `shouldBe` Right step
      verify Nothing (code other 0) `shouldBe` Left TotpInvalidCode
      verify (Just step) (code used 0) `shouldBe` Left (TotpCodeReplayed step)
      verify (Just step) (code used (-30)) `shouldSatisfy` isLeft
      verify (Just step) (code used 30) `shouldBe` Right (TotpTimeStep (step.unTotpTimeStep + 1))
    -- A secret stored by an earlier release, and the skew that the server chooses.
    let old = mustRight (totpEnrolmentFromText rfcSha1Base32)
    for_ [-60, -30, 0, 30, 60] $ \seconds ->
      for_ [0, 1, 2] $ \skew ->
        verifyTotpEnrolmentAt skew old now Nothing (code TotpSha1 seconds)
          `shouldBe` verifyTotpAt defaultTotpConfig {skewSteps = skew} rfcSha1Secret now Nothing (code TotpSha1 seconds)
    -- The recorded digits and period are used.
    let slow = defaultTotpConfig {digits = 8, periodSeconds = 60}
    verifyTotpEnrolmentAt
      1
      (enrolmentWith slow rfcSha1Secret)
      now
      Nothing
      (mustRight (generateTotpAt slow rfcSha1Secret now))
      `shouldBe` Right (TotpTimeStep (1234567890 `div` 60))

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
