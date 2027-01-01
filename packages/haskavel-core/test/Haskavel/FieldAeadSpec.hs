module Haskavel.FieldAeadSpec (spec) where

import Control.Monad (forM_)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Either (isLeft)
import Data.List (isInfixOf)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Database.Persist (PersistValue (..), SqlType (..), fromPersistValue, toPersistValue)
import Database.Persist.Sql (sqlType)
import Haskavel.Auth.Totp (exposeTotpSecretBytes, generateTotpSecret, mkTotpSecret)
import Haskavel.Config.Secret (mkSecret)
import Haskavel.Crypto.FieldAead (
  EncryptedField,
  FieldAeadError (..),
  FieldAeadKeyEntry (..),
  activeFieldAeadKeyId,
  decryptFieldBytes,
  decryptFieldText,
  encryptFieldBytes,
  encryptFieldText,
  encryptedFieldEnvelope,
  encryptedFieldKeyId,
  fieldAadFromText,
  keyringKeyIds,
  minimumMasterKeyBytes,
  mkFieldAeadKeyId,
  mkFieldAeadKeyring,
  mkFieldAeadPurpose,
  needsReencrypt,
  noFieldAad,
  parseEncryptedField,
  reencryptField,
  reencryptFieldIfNeeded,
  renderFieldAeadError,
  singleKeyFieldAeadKeyring,
  unFieldAeadKeyId,
  unFieldAeadPurpose,
 )
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldNotBe, shouldSatisfy)
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck (ioProperty)

mustRight :: Show e => Either e a -> a
mustRight = either (\e -> error ("Unexpected Left: " <> show e)) id

spec :: Spec
spec = describe "Haskavel.Crypto.FieldAead" $ do
  let k1Id = mustRight (mkFieldAeadKeyId "k1-2026")
      k2Id = mustRight (mkFieldAeadKeyId "k2-2027")
      k1Mat = mkSecret "0123456789abcdef0123456789abcdef-key-one"
      k2Mat = mkSecret "fedcba9876543210fedcba9876543210-key-two"
      purposeTotp = mustRight (mkFieldAeadPurpose "totp.secret")
      purposeOAuth = mustRight (mkFieldAeadPurpose "oauth.pkce.code_verifier")
      ring1 = mustRight (singleKeyFieldAeadKeyring k1Id k1Mat)
      ring2WithPrev =
        mustRight
          ( mkFieldAeadKeyring
              FieldAeadKeyEntry {keyId = k2Id, keyMaterial = k2Mat}
              [FieldAeadKeyEntry {keyId = k1Id, keyMaterial = k1Mat}]
          )
      ring2Only = mustRight (singleKeyFieldAeadKeyring k2Id k2Mat)

  it "validates key IDs, purposes, key material length, and duplicate key IDs" $ do
    mkFieldAeadKeyId "" `shouldSatisfy` isLeft
    mkFieldAeadKeyId "bad.kid" `shouldSatisfy` isLeft
    mkFieldAeadKeyId "bad kid" `shouldSatisfy` isLeft
    mkFieldAeadKeyId (T.replicate 65 "a") `shouldSatisfy` isLeft
    unFieldAeadKeyId k1Id `shouldBe` "k1-2026"

    mkFieldAeadPurpose "" `shouldSatisfy` isLeft
    mkFieldAeadPurpose "has space" `shouldSatisfy` isLeft
    mkFieldAeadPurpose "has\nnewline" `shouldSatisfy` isLeft
    mkFieldAeadPurpose (T.replicate 129 "p") `shouldSatisfy` isLeft
    unFieldAeadPurpose purposeTotp `shouldBe` "totp.secret"

    minimumMasterKeyBytes `shouldBe` 32
    either
      Just
      (const Nothing)
      (singleKeyFieldAeadKeyring k1Id (mkSecret "too-short-31-bytes-012345678901"))
      `shouldBe` Just (FieldAeadWeakKeyMaterial 31)
    either
      Just
      (const Nothing)
      ( mkFieldAeadKeyring
          FieldAeadKeyEntry {keyId = k1Id, keyMaterial = k1Mat}
          [FieldAeadKeyEntry {keyId = k1Id, keyMaterial = k2Mat}]
      )
      `shouldBe` Just (FieldAeadDuplicateKeyId k1Id)

    activeFieldAeadKeyId ring2WithPrev `shouldBe` k2Id
    keyringKeyIds ring2WithPrev `shouldBe` [k2Id, k1Id]

  it "encrypts and decrypts text/bytes with unique nonces, empty plaintexts, and PersistField" $ do
    let aad = fieldAadFromText "account_totp:secret:42"
    enc1 <- mustRight <$> encryptFieldText ring1 purposeTotp aad "super-secret-seed-value"
    enc2 <- mustRight <$> encryptFieldText ring1 purposeTotp aad "super-secret-seed-value"

    enc1 `shouldNotBe` enc2
    encryptedFieldEnvelope enc1 `shouldNotBe` encryptedFieldEnvelope enc2
    encryptedFieldKeyId enc1 `shouldBe` Right k1Id
    decryptFieldText ring1 purposeTotp aad enc1 `shouldBe` Right "super-secret-seed-value"
    decryptFieldText ring1 purposeTotp aad enc2 `shouldBe` Right "super-secret-seed-value"

    -- Empty plaintext round-trips cleanly through 5-segment envelope
    emptyEnc <- mustRight <$> encryptFieldBytes ring1 purposeTotp noFieldAad BS.empty
    decryptFieldBytes ring1 purposeTotp noFieldAad emptyEnc `shouldBe` Right BS.empty

    -- Redacted Show on EncryptedField, KeyEntry, and Keyring
    show enc1 `shouldBe` "<REDACTED:EncryptedField>"
    let entryShow = show FieldAeadKeyEntry {keyId = k1Id, keyMaterial = k1Mat}
    entryShow `shouldSatisfy` ("<REDACTED>" `isInfixOf`)
    entryShow `shouldSatisfy` (not . ("0123456789abcdef" `isInfixOf`))
    let ringShow = show ring2WithPrev
    ringShow `shouldSatisfy` ("k2-2027" `isInfixOf`)
    ringShow `shouldSatisfy` (not . ("0123456789abcdef" `isInfixOf`))
    ringShow `shouldSatisfy` (not . ("fedcba9876543210" `isInfixOf`))

    -- PersistField & PersistFieldSql round-trip
    sqlType (Proxy :: Proxy EncryptedField) `shouldBe` SqlString
    case toPersistValue enc1 of
      PersistText rawEnv -> do
        rawEnv `shouldBe` encryptedFieldEnvelope enc1
        fromPersistValue (PersistText rawEnv) `shouldBe` Right enc1
      other -> expectationFailure ("Expected PersistText, got: " <> show other)
    fromPersistValue @EncryptedField (PersistInt64 42) `shouldSatisfy` isLeft
    fromPersistValue @EncryptedField (PersistText "not-an-envelope") `shouldSatisfy` isLeft

  it "decrypts stored envelopes written with crypton 2.3.3" $ do
    -- Written by 'encryptFieldBytes' built against crypton 2.3.3. Do not
    -- regenerate them: they stand for values that are already in databases.
    -- Each row is (plaintext length, caller AAD length, envelope). The
    -- authenticated header is 36 bytes longer than the caller AAD, so the rows
    -- cover whole and partial 16-byte blocks on both sides.
    let stored :: [(Int, Int, Text)]
        stored =
          [ (0, 0, "v1.k1-2026.FW0_y6QjIMnPO4v-..vT_I6i_DmqlGGa_DUHr_0Q")
          , (0, 12, "v1.k1-2026.Isp6FL-Cza4npaCh..hA9BEZQ5MeBzp7rfAFmtYg")
          , (1, 22, "v1.k1-2026.C5AvUUJMQeCMeXP5.mA.QWSI6aaeRzf7eH_k62xx4w")
          , (15, 80, "v1.k1-2026.RmrPIwht8FKvuxpe.OKnlBllPudeE-iLJXEuk.N3EaS6Ebhf_iSAaQnAoF0Q")
          , (16, 12, "v1.k1-2026.P1M79vmjUCG3eRW7.pGWjkwLA9aP8eOJ5aWK14w.UDAv9DvCnyf8JzaIaGTdAw")
          , (17, 22, "v1.k1-2026.zjN8TjvOHn51Ed6p.QvRtsaKZuVbRNN995k5BBFI.I-GY5AbuhB52oWUPwhXzYQ")
          ,
            ( 31
            , 0
            , "v1.k1-2026.TO9dtvoH1T4l-qXw.dvfdIOBMN79niPh212W-cuh7nFiDj0x0W6RWeL56Ig.kTD9W4ouyoF1F2cOnSd0PA"
            )
          ,
            ( 64
            , 12
            , "v1.k1-2026.tV6JKNYuLs2kWhjZ.CzgpqOn-kNgKIaezbMkx3AooRtqb6C4NP-06fv8ZmHm1EuNticJOHKXPKux2CG_bewx2HmbZmy6hJ-xajgjgpA.ZCz_a_BixFroSlItoU4mVg"
            )
          ,
            ( 100
            , 22
            , "v1.k1-2026.T5HxqiW1JnF1Vbjj.FLXsNR2P4dGhGVfkVQBhS-enYKbyeMWh7tTP9TJcAenq6OAJ0Ob80wTSbVluMYtfVbg8GbFBNtndQq-0Hy16QX5g5sTcJKhtgbm_U-tRZlUh_DyvSzSV-PDfeOBsL7N8OKvZlQ.fAwY_KOXayR3NIyjTFYkzQ"
            )
          ,
            ( 257
            , 80
            , "v1.k1-2026.XuyNuNwuQMejLg0g.iWQedl_yNfkvUKigDQXROQyTnhE2zAm5vVqmbCiTaFMi7jeIusABiuhqtqW4LkBQPMFBa1wKSKY88ZcMn7oEye1cb1-onAPHLqmx84obXh14fn7f2vZ8LRe__RC09Sn_3cwpaOGTOEBdlHFa72cfhSrUVVn1dCotH8LbZf2hLJdTjSNXqehvm-INJzq7bawIS1MJtLhr4DgheFIGG1jhMW4lfPlD1zH8MzxgB2Iex1s1uGSi0-uCTxt1baHe0AQuvgbFhwS8iv8xhlMByJAfPvY1O2ToZuzz8HugPPE970FJa9XWKGa-frJLLPMQw0J8x6scXl-KiScVtnEIMmOZ_Ag.UuphuIwppbIqUZqBi0x8ow"
            )
          ]
    forM_ stored $ \(plaintextLength, aadLength, envelope) -> do
      let aad = fieldAadFromText (T.replicate aadLength "a")
          plaintext = BS.pack (take plaintextLength (cycle [0 .. 255]))
          field = mustRight (parseEncryptedField envelope)
      decryptFieldBytes ring1 purposeTotp aad field `shouldBe` Right plaintext
      decryptFieldBytes ring1 purposeTotp (fieldAadFromText "another row") field
        `shouldBe` Left FieldAeadAuthenticationFailed

  it "enforces HKDF purpose isolation and caller AAD binding" $ do
    let aadRow42 = fieldAadFromText "account_totp:secret:42"
        aadRow99 = fieldAadFromText "account_totp:secret:99"
    enc <- mustRight <$> encryptFieldText ring1 purposeTotp aadRow42 "my-totp-seed"

    -- Cross-purpose decryption fails authentication
    decryptFieldText ring1 purposeOAuth aadRow42 enc `shouldBe` Left FieldAeadAuthenticationFailed

    -- Cross-row AAD swap fails authentication
    decryptFieldText ring1 purposeTotp aadRow99 enc `shouldBe` Left FieldAeadAuthenticationFailed
    decryptFieldText ring1 purposeTotp noFieldAad enc `shouldBe` Left FieldAeadAuthenticationFailed

  it "supports zero-downtime key rotation, needsReencrypt, and reencryptFieldIfNeeded" $ do
    let aad = fieldAadFromText "account:101"
    sealedV1 <- mustRight <$> encryptFieldText ring1 purposeTotp aad "rotatable-secret"
    needsReencrypt ring1 sealedV1 `shouldBe` False
    needsReencrypt ring2WithPrev sealedV1 `shouldBe` True

    -- Previous key still decrypts cleanly after rotating active key to k2
    decryptFieldText ring2WithPrev purposeTotp aad sealedV1 `shouldBe` Right "rotatable-secret"

    -- Conditional re-encryption upgrades to k2 and marks changed=True
    (changed1, sealedV2) <-
      mustRight <$> reencryptFieldIfNeeded ring2WithPrev purposeTotp aad sealedV1
    changed1 `shouldBe` True
    encryptedFieldKeyId sealedV2 `shouldBe` Right k2Id
    needsReencrypt ring2WithPrev sealedV2 `shouldBe` False

    -- Second conditional pass is a verified no-op
    (changed2, sealedV2Again) <-
      mustRight <$> reencryptFieldIfNeeded ring2WithPrev purposeTotp aad sealedV2
    changed2 `shouldBe` False
    sealedV2Again `shouldBe` sealedV2

    -- Unconditional reencryptField rotates IV even on active key
    sealedV2Fresh <- mustRight <$> reencryptField ring2WithPrev purposeTotp aad sealedV2
    sealedV2Fresh `shouldNotBe` sealedV2
    decryptFieldText ring2WithPrev purposeTotp aad sealedV2Fresh `shouldBe` Right "rotatable-secret"

    -- After retiring k1, k2 envelopes still decrypt while k1 envelopes report UnknownKeyId
    decryptFieldText ring2Only purposeTotp aad sealedV2 `shouldBe` Right "rotatable-secret"
    decryptFieldText ring2Only purposeTotp aad sealedV1 `shouldBe` Left (FieldAeadUnknownKeyId k1Id)

  it "rejects tampered envelopes, unsupported versions, malformed dimensions, and invalid UTF-8" $ do
    let aad = fieldAadFromText "tamper-check"
    enc <- mustRight <$> encryptFieldText ring1 purposeTotp aad "sensitive-payload"
    let parts = T.splitOn "." (encryptedFieldEnvelope enc)
    case parts of
      [ver, kidTxt, ivB64, ctB64, tagB64] -> do
        -- Unsupported version
        parseEncryptedField (T.intercalate "." ["v2", kidTxt, ivB64, ctB64, tagB64])
          `shouldBe` Left (FieldAeadUnsupportedVersion "v2")

        -- Tampered ciphertext fails GCM tag verification
        let flippedCt = flipFirstChar ctB64
            tamperedCtEnv = T.intercalate "." [ver, kidTxt, ivB64, flippedCt, tagB64]
        case parseEncryptedField tamperedCtEnv of
          Right tampered ->
            decryptFieldText ring1 purposeTotp aad tampered `shouldBe` Left FieldAeadAuthenticationFailed
          Left err ->
            -- Non-canonical trailing bits can also be rejected at parse time
            renderFieldAeadError err `shouldSatisfy` (not . T.null)

        -- Tampered tag fails GCM tag verification
        let flippedTag = flipFirstChar tagB64
            tamperedTagEnv = T.intercalate "." [ver, kidTxt, ivB64, ctB64, flippedTag]
        case parseEncryptedField tamperedTagEnv of
          Right tampered ->
            decryptFieldText ring1 purposeTotp aad tampered `shouldBe` Left FieldAeadAuthenticationFailed
          Left err -> renderFieldAeadError err `shouldSatisfy` (not . T.null)

        -- Swapping kid in envelope header to k2 fails authentication (bound in AAD + HKDF)
        let swappedKidEnv = T.intercalate "." [ver, unFieldAeadKeyId k2Id, ivB64, ctB64, tagB64]
            swappedKid = mustRight (parseEncryptedField swappedKidEnv)
        decryptFieldText ring2WithPrev purposeTotp aad swappedKid
          `shouldBe` Left FieldAeadAuthenticationFailed
      _ -> expectationFailure "Expected 5 envelope segments"

    -- Invalid UTF-8 bytes decrypt via decryptFieldBytes but fail decryptFieldText
    badUtf8Enc <-
      mustRight <$> encryptFieldBytes ring1 purposeTotp noFieldAad (BS.pack [0xff, 0xfe, 0x00])
    decryptFieldBytes ring1 purposeTotp noFieldAad badUtf8Enc
      `shouldBe` Right (BS.pack [0xff, 0xfe, 0x00])
    decryptFieldText ring1 purposeTotp noFieldAad badUtf8Enc `shouldBe` Left FieldAeadInvalidUtf8

  it "pairs with TotpSecret to seal and unseal 2FA seeds at rest" $ do
    totpSecret <- generateTotpSecret
    let aad = fieldAadFromText "account_totp:user-7"
    sealed <- mustRight <$> encryptFieldBytes ring1 purposeTotp aad (exposeTotpSecretBytes totpSecret)
    rawBytes <- either (fail . show) pure (decryptFieldBytes ring1 purposeTotp aad sealed)
    mkTotpSecret rawBytes `shouldBe` Right totpSecret

  prop "round-trips arbitrary byte payloads and caller AAD through AES-256-GCM" $
    \(rawPayload :: [Int]) (rawAad :: [Int]) -> ioProperty $ do
      let payload = BS.pack (map fromIntegral rawPayload) :: ByteString
          aad = fieldAadFromText (TE.decodeUtf8Lenient (BS.pack (map fromIntegral rawAad)))
      encRes <- encryptFieldBytes ring1 purposeTotp aad payload
      pure $
        case encRes of
          Left _ -> False
          Right sealed ->
            decryptFieldBytes ring1 purposeTotp aad sealed == Right payload
              && parseEncryptedField (encryptedFieldEnvelope sealed) == Right sealed
  where
    flipFirstChar :: Text -> Text
    flipFirstChar txt =
      case T.uncons txt of
        Nothing -> "A"
        Just (c, rest) -> T.cons (if c == 'A' then 'B' else 'A') rest
