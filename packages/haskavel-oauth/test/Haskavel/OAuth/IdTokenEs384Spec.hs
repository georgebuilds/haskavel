module Haskavel.OAuth.IdTokenEs384Spec (spec) where

import Control.Monad (unless)
import Crypto.Hash (SHA384 (..))
import Crypto.PubKey.ECC.ECDSA qualified as ECDSA
import Crypto.PubKey.ECC.Generate qualified as ECC
import Crypto.PubKey.ECC.Types (CurveName (..), Point (..), getCurveByName)
import Data.Aeson (
  FromJSON (..),
  Value,
  eitherDecodeFileStrict',
  encode,
  object,
  withObject,
  (.:),
  (.=),
 )
import Data.ByteArray.Encoding (Base (Base16, Base64URLUnpadded), convertFromBase, convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Either (isRight)
import Data.Foldable (for_)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime (..), fromGregorian)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Haskavel.Config.Secret (mkSecret)
import Haskavel.OAuth (
  Jwk (..),
  JwkSet (..),
  OAuthProviderConfig (..),
  OAuthProviderError (..),
  OAuthProviderKind (..),
  OAuthResponseMode (..),
  OidcIdTokenClaims (..),
  defaultIdTokenPolicy,
  validateOidcIdTokenClaims,
 )
import Haskavel.OAuth.JwsEcdsa (JwsEcdsa (..), verifyJwsEcdsa)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

-- | One published case: test ID, message, signature, and expected result.
data Vector = Vector !Int !ByteString !ByteString !Bool

data VectorGroup = VectorGroup
  { groupX :: !ByteString
  , groupY :: !ByteString
  , groupTests :: ![Vector]
  }

data VectorFile = VectorFile
  { fileCount :: !Int
  , fileGroups :: ![VectorGroup]
  }

instance FromJSON Vector where
  parseJSON raw = do
    (testId, message, signature, result) <- parseJSON raw
    valid <- case result :: Text of
      "valid" -> pure True
      "invalid" -> pure False
      other -> fail ("unexpected result " <> T.unpack other)
    Vector testId <$> decoded Base16 message <*> decoded Base16 signature <*> pure valid

instance FromJSON VectorGroup where
  parseJSON = withObject "VectorGroup" $ \o ->
    VectorGroup
      <$> (o .: "x" >>= decoded Base64URLUnpadded)
      <*> (o .: "y" >>= decoded Base64URLUnpadded)
      <*> o .: "tests"

instance FromJSON VectorFile where
  parseJSON = withObject "VectorFile" $ \o ->
    VectorFile <$> o .: "numberOfTests" <*> o .: "groups"

decoded :: MonadFail m => Base -> Text -> m ByteString
decoded base = either fail pure . convertFromBase base . TE.encodeUtf8

base64Url :: ByteString -> Text
base64Url = TE.decodeUtf8 . convertToBase Base64URLUnpadded

-- | Big-endian encoding, left-padded with zeroes to the given size.
integerBytes :: Int -> Integer -> ByteString
integerBytes size value =
  BS.pack [fromIntegral (value `div` (256 ^ i)) | i <- [size - 1, size - 2 .. 0]]

now :: UTCTime
now = UTCTime (fromGregorian 2026 12 31) 0

provider :: OAuthProviderConfig
provider =
  OAuthProviderConfig
    { providerName = "oidc"
    , providerKind = OAuthProviderOidc
    , clientId = "client-123"
    , clientSecret = mkSecret "secret"
    , authorizationEndpoint = "https://idp.example.test/authorize"
    , tokenEndpoint = "https://idp.example.test/token"
    , userInfoEndpoint = Nothing
    , emailsEndpoint = Nothing
    , expectedIssuer = Just "https://idp.example.test"
    , jwksUri = Just "https://idp.example.test/jwks"
    , idTokenPolicy = defaultIdTokenPolicy
    , trustedAudiences = []
    , scopes = ["openid"]
    , responseMode = OAuthResponseModeQuery
    , allowInsecureHttpForLocalTest = False
    }

validate :: [Jwk] -> Text -> Either OAuthProviderError Text
validate keys token =
  (.oidcSubject) <$> validateOidcIdTokenClaims provider Nothing now 60 (JwkSet keys) token

claimsFor :: Text -> Value
claimsFor subject =
  object
    [ "iss" .= ("https://idp.example.test" :: Text)
    , "sub" .= subject
    , "aud" .= ("client-123" :: Text)
    , "exp" .= (nowSeconds + 300)
    , "iat" .= nowSeconds
    ]
  where
    nowSeconds = floor (utcTimeToPOSIXSeconds now) :: Integer

signingInputFor :: Text -> Text -> Text -> Text
signingInputFor algorithm keyId subject =
  segment (object ["alg" .= algorithm, "kid" .= keyId]) <> "." <> segment (claimsFor subject)
  where
    segment = base64Url . LBS.toStrict . encode

newKey :: CurveName -> IO (Jwk, ECDSA.PrivateKey)
newKey curveName = do
  (publicKey, privateKey) <- ECC.generate (getCurveByName curveName)
  let (crv, algorithm, size) = case curveName of
        SEC_p256r1 -> ("P-256", "ES256", 32)
        _ -> ("P-384", "ES384", 48)
  case publicKey.public_q of
    PointO -> fail "key generation returned the point at infinity"
    Point x y ->
      pure
        ( Jwk
            { jwkKeyId = Just "ec-key"
            , jwkKeyType = "EC"
            , jwkAlgorithm = Just algorithm
            , jwkUse = Just "sig"
            , jwkRsaModulus = Nothing
            , jwkRsaExponent = Nothing
            , jwkCurve = Just crv
            , jwkX = Just (base64Url (integerBytes size x))
            , jwkY = Just (base64Url (integerBytes size y))
            , jwkPublicKey = Nothing
            }
        , privateKey
        )

signWith384 :: ECDSA.PrivateKey -> Text -> IO (Integer, Integer)
signWith384 privateKey signingInput = do
  ECDSA.Signature r s <- ECDSA.sign privateKey SHA384 (TE.encodeUtf8 signingInput)
  pure (r, s)

-- | The ASN.1 DER form that JWS does not use.
derSignature :: Integer -> Integer -> ByteString
derSignature r s = BS.pack [0x30, fromIntegral (BS.length body)] <> body
  where
    body = derInteger r <> derInteger s
    derInteger n =
      let digits = BS.dropWhile (== 0) (integerBytes 48 n)
          content = if BS.head digits >= 0x80 then BS.cons 0 digits else digits
       in BS.pack [0x02, fromIntegral (BS.length content)] <> content

spec :: Spec
spec = describe "ES384 ID tokens" $ do
  it "agrees with all 280 Wycheproof P-384 / SHA-384 vectors" $ do
    file <-
      eitherDecodeFileStrict' @VectorFile "test/fixtures/es384_wycheproof.json" >>= either fail pure
    let cases = [(g, t) | g <- file.fileGroups, t <- g.groupTests]
    file.fileCount `shouldBe` 280
    length cases `shouldBe` 280
    for_ cases $ \(g, Vector testId message signature valid) ->
      unless (isRight (verifyJwsEcdsa JwsEs384 g.groupX g.groupY message signature) == valid) $
        expectationFailure ("Wycheproof tcId " <> show testId <> ": expected valid = " <> show valid)

  it "accepts a signed token whether or not the JWK declares alg and use" $ do
    (jwk, privateKey) <- newKey SEC_p384r1
    let input = signingInputFor "ES384" "ec-key" "subject-1"
    (r, s) <- signWith384 privateKey input
    let token = input <> "." <> base64Url (integerBytes 48 r <> integerBytes 48 s)
    validate [jwk] token `shouldBe` Right "subject-1"
    validate [jwk {jwkAlgorithm = Nothing, jwkUse = Nothing}] token `shouldBe` Right "subject-1"

  it "requires the token alg, key type, curve, key alg, and key ID to agree" $ do
    (jwk, privateKey) <- newKey SEC_p384r1
    (p256Jwk, _) <- newKey SEC_p256r1
    let input = signingInputFor "ES384" "ec-key" "subject-1"
    (r, s) <- signWith384 privateKey input
    let signature = base64Url (integerBytes 48 r <> integerBytes 48 s)
        token = input <> "." <> signature
        noKey = Left (OAuthUnknownIdTokenKey "ec-key")
    validate [p256Jwk] token `shouldBe` noKey
    validate [p256Jwk {jwkAlgorithm = Nothing}] token `shouldBe` noKey
    validate [jwk {jwkCurve = Just "P-256"}] token `shouldBe` noKey
    validate [jwk {jwkCurve = Nothing}] token `shouldBe` noKey
    validate [jwk {jwkKeyType = "RSA"}] token `shouldBe` noKey
    validate [jwk {jwkAlgorithm = Just "ES256"}] token `shouldBe` noKey
    validate [jwk {jwkUse = Just "enc"}] token `shouldBe` noKey
    validate [jwk {jwkKeyId = Just "other-key"}] token `shouldBe` noKey
    validate [] token `shouldBe` noKey
    -- A P-384 key cannot be used through another algorithm name.
    for_ ["ES256", "RS256"] $ \algorithm ->
      validate
        [jwk {jwkAlgorithm = Nothing}]
        (signingInputFor algorithm "ec-key" "subject-1" <> "." <> signature)
        `shouldBe` noKey
    -- Each header is signed with the P-384 key, so only the name is at fault.
    for_
      [ ("none", "Unsigned id_token algorithm is not allowed")
      , ("HS256", "Unsupported id_token algorithm: HS256")
      , ("HS384", "Unsupported id_token algorithm: HS384")
      , ("ES512", "Unsupported id_token algorithm: ES512")
      , ("es384", "Unsupported id_token algorithm: es384")
      ]
      $ \(algorithm, message) -> do
        let refusedInput = signingInputFor algorithm "ec-key" "subject-1"
        (refusedR, refusedS) <- signWith384 privateKey refusedInput
        let refusedSignature = base64Url (integerBytes 48 refusedR <> integerBytes 48 refusedS)
        validate [jwk {jwkAlgorithm = Nothing}] (refusedInput <> "." <> refusedSignature)
          `shouldBe` claimsError message
    -- A P-256 key relabelled as P-384 has coordinates of the wrong width.
    validate [p256Jwk {jwkCurve = Just "P-384", jwkAlgorithm = Just "ES384"}] token
      `shouldBe` claimsError "ES384 public key coordinates must be 48 bytes"

  it "refuses malformed encodings, invalid points, other keys, and changed payloads" $ do
    (jwk, privateKey) <- newKey SEC_p384r1
    (otherJwk, _) <- newKey SEC_p384r1
    let input = signingInputFor "ES384" "ec-key" "subject-1"
    (r, s) <- signWith384 privateKey input
    let rBytes = integerBytes 48 r
        sBytes = integerBytes 48 s
        raw = rBytes <> sBytes
        withSignature bytes = input <> "." <> base64Url bytes
        wrongLength = claimsError "ES384 signature must be 96 bytes"
        wrongSignature = claimsError "id_token signature is invalid"
    for_
      [ derSignature r s
      , BS.init raw
      , BS.snoc raw 0
      , BS.cons 0 rBytes <> BS.cons 0 sBytes
      , BS.take 64 raw
      ]
      $ \bytes -> validate [jwk] (withSignature bytes) `shouldBe` wrongLength
    validate [jwk] (withSignature (sBytes <> rBytes)) `shouldBe` wrongSignature
    validate [jwk] (withSignature (BS.replicate 96 0)) `shouldBe` wrongSignature
    validate [otherJwk] (withSignature raw) `shouldBe` wrongSignature
    validate [jwk] (signingInputFor "ES384" "ec-key" "subject-2" <> "." <> base64Url raw)
      `shouldBe` wrongSignature
    validate [jwk {jwkY = otherJwk.jwkY}] (withSignature raw)
      `shouldBe` claimsError "ES384 public key point is invalid"
    validate
      [jwk {jwkX = base64Url . BS.cons 0 <$> (jwk.jwkX >>= decoded Base64URLUnpadded)}]
      (withSignature raw)
      `shouldBe` claimsError "ES384 public key coordinates must be 48 bytes"
    validate [jwk {jwkY = Nothing}] (withSignature raw)
      `shouldBe` Left (OAuthUnknownIdTokenKey "ec-key")

  it "does not let an unusable P-384 key affect another key in the set" $ do
    (jwk, privateKey) <- newKey SEC_p384r1
    let input = signingInputFor "ES384" "ec-key" "subject-1"
        unusable = jwk {jwkKeyId = Just "broken-key", jwkX = Just "not base64url!", jwkY = Just ""}
    (r, s) <- signWith384 privateKey input
    validate [unusable, jwk] (input <> "." <> base64Url (integerBytes 48 r <> integerBytes 48 s))
      `shouldBe` Right "subject-1"
  where
    claimsError = Left . OAuthInvalidIdTokenClaims
