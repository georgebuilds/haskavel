module Haskavel.OAuth.IdTokenPolicySpec (spec) where

import Control.Concurrent.STM (atomically, modifyTVar', newTVarIO, readTVarIO)
import Crypto.Hash (Digest, HashAlgorithm, SHA256 (..), SHA384 (..), hash)
import Crypto.PubKey.ECC.ECDSA qualified as ECDSA
import Crypto.PubKey.ECC.Generate qualified as ECC
import Crypto.PubKey.ECC.Types (CurveName (..), Point (..), getCurveByName)
import Crypto.PubKey.RSA qualified as RSA
import Crypto.PubKey.RSA.PKCS15 qualified as RSA15
import Data.Aeson (Value (..), eitherDecode, encode, object, (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Pair)
import Data.ByteArray.Encoding (Base (Base64URLUnpadded), convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Either (isLeft)
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime (..), fromGregorian)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Haskavel.Config (ConfigError (..), ConfigSource (..), ConfigSourceKind (..))
import Haskavel.OAuth
import Network.HTTP.Client (defaultManagerSettings, newManager)
import Network.HTTP.Types (hContentType, status200)
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

-- | A provider key: its published JWK members and a function that signs with it.
data Signer = Signer
  { signerAlgorithm :: !Text
  , signerJwk :: ![Pair]
  , signerSign :: !(ByteString -> IO ByteString)
  }

base64Url :: ByteString -> Text
base64Url = TE.decodeUtf8 . convertToBase Base64URLUnpadded

integerBytes :: Int -> Integer -> ByteString
integerBytes size value =
  BS.pack [fromIntegral (value `div` (256 ^ i)) | i <- [size - 1, size - 2 .. 0]]

rsaSigner :: IO Signer
rsaSigner = do
  (publicKey, privateKey) <- RSA.generate 256 65537
  pure
    Signer
      { signerAlgorithm = "RS256"
      , signerJwk =
          [ "kty" .= ("RSA" :: Text)
          , "alg" .= ("RS256" :: Text)
          , "use" .= ("sig" :: Text)
          , "n" .= base64Url (integerBytes 256 publicKey.public_n)
          , "e" .= base64Url (integerBytes 3 publicKey.public_e)
          ]
      , signerSign = \message -> either (fail . show) pure (RSA15.signDigest Nothing privateKey (hash message :: Digest SHA256))
      }

ecSigner :: HashAlgorithm hash => Text -> Text -> CurveName -> Int -> hash -> IO Signer
ecSigner algorithm curve curveName size hashAlgorithm = do
  (publicKey, privateKey) <- ECC.generate (getCurveByName curveName)
  (x, y) <- case publicKey.public_q of
    Point x y -> pure (x, y)
    PointO -> fail "key generation returned the point at infinity"
  pure
    Signer
      { signerAlgorithm = algorithm
      , signerJwk =
          [ "kty" .= ("EC" :: Text)
          , "alg" .= algorithm
          , "use" .= ("sig" :: Text)
          , "crv" .= curve
          , "x" .= base64Url (integerBytes size x)
          , "y" .= base64Url (integerBytes size y)
          ]
      , signerSign = \message -> do
          ECDSA.Signature r s <- ECDSA.sign privateKey hashAlgorithm message
          pure (integerBytes size r <> integerBytes size s)
      }

p256Signer, p384Signer :: IO Signer
p256Signer = ecSigner "ES256" "P-256" SEC_p256r1 32 SHA256
p384Signer = ecSigner "ES384" "P-384" SEC_p384r1 48 SHA384

-- | The published JWK with a key ID. Later members replace earlier ones.
jwkWith :: Text -> Signer -> [Pair] -> Value
jwkWith keyId signer changes =
  Object (KeyMap.fromList (signer.signerJwk <> ["kid" .= keyId] <> changes))

jwksDocument :: [Value] -> Value
jwksDocument keys = object ["keys" .= keys]

decodeKeys :: [Value] -> IO JwkSet
decodeKeys = either fail pure . eitherDecode . encode . jwksDocument

now :: UTCTime
now = UTCTime (fromGregorian 2026 12 31) 0

-- | Signs a valid token. Extra header members are added as they are.
tokenWith :: Signer -> Text -> [Pair] -> IO Text
tokenWith signer keyId extraHeader = do
  let nowSeconds = floor (utcTimeToPOSIXSeconds now) :: Integer
      segment = base64Url . LBS.toStrict . encode . object
      input =
        segment (["alg" .= signer.signerAlgorithm, "kid" .= keyId] <> extraHeader)
          <> "."
          <> segment
            [ "iss" .= ("https://idp.example.test" :: Text)
            , "sub" .= ("subject-1" :: Text)
            , "aud" .= ("client-123" :: Text)
            , "exp" .= (nowSeconds + 300)
            , "iat" .= nowSeconds
            ]
  signature <- signer.signerSign (TE.encodeUtf8 input)
  pure (input <> "." <> base64Url signature)

environment :: [(Text, Text)]
environment =
  [ ("APP_BASE_URL", "https://app.example.test")
  , ("OAUTH_GITHUB_CLIENT_ID", "client-123")
  , ("OAUTH_GITHUB_CLIENT_SECRET", "secret")
  , ("OAUTH_GOOGLE_CLIENT_ID", "client-123")
  , ("OAUTH_GOOGLE_CLIENT_SECRET", "secret")
  , ("OAUTH_GOOGLE_ISSUER", "https://idp.example.test")
  , ("OAUTH_OIDC_CLIENT_ID", "client-123")
  , ("OAUTH_OIDC_CLIENT_SECRET", "secret")
  , ("OAUTH_OIDC_AUTH_URL", "https://idp.example.test/authorize")
  , ("OAUTH_OIDC_TOKEN_URL", "https://idp.example.test/token")
  , ("OAUTH_OIDC_JWKS_URL", "https://idp.example.test/jwks")
  , ("OAUTH_OIDC_ISSUER", "https://idp.example.test")
  ]

parseWith :: [(Text, Text)] -> Either [ConfigError] OAuthConfig
parseWith extra = parseOAuthConfig (ConfigSource (\key -> (SourceProcessEnv,) <$> Map.lookup key values))
  where
    values = Map.fromList (environment <> extra)

providerNamed :: Text -> [(Text, Text)] -> IO OAuthProviderConfig
providerNamed name extra = do
  config <- either (fail . show) pure (parseWith extra)
  maybe (fail "missing provider") pure (lookupOAuthProvider name config)

validate :: OAuthProviderConfig -> JwkSet -> Text -> Either OAuthProviderError Text
validate provider keys token =
  (.oidcSubject) <$> validateOidcIdTokenClaims provider Nothing now 60 keys token

spec :: Spec
spec = describe "ID token policy" $ do
  it "reads algorithm names exactly and cannot name unsigned or shared-secret algorithms" $ do
    for_ [rs256, es256, es384] $ \algorithm ->
      parseIdTokenAlgorithm (idTokenAlgorithmName algorithm) `shouldBe` Just algorithm
    for_ ["none", "HS256", "HS384", "HS512", "ES512", "PS256", "EdDSA", "es384", " ES384", ""] $ \name ->
      parseIdTokenAlgorithm name `shouldBe` Nothing
    show defaultIdTokenPolicy `shouldBe` "[RS256,ES256,ES384]"
    allowOnly (es384 :| [rs256, es384]) `shouldBe` allowOnly (rs256 :| [es384])

  it "keeps accepting RS256, ES256, and ES384 from providers without an allowlist" $ do
    signers <- sequence [rsaSigner, p256Signer, p384Signer]
    for_ ["google", "oidc"] $ \name ->
      for_ [[], [("OAUTH_GOOGLE_ID_TOKEN_ALGORITHMS", " "), ("OAUTH_OIDC_ID_TOKEN_ALGORITHMS", "")]] $ \extra -> do
        provider <- providerNamed name extra
        provider.idTokenPolicy `shouldBe` defaultIdTokenPolicy
        for_ signers $ \signer -> do
          keys <- decodeKeys [jwkWith "key-1" signer []]
          token <- tokenWith signer "key-1" []
          validate provider keys token `shouldBe` Right "subject-1"

  it "refuses a correctly signed token whose algorithm the provider's policy omits" $ do
    signers <- sequence [rsaSigner, p256Signer, p384Signer]
    for_ signers $ \signer -> do
      keys <- decodeKeys [jwkWith "key-1" signer []]
      token <- tokenWith signer "key-1" []
      for_ [rs256, es256, es384] $ \allowed -> do
        provider <- (\p -> p {idTokenPolicy = allowOnly (allowed :| [])}) <$> providerNamed "oidc" []
        let name = signer.signerAlgorithm
            refusal =
              Left
                (OAuthInvalidIdTokenClaims ("id_token algorithm is not allowed for this provider: " <> name))
        if name == idTokenAlgorithmName allowed
          then validate provider keys token `shouldBe` Right "subject-1"
          else do
            validate provider keys token `shouldBe` refusal
            -- The policy comes before key selection, so an unknown key does not change the answer.
            validate provider (JwkSet []) token `shouldBe` refusal

  it "reads a separate allowlist for each provider from the environment" $ do
    let extra =
          [ ("OAUTH_GOOGLE_ID_TOKEN_ALGORITHMS", "RS256")
          , ("OAUTH_OIDC_ID_TOKEN_ALGORITHMS", " ES384 , ES256 ")
          , ("OAUTH_OIDC_PROVIDER_NAME", "acme")
          ]
    google <- providerNamed "google" extra
    acme <- providerNamed "acme" extra
    google.idTokenPolicy `shouldBe` allowOnly (rs256 :| [])
    acme.idTokenPolicy `shouldBe` allowOnly (es256 :| [es384])
    show acme `shouldSatisfy` ("idTokenPolicy = [ES256,ES384]" `T.isInfixOf`) . T.pack

  it "stops at startup when an allowlist has an unknown name or an empty entry" $
    for_ ["OAUTH_GOOGLE_ID_TOKEN_ALGORITHMS", "OAUTH_OIDC_ID_TOKEN_ALGORITHMS"] $ \key ->
      for_ ["none", "HS256", "RS256,HS256", "es384", "ES384,", ",", "RS256 ES256", "ES512"] $ \value ->
        case parseWith [(key, value)] of
          Left [err] -> do
            err.errKey `shouldBe` key
            err.errExpected `shouldBe` "comma-separated list of RS256, ES256, ES384"
          other -> fail ("expected one error for " <> show value <> ", got " <> show other)

  it "refuses every crit header, including an empty list and null" $ do
    signer <- p384Signer
    provider <- providerNamed "oidc" []
    keys <- decodeKeys [jwkWith "key-1" signer []]
    let critical = [toCrit ([] :: [Text]), toCrit Null, toCrit ["exp" :: Text], toCrit ("exp" :: Text)]
        toCrit value = "crit" .= value
    for_ critical $ \crit -> do
      token <- tokenWith signer "key-1" [crit]
      validate provider keys token
        `shouldBe` Left (OAuthInvalidIdTokenClaims "Unsupported critical id_token header parameters")

  it "skips a wrongly typed key, keeps the others, and refuses tokens signed by the skipped key" $ do
    broken <- p384Signer
    healthy <- rsaSigner
    provider <- providerNamed "oidc" []
    brokenToken <- tokenWith broken "broken" []
    healthyToken <- tokenWith healthy "healthy" []
    let number = Number 1
        faults =
          [ jwkWith "broken" broken [member .= number]
          | member <- ["kid", "kty", "alg", "use", "crv", "x", "y", "n", "e"]
          ]
            <> [ jwkWith "broken" broken ["kty" .= Null]
               , jwkWith "broken" broken ["alg" .= ["ES384" :: Text]]
               , Null
               , String "broken"
               ]
    for_ faults $ \fault ->
      for_ [[fault, jwkWith "healthy" healthy []], [jwkWith "healthy" healthy [], fault]] $ \document -> do
        keys <- decodeKeys document
        length keys.unJwkSet `shouldBe` 1
        validate provider keys healthyToken `shouldBe` Right "subject-1"
        validate provider keys brokenToken `shouldBe` Left (OAuthUnknownIdTokenKey "broken")
    -- The document itself must still have the right shape.
    for_ [object [], object ["keys" .= ("none" :: Text)], object ["keys" .= Null], Array mempty] $ \document ->
      eitherDecode @JwkSet (encode document) `shouldSatisfy` isLeft

  it "signs in next to a broken key and refetches only once for a token that names it" $ do
    broken <- p384Signer
    healthy <- p384Signer
    tokens <- newTVarIO =<< tokenWith healthy "healthy" []
    fetches <- newTVarIO (0 :: Int)
    let keys = [jwkWith "broken" broken ["use" .= Number 1], jwkWith "healthy" healthy []]
        app request respond = do
          body <- case Wai.pathInfo request of
            ["jwks"] -> do
              atomically (modifyTVar' fetches (+ 1))
              pure (jwksDocument keys)
            _ -> do
              token <- readTVarIO tokens
              pure (object ["id_token" .= token])
          respond (Wai.responseLBS status200 [(hContentType, "application/json")] (encode body))
    manager <- newManager defaultManagerSettings
    Warp.testWithApplication (pure app) $ \port -> do
      let base = "http://127.0.0.1:" <> T.pack (show port)
          extra = [("OAUTH_OIDC_TOKEN_URL", base <> "/token"), ("OAUTH_OIDC_JWKS_URL", base <> "/jwks")]
      config <- either (fail . show) pure (parseWith extra)
      provider <- providerNamed "oidc" extra
      cache <- newJwksCache
      let signIn candidate =
            fmap (.oiSubject)
              <$> exchangeAuthorizationCode
                manager
                cache
                config
                candidate
                "code"
                (PkceVerifier "verifier")
                Nothing
                now
      signIn provider >>= (`shouldBe` Right "subject-1")
      readTVarIO fetches >>= (`shouldBe` 1)
      -- A policy refusal does not fetch the keys again.
      signIn provider {idTokenPolicy = allowOnly (rs256 :| [])} >>= (`shouldSatisfy` isLeft)
      readTVarIO fetches >>= (`shouldBe` 1)
      brokenToken <- tokenWith broken "broken" []
      atomically (modifyTVar' tokens (const brokenToken))
      signIn provider >>= (`shouldBe` Left (OAuthUnknownIdTokenKey "broken"))
      readTVarIO fetches >>= (`shouldBe` 2)
