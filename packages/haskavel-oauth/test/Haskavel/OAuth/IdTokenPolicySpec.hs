{-# LANGUAGE LambdaCase #-}

module Haskavel.OAuth.IdTokenPolicySpec (
  spec,

  -- * Shared with other specs
  Signer (..),
  StubProvider (..),
  base64Url,
  decodeKeys,
  integerBytes,
  json,
  jwkWith,
  jwksDocument,
  newRsaKey,
  p384Signer,
  providerNamed,
  rawObject,
  rsaSignerFor,
  signRaw,
  tokenClaiming,
  tokenWith,
  validate,
  withStubProvider,
) where

import Control.Concurrent (forkIO, killThread)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar)
import Control.Concurrent.STM (
  TVar,
  atomically,
  check,
  modifyTVar',
  newTVarIO,
  readTVar,
  readTVarIO,
  swapTVar,
  writeTVar,
 )
import Control.Monad (join, void)
import Crypto.Hash (Digest, HashAlgorithm, SHA256 (..), SHA384 (..), hash)
import Crypto.Number.Prime (generatePrime)
import Crypto.PubKey.ECC.ECDSA qualified as ECDSA
import Crypto.PubKey.ECC.Generate qualified as ECC
import Crypto.PubKey.ECC.Types (CurveName (..), Point (..), getCurveByName)
import Crypto.PubKey.RSA qualified as RSA
import Crypto.PubKey.RSA.PKCS15 qualified as PKCS15
import Crypto.PubKey.RSA.PSS qualified as PSS
import Data.Aeson (Value (..), encode, object, (.=))
import Data.Aeson.Key qualified as Key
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
import Data.Time (NominalDiffTime, UTCTime (..), addUTCTime, fromGregorian)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Data.Traversable (for)
import Data.Word (Word64)
import Haskavel.Config (ConfigError (..), ConfigSource (..), ConfigSourceKind (..))
import Haskavel.OAuth
import Haskavel.OAuth.JwsRsa (JwsRsa (..), jwsRsaName)
import Haskavel.Services (Clock (..))
import Network.HTTP.Client (
  ManagerSettings (..),
  Request (..),
  defaultManagerSettings,
  newManager,
 )
import Network.HTTP.Types (hContentType, status200)
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp
import System.Timeout (timeout)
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

-- | A new RSA key whose modulus has exactly this number of bits.
newRsaKey :: Int -> IO RSA.PrivateKey
newRsaKey bits = do
  p <- generatePrime (bits - bits `div` 2)
  q <- generatePrime (bits `div` 2)
  maybe (newRsaKey bits) (pure . snd) (RSA.generateWith (p, q) ((bits + 7) `div` 8) 65537)

rsaSigner, ps256Signer :: IO Signer
rsaSigner = rsaSignerFor JwsRs256 <$> newRsaKey 2048
ps256Signer = rsaSignerFor JwsPs256 <$> newRsaKey 2048

rsaSignerFor :: JwsRsa -> RSA.PrivateKey -> Signer
rsaSignerFor algorithm privateKey =
  Signer
    { signerAlgorithm = jwsRsaName algorithm
    , signerJwk =
        [ "kty" .= ("RSA" :: Text)
        , "alg" .= jwsRsaName algorithm
        , "use" .= ("sig" :: Text)
        , "n" .= base64Url (integerBytes publicKey.public_size publicKey.public_n)
        , "e" .= base64Url (integerBytes 3 publicKey.public_e)
        ]
    , signerSign = \message -> do
        let digest = hash message :: Digest SHA256
        signed <- case algorithm of
          JwsRs256 -> pure (PKCS15.signDigest Nothing privateKey digest)
          JwsPs256 -> PSS.signDigest Nothing (PSS.defaultPSSParams SHA256) privateKey digest
        either (fail . show) pure signed
    }
  where
    publicKey = privateKey.private_pub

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
decodeKeys = either (fail . T.unpack) pure . decodeJwkSet . json . jwksDocument

json :: Value -> ByteString
json = LBS.toStrict . encode

now :: UTCTime
now = UTCTime (fromGregorian 2026 12 31) 0

-- | Signs a valid token. Extra header members are added as they are.
tokenWith :: Signer -> Text -> [Pair] -> IO Text
tokenWith signer keyId extraHeader =
  signRaw signer (json (object (headerMembers signer keyId <> extraHeader))) (json (object claims))

-- | Signs a token with changed claims. Later members replace earlier ones.
tokenClaiming :: Signer -> [Pair] -> IO Text
tokenClaiming signer changes =
  signRaw signer (json (object (headerMembers signer "key-1"))) $
    json (Object (KeyMap.fromList (claims <> changes)))

headerMembers :: Signer -> Text -> [Pair]
headerMembers signer keyId = ["alg" .= signer.signerAlgorithm, "kid" .= keyId]

claims :: [Pair]
claims =
  [ "iss" .= ("https://idp.example.test" :: Text)
  , "sub" .= ("subject-1" :: Text)
  , "aud" .= ("client-123" :: Text)
  , "exp" .= (nowSeconds + 300)
  , "iat" .= nowSeconds
  ]
  where
    nowSeconds = floor (utcTimeToPOSIXSeconds now) :: Integer

-- | Signs header and payload bytes exactly as given.
signRaw :: Signer -> ByteString -> ByteString -> IO Text
signRaw signer header payload = do
  let input = base64Url header <> "." <> base64Url payload
  signature <- signer.signerSign (TE.encodeUtf8 input)
  pure (input <> "." <> base64Url signature)

-- | An object whose members keep their order, so that names can repeat.
rawObject :: [(ByteString, Value)] -> ByteString
rawObject members =
  "{" <> BS.intercalate "," ["\"" <> name <> "\":" <> json value | (name, value) <- members] <> "}"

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
    for_ [rs256, ps256, es256, es384, mlDsa44, mlDsa65, mlDsa87] $ \algorithm ->
      parseIdTokenAlgorithm (idTokenAlgorithmName algorithm) `shouldBe` Just algorithm
    for_
      [ "none"
      , "HS256"
      , "HS384"
      , "HS512"
      , "ES512"
      , "PS384"
      , "PS512"
      , "ps256"
      , "ML-DSA"
      , "ml-dsa-65"
      , "MLDSA65"
      , "ML-DSA-65-ES256"
      , "HashML-DSA-65"
      , "EdDSA"
      , "es384"
      , " ES384"
      , ""
      ]
      $ \name ->
        parseIdTokenAlgorithm name `shouldBe` Nothing
    show defaultIdTokenPolicy `shouldBe` "[RS256,ES256,ES384]"
    allowOnly (es384 :| [rs256, es384]) `shouldBe` allowOnly (rs256 :| [es384])

  it "keeps accepting RS256, ES256, and ES384 from providers without an allowlist" $ do
    signers <- sequence [rsaSigner, p256Signer, p384Signer]
    for_ ["google", "oidc"] $ \name ->
      do
        provider <- providerNamed name []
        provider.idTokenPolicy `shouldBe` defaultIdTokenPolicy
        for_ signers $ \signer -> do
          keys <- decodeKeys [jwkWith "key-1" signer []]
          token <- tokenWith signer "key-1" []
          validate provider keys token `shouldBe` Right "subject-1"

  it "refuses a correctly signed token whose algorithm the provider's policy omits" $ do
    signers <- sequence [rsaSigner, ps256Signer, p256Signer, p384Signer]
    for_ signers $ \signer -> do
      keys <- decodeKeys [jwkWith "key-1" signer []]
      token <- tokenWith signer "key-1" []
      for_ [rs256, ps256, es256, es384] $ \allowed -> do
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

  it "stops at startup when an allowlist is blank, repeats a name, or has an unknown or empty entry" $
    for_ ["OAUTH_GOOGLE_ID_TOKEN_ALGORITHMS", "OAUTH_OIDC_ID_TOKEN_ALGORITHMS"] $ \key ->
      for_
        [ ""
        , " "
        , "RS256, RS256"
        , "ES384,RS256,ES384"
        , "none"
        , "HS256"
        , "RS256,HS256"
        , "es384"
        , "ES384,"
        , ","
        , "RS256 ES256"
        , "ES512"
        ]
        $ \value ->
          case parseWith [(key, value)] of
            Left [err] -> do
              err.errKey `shouldBe` key
              err.errExpected
                `shouldBe` "comma-separated list of RS256, PS256, ES256, ES384, ML-DSA-44, ML-DSA-65, ML-DSA-87"
            other -> fail ("expected one error for " <> show value <> ", got " <> show other)

  it "accepts other audiences only when the provider's list contains every one of them" $ do
    signer <- p384Signer
    keys <- decodeKeys [jwkWith "key-1" signer []]
    let ours = "azp" .= ("client-123" :: Text)
        several names = "aud" .= (names :: [Text])
        untrusted slot =
          Left . OAuthInvalidIdTokenClaims $
            "id_token names an untrusted audience. If you trust every audience that this provider adds, list them in OAUTH_"
              <> slot
              <> "_TRUSTED_AUDIENCES or the trustedAudiences field"
        refusal = Left . OAuthInvalidIdTokenClaims
        needsAzp = refusal "Multi-audience id_token missing matching azp claim"
        missing = refusal "Audience claim does not contain client_id"
        accepted = Right "subject-1"
    for_ [("google", "GOOGLE"), ("oidc", "OIDC")] $ \(name, slot) -> do
      let trusting list = providerNamed name [("OAUTH_" <> slot <> "_TRUSTED_AUDIENCES", list) | list /= ""]
          attempt provider changes = validate provider keys <$> tokenClaiming signer changes
          expecting list cases = do
            provider <- trusting list
            for_ cases $ \(changes, expected) -> attempt provider changes >>= (`shouldBe` expected)
          -- These do not depend on the list.
          always =
            [ ([], accepted)
            , ([ours], accepted)
            , ([several ["client-123"]], accepted)
            , ([several ["client-123", "client-123"], ours], accepted)
            , (["azp" .= ("api" :: Text)], refusal "azp claim does not match client_id")
            , ([several ["api"], ours], missing)
            , (["aud" .= ("api" :: Text), ours], missing)
            , ([several ["client-123", "api"]], needsAzp)
            , ([several ["client-123", "api"], "azp" .= ("api" :: Text)], needsAzp)
            ]
      expecting "" $ always <> [([several ["client-123", "api"], ours], untrusted slot)]
      expecting " api , https://api.example.test/v1" $
        always
          <> [ ([several ["client-123", "api"], ours], accepted)
             , ([several ["https://api.example.test/v1", "api", "client-123"], ours], accepted)
             , ([several ["client-123", "api", "other"], ours], untrusted slot)
             , ([several ["client-123", "API"], ours], untrusted slot)
             , ([several ["client-123", " api"], ours], untrusted slot)
             ]

  it "stops at startup when a list of trusted audiences is blank, or has an empty or repeated entry" $ do
    for_ ["OAUTH_GOOGLE_TRUSTED_AUDIENCES", "OAUTH_OIDC_TRUSTED_AUDIENCES"] $ \key ->
      for_ ["", " ", ",", "api,", "api,,other", "api, api"] $ \value ->
        case parseWith [(key, value)] of
          Left [err] -> err.errKey `shouldBe` key
          other -> fail ("expected one error for " <> show value <> ", got " <> show other)
    for_ [("google", "OIDC"), ("oidc", "GOOGLE")] $ \(name, otherSlot) -> do
      provider <- providerNamed name [("OAUTH_" <> otherSlot <> "_TRUSTED_AUDIENCES", "api")]
      provider.trustedAudiences `shouldBe` []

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
    for_ ["{}", "{\"keys\":\"none\"}", "{\"keys\":null}", "[]", "{\"keys\":[]} x", "{"] $ \document ->
      decodeJwkSet document `shouldSatisfy` isLeft

  it "refuses duplicate members in the header and the payload, in either order" $ do
    signer <- p384Signer
    provider <- providerNamed "oidc" []
    keys <- decodeKeys [jwkWith "key-1" signer []]
    let header = [("alg", String "ES384"), ("kid", String "key-1")]
        payload = [(TE.encodeUtf8 (Key.toText name), value) | (name, value) <- claims]
        refusalNaming part name =
          Left
            ( OAuthInvalidIdTokenClaims
                ("Failed to decode id_token " <> part <> ": duplicate member \"" <> name <> "\"")
            )
    signRaw signer (rawObject header) (rawObject payload)
      >>= (`shouldBe` Right "subject-1") . validate provider keys
    for_
      [ ("alg", ("alg", String "RS256"))
      , ("alg", ("alg", String "ES384"))
      , ("kid", ("kid", Null))
      , ("kid", ("kid", String "other"))
      , -- The escaped name is the same member name.
        ("alg", ("\\u0061lg", String "none"))
      ]
      $ \(name, extra) -> for_ [header <> [extra], extra : header] $ \members -> do
        token <- signRaw signer (rawObject members) (rawObject payload)
        validate provider keys token `shouldBe` refusalNaming "header" name
    for_ [("sub", String "admin"), ("aud", String "client-123"), ("exp", Number 1)] $ \extra@(name, _) ->
      for_ [payload <> [extra], extra : payload] $ \members -> do
        token <- signRaw signer (rawObject header) (rawObject members)
        validate provider keys token `shouldBe` refusalNaming "JSON" (TE.decodeUtf8 name)

  it "skips a key with duplicate members and refuses a key set with duplicate members" $ do
    broken <- p384Signer
    healthy <- p256Signer
    provider <- providerNamed "oidc" []
    brokenToken <- tokenWith broken "broken" []
    healthyToken <- tokenWith healthy "healthy" []
    let members =
          [(TE.encodeUtf8 (Key.toText name), value) | (name, value) <- broken.signerJwk]
            <> [("kid", String "broken")]
        healthyKey = json (jwkWith "healthy" healthy [])
        keySet keys = "[" <> BS.intercalate "," keys <> "]"
    for_ [("use", String "enc"), ("use", String "sig"), ("kid", Null), ("x", String "AA")] $ \extra ->
      for_ [members <> [extra], extra : members] $ \key -> do
        decoded <-
          either (fail . T.unpack) pure $
            decodeJwkSet ("{\"keys\":" <> keySet [rawObject key, healthyKey] <> "}")
        validate provider decoded healthyToken `shouldBe` Right "subject-1"
        validate provider decoded brokenToken `shouldBe` Left (OAuthUnknownIdTokenKey "broken")
    let usable = keySet [healthyKey]
    for_ ["null", "[]", usable] $ \other ->
      for_ [(usable, other), (other, usable)] $ \(one, two) ->
        decodeJwkSet ("{\"keys\":" <> one <> ",\"keys\":" <> two <> "}")
          `shouldBe` Left "duplicate member \"keys\""

  it "skips a key whose key_ops is malformed, repeated, unrelated, or contradicts use" $ do
    signer <- p384Signer
    other <- rsaSigner
    provider <- providerNamed "oidc" []
    token <- tokenWith signer "key-1" []
    let attempt :: [Pair] -> IO (Either OAuthProviderError Text)
        attempt changes = do
          keys <- decodeKeys [jwkWith "key-1" signer changes, jwkWith "other" other []]
          pure (validate provider keys token)
        operations names = "key_ops" .= (names :: [Text])
    for_ [["verify"], ["sign", "verify"], ["verify", "https://example.test/op"]] $ \names ->
      attempt [operations names] >>= (`shouldBe` Right "subject-1")
    -- RFC 7517 only discourages unrelated operations when use is absent.
    let withoutUse = signer {signerJwk = filter ((/= "use") . fst) signer.signerJwk}
    mixed <- decodeKeys [jwkWith "key-1" withoutUse [operations ["verify", "encrypt"]]]
    validate provider mixed token `shouldBe` Right "subject-1"
    for_
      [ operations ["verify", "verify"]
      , operations ["verify", "encrypt"]
      , operations ["verify", "deriveBits"]
      , operations ["sign"]
      , operations []
      , "key_ops" .= ("verify" :: Text)
      , "key_ops" .= [Number 1]
      ]
      $ \change -> attempt [change] >>= (`shouldBe` Left (OAuthUnknownIdTokenKey "key-1"))

  it "tells an absent member from a null one, which removes a restriction if it is ignored" $ do
    signer <- p384Signer
    other <- rsaSigner
    provider <- providerNamed "oidc" []
    token <- tokenWith signer "key-1" []
    for_ ["alg", "use", "key_ops"] $ \member -> do
      let without = signer {signerJwk = filter ((/= member) . fst) signer.signerJwk}
      absent <- decodeKeys [jwkWith "key-1" without []]
      validate provider absent token `shouldBe` Right "subject-1"
      JwkSet remaining <- decodeKeys [jwkWith "key-1" signer [member .= Null], jwkWith "other" other []]
      map (.jwkKeyId) remaining `shouldBe` [Just "other"]
    decodeJwkSet (json (jwksDocument [jwkWith "key-1" signer ["kid" .= Null]])) `shouldSatisfy` isLeft

  it "refuses a key set in which no key could verify a signature, and says why" $ do
    rsa <- rsaSigner
    short <-
      pure
        rsa {signerJwk = ("n" .= base64Url (BS.replicate 128 255)) : filter ((/= "n") . fst) rsa.signerJwk}
    ec <- p384Signer
    p256 <- p256Signer
    let set keys = decodeJwkSet (json (jwksDocument keys))
        without member signer = signer {signerJwk = filter ((/= member) . fst) signer.signerJwk}
        cases =
          [ (object ["kty" .= ("RSA" :: Text), "use" .= ("enc" :: Text)], "kid")
          , (jwkWith "k" rsa ["use" .= ("enc" :: Text)], "use")
          , (jwkWith "k" rsa ["alg" .= ("PS384" :: Text)], "PS384")
          , (jwkWith "k" ec ["alg" .= ("ES256" :: Text)], "ES256")
          , (jwkWith "k" (without "n" rsa) [], "missing required n")
          , (jwkWith "k" short [], "at least 2048 bits")
          , (jwkWith "k" ec ["x" .= ("not base64url!" :: Text)], "base64url")
          , (jwkWith "k" ec ["y" .= base64Url (BS.replicate 48 1)], "point is invalid")
          , (jwkWith "k" ec ["crv" .= ("P-521" :: Text)], "P-521")
          , (object ["kty" .= ("OKP" :: Text), "kid" .= ("k" :: Text)], "OKP")
          ]
    for_ cases $ \(key, reason) -> do
      case set [key] of
        Left message -> do
          message `shouldSatisfy` T.isPrefixOf "the key set does not have a usable key; "
          message `shouldSatisfy` T.isInfixOf reason
        Right keys -> fail ("accepted " <> show keys)
      -- The same key does not disable a usable one.
      (length . (.unJwkSet) <$> set [key, jwkWith "good" p256 []]) `shouldBe` Right 1

  it "tries each usable key that has the key ID, the type, and the algorithm of the token" $ do
    provider <- providerNamed "oidc" []
    for_ [rsaSigner, p256Signer, p384Signer] $ \newSigner -> do
      signers <- sequence (replicate 3 newSigner)
      other <- newSigner
      keys <- decodeKeys [jwkWith "shared" signer [] | signer <- signers]
      for_ signers $ \signer -> do
        token <- tokenWith signer "shared" []
        validate provider keys token `shouldBe` Right "subject-1"
      forged <- tokenWith other "shared" []
      validate provider keys forged
        `shouldBe` invalidSignature " (tried 3 keys with this key ID)"
      -- A key with another ID is not tried.
      separate <-
        decodeKeys (jwkWith "other" other [] : [jwkWith "shared" signer [] | signer <- take 1 signers])
      validate provider separate forged `shouldBe` invalidSignature ""

  it "tries at most four keys, and counts only usable ones" $ do
    provider <- providerNamed "oidc" []
    signers <- sequence (replicate 5 p384Signer)
    rsa <- rsaSigner
    let shared = [jwkWith "shared" signer [] | signer <- signers]
        unusable = [jwkWith "shared" signer ["use" .= ("enc" :: Text)] | signer <- signers]
    tokens <- traverse (\signer -> tokenWith signer "shared" []) signers
    keys <- decodeKeys shared
    map (validate provider keys) tokens
      `shouldBe` replicate 4 (Right "subject-1")
        <> [invalidSignature " (tried the first 4 of 5 keys with this key ID)"]
    -- Skipped keys, and keys for another algorithm, do not use up the limit.
    mixed <- decodeKeys (unusable <> replicate 4 (jwkWith "shared" rsa []) <> drop 1 shared)
    map (validate provider mixed) (drop 1 tokens) `shouldBe` replicate 4 (Right "subject-1")
    -- A record that did not come from the decoder can have values that are not valid.
    let broken = [key {jwkX = Just "AA"} | key <- take 4 keys.unJwkSet]
        handBuilt = JwkSet (broken <> take 4 keys.unJwkSet)
        wrongSize = "ES384 public key coordinates must be 48 bytes"
    map (validate provider handBuilt) tokens
      `shouldBe` replicate 4 (Right "subject-1")
        <> [ invalidSignature
               (" (tried 4 keys with this key ID); another key with this key ID is not usable: " <> wrongSize)
           ]
    for_ (take 1 tokens) $ \token ->
      validate provider (JwkSet (take 1 broken)) token
        `shouldBe` Left (OAuthInvalidIdTokenClaims wrongSize)

  it "uses an RSA key for one algorithm only when keys share a key ID" $ do
    provider <- (\p -> p {idTokenPolicy = allowOnly (rs256 :| [ps256])}) <$> providerNamed "oidc" []
    private <- newRsaKey 2048
    good <- ps256Signer
    let reused = map (`rsaSignerFor` private) [JwsRs256, JwsPs256]
        document = [jwkWith "shared" signer [] | signer <- reused <> [good]]
    keys <- decodeKeys document
    tokenWith good "shared" [] >>= (`shouldBe` Right "subject-1") . validate provider keys
    reusedToken <- tokenWith (reused !! 1) "shared" []
    validate provider keys reusedToken
      `shouldBe` invalidSignature
        "; another key with this key ID is not usable: the RSA key is published for both RS256 and PS256"
    withoutGood <- decodeKeys (take 2 document)
    validate provider withoutGood reusedToken
      `shouldBe` Left
        ( OAuthInvalidTokenResponse
            "The provider's key shared is not usable: the RSA key is published for both RS256 and PS256"
        )

  it "signs in with keys that share a key ID, and does not ask for keys again when none fits" $ do
    signers@[one, two, skipped] <- sequence (replicate 3 p384Signer)
    let document =
          [ jwkWith "shared" one []
          , jwkWith "shared" two []
          , jwkWith "shared" skipped ["use" .= ("enc" :: Text)]
          ]
    withStubProvider (jwksDocument document) $ \stub -> do
      results <- for signers $ \signer -> do
        atomically . writeTVar stub.stubToken =<< tokenWith signer "shared" []
        stub.stubSignIn 20 id
      results
        `shouldBe` [ Right "subject-1"
                   , Right "subject-1"
                   , invalidSignature
                       " (tried 2 keys with this key ID); another key with this key ID is not usable: use \"enc\" is not supported"
                   ]
      readTVarIO stub.stubFetches >>= (`shouldBe` 1)

  it "checks the JWK alg of a key record that did not come from the decoder" $ do
    signer <- rsaSigner
    provider <- providerNamed "oidc" []
    token <- tokenWith signer "key-1" []
    JwkSet keys <- decodeKeys [jwkWith "key-1" signer []]
    for_ ["ES256", "PS256", "RS512"] $ \name ->
      validate provider (JwkSet [key {jwkAlgorithm = Just name} | key <- keys]) token
        `shouldBe` Left (OAuthUnknownIdTokenKey "key-1")

  it "checks the header and the policy before it fetches keys" $ do
    signer <- rsaSigner
    withStubProvider (object ["keys" .= Null]) $ \stub -> do
      atomically . writeTVar stub.stubToken =<< tokenWith signer "key-1" []
      result <- stub.stubSignIn 0 (\p -> p {idTokenPolicy = allowOnly (es384 :| [])})
      result
        `shouldBe` Left
          (OAuthInvalidIdTokenClaims "id_token algorithm is not allowed for this provider: RS256")
      atomically . writeTVar stub.stubToken =<< tokenWith signer "key-1" ["crit" .= ([] :: [Text])]
      stub.stubSignIn 0 id >>= (`shouldSatisfy` isLeft)
      readTVarIO stub.stubFetches >>= (`shouldBe` 0)

  it "reports a key set without a usable key instead of an unknown key" $ do
    signer <- rsaSigner
    for_ [[], [jwkWith "key-1" signer ["use" .= Number 1]]] $ \keys ->
      withStubProvider (jwksDocument keys) $ \stub -> do
        atomically . writeTVar stub.stubToken =<< tokenWith signer "key-1" []
        result <- stub.stubSignIn 0 id
        case result of
          Left (OAuthInvalidTokenResponse reason) ->
            reason `shouldSatisfy` T.isPrefixOf "Invalid JWKS: the key set does not have a usable key"
          other -> fail ("unexpected result: " <> show other)
        readTVarIO stub.stubFetches >>= (`shouldBe` 1)

  it "refreshes for a token that names a skipped key, and keeps the reason if that does not help" $ do
    broken <- p384Signer
    healthy <- p384Signer
    withStubProvider
      (jwksDocument [jwkWith "broken" broken ["use" .= Number 1], jwkWith "healthy" healthy []])
      $ \stub -> do
        healthyToken <- tokenWith healthy "healthy" []
        brokenToken <- tokenWith broken "broken" []
        let signInWith token seconds =
              atomically (writeTVar stub.stubToken token) >> stub.stubSignIn seconds id
            fetchesShouldBe expected = readTVarIO stub.stubFetches >>= (`shouldBe` expected)
            notUsable = \case
              Left (OAuthInvalidTokenResponse reason) -> "The provider's key broken is not usable: " `T.isPrefixOf` reason
              _ -> False
        signInWith healthyToken 0 >>= (`shouldBe` Right "subject-1")
        for_ [1, 2, 10] $ \seconds -> signInWith brokenToken seconds >>= (`shouldSatisfy` notUsable)
        fetchesShouldBe 2
        -- A refresh that fails does not hide the reason.
        atomically (writeTVar stub.stubKeys (jwksDocument []))
        signInWith brokenToken 11 >>= (`shouldSatisfy` notUsable)
        fetchesShouldBe 3
        -- The provider corrects the key under the same ID.
        atomically (writeTVar stub.stubKeys (jwksDocument [jwkWith "broken" broken []]))
        signInWith brokenToken 20 >>= (`shouldSatisfy` notUsable)
        signInWith brokenToken 21 >>= (`shouldBe` Right "subject-1")
        fetchesShouldBe 4

  it "refreshes for an unknown key at most once in ten seconds, and still follows a rotation" $ do
    old <- p384Signer
    new <- p384Signer
    withStubProvider (jwksDocument [jwkWith "old" old []]) $ \stub -> do
      let fetchesShouldBe expected = readTVarIO stub.stubFetches >>= (`shouldBe` expected)
          unknown = Left (OAuthUnknownIdTokenKey "new")
      -- A set that this callback fetched is not fetched again.
      atomically . writeTVar stub.stubToken =<< tokenWith new "new" []
      stub.stubSignIn 0 id >>= (`shouldBe` unknown)
      fetchesShouldBe 1
      for_ [1, 2, 3, 10] $ \seconds -> stub.stubSignIn seconds id >>= (`shouldBe` unknown)
      fetchesShouldBe 2
      atomically (writeTVar stub.stubKeys (jwksDocument [jwkWith "new" new []]))
      stub.stubSignIn 12 id >>= (`shouldBe` Right "subject-1")
      fetchesShouldBe 3

  it "shares one refresh between callbacks that meet a rotation together" $ do
    old <- p384Signer
    new <- p384Signer
    withStubProvider (jwksDocument [jwkWith "old" old []]) $ \stub -> do
      atomically . writeTVar stub.stubToken =<< tokenWith old "old" []
      stub.stubSignIn 0 id >>= (`shouldBe` Right "subject-1")
      atomically . writeTVar stub.stubToken =<< tokenWith new "new" []
      atomically (writeTVar stub.stubKeys (jwksDocument [jwkWith "new" new []]))
      finished <- concurrentSignIns stub 8 1
      finished `shouldBe` replicate 8 (Right "subject-1")
      readTVarIO stub.stubFetches >>= (`shouldBe` 2)

  it "counts a cancelled refresh and still gives its keys to the callbacks that wait" $ do
    old <- p384Signer
    new <- p384Signer
    withStubProvider (jwksDocument [jwkWith "old" old []]) $ \stub -> do
      oldToken <- tokenWith old "old" []
      newToken <- tokenWith new "new" []
      otherToken <- tokenWith new "other" []
      let signInWith token seconds =
            atomically (writeTVar stub.stubToken token) >> stub.stubSignIn seconds id
          awaitFetches = awaitCount stub.stubFetches
          -- Cancels a sign-in after the provider has received its request.
          cancelDuringRefresh seconds fetches = do
            atomically (writeTVar stub.stubHold True)
            leader <- forkIO (void (signInWith newToken seconds))
            awaitFetches fetches
            killThread leader
          fetchesShouldBe expected = readTVarIO stub.stubFetches >>= (`shouldBe` expected)
      signInWith oldToken 0 >>= (`shouldBe` Right "subject-1")
      atomically (writeTVar stub.stubKeys (jwksDocument [jwkWith "new" new []]))
      cancelDuringRefresh 1 2
      waiting <- newEmptyMVar
      _ <- forkIO (stub.stubSignIn 1 id >>= putMVar waiting)
      -- The waiting callback must not finish before the provider answers.
      timeout 200_000 (readMVar waiting) >>= (`shouldBe` Nothing)
      atomically (writeTVar stub.stubHold False)
      readMVar waiting >>= (`shouldBe` Right "subject-1")
      signInWith otherToken 2 >>= (`shouldBe` Left (OAuthUnknownIdTokenKey "other"))
      fetchesShouldBe 2
      -- A cancelled refresh that fails also counts, and the cached keys stay.
      atomically (writeTVar stub.stubKeys (jwksDocument []))
      atomically (writeTVar stub.stubHold True)
      leader <- forkIO (void (signInWith otherToken 20))
      awaitFetches 3
      killThread leader
      ending <- newEmptyMVar
      _ <- forkIO (signInWith otherToken 20 >>= putMVar ending)
      atomically (writeTVar stub.stubHold False)
      -- This sign-in joins the request or comes after it, so the request has ended.
      readMVar ending >>= (`shouldSatisfy` isLeft)
      for_ [21, 29] $ \seconds ->
        signInWith otherToken seconds >>= (`shouldBe` Left (OAuthUnknownIdTokenKey "other"))
      signInWith newToken 29 >>= (`shouldBe` Right "subject-1")
      fetchesShouldBe 3

  it "ends key age and refresh spacing when either clock says so" $ do
    signer <- p384Signer
    known <- tokenWith signer "key-1" []
    unknown <- tokenWith signer "other" []
    let accepted = Right "subject-1"
        refused = Left (OAuthUnknownIdTokenKey "other")
        -- (case, elapsed seconds, system clock seconds, requests after the second sign-in)
        run token first expected cases =
          for_ cases $ \(name, elapsed, systemTime, fetches) ->
            withStubProvider (jwksDocument [jwkWith "key-1" signer []]) $ \stub -> do
              let signInAt elapsedTime offset = do
                    atomically (writeTVar stub.stubToken token >> writeTVar stub.stubSystemTime offset)
                    stub.stubSignIn elapsedTime id
              atomically (writeTVar stub.stubToken known)
              stub.stubSignIn 0 id >>= (`shouldBe` accepted)
              for_ first $ \time -> signInAt time 0 >>= (`shouldBe` expected)
              signInAt elapsed systemTime >>= (`shouldBe` expected)
              fetched <- readTVarIO stub.stubFetches
              (name :: Text, fetched) `shouldBe` (name, fetches)
    run
      known
      []
      accepted
      [ ("both clocks within the limit", 300, 300, 1)
      , ("both clocks past the limit", 301, 301, 2)
      , ("suspend: only the system clock advances", 3, 301, 2)
      , ("system clock stepped back", 3, -30, 1)
      , ("system clock stepped back, key too old", 301, -30, 2)
      , ("system clock stepped forward within the limit", 3, 200, 1)
      ]
    -- One refresh happens at 0 seconds on both clocks.
    run
      unknown
      [0]
      refused
      [ ("both clocks within the interval", 9, 9, 2)
      , ("both clocks past the interval", 10, 10, 3)
      , ("suspend: only the system clock advances", 2, 60, 3)
      , ("system clock stepped back", 2, -30, 2)
      , ("system clock stepped back, interval over", 10, -30, 3)
      ]

  it "reads both clocks after the token request, not before it" $ do
    signer <- p384Signer
    known <- tokenWith signer "key-1" []
    unknown <- tokenWith signer "other" []
    let duringTokenRequest stub elapsed systemTime =
          atomically . writeTVar stub.stubOnToken . atomically $ do
            writeTVar stub.stubElapsed (elapsed * 1_000_000_000)
            writeTVar stub.stubSystemTime systemTime
        signIn stub token seconds =
          atomically (writeTVar stub.stubToken token) >> stub.stubSignIn seconds id
        fetchesShouldBe stub expected = readTVarIO stub.stubFetches >>= (`shouldBe` expected)
    -- The computer is suspended during the token request, so the cached keys are too old.
    withStubProvider (jwksDocument [jwkWith "key-1" signer []]) $ \stub -> do
      signIn stub known 0 >>= (`shouldBe` Right "subject-1")
      duringTokenRequest stub 1 301
      signIn stub known 1 >>= (`shouldBe` Right "subject-1")
      fetchesShouldBe stub 2
    -- A refresh after a token request of 20 seconds started at 20 seconds, not at 0.
    withStubProvider (jwksDocument [jwkWith "key-1" signer []]) $ \stub -> do
      signIn stub known 0 >>= (`shouldBe` Right "subject-1")
      duringTokenRequest stub 20 20
      for_ [0, 20] $ \seconds ->
        signIn stub unknown seconds >>= (`shouldBe` Left (OAuthUnknownIdTokenKey "other"))
      fetchesShouldBe stub 2

  it "does not use keys that are too old when they arrive, and asks the provider at most twice" $ do
    signer <- p384Signer
    token <- tokenWith signer "key-1" []
    for_ [(1, Right "subject-1"), (9, Left tooOld)] $ \(late, expected) ->
      withStubProvider (jwksDocument [jwkWith "key-1" signer []]) $ \stub -> do
        atomically $ do
          writeTVar stub.stubToken token
          -- The computer is suspended during the first key requests.
          writeTVar stub.stubOnKeys . atomically $ do
            count <- readTVar stub.stubFetches
            if count <= late then modifyTVar' stub.stubSystemTime (+ 301) else pure ()
        stub.stubSignIn 0 id >>= (`shouldBe` expected)
        readTVarIO stub.stubFetches >>= (`shouldBe` 2)

  it "uses at most two key requests when other keys arrive between a late response and the retry" $ do
    signer <- p384Signer
    other <- p384Signer
    token <- tokenWith signer "key-1" []
    otherKeys <- decodeKeys [jwkWith "other" other []]
    for_ [(1, Right "subject-1"), (9, Left tooOld)] $ \(late, expected) ->
      withStubProvider (jwksDocument [jwkWith "key-1" signer []]) $ \stub -> do
        let storeOtherKeys = storeJwksCache stub.stubCache stub.stubKeysUri (addUTCTime 301 now) otherKeys
        atomically $ do
          writeTVar stub.stubToken token
          writeTVar stub.stubOnKeys . atomically $ do
            count <- readTVar stub.stubFetches
            if count <= late then modifyTVar' stub.stubSystemTime (+ 301) else pure ()
            -- The next reading checks the age of the late response.
            if count == 1 then writeTVar stub.stubOnClock storeOtherKeys else pure ()
        stub.stubSignIn 0 id >>= (`shouldBe` expected)
        readTVarIO stub.stubFetches >>= (`shouldBe` 2)

  it "reports late responses instead of the older reason for a skipped key" $ do
    broken <- p384Signer
    healthy <- p384Signer
    withStubProvider
      (jwksDocument [jwkWith "broken" broken ["use" .= Number 1], jwkWith "healthy" healthy []])
      $ \stub -> do
        atomically . writeTVar stub.stubToken =<< tokenWith healthy "healthy" []
        stub.stubSignIn 0 id >>= (`shouldBe` Right "subject-1")
        atomically . writeTVar stub.stubToken =<< tokenWith broken "broken" []
        atomically (writeTVar stub.stubOnKeys (atomically (modifyTVar' stub.stubSystemTime (+ 301))))
        stub.stubSignIn 1 id >>= (`shouldBe` Left tooOld)
        readTVarIO stub.stubFetches >>= (`shouldBe` 3)

  it "uses the same key for a URL with surrounding whitespace in the cache functions and the sign-in" $ do
    signer <- p384Signer
    keys <- decodeKeys [jwkWith "key-1" signer []]
    for_ [(id, padded), (padded, id), (padded, padded)] $ \(stored, configured) ->
      withStubProvider (jwksDocument []) $ \stub -> do
        atomically . writeTVar stub.stubToken =<< tokenWith signer "key-1" []
        storeJwksCache stub.stubCache (stored stub.stubKeysUri) now keys
        lookupJwksCache stub.stubCache (configured stub.stubKeysUri) now 300 >>= (`shouldBe` Just keys)
        stub.stubSignIn 0 (\p -> p {jwksUri = configured <$> p.jwksUri}) >>= (`shouldBe` Right "subject-1")
        readTVarIO stub.stubFetches >>= (`shouldBe` 0)

  it "accepts an RSA modulus of 16384 bits and skips a longer one, or a longer exponent" $ do
    signer <- rsaSigner
    let attempt members =
          length . (.unJwkSet) <$> decodeJwkSet (json (jwksDocument [jwkWith "k" signer members]))
        ones size = base64Url (BS.replicate size 255)
        refusedFor reason = either (T.isInfixOf reason) (const False)
    attempt ["n" .= ones 2048] `shouldBe` Right 1
    for_ [2049, 180_000] $ \size ->
      attempt ["n" .= ones size] `shouldSatisfy` refusedFor "must not have more than 16384 bits"
    attempt ["e" .= ones 180_000] `shouldSatisfy` refusedFor "exponent must be less than modulus"

  it "applies the same age rule to the public cache lookup" $ do
    elapsed <- newTVarIO 0
    cache <-
      newJwksCacheWithClock (Clock (fail "the lookup must use the supplied time") (readTVarIO elapsed))
    let keys = JwkSet []
        uri = "https://idp.example.test/jwks"
        lookupAt seconds = lookupJwksCache cache uri (addUTCTime seconds now) 300
    storeJwksCache cache uri now keys
    for_ [(0, Just keys), (300, Just keys), (301, Nothing), (-1, Just keys)] $ \(seconds, expected) ->
      lookupAt seconds >>= (`shouldBe` expected)
    atomically (writeTVar elapsed 301_000_000_000)
    for_ [0, -1] $ \seconds -> lookupAt seconds >>= (`shouldBe` Nothing)

  it "ends a key request whose body stalls, and tells every callback that waits" $ do
    old <- p384Signer
    new <- p384Signer
    withStubProvider (jwksDocument [jwkWith "old" old []]) $ \stub -> do
      atomically . writeTVar stub.stubToken =<< tokenWith old "old" []
      stub.stubSignIn 0 id >>= (`shouldBe` Right "subject-1")
      atomically . writeTVar stub.stubToken =<< tokenWith new "new" []
      atomically (writeTVar stub.stubStall True)
      results <- timeout 13_000_000 (concurrentSignIns stub 3 1)
      results `shouldBe` Just (replicate 3 (Left (OAuthHttpExchangeFailed "provider response timed out")))
      atomically (writeTVar stub.stubStall False)
      atomically (writeTVar stub.stubKeys (jwksDocument [jwkWith "new" new []]))
      stub.stubSignIn 11 id >>= (`shouldBe` Right "subject-1")
      readTVarIO stub.stubFetches >>= (`shouldBe` 3)

  it "shares one key request, and its failure, between callbacks with a cold, expired, or stale cache" $ do
    old <- p384Signer
    new <- p384Signer
    oldToken <- tokenWith old "old" []
    newToken <- tokenWith new "new" []
    let isInvalid = \case
          Left (OAuthInvalidTokenResponse reason) -> "Invalid JWKS: " `T.isPrefixOf` reason
          _ -> False
    for_ [(Nothing, 0), (Just oldToken, 301), (Just oldToken, 1)] $ \(warm, seconds) ->
      for_ [True, False] $ \works ->
        withStubProvider (jwksDocument [jwkWith "old" old []]) $ \stub -> do
          for_ warm $ \token -> do
            atomically (writeTVar stub.stubToken token)
            stub.stubSignIn 0 id >>= (`shouldBe` Right "subject-1")
          before <- readTVarIO stub.stubFetches
          atomically $ do
            writeTVar stub.stubToken newToken
            writeTVar stub.stubKeys (jwksDocument [jwkWith "new" new [] | works])
            writeTVar stub.stubHold True
          results <- newEmptyMVar
          _ <- forkIO (concurrentSignIns stub 5 seconds >>= putMVar results)
          -- Every callback has its token before the provider answers the key request.
          awaitCount stub.stubTokens (before + 5)
          timeout 200_000 (readMVar results) >>= (`shouldBe` Nothing)
          atomically (writeTVar stub.stubHold False)
          answers <- readMVar results
          if works
            then answers `shouldBe` replicate 5 (Right "subject-1")
            else answers `shouldSatisfy` all isInvalid
          readTVarIO stub.stubFetches >>= (`shouldBe` before + 1)

  it "does not let an older response replace newer keys" $ do
    old <- p384Signer
    new <- p384Signer
    withStubProvider (jwksDocument [jwkWith "old" old []]) $ \stub -> do
      atomically . writeTVar stub.stubToken =<< tokenWith new "new" []
      atomically (writeTVar stub.stubHold True)
      waiting <- newEmptyMVar
      _ <- forkIO (stub.stubSignIn 0 id >>= putMVar waiting)
      awaitCount stub.stubFetches 1
      newKeys <- decodeKeys [jwkWith "new" new []]
      storeJwksCache stub.stubCache stub.stubKeysUri now newKeys
      atomically (writeTVar stub.stubHold False)
      readMVar waiting >>= (`shouldBe` Right "subject-1")
      lookupJwksCache stub.stubCache stub.stubKeysUri now 300 >>= (`shouldBe` Just newKeys)

  it "ends a running key request when the cache is closed, and does not start another" $ do
    signer <- p384Signer
    withStubProvider (jwksDocument [jwkWith "key-1" signer []]) $ \stub -> do
      atomically . writeTVar stub.stubToken =<< tokenWith signer "key-1" []
      atomically (writeTVar stub.stubHold True)
      waiting <- newEmptyMVar
      _ <- forkIO (stub.stubSignIn 0 id >>= putMVar waiting)
      awaitCount stub.stubFetches 1
      closeJwksCache stub.stubCache
      let cancelled = Left (OAuthHttpExchangeFailed "The provider key request was cancelled")
      timeout 2_000_000 (readMVar waiting) >>= (`shouldBe` Just cancelled)
      atomically (writeTVar stub.stubHold False)
      stub.stubSignIn 0 id >>= (`shouldBe` cancelled)
      closeJwksCache stub.stubCache
      readTVarIO stub.stubFetches >>= (`shouldBe` 1)

  it "does not give keys that one provider fetched over HTTP to a provider that requires HTTPS" $ do
    signer <- p384Signer
    for_ [False, True] $ \warm ->
      withStubProvider (jwksDocument [jwkWith "key-1" signer []]) $ \stub -> do
        atomically . writeTVar stub.stubToken =<< tokenWith signer "key-1" []
        if warm then stub.stubSignIn 0 id >>= (`shouldBe` Right "subject-1") else pure ()
        before <- readTVarIO stub.stubFetches
        -- The test manager sends this HTTPS address to the local provider.
        let strict p =
              p {allowInsecureHttpForLocalTest = False, tokenEndpoint = "https://idp.example.test/token"}
        stub.stubSignIn 0 strict >>= (`shouldBe` Left (OAuthInsecureEndpointRejected stub.stubKeysUri))
        readTVarIO stub.stubFetches >>= (`shouldBe` before)

  it "refuses a GitHub configuration that also asks for ID token checks" $ do
    signer <- rsaSigner
    withStubProvider (jwksDocument [jwkWith "key-1" signer []]) $ \stub -> do
      atomically . writeTVar stub.stubToken =<< tokenWith signer "key-1" []
      let plain p =
            p
              { providerKind = OAuthProviderGitHub
              , jwksUri = Nothing
              , expectedIssuer = Nothing
              , scopes = ["read:user", "user:email"]
              , userInfoEndpoint = Just (p.tokenEndpoint <> "/user")
              , emailsEndpoint = Just (p.tokenEndpoint <> "/emails")
              }
      for_
        [ \p -> (plain p) {jwksUri = p.jwksUri}
        , \p -> (plain p) {expectedIssuer = p.expectedIssuer}
        , \p -> (plain p) {idTokenPolicy = allowOnly (es384 :| [])}
        , \p -> (plain p) {trustedAudiences = ["api"]}
        , \p -> (plain p) {scopes = ["read:user", "openid"]}
        , \p -> (plain p) {scopes = ["read:user openid"]}
        ]
        $ \change -> do
          result <- stub.stubSignIn 0 change
          result `shouldSatisfy` \case
            Left (OAuthInvalidTokenResponse reason) -> "OAuthProviderGitHub does not verify" `T.isPrefixOf` reason
            _ -> False
      -- Without them the same provider signs in through the profile API.
      stub.stubSignIn 0 plain >>= (`shouldBe` Right "42")

  it "stops at startup when OIDC settings have the GitHub prefix"
    $ for_
      [ "OAUTH_GITHUB_ISSUER"
      , "OAUTH_GITHUB_JWKS_URL"
      , "OAUTH_GITHUB_ID_TOKEN_ALGORITHMS"
      , "OAUTH_GITHUB_TRUSTED_AUDIENCES"
      ]
    $ \key ->
      case parseWith [(key, "https://idp.example.test")] of
        Left [err] -> do
          err.errKey `shouldBe` key
          err.errMessage `shouldSatisfy` T.isInfixOf "GitHub sign-in does not verify an ID token"
        other -> fail ("expected one error for " <> show key <> ", got " <> show other)

invalidSignature :: Text -> Either OAuthProviderError Text
invalidSignature details = Left (OAuthInvalidIdTokenClaims ("id_token signature is invalid" <> details))

tooOld :: OAuthProviderError
tooOld = OAuthHttpExchangeFailed "The provider's keys were too old when they arrived"

padded :: Text -> Text
padded uri = " " <> uri <> "\n"

-- | Waits for a number of requests, and fails if it does not arrive.
awaitCount :: TVar Int -> Int -> IO ()
awaitCount counter expected =
  timeout 5_000_000 (atomically (readTVar counter >>= check . (== expected)))
    >>= maybe (fail ("the provider did not receive request " <> show expected)) pure

-- | Starts sign-ins together and waits for all of them.
concurrentSignIns :: StubProvider -> Int -> NominalDiffTime -> IO [Either OAuthProviderError Text]
concurrentSignIns stub count seconds = do
  results <- newTVarIO []
  for_ [1 .. count] $ \_ ->
    forkIO (stub.stubSignIn seconds id >>= \result -> atomically (modifyTVar' results (result :)))
  atomically $ do
    done <- readTVar results
    check (length done == count)
    pure done

-- | A provider on localhost that counts key set requests.
data StubProvider = StubProvider
  { stubToken :: !(TVar Text)
  , stubKeys :: !(TVar Value)
  , stubFetches :: !(TVar Int)
  , stubHold :: !(TVar Bool)
  -- ^ The key set endpoint counts a request at once, and answers when this is False.
  , stubStall :: !(TVar Bool)
  -- ^ The key set endpoint sends headers and a part of the body, and then waits.
  , stubTokens :: !(TVar Int)
  -- ^ The number of token requests.
  , stubOnToken :: !(TVar (IO ()))
  -- ^ Runs during a token request, before the response.
  , stubOnKeys :: !(TVar (IO ()))
  -- ^ Runs during a key request, before the response.
  , stubOnClock :: !(TVar (IO ()))
  -- ^ Runs once, at the next reading of the system clock.
  , stubElapsed :: !(TVar Word64)
  , stubCache :: !JwksCache
  , stubKeysUri :: !Text
  , stubSystemTime :: !(TVar NominalDiffTime)
  -- ^ The system clock, as an offset. It is independent of the elapsed time.
  , stubSignIn ::
      !( NominalDiffTime ->
         (OAuthProviderConfig -> OAuthProviderConfig) ->
         IO (Either OAuthProviderError Text)
       )
  -- ^ Signs in when this many seconds have elapsed, with a changed configuration.
  }

withStubProvider :: Value -> (StubProvider -> IO a) -> IO a
withStubProvider initialKeys action = do
  token <- newTVarIO ""
  keys <- newTVarIO initialKeys
  fetches <- newTVarIO 0
  hold <- newTVarIO False
  stall <- newTVarIO False
  tokens <- newTVarIO 0
  onToken <- newTVarIO (pure ())
  onKeys <- newTVarIO (pure ())
  onClock <- newTVarIO (pure ())
  address <- newTVarIO 0
  elapsed <- newTVarIO 0
  systemTime <- newTVarIO 0
  let toLocalProvider req
        | req.host == "idp.example.test" = do
            port <- readTVarIO address
            pure req {secure = False, host = "127.0.0.1", port = port}
        | otherwise = pure req
  manager <- newManager defaultManagerSettings {managerModifyRequest = toLocalProvider}
  let app request respond = do
        body <- case Wai.pathInfo request of
          ["jwks"] -> do
            atomically (modifyTVar' fetches (+ 1))
            join (readTVarIO onKeys)
            atomically (readTVar hold >>= check . not)
            readTVarIO keys
          ["token", "user"] -> pure (object ["id" .= Number 42, "login" .= ("octocat" :: Text)])
          ["token", "emails"] -> pure (Array mempty)
          _ -> do
            atomically (modifyTVar' tokens (+ 1))
            join (readTVarIO onToken)
            idToken <- readTVarIO token
            pure (object ["id_token" .= idToken, "access_token" .= ("unused" :: Text)])
        stalled <- (&& Wai.pathInfo request == ["jwks"]) <$> readTVarIO stall
        respond $
          if stalled
            then Wai.responseStream status200 [(hContentType, "application/json")] $ \write flush -> do
              write "{\"keys\":" >> flush
              atomically (readTVar stall >>= check . not)
            else Wai.responseLBS status200 [(hContentType, "application/json")] (encode body)
  Warp.testWithApplication (pure app) $ \port -> do
    atomically (writeTVar address port)
    let base = "http://127.0.0.1:" <> T.pack (show port)
        extra = [("OAUTH_OIDC_TOKEN_URL", base <> "/token"), ("OAUTH_OIDC_JWKS_URL", base <> "/jwks")]
    config <- either (fail . show) pure (parseWith extra)
    provider <- providerNamed "oidc" extra
    cache <-
      newJwksCacheWithClock
        Clock
          { nowUtc = do
              join (atomically (swapTVar onClock (pure ())))
              (`addUTCTime` now) <$> readTVarIO systemTime
          , monotonicNsec = readTVarIO elapsed
          }
    action
      StubProvider
        { stubToken = token
        , stubKeys = keys
        , stubFetches = fetches
        , stubHold = hold
        , stubStall = stall
        , stubTokens = tokens
        , stubOnToken = onToken
        , stubOnKeys = onKeys
        , stubOnClock = onClock
        , stubElapsed = elapsed
        , stubCache = cache
        , stubKeysUri = base <> "/jwks"
        , stubSystemTime = systemTime
        , stubSignIn = \seconds change -> do
            atomically (writeTVar elapsed (truncate (seconds * 1_000_000_000)))
            offset <- readTVarIO systemTime
            fmap (.oiSubject)
              <$> exchangeAuthorizationCode
                manager
                cache
                config
                (change provider)
                "code"
                (PkceVerifier "verifier")
                Nothing
                (addUTCTime offset now)
        }
