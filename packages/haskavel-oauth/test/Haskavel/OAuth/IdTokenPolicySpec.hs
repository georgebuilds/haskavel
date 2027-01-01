{-# LANGUAGE LambdaCase #-}

module Haskavel.OAuth.IdTokenPolicySpec (spec) where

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
  writeTVar,
 )
import Control.Monad (void)
import Crypto.Hash (Digest, HashAlgorithm, SHA256 (..), SHA384 (..), hash)
import Crypto.PubKey.ECC.ECDSA qualified as ECDSA
import Crypto.PubKey.ECC.Generate qualified as ECC
import Crypto.PubKey.ECC.Types (CurveName (..), Point (..), getCurveByName)
import Crypto.PubKey.RSA qualified as RSA
import Crypto.PubKey.RSA.PKCS15 qualified as RSA15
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
import Haskavel.Config (ConfigError (..), ConfigSource (..), ConfigSourceKind (..))
import Haskavel.OAuth
import Network.HTTP.Client (defaultManagerSettings, newManager)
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
decodeKeys = either (fail . T.unpack) pure . decodeJwkSet . json . jwksDocument

json :: Value -> ByteString
json = LBS.toStrict . encode

now :: UTCTime
now = UTCTime (fromGregorian 2026 12 31) 0

-- | Signs a valid token. Extra header members are added as they are.
tokenWith :: Signer -> Text -> [Pair] -> IO Text
tokenWith signer keyId extraHeader =
  signRaw signer (json (object (headerMembers signer keyId <> extraHeader))) (json (object claims))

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
    attempt ["use" .= Null, operations ["verify", "encrypt"]] >>= (`shouldBe` Right "subject-1")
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

  it "signs in next to a skipped key and does not refetch for a token that names it" $ do
    broken <- p384Signer
    healthy <- p384Signer
    withStubProvider
      (jwksDocument [jwkWith "broken" broken ["use" .= Number 1], jwkWith "healthy" healthy []])
      $ \stub -> do
        atomically . writeTVar stub.stubToken =<< tokenWith healthy "healthy" []
        stub.stubSignIn 0 id >>= (`shouldBe` Right "subject-1")
        atomically . writeTVar stub.stubToken =<< tokenWith broken "broken" []
        for_ [0, 60] $ \seconds -> do
          result <- stub.stubSignIn seconds id
          case result of
            Left (OAuthInvalidTokenResponse reason) ->
              reason `shouldSatisfy` T.isPrefixOf "The provider's key broken is not usable: "
            other -> fail ("unexpected result: " <> show other)
        readTVarIO stub.stubFetches >>= (`shouldBe` 1)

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
      results <- newTVarIO []
      for_ [1 .. 8 :: Int] $ \_ ->
        forkIO (stub.stubSignIn 1 id >>= \result -> atomically (modifyTVar' results (result :)))
      finished <- atomically $ do
        done <- readTVar results
        check (length done == 8)
        pure done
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
          awaitFetches expected = atomically (readTVar stub.stubFetches >>= check . (== expected))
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
      atomically (writeTVar stub.stubHold False)
      for_ [21, 29] $ \seconds ->
        signInWith otherToken seconds >>= (`shouldBe` Left (OAuthUnknownIdTokenKey "other"))
      signInWith newToken 29 >>= (`shouldBe` Right "subject-1")
      fetchesShouldBe 3

  it "measures key age and refresh spacing in elapsed time, not in system time" $ do
    signer <- p384Signer
    withStubProvider (jwksDocument [jwkWith "key-1" signer []]) $ \stub -> do
      known <- tokenWith signer "key-1" []
      unknown <- tokenWith signer "other" []
      let signInAt token elapsed systemTime = do
            atomically (writeTVar stub.stubToken token >> writeTVar stub.stubSystemTime systemTime)
            stub.stubSignIn elapsed id
          fetchesShouldBe expected = readTVarIO stub.stubFetches >>= (`shouldBe` expected)
          accepted = Right "subject-1"
          refused = Left (OAuthUnknownIdTokenKey "other")
      signInAt known 0 0 >>= (`shouldBe` accepted)
      signInAt unknown 1 0 >>= (`shouldBe` refused)
      fetchesShouldBe 2
      -- Neither direction of a correction allows another refresh.
      for_ [-30, 30] $ \systemTime -> signInAt unknown 2 systemTime >>= (`shouldBe` refused)
      fetchesShouldBe 2
      -- A system clock that stands still or jumps ahead does not change the age.
      signInAt known 3 310 >>= (`shouldBe` accepted)
      fetchesShouldBe 2
      signInAt known 302 (-30) >>= (`shouldBe` accepted)
      fetchesShouldBe 3

  it "expires the public cache lookup by elapsed time as well as by the supplied time" $ do
    elapsed <- newTVarIO 0
    cache <- newJwksCacheWithClock (readTVarIO elapsed)
    let keys = JwkSet []
        lookupAt seconds = lookupJwksCache cache "https://idp.example.test/jwks" (addUTCTime seconds now) 300
    storeJwksCache cache "https://idp.example.test/jwks" now keys
    for_ [(0, Just keys), (300, Just keys), (301, Nothing), (-1, Nothing)] $ \(seconds, expected) ->
      lookupAt seconds >>= (`shouldBe` expected)
    atomically (writeTVar elapsed 301_000_000_000)
    lookupAt 0 >>= (`shouldBe` Nothing)

  it "refuses a GitHub configuration that also asks for ID token checks" $ do
    signer <- rsaSigner
    withStubProvider (jwksDocument [jwkWith "key-1" signer []]) $ \stub -> do
      atomically . writeTVar stub.stubToken =<< tokenWith signer "key-1" []
      let plain p =
            p
              { providerKind = OAuthProviderGitHub
              , jwksUri = Nothing
              , expectedIssuer = Nothing
              , userInfoEndpoint = Just (p.tokenEndpoint <> "/user")
              , emailsEndpoint = Just (p.tokenEndpoint <> "/emails")
              }
      for_
        [ \p -> (plain p) {jwksUri = p.jwksUri}
        , \p -> (plain p) {expectedIssuer = p.expectedIssuer}
        , \p -> (plain p) {idTokenPolicy = allowOnly (es384 :| [])}
        ]
        $ \change -> do
          result <- stub.stubSignIn 0 change
          result `shouldSatisfy` \case
            Left (OAuthInvalidTokenResponse reason) -> "OAuthProviderGitHub does not verify" `T.isPrefixOf` reason
            _ -> False
      -- Without them the same provider signs in through the profile API.
      stub.stubSignIn 0 plain >>= (`shouldBe` Right "42")

-- | A provider on localhost that counts key set requests.
data StubProvider = StubProvider
  { stubToken :: !(TVar Text)
  , stubKeys :: !(TVar Value)
  , stubFetches :: !(TVar Int)
  , stubHold :: !(TVar Bool)
  -- ^ The key set endpoint counts a request at once, and answers when this is False.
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
  elapsed <- newTVarIO 0
  systemTime <- newTVarIO 0
  manager <- newManager defaultManagerSettings
  let app request respond = do
        body <- case Wai.pathInfo request of
          ["jwks"] -> do
            atomically (modifyTVar' fetches (+ 1))
            atomically (readTVar hold >>= check . not)
            readTVarIO keys
          ["token", "user"] -> pure (object ["id" .= Number 42, "login" .= ("octocat" :: Text)])
          ["token", "emails"] -> pure (Array mempty)
          _ -> do
            idToken <- readTVarIO token
            pure (object ["id_token" .= idToken, "access_token" .= ("unused" :: Text)])
        respond (Wai.responseLBS status200 [(hContentType, "application/json")] (encode body))
  Warp.testWithApplication (pure app) $ \port -> do
    let base = "http://127.0.0.1:" <> T.pack (show port)
        extra = [("OAUTH_OIDC_TOKEN_URL", base <> "/token"), ("OAUTH_OIDC_JWKS_URL", base <> "/jwks")]
    config <- either (fail . show) pure (parseWith extra)
    provider <- providerNamed "oidc" extra
    cache <- newJwksCacheWithClock (readTVarIO elapsed)
    action
      StubProvider
        { stubToken = token
        , stubKeys = keys
        , stubFetches = fetches
        , stubHold = hold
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
