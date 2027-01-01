module Haskavel.OAuth.IdTokenMlDsaSpec (spec) where

import Control.Concurrent.STM (atomically, readTVarIO, writeTVar)
import Control.Monad (unless, when)
import Crypto.Error (CryptoFailable (..), maybeCryptoError)
import Crypto.PubKey.MLDSA (MLDSA, MLDSA44, MLDSA65, MLDSA87)
import Crypto.PubKey.MLDSA qualified as MLDSA
import Data.Aeson (
  FromJSON (..),
  Value (..),
  eitherDecodeFileStrict',
  object,
  withObject,
  (.:),
  (.=),
 )
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Pair, Parser)
import Data.ByteArray (convert)
import Data.ByteArray.Encoding (Base (Base64, Base64URLUnpadded), convertFromBase)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Either (isRight)
import Data.Foldable (for_, toList)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Haskavel.OAuth
import Haskavel.OAuth.IdTokenPolicySpec (
  Signer (..),
  StubProvider (..),
  base64Url,
  decodeKeys,
  json,
  jwkWith,
  jwksDocument,
  newRsaKey,
  p384Signer,
  providerNamed,
  rawObject,
  rsaSignerFor,
  signRaw,
  tokenWith,
  validate,
  withStubProvider,
 )
import Haskavel.OAuth.JwsMlDsa (
  JwsMlDsa (..),
  jwsMlDsaName,
  verifyJwsMlDsa,
  verifyMlDsaWithContext,
 )
import Haskavel.OAuth.JwsRsa (JwsRsa (..))
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

-- | One published case: test ID, context, message, signature, and the published result.
data Vector = Vector !Int !ByteString !ByteString !ByteString !Bool

data VectorGroup = VectorGroup
  { groupSource :: !Text
  , groupAlgorithm :: !JwsMlDsa
  , groupPreHash :: !Bool
  , groupKey :: !ByteString
  , groupTests :: ![Vector]
  }

-- | A JWK and a compact JWS from RFC 9964 appendix A.1.
data Example = Example
  { exampleJwk :: !Value
  , exampleJws :: !Text
  }

data VectorFile = VectorFile
  { fileCount :: !Int
  , fileExamples :: ![Example]
  , fileGroups :: ![VectorGroup]
  }

fromBase64 :: Text -> Parser ByteString
fromBase64 = either fail pure . convertFromBase Base64 . TE.encodeUtf8

instance FromJSON Vector where
  parseJSON raw = do
    (testId, context, message, signature, valid) <- parseJSON raw
    Vector testId <$> fromBase64 context <*> fromBase64 message <*> fromBase64 signature <*> pure valid

instance FromJSON VectorGroup where
  parseJSON = withObject "VectorGroup" $ \o -> do
    name <- o .: "alg"
    algorithm <-
      maybe (fail "unexpected algorithm") pure $
        find ((== name) . jwsMlDsaName) [minBound .. maxBound]
    VectorGroup
      <$> o .: "source"
      <*> pure algorithm
      <*> o .: "preHash"
      <*> (o .: "pub" >>= fromBase64)
      <*> o .: "tests"

instance FromJSON Example where
  parseJSON = withObject "Example" $ \o -> Example <$> o .: "jwk" <*> o .: "jws"

instance FromJSON VectorFile where
  parseJSON = withObject "VectorFile" $ \o ->
    VectorFile <$> o .: "numberOfTests" <*> o .: "examples" <*> o .: "groups"

readVectors :: IO VectorFile
readVectors = eitherDecodeFileStrict' "test/fixtures/mldsa_vectors.json" >>= either fail pure

-- | A new key pair, as a provider publishes it, with a signature context.
signerWithContext :: ByteString -> JwsMlDsa -> IO Signer
signerWithContext contextBytes algorithm =
  case algorithm of
    JwsMlDsa44 -> signerOf (Proxy @MLDSA44)
    JwsMlDsa65 -> signerOf (Proxy @MLDSA65)
    JwsMlDsa87 -> signerOf (Proxy @MLDSA87)
  where
    signerOf :: MLDSA p => Proxy p -> IO Signer
    signerOf parameters = do
      (publicKey, privateKey) <- MLDSA.generateKeyPair parameters
      context <- maybe (fail "context too long") pure (maybeCryptoError (MLDSA.context contextBytes))
      pure
        Signer
          { signerAlgorithm = jwsMlDsaName algorithm
          , signerJwk =
              [ "kty" .= ("AKP" :: Text)
              , "alg" .= jwsMlDsaName algorithm
              , "use" .= ("sig" :: Text)
              , "pub" .= base64Url (convert publicKey)
              ]
          , signerSign = fmap convert . MLDSA.sign privateKey context
          }

newSigner :: JwsMlDsa -> IO Signer
newSigner = signerWithContext ""

-- | The public name of each algorithm, and its public key and signature lengths.
algorithms :: NonEmpty (JwsMlDsa, IdTokenAlgorithm, Int, Int)
algorithms =
  (JwsMlDsa44, mlDsa44, 1312, 2420)
    :| [(JwsMlDsa65, mlDsa65, 1952, 3309), (JwsMlDsa87, mlDsa87, 2592, 4627)]

-- | A provider that allows all three algorithms.
allowingAll :: IO OAuthProviderConfig
allowingAll =
  (\provider -> provider {idTokenPolicy = allowOnly ((\(_, allowed, _, _) -> allowed) <$> algorithms)})
    <$> providerNamed "oidc" []

without :: Text -> Signer -> Signer
without member signer = signer {signerJwk = filter ((/= member) . Key.toText . fst) signer.signerJwk}

spec :: Spec
spec = describe "ML-DSA ID tokens" $ do
  it "agrees with 274 published NIST ACVP and Wycheproof vectors" $ do
    vectors <- readVectors
    counts <- traverse checkGroup vectors.fileGroups
    sum (length . (.groupTests) <$> vectors.fileGroups) `shouldBe` vectors.fileCount
    vectors.fileCount `shouldBe` 274
    -- Accepted and refused cases for each source and algorithm.
    Map.toList (Map.fromListWith (\(a, b) (c, d) -> (a + c, b + d)) counts)
      `shouldBe` [ (("acvp", JwsMlDsa44), (3, 15))
                 , (("acvp", JwsMlDsa65), (3, 15))
                 , (("acvp", JwsMlDsa87), (3, 15))
                 , (("wycheproof", JwsMlDsa44), (36, 36))
                 , (("wycheproof", JwsMlDsa65), (34, 38))
                 , (("wycheproof", JwsMlDsa87), (35, 41))
                 ]

  it "verifies the RFC 9964 examples, and refuses their private keys and changed copies" $ do
    vectors <- readVectors
    provider <- allowingAll
    length vectors.fileExamples `shouldBe` 3
    for_ (zip [minBound ..] vectors.fileExamples) $ \(algorithm, example) -> do
      decodeJwkSet (json (jwksDocument [example.exampleJwk]))
        `shouldBe` Left
          "the key set does not have a usable key; Error in $: the published key has the private member priv"
      keys <- decodeKeys [removing "priv" example.exampleJwk]
      -- The payload is a sentence. Only a valid signature gets as far as the claims.
      validate provider keys example.exampleJws
        `shouldSatisfy` either (T.isInfixOf "JSON" . T.pack . show) (const False)
      validate provider keys example.exampleJws `shouldSatisfy` (/= wrongSignature)
      case T.splitOn "." example.exampleJws of
        [header, payload, signature] -> do
          publicKey <- case keys of
            JwkSet [Jwk {jwkPublicKey = Just key}] -> fromBase64Url key
            _ -> fail "expected one key"
          signatureBytes <- fromBase64Url signature
          let input = TE.encodeUtf8 (header <> "." <> payload)
          verifyJwsMlDsa algorithm publicKey input signatureBytes `shouldBe` Right ()
          validate provider keys (T.intercalate "." [header, payload <> "AA", signature])
            `shouldBe` wrongSignature
        _ -> expectationFailure "expected three parts"

  it "does not accept ML-DSA until the provider's policy lists it, in code or in the environment" $
    for_ algorithms $ \(algorithm, allowed, _, _) -> do
      signer <- newSigner algorithm
      token <- tokenWith signer "key-1" []
      keys <- decodeKeys [jwkWith "key-1" signer []]
      let name = signer.signerAlgorithm
          others = [other | (_, other, _, _) <- toList algorithms, other /= allowed]
          notAllowed =
            Left (OAuthInvalidIdTokenClaims ("id_token algorithm is not allowed for this provider: " <> name))
      allowsAlgorithm defaultIdTokenPolicy allowed `shouldBe` False
      for_ [("google", "OAUTH_GOOGLE_ID_TOKEN_ALGORITHMS"), ("oidc", "OAUTH_OIDC_ID_TOKEN_ALGORITHMS")] $
        \(slot, variable) -> do
          byDefault <- providerNamed slot []
          validate byDefault keys token `shouldBe` notAllowed
          optedIn <- providerNamed slot [(variable, name)]
          optedIn.idTokenPolicy `shouldBe` allowOnly (allowed :| [])
          validate optedIn keys token `shouldBe` Right "subject-1"
          validate byDefault {idTokenPolicy = allowOnly (allowed :| [])} keys token
            `shouldBe` Right "subject-1"
          -- Each algorithm needs its own entry.
          validate byDefault {idTokenPolicy = allowOnly (rs256 :| others)} keys token `shouldBe` notAllowed

  it "refuses signatures of another length, key, context, message, or algorithm" $ do
    provider <- allowingAll
    for_ algorithms $ \(algorithm, _, _, size) -> do
      signer <- newSigner algorithm
      other <- newSigner algorithm
      withContext <- signerWithContext "id_token" algorithm
      keys <- decodeKeys [jwkWith "key-1" signer []]
      let attempt sign = validate provider keys <$> tokenWith signer {signerSign = sign} "key-1" []
          wrongLength =
            Left
              ( OAuthInvalidIdTokenClaims
                  (signer.signerAlgorithm <> " signature must be " <> T.pack (show size) <> " bytes")
              )
          flipAt index bytes =
            let (before, rest) = BS.splitAt index bytes
             in before <> BS.pack (take 1 ((255 -) <$> BS.unpack rest)) <> BS.drop 1 rest
      attempt signer.signerSign >>= (`shouldBe` Right "subject-1")
      for_ [BS.init, (`BS.snoc` 0), BS.cons 0, BS.take 64, \s -> s <> s] $ \change ->
        attempt (fmap change . signer.signerSign) >>= (`shouldBe` wrongLength)
      attempt (const (pure ""))
        >>= (`shouldBe` Left (OAuthInvalidIdTokenClaims "Malformed JWT structure in id_token"))
      -- The commitment hash, the response, and the hint.
      for_ [flipAt 0, flipAt (size `div` 2), flipAt (size - 1), const (BS.replicate size 0)] $ \change ->
        attempt (fmap change . signer.signerSign) >>= (`shouldBe` wrongSignature)
      attempt other.signerSign >>= (`shouldBe` wrongSignature)
      attempt (signer.signerSign . (<> "x")) >>= (`shouldBe` wrongSignature)
      contextKeys <- decodeKeys [jwkWith "key-1" withContext []]
      contextToken <- tokenWith withContext "key-1" []
      validate provider contextKeys contextToken `shouldBe` wrongSignature

  it "needs an AKP key with a matching alg, a public key of the exact length, and no private member" $ do
    provider <- allowingAll
    ec <- p384Signer
    for_ algorithms $ \(algorithm, _, size, _) -> do
      signer <- newSigner algorithm
      token <- tokenWith signer "key-1" []
      publicKey <- case lookup "pub" signer.signerJwk of
        Just (String raw) -> fromBase64Url raw
        _ -> fail "expected a public key"
      let raw = base64Url publicKey
          otherNames = [jwsMlDsaName name | name <- [minBound ..], name /= algorithm]
          lengthError = "public key must be " <> T.pack (show size) <> " bytes"
          refused key reason = do
            case decodeJwkSet (json (jwksDocument [key])) of
              Left message -> message `shouldSatisfy` T.isInfixOf reason
              Right _ -> expectationFailure ("accepted a key: " <> T.unpack reason)
            -- The other keys stay usable, and the token gets an unknown key error.
            keys <- decodeKeys [key, jwkWith "other" ec []]
            validate provider keys token `shouldBe` unknownKey
      for_
        ( [ (jwkWith "key-1" (without "alg" signer) [], "alg (absent) is not supported")
          , (jwkWith "key-1" signer ["alg" .= ("ES384" :: Text)], "alg \"ES384\" is not supported")
          , (jwkWith "key-1" signer ["alg" .= ("ml-dsa-44" :: Text)], "is not supported")
          , (jwkWith "key-1" (without "pub" signer) [], "missing required pub")
          , (jwkWith "key-1" signer ["pub" .= ("" :: Text)], "Empty JWK pub")
          , (jwkWith "key-1" signer ["pub" .= base64Url (BS.init publicKey)], lengthError)
          , (jwkWith "key-1" signer ["pub" .= base64Url (publicKey <> "\0")], lengthError)
          , (jwkWith "key-1" signer ["pub" .= (raw <> "==")], "base64url JWK pub")
          , (jwkWith "key-1" signer ["use" .= ("enc" :: Text)], "use \"enc\" is not supported")
          , (jwkWith "key-1" signer ["key_ops" .= ["sign" :: Text]], "key_ops does not allow verify")
          , (jwkWith "key-1" signer ["priv" .= base64Url (BS.replicate 32 0)], "private member priv")
          , (jwkWith "key-1" signer ["priv" .= Null], "private member priv")
          , (jwkWith "key-1" signer ["kty" .= ("OKP" :: Text)], "kty \"OKP\" is not supported")
          ]
            <> [(jwkWith "key-1" signer ["alg" .= name], "public key must be") | name <- otherNames]
        )
        (uncurry refused)
      for_ [["verify"], ["sign", "verify"]] $ \operations -> do
        keys <- decodeKeys [jwkWith "key-1" signer ["key_ops" .= (operations :: [Text])]]
        validate provider keys token `shouldBe` Right "subject-1"
      -- A key record that did not come from the decoder is checked in the same way.
      JwkSet records <- decodeKeys [jwkWith "key-1" signer []]
      let changed change = validate provider (JwkSet (change <$> records)) token
          invalid = Left . OAuthInvalidIdTokenClaims
      changed id `shouldBe` Right "subject-1"
      changed (\jwk -> jwk {jwkAlgorithm = Nothing}) `shouldBe` unknownKey
      for_ otherNames $ \name -> changed (\jwk -> jwk {jwkAlgorithm = Just name}) `shouldBe` unknownKey
      changed (\jwk -> jwk {jwkKeyType = "RSA"}) `shouldBe` unknownKey
      changed (\jwk -> jwk {jwkPublicKey = Nothing}) `shouldBe` unknownKey
      changed (\jwk -> jwk {jwkPublicKey = Just (base64Url (BS.init publicKey))})
        `shouldBe` invalid (signer.signerAlgorithm <> " " <> lengthError)

  it "does not mix ML-DSA keys with other algorithms, and ignores pub and priv in other key types" $ do
    ml <- newSigner JwsMlDsa65
    ec <- p384Signer
    rsa <- rsaSignerFor JwsRs256 <$> newRsaKey 2048
    mixed <-
      (\p -> p {idTokenPolicy = allowOnly (rs256 :| [es384, mlDsa65])}) <$> providerNamed "oidc" []
    keys <- decodeKeys [jwkWith "ml" ml [], jwkWith "ec" ec [], jwkWith "rsa" rsa []]
    for_ [(ml, "ml"), (ec, "ec"), (rsa, "rsa")] $ \(signer, ownKey) ->
      for_ ["ml", "ec", "rsa"] $ \keyId -> do
        token <- tokenWith signer keyId []
        validate mixed keys token
          `shouldBe` if keyId == ownKey then Right "subject-1" else Left (OAuthUnknownIdTokenKey keyId)
    -- An ML-DSA signature under another name, and the other way round.
    for_ [("ES384", "ec", ml), ("RS256", "rsa", ml), ("ML-DSA-65", "ml", ec), ("ML-DSA-65", "ml", rsa)] $
      \(name, keyId, signer) -> do
        token <- tokenWith signer {signerAlgorithm = name} keyId []
        validate mixed keys token
          `shouldSatisfy` either (T.isInfixOf "signature" . T.pack . show) (const False)
    -- Two keys with one key ID: the algorithm of the token selects the key.
    shared <- decodeKeys [jwkWith "key-1" ml [], jwkWith "key-1" ec []]
    for_ [ml, ec] $ \signer ->
      tokenWith signer "key-1" [] >>= (`shouldBe` Right "subject-1") . validate mixed shared
    for_ [["pub" .= Number 5], ["pub" .= ("x" :: Text)], ["priv" .= ("x" :: Text)]] $ \extra -> do
      tolerant <- decodeKeys [jwkWith "ec" ec extra]
      tokenWith ec "ec" [] >>= (`shouldBe` Right "subject-1") . validate mixed tolerant

  it "keeps the rules for duplicate members and critical headers" $ do
    provider <- allowingAll
    signer <- newSigner JwsMlDsa44
    other <- newSigner JwsMlDsa44
    token <- tokenWith signer "key-1" []
    let members = [(TE.encodeUtf8 (Key.toText name), value) | (name, value) <- signer.signerJwk <> keyId]
        keyId = ["kid" .= ("key-1" :: Text)] :: [Pair]
        document key = "{\"keys\":[" <> rawObject key <> "]}"
    isRight (decodeJwkSet (document members)) `shouldBe` True
    for_ [("pub", lookup "pub" other.signerJwk), ("alg", Just "ML-DSA-44"), ("alg", Just "ML-DSA-65")] $
      \(name, value) -> for_ [(name, v) | Just v <- [value]] $ \extra ->
        for_ [members <> [extra], extra : members] $ \key ->
          decodeJwkSet (document key)
            `shouldBe` Left
              ("the key set does not have a usable key; duplicate member \"" <> TE.decodeUtf8 name <> "\"")
    keys <- decodeKeys [jwkWith "key-1" signer []]
    critical <- tokenWith signer "key-1" ["crit" .= ([] :: [Text])]
    validate provider keys critical
      `shouldBe` Left (OAuthInvalidIdTokenClaims "Unsupported critical id_token header parameters")
    repeated <-
      signRaw
        signer
        (rawObject [("alg", "ML-DSA-44"), ("kid", "key-1"), ("alg", "ML-DSA-44")])
        (json (object []))
    validate provider keys repeated
      `shouldSatisfy` either (T.isInfixOf "duplicate" . T.pack . show) (const False)
    validate provider keys token `shouldBe` Right "subject-1"

  it "signs in, checks the policy before it fetches keys, and follows a key rotation" $
    for_ algorithms $ \(algorithm, allowed, _, _) -> do
      old <- newSigner algorithm
      new <- newSigner algorithm
      withStubProvider (jwksDocument [jwkWith "old" old []]) $ \stub -> do
        let optedIn provider = provider {idTokenPolicy = allowOnly (allowed :| [])}
            present signer keyId = tokenWith signer keyId [] >>= atomically . writeTVar stub.stubToken
            fetchesShouldBe expected = readTVarIO stub.stubFetches >>= (`shouldBe` expected)
        present old "old"
        stub.stubSignIn 0 id
          >>= ( `shouldBe`
                  Left
                    ( OAuthInvalidIdTokenClaims
                        ("id_token algorithm is not allowed for this provider: " <> old.signerAlgorithm)
                    )
              )
        fetchesShouldBe 0
        for_ [0, 1] $ \seconds -> stub.stubSignIn seconds optedIn >>= (`shouldBe` Right "subject-1")
        fetchesShouldBe 1
        -- A wrong signature for a known key does not cause a request.
        present new "old"
        stub.stubSignIn 2 optedIn >>= (`shouldBe` wrongSignature)
        fetchesShouldBe 1
        atomically (writeTVar stub.stubKeys (jwksDocument [jwkWith "new" new []]))
        present new "new"
        stub.stubSignIn 3 optedIn >>= (`shouldBe` Right "subject-1")
        fetchesShouldBe 2
        -- A provider that publishes its private key gets an error that says so.
        atomically . writeTVar stub.stubKeys $
          jwksDocument [jwkWith "leaked" old ["priv" .= ("AAAA" :: Text)], jwkWith "new" new []]
        present old "leaked"
        stub.stubSignIn 20 optedIn
          >>= ( `shouldBe`
                  Left
                    ( OAuthInvalidTokenResponse
                        "The provider's key leaked is not usable: Error in $: the published key has the private member priv"
                    )
              )
        fetchesShouldBe 3
  where
    wrongSignature = Left (OAuthInvalidIdTokenClaims "id_token signature is invalid")
    unknownKey = Left (OAuthUnknownIdTokenKey "key-1")

removing :: Text -> Value -> Value
removing name (Object members) = Object (KeyMap.delete (Key.fromText name) members)
removing _ value = value

fromBase64Url :: Text -> IO ByteString
fromBase64Url = either fail pure . convertFromBase Base64URLUnpadded . TE.encodeUtf8

{- | Checks one group, and counts the accepted and the refused cases. The published
result is for the published context. ID tokens have an empty context, so the function
that verifies them accepts a valid case only if its context is empty. A pre-hash
signature is valid only for HashML-DSA, so both functions refuse it.
-}
checkGroup :: VectorGroup -> IO ((Text, JwsMlDsa), (Int, Int))
checkGroup group = do
  for_ group.groupTests $ \(Vector testId context message signature published) -> do
    let valid = published && not group.groupPreHash
        name = show group.groupAlgorithm <> " " <> T.unpack group.groupSource <> " tcId " <> show testId
        inContext = case MLDSA.context context of
          CryptoPassed checked ->
            isRight (verifyMlDsaWithContext checked group.groupAlgorithm group.groupKey message signature)
          CryptoFailed _ -> False
        asJws = isRight (verifyJwsMlDsa group.groupAlgorithm group.groupKey message signature)
    unless (inContext == valid) $
      expectationFailure (name <> ": expected valid = " <> show valid)
    when (asJws /= (valid && BS.null context)) $
      expectationFailure (name <> ": wrong result for an empty context")
  let accepted = length [() | Vector _ _ _ _ True <- group.groupTests, not group.groupPreHash]
  pure ((group.groupSource, group.groupAlgorithm), (accepted, length group.groupTests - accepted))
