{-# LANGUAGE LambdaCase #-}

module Haskavel.OAuth.IdTokenRsaSpec (spec) where

import Control.Concurrent.STM (atomically, readTVarIO, writeTVar)
import Control.Monad (unless, when)
import Crypto.Hash (Digest, SHA256 (..), hash)
import Crypto.Number.Basic (numBits)
import Crypto.Number.ModArithmetic (expFast)
import Crypto.Number.Serialize (os2ip)
import Crypto.PubKey.RSA (PrivateKey (..), PublicKey (..))
import Crypto.PubKey.RSA.PSS qualified as PSS
import Crypto.PubKey.RSA.Prim qualified as RSA
import Crypto.Random (getRandomBytes)
import Data.Aeson (
  FromJSON (..),
  eitherDecodeFileStrict',
  eitherDecodeStrict,
  withObject,
  (.:),
  (.:?),
  (.=),
 )
import Data.ByteArray.Encoding (Base (Base16), convertFromBase)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Haskavel.OAuth
import Haskavel.OAuth.IdTokenPolicySpec (
  Signer (..),
  StubProvider (..),
  decodeKeys,
  integerBytes,
  json,
  jwkWith,
  jwksDocument,
  newRsaKey,
  p384Signer,
  providerNamed,
  rsaSignerFor,
  tokenWith,
  validate,
  withStubProvider,
 )
import Haskavel.OAuth.JwsRsa (JwsRsa (..), jwsRsaName, verifyJwsRsa)
import Haskavel.OAuth.KeyMaterial (rsaPublicKey)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

-- | One published case: test ID, message, signature, and the published result.
data Vector = Vector !Int !ByteString !ByteString !Text

data VectorGroup = VectorGroup
  { groupFile :: !Text
  , groupAlgorithm :: !JwsRsa
  , groupHash :: !Text
  , groupMgfHash :: !(Maybe Text)
  , groupSaltLength :: !(Maybe Int)
  , groupKey :: !PublicKey
  , groupTests :: ![Vector]
  }

data VectorFile = VectorFile
  { fileCount :: !Int
  , fileGroups :: ![VectorGroup]
  }

instance FromJSON Vector where
  parseJSON raw = do
    (testId, message, signature, result) <- parseJSON raw
    Vector testId <$> decoded message <*> decoded signature <*> pure result
    where
      decoded = either fail pure . convertFromBase Base16 . TE.encodeUtf8

instance FromJSON VectorGroup where
  parseJSON = withObject "VectorGroup" $ \o -> do
    algorithm <-
      o .: "alg" >>= \case
        "RS256" -> pure JwsRs256
        "PS256" -> pure JwsPs256
        other -> fail ("unexpected algorithm " <> T.unpack other)
    key <- rsaPublicKey <$> o .:? "n" <*> o .:? "e" >>= either (fail . T.unpack) pure
    VectorGroup
      <$> o .: "file"
      <*> pure algorithm
      <*> o .: "sha"
      <*> o .:? "mgfSha"
      <*> o .:? "sLen"
      <*> pure key
      <*> o .: "tests"

instance FromJSON VectorFile where
  parseJSON = withObject "VectorFile" $ \o ->
    VectorFile <$> o .: "numberOfTests" <*> o .: "groups"

-- | A provider that allows exactly these algorithms.
allowing :: NonEmpty IdTokenAlgorithm -> IO OAuthProviderConfig
allowing algorithms =
  (\provider -> provider {idTokenPolicy = allowOnly algorithms}) <$> providerNamed "oidc" []

-- | Gives a signer's signatures another name, or changes how it signs.
named :: Text -> Signer -> Signer
named algorithm signer = signer {signerAlgorithm = algorithm}

-- | The JWK without its @alg@.
undeclared :: Signer -> Signer
undeclared signer = signer {signerJwk = filter ((/= "alg") . fst) signer.signerJwk}

{- | A PS256 signature whose RSA result also has the highest bit of the modulus set.
Everything else in the result is valid. The encoded message has one bit less than the
modulus (RFC 8017 section 8.1.2), so a verifier must refuse the additional bit. For a
modulus of 8k + 1 bits, the bit is in an octet of its own.
-}
signWithExtraBit :: PrivateKey -> ByteString -> IO ByteString
signWithExtraBit key message = do
  salt <- getRandomBytes 32
  valid <-
    either (fail . show) pure $
      PSS.signDigestWithSalt
        salt
        Nothing
        (PSS.defaultPSSParams SHA256)
        key
        (hash message :: Digest SHA256)
  let public = key.private_pub
      result = expFast (os2ip valid) public.public_e public.public_n
      wider = result + 2 ^ (numBits public.public_n - 1)
  if wider >= public.public_n
    then signWithExtraBit key message
    else do
      let signature = RSA.dp Nothing key (integerBytes public.public_size wider)
      expFast (os2ip signature) public.public_e public.public_n `shouldBe` wider
      pure signature

spec :: Spec
spec = describe "RSA ID tokens" $ do
  it "agrees with 399 Wycheproof vectors for PS256 and RS256" $ do
    file <-
      eitherDecodeFileStrict' @VectorFile "test/fixtures/rsa_wycheproof.json" >>= either fail pure
    accepted <- concat <$> traverse checkGroup file.fileGroups
    file.fileCount `shouldBe` 399
    length accepted `shouldBe` 399
    length (filter (== Just JwsPs256) accepted) `shouldBe` 190
    length (filter (== Just JwsRs256) accepted) `shouldBe` 15

  it "verifies RS256 and PS256 with keys of 2048, 2049, 3072, and 4096 bits" $
    for_ [2048, 2049, 3072, 4096] $ \bits -> do
      key <- newRsaKey bits
      numBits key.private_pub.public_n `shouldBe` bits
      for_ [(JwsRs256, rs256), (JwsPs256, ps256)] $ \(algorithm, allowed) -> do
        provider <- allowing (allowed :| [])
        let signer = rsaSignerFor algorithm key
        token <- tokenWith signer "key-1" []
        for_ [signer, undeclared signer] $ \published -> do
          keys <- decodeKeys [jwkWith "key-1" published []]
          validate provider keys token `shouldBe` Right "subject-1"
      -- The RSA result can have a bit that the encoded message does not have.
      provider <- allowing (ps256 :| [])
      let signer = rsaSignerFor JwsPs256 key
      keys <- decodeKeys [jwkWith "key-1" signer []]
      forged <- tokenWith signer {signerSign = signWithExtraBit key} "key-1" []
      validate provider keys forged `shouldBe` wrongSignature

  it "refuses PS256 with a modulus of less than 2048 bits" $
    for_ [1024, 2047] $ \bits -> do
      signer <- rsaSignerFor JwsPs256 <$> newRsaKey bits
      decodeJwkSet (json (jwksDocument [jwkWith "key-1" signer []]))
        `shouldSatisfy` either (T.isInfixOf "RSA modulus must have at least 2048 bits") (const False)

  it "does not accept PS256 until the provider's policy lists it, in code or in the environment" $ do
    signer <- rsaSignerFor JwsPs256 <$> newRsaKey 2048
    token <- tokenWith signer "key-1" []
    keys <- decodeKeys [jwkWith "key-1" signer []]
    allowsAlgorithm defaultIdTokenPolicy ps256 `shouldBe` False
    for_ [("google", "OAUTH_GOOGLE_ID_TOKEN_ALGORITHMS"), ("oidc", "OAUTH_OIDC_ID_TOKEN_ALGORITHMS")] $
      \(name, variable) -> do
        byDefault <- providerNamed name []
        validate byDefault keys token
          `shouldBe` Left
            (OAuthInvalidIdTokenClaims "id_token algorithm is not allowed for this provider: PS256")
        optedIn <- providerNamed name [(variable, "PS256")]
        optedIn.idTokenPolicy `shouldBe` allowOnly (ps256 :| [])
        validate optedIn keys token `shouldBe` Right "subject-1"
        validate byDefault {idTokenPolicy = allowOnly (ps256 :| [])} keys token `shouldBe` Right "subject-1"

  it "refuses other salt lengths, malformed signatures, other keys, and the other RSA format" $ do
    key <- newRsaKey 2048
    other <- rsaSignerFor JwsPs256 <$> newRsaKey 2048
    provider <- allowing (ps256 :| [])
    let signer = rsaSignerFor JwsPs256 key
        modulus = key.private_pub.public_n
        withSalt size message = do
          salt <- getRandomBytes size
          either (fail . show) pure $
            PSS.signDigestWithSalt
              salt
              Nothing
              (PSS.defaultPSSParams SHA256)
              key
              (hash message :: Digest SHA256)
        attempt sign = do
          keys <- decodeKeys [jwkWith "key-1" (undeclared signer) []]
          validate provider keys <$> tokenWith signer {signerSign = sign} "key-1" []
    -- A 2048-bit key has room for at most 222 bytes of salt.
    for_ [0, 20, 31, 32, 33, 48, 64, 222] $ \size ->
      attempt (withSalt size)
        >>= (`shouldBe` if size == 32 then Right "subject-1" else wrongSignature)
    for_
      [ BS.init
      , (`BS.snoc` 0)
      , BS.cons 0
      , const (integerBytes 256 0)
      , const (integerBytes 256 1)
      , const (integerBytes 256 (modulus - 1))
      , const (integerBytes 256 modulus)
      , const (BS.replicate 256 255)
      , \signature -> integerBytes 257 (os2ip signature + modulus)
      ]
      $ \change -> attempt (fmap change . signer.signerSign) >>= (`shouldBe` wrongSignature)
    attempt other.signerSign >>= (`shouldBe` wrongSignature)
    attempt (signer.signerSign . (<> "x")) >>= (`shouldBe` wrongSignature)
    -- The same key and the other format, under both names.
    for_ [(JwsPs256, JwsRs256, ps256), (JwsRs256, JwsPs256, rs256)] $ \(name, format, allowed) -> do
      only <- allowing (allowed :| [])
      keys <- decodeKeys [jwkWith "key-1" (undeclared signer) []]
      token <- tokenWith (named (jwsRsaName name) (rsaSignerFor format key)) "key-1" []
      validate only keys token `shouldBe` wrongSignature

  it "uses a key that declares RS256 or PS256 for that algorithm only, and not for other key types" $ do
    key <- newRsaKey 2048
    ec <- p384Signer
    let signers = [(rs256, rsaSignerFor JwsRs256 key), (ps256, rsaSignerFor JwsPs256 key)]
    for_ signers $ \(allowed, signer) ->
      for_ signers $ \(declared, published) ->
        for_ [allowed :| [], rs256 :| [ps256]] $ \policy -> do
          provider <- allowing policy
          keys <- decodeKeys [jwkWith "key-1" published []]
          token <- tokenWith signer "key-1" []
          validate provider keys token
            `shouldBe` if allowed == declared then Right "subject-1" else unknownKey
    provider <- allowing (ps256 :| [es384])
    ecKeys <- decodeKeys [jwkWith "key-1" ec []]
    psToken <- tokenWith (rsaSignerFor JwsPs256 key) "key-1" []
    validate provider ecKeys psToken `shouldBe` unknownKey
    decodeJwkSet (json (jwksDocument [jwkWith "key-1" ec ["alg" .= ("PS256" :: Text)]]))
      `shouldSatisfy` either (T.isInfixOf "alg \"PS256\" is not supported") (const False)

  it "needs one declared algorithm for each RSA key when a policy allows RS256 and PS256" $ do
    one <- newRsaKey 2048
    two <- newRsaKey 2048
    ec <- p384Signer
    both <- allowing (es384 :| [ps256, rs256])
    let rsOne = rsaSignerFor JwsRs256 one
        psOne = rsaSignerFor JwsPs256 one
        psTwo = rsaSignerFor JwsPs256 two
        plain = undeclared rsOne
        ecKey = jwkWith "ec" ec []
        check provider document signer keyId expected = do
          token <- tokenWith signer keyId []
          for_ [document, reverse document] $ \keys -> do
            set <- decodeKeys keys
            validate provider set token `shouldBe` expected
    -- A separate key for each algorithm works.
    let separate = [jwkWith "rs" rsOne [], jwkWith "ps" psTwo [], ecKey]
    check both separate rsOne "rs" (Right "subject-1")
    check both separate psTwo "ps" (Right "subject-1")
    check both separate ec "ec" (Right "subject-1")
    -- An EC key fits one algorithm, so it does not need an alg.
    check both [jwkWith "ec" (undeclared ec) []] ec "ec" (Right "subject-1")
    -- A key without an alg is not used for either algorithm.
    for_ [rsOne, psOne] $ \signer -> do
      check both [jwkWith "key-1" plain [], ecKey] signer "key-1" (notUsable "key-1" noAlgorithm)
      -- Another key with the same key ID still is.
      check
        both
        [jwkWith "key-1" (undeclared psTwo) [], jwkWith "key-1" signer []]
        signer
        "key-1"
        (Right "subject-1")
    -- A key that is published for both is not used, whatever its key IDs are. The
    -- exponent is not what identifies it.
    for_ [("key-1", "key-1"), ("rs", "ps")] $ \(rsId, psId) ->
      for_ [[], ["e" .= ("Aw" :: Text)]] $ \exponent' -> do
        check
          both
          [jwkWith rsId rsOne [], jwkWith psId psOne exponent', ecKey]
          rsOne
          rsId
          (notUsable rsId forBoth)
        check
          both
          [jwkWith rsId rsOne exponent', jwkWith psId psOne [], ecKey]
          psOne
          psId
          (notUsable psId forBoth)
        check both [jwkWith rsId rsOne [], jwkWith psId psOne exponent', ecKey] ec "ec" (Right "subject-1")
    -- Publishing it twice for one algorithm is not a conflict.
    check both [jwkWith "a" psOne [], jwkWith "b" psOne []] psOne "b" (Right "subject-1")
    -- A key that does not fit the token does not change the unknown key error.
    check both [jwkWith "key-1" plain [], ecKey] ec "key-1" unknownKey
    -- With only one of the algorithms, the policy says what the key is for.
    for_ [(rs256 :| [es384], rsOne), (ps256 :| [es384], psOne)] $ \(policy, signer) -> do
      provider <- allowing policy
      check provider [jwkWith "key-1" plain []] signer "key-1" (Right "subject-1")
      check
        provider
        [jwkWith "rs" rsOne [], jwkWith "ps" psOne []]
        signer
        (if signer.signerAlgorithm == "RS256" then "rs" else "ps")
        (Right "subject-1")
    byDefault <- providerNamed "oidc" []
    check byDefault [jwkWith "key-1" plain []] rsOne "key-1" (Right "subject-1")

  -- A decision: an entry that cannot verify does not count as a use of the key. Only a
  -- set that still contains the entry refuses the key.
  it "does not consider an entry for the other algorithm that is unusable for verification" $ do
    key <- newRsaKey 2048
    both <- allowing (rs256 :| [ps256])
    let rs = rsaSignerFor JwsRs256 key
        ps = rsaSignerFor JwsPs256 key
        forEncryption = ["use" .= ("enc" :: Text)]
        forSigning = ["key_ops" .= ["sign" :: Text]]
    for_ [(rs, ps), (ps, rs)] $ \(signer, other) ->
      for_ [forEncryption, forSigning] $ \unusable -> do
        let document = [jwkWith "used" signer [], jwkWith "other" other unusable]
        token <- tokenWith signer "used" []
        for_ [document, reverse document] $ \keys -> do
          strict <- decodeKeys keys
          validate both strict token `shouldBe` Right "subject-1"
          -- The FromJSON instance keeps the entry for encryption, and skips the other.
          byShape <- either fail pure (eitherDecodeStrict (json (jwksDocument keys)))
          validate both byShape token
            `shouldBe` if unusable == forEncryption then notUsable "used" forBoth else Right "subject-1"
        -- A set that the caller builds contains what the caller puts in it.
        JwkSet used <- decodeKeys [jwkWith "used" signer []]
        JwkSet others <- decodeKeys [jwkWith "other" other []]
        let built = JwkSet (used <> [jwk {jwkUse = Just "enc"} | jwk <- others])
        validate both built token `shouldBe` notUsable "used" forBoth
        withStubProvider (jwksDocument document) $ \stub -> do
          atomically (writeTVar stub.stubToken token)
          stub.stubSignIn 0 (\provider -> provider {idTokenPolicy = allowOnly (rs256 :| [ps256])})
            >>= (`shouldBe` Right "subject-1")

  it "tells a sign-in why an RSA key is not used, and follows a correction of the key set" $ do
    one <- newRsaKey 2048
    two <- newRsaKey 2048
    let rsOne = rsaSignerFor JwsRs256 one
        psOne = rsaSignerFor JwsPs256 one
        psTwo = rsaSignerFor JwsPs256 two
        corrected = jwksDocument [jwkWith "rs" rsOne [], jwkWith "ps" psTwo []]
        mixed provider = provider {idTokenPolicy = allowOnly (rs256 :| [ps256])}
    for_
      [ ([jwkWith "rs" (undeclared rsOne) [], jwkWith "ps" psTwo []], noAlgorithm)
      , ([jwkWith "rs" rsOne [], jwkWith "ps" psTwo [], jwkWith "old" psOne []], forBoth)
      ]
      $ \(document, reason) -> withStubProvider (jwksDocument document) $ \stub -> do
        rsToken <- tokenWith rsOne "rs" []
        psToken <- tokenWith psTwo "ps" []
        let signIn token seconds change =
              atomically (writeTVar stub.stubToken token) >> stub.stubSignIn seconds change
            fetchesShouldBe expected = readTVarIO stub.stubFetches >>= (`shouldBe` expected)
        signIn rsToken 0 mixed >>= (`shouldBe` notUsable "rs" reason)
        fetchesShouldBe 1
        -- The other keys work, and so does this one for a provider with one algorithm.
        signIn psToken 0 mixed >>= (`shouldBe` Right "subject-1")
        signIn rsToken 0 id >>= (`shouldBe` Right "subject-1")
        fetchesShouldBe 1
        -- It causes the same limited refresh as a skipped key, and a failure keeps the reason.
        for_ [1, 2] $ \seconds -> signIn rsToken seconds mixed >>= (`shouldBe` notUsable "rs" reason)
        fetchesShouldBe 2
        atomically (writeTVar stub.stubKeys (jwksDocument []))
        signIn rsToken 11 mixed >>= (`shouldBe` notUsable "rs" reason)
        fetchesShouldBe 3
        atomically (writeTVar stub.stubKeys corrected)
        signIn rsToken 21 mixed >>= (`shouldBe` Right "subject-1")
        signIn psToken 21 mixed >>= (`shouldBe` Right "subject-1")
        fetchesShouldBe 4
  where
    wrongSignature = Left (OAuthInvalidIdTokenClaims "id_token signature is invalid")
    unknownKey = Left (OAuthUnknownIdTokenKey "key-1")
    noAlgorithm = "the RSA key does not have an alg, and the policy allows RS256 and PS256"
    forBoth = "the RSA key is published for both RS256 and PS256"
    notUsable keyId reason =
      Left (OAuthInvalidTokenResponse ("The provider's key " <> keyId <> " is not usable: " <> reason))

{- | Checks one group of vectors, and gives the algorithm of each accepted one. The
published results are for the parameters of the group, so only a group with the
parameters of the algorithm can have valid signatures here.
-}
checkGroup :: VectorGroup -> IO [Maybe JwsRsa]
checkGroup group = do
  let publicKey = group.groupKey
      parametersFit =
        group.groupHash == "SHA-256"
          && case group.groupAlgorithm of
            JwsRs256 -> True
            JwsPs256 -> group.groupMgfHash == Just "SHA-256" && group.groupSaltLength == Just 32
      other = if group.groupAlgorithm == JwsRs256 then JwsPs256 else JwsRs256
  traverse
    ( \(Vector testId message signature result) -> do
        let valid = parametersFit && result == "valid"
            name = T.unpack group.groupFile <> " tcId " <> show testId
        unless (verifyJwsRsa group.groupAlgorithm publicKey message signature == valid) $
          expectationFailure (name <> ": expected valid = " <> show valid)
        when (valid && verifyJwsRsa other publicKey message signature) $
          expectationFailure (name <> ": accepted for the other RSA algorithm")
        pure (if valid then Just group.groupAlgorithm else Nothing)
    )
    group.groupTests
