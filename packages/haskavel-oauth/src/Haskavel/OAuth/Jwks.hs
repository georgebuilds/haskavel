{- |
Module      : Haskavel.OAuth.Jwks
Description : JWK/JWKS parsing and bounded cache for OIDC ID token signature verification.
License     : MIT

Parses RFC 7517 JSON Web Key Sets and provides a process-local, time-bounded
cache keyed by the provider @jwks_uri@. The HTTP fetch stays in
"Haskavel.OAuth.Provider"; this module owns only the wire types and cache.
-}
module Haskavel.OAuth.Jwks (
  Jwk (..),
  JwkSet (..),
  decodeJwkSet,
  JwksCache,
  newJwksCache,
  newJwksCacheWithClock,
  closeJwksCache,
  lookupJwksCache,
  storeJwksCache,
) where

import Control.Monad (unless, void, when)
import Data.Aeson (FromJSON (..), withObject, (.:), (.:!), (.:?))
import Data.Aeson.Types (Parser, parseMaybe)
import Data.ByteString (ByteString)
import Data.List (find, intersect, nub)
import Data.Maybe (isNothing, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (NominalDiffTime, UTCTime)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import Haskavel.OAuth.IdTokenAlgorithm (IdTokenAlgorithm (..))
import Haskavel.OAuth.IdTokenPolicy (idTokenAlgorithmName)
import Haskavel.OAuth.JwsEcdsa (JwsEcdsa (..), jwsEcdsaCurve)
import Haskavel.OAuth.KeyMaterial (ecdsaCoordinates, rsaPublicKey)
import Haskavel.OAuth.KeySet (
  CachedKeySet (..),
  HasKeySetCache (..),
  KeySetCache,
  VerificationKey (..),
  closeKeySetCache,
  decodeKeySet,
  lookupKeySet,
  newKeySetCache,
  storeKeySet,
 )

{- | One JSON Web Key with the fields needed for RSA (RS256), P-256 ECDSA
(ES256), and P-384 ECDSA (ES384) signature verification. Unsupported key types
remain parseable so an unrelated key in a provider's set does not invalidate
the whole document.
-}
data Jwk = Jwk
  { jwkKeyId :: !(Maybe Text)
  , jwkKeyType :: !Text
  , jwkAlgorithm :: !(Maybe Text)
  , jwkUse :: !(Maybe Text)
  , jwkRsaModulus :: !(Maybe Text)
  , jwkRsaExponent :: !(Maybe Text)
  , jwkCurve :: !(Maybe Text)
  , jwkX :: !(Maybe Text)
  , jwkY :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

{- | RFC 7517 section 4.3: operations must be unique and consistent with @use@.
Verification also needs the @verify@ operation. Unknown operations are allowed.
-}
checkKeyOperations :: Maybe Text -> [Text] -> Parser ()
checkKeyOperations use operations = do
  when (nub operations /= operations) $ fail "key_ops has duplicate operations"
  when ("verify" `notElem` operations) $ fail "key_ops does not allow verify"
  let unrelated = operations `intersect` encryptionOperations
  when (use == Just "sig" && not (null unrelated)) $
    fail ("key_ops contradicts use: " <> T.unpack (T.intercalate ", " unrelated))
  where
    encryptionOperations =
      ["encrypt", "decrypt", "wrapKey", "unwrapKey", "deriveKey", "deriveBits"]

{- | Refuses a key whose @key_ops@ does not allow signature verification. A @null@
in @kid@, @alg@, @use@, or @key_ops@ is refused too, because reading it as an
absent member would remove a restriction.
-}
instance FromJSON Jwk where
  parseJSON = withObject "Jwk" $ \obj -> do
    use <- obj .:! "use"
    obj .:! "key_ops" >>= mapM_ (checkKeyOperations use)
    Jwk
      <$> obj .:! "kid"
      <*> obj .: "kty"
      <*> obj .:! "alg"
      <*> pure use
      <*> obj .:? "n"
      <*> obj .:? "e"
      <*> obj .:? "crv"
      <*> obj .:? "x"
      <*> obj .:? "y"

{- | Checks that a key could verify an ID token: it has a key ID, it is not limited
to another use or algorithm, and its public key values are valid.
-}
instance VerificationKey Jwk where
  checkVerificationKey jwk = do
    when (isNothing jwk.jwkKeyId) $ Left "the key does not have a kid"
    unless (maybe True (== "sig") jwk.jwkUse) $ refuse "use" jwk.jwkUse
    case (jwk.jwkKeyType, jwk.jwkCurve) of
      ("RSA", _) -> do
        checkAlgorithm IdTokenRs256
        void (rsaPublicKey jwk.jwkRsaModulus jwk.jwkRsaExponent)
      ("EC", Just curve)
        | Just ecdsa <- find ((== curve) . jwsEcdsaCurve) [JwsEs256, JwsEs384] -> do
            checkAlgorithm (IdTokenEcdsa ecdsa)
            void (ecdsaCoordinates ecdsa jwk.jwkX jwk.jwkY)
      ("EC", curve) -> refuse "crv" curve
      (keyType, _) -> refuse "kty" (Just keyType)
    where
      refuse member value =
        Left (member <> " " <> maybe "(absent)" (T.pack . show) value <> " is not supported")
      checkAlgorithm algorithm =
        unless (maybe True (== idTokenAlgorithmName algorithm) jwk.jwkAlgorithm) $
          refuse "alg" jwk.jwkAlgorithm

{- | RFC 7517 @{ "keys": [...] }@ document. The 'FromJSON' instance checks only the
shape. It skips an entry that is not a well-formed 'Jwk', as RFC 7517 section 5
recommends, and the result can be empty. Aeson removes duplicate members before
the instance runs. Use 'decodeJwkSet' for bytes from a provider.
-}
newtype JwkSet = JwkSet {unJwkSet :: [Jwk]}
  deriving stock (Eq, Show)

instance FromJSON JwkSet where
  parseJSON = withObject "JwkSet" $ \obj ->
    JwkSet . mapMaybe (parseMaybe parseJSON) <$> obj .: "keys"

{- | Decodes a provider's key set and keeps the keys that could verify an ID token.
It skips an entry that is not well formed, that has duplicate members, that has
another use, type, curve, or algorithm, or whose public key values are not valid.
It refuses a document with duplicate top-level members, and a document without
any usable key. The error gives the reasons. Duplicate members inside other
top-level members are not checked.
-}
decodeJwkSet :: ByteString -> Either Text JwkSet
decodeJwkSet bytes = JwkSet . fst <$> decodeKeySet bytes

{- | A process-local cache of key sets, keyed by the provider @jwks_uri@. Use a
separate cache for each HTTP manager that trusts different certificates.
-}
newtype JwksCache = JwksCache (KeySetCache JwkSet)

instance HasKeySetCache JwkSet JwksCache where
  keySetCache (JwksCache cache) = cache

-- | Creates an empty process-local cache.
newJwksCache :: IO JwksCache
newJwksCache = newJwksCacheWithClock getMonotonicTimeNSec

{- | Creates an empty cache with another source of elapsed nanoseconds, such as
@monotonicNsec@ of a test clock. The source must not go backwards.
-}
newJwksCacheWithClock :: IO Word64 -> IO JwksCache
newJwksCacheWithClock clock = JwksCache <$> newKeySetCache clock

{- | Ends the key requests that are running for this cache and refuses new ones.
Sign-ins that wait for a key request fail. 'Haskavel.OAuth.Routes.defaultOAuthRuntime'
closes its cache when the application shuts down. Close a cache that you created
yourself when you stop using it. A key request ends after 10 seconds in any case.
-}
closeJwksCache :: JwksCache -> IO ()
closeJwksCache (JwksCache cache) = closeKeySetCache cache

{- | Returns a cached key set that is not older than the supplied maximum age. The
age is the larger of two values: the time up to the supplied 'UTCTime', and the
elapsed time of the cache's own clock. A missing or older entry returns 'Nothing'
so the caller fetches.
-}
lookupJwksCache ::
  JwksCache ->
  Text ->
  UTCTime ->
  NominalDiffTime ->
  IO (Maybe JwkSet)
lookupJwksCache (JwksCache cache) uri now maxAge =
  fmap (.cachedKeys) <$> lookupKeySet cache uri now maxAge

-- | Stores a successfully fetched key set under its provider @jwks_uri@.
storeJwksCache :: JwksCache -> Text -> UTCTime -> JwkSet -> IO ()
storeJwksCache (JwksCache cache) = storeKeySet cache
