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
  lookupJwksCache,
  storeJwksCache,
) where

import Control.Monad (void, when)
import Data.Aeson (FromJSON (..), withObject, (.:), (.:?))
import Data.Aeson.Types (Parser, parseMaybe)
import Data.ByteString (ByteString)
import Data.List (intersect, nub)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (NominalDiffTime, UTCTime, diffUTCTime)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import Haskavel.OAuth.KeySet (
  CachedKeySet (..),
  HasKeySetCache (..),
  KeySetCache,
  cacheClock,
  decodeKeySet,
  keySetAge,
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

-- | Refuses a key whose @key_ops@ does not allow signature verification.
instance FromJSON Jwk where
  parseJSON = withObject "Jwk" $ \obj -> do
    use <- obj .:? "use"
    obj .:? "key_ops" >>= mapM_ (checkKeyOperations use)
    Jwk
      <$> obj .:? "kid"
      <*> obj .: "kty"
      <*> obj .:? "alg"
      <*> obj .:? "use"
      <*> obj .:? "n"
      <*> obj .:? "e"
      <*> obj .:? "crv"
      <*> obj .:? "x"
      <*> obj .:? "y"

{- | RFC 7517 @{ "keys": [...] }@ document. Decoding skips an entry that is not
a well-formed 'Jwk', as RFC 7517 section 5 recommends, so that one broken key
does not disable the others. A token that names a skipped key is refused,
because the key is not in the set. Aeson removes duplicate members before this
instance runs, so use 'decodeJwkSet' for bytes from a provider.
-}
newtype JwkSet = JwkSet {unJwkSet :: [Jwk]}
  deriving stock (Eq, Show)

instance FromJSON JwkSet where
  parseJSON = withObject "JwkSet" $ \obj ->
    JwkSet . mapMaybe (parseMaybe parseJSON) <$> obj .: "keys"

{- | Decodes a provider's key set. It skips an entry that is not well formed or
that has duplicate members. It refuses a document with duplicate members of its
own, and a document without any usable key.
-}
decodeJwkSet :: ByteString -> Either Text JwkSet
decodeJwkSet bytes = JwkSet . fst <$> decodeKeySet bytes

-- | A process-local cache of key sets, keyed by the provider @jwks_uri@.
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

{- | Returns a cached key set only when it is younger than the supplied
maximum age, by the supplied time and by elapsed time. A missing or stale entry returns 'Nothing' so the caller fetches.
-}
lookupJwksCache ::
  JwksCache ->
  Text ->
  UTCTime ->
  NominalDiffTime ->
  IO (Maybe JwkSet)
lookupJwksCache (JwksCache cache) uri now maxAge = do
  cached <- lookupKeySet cache uri
  case cached of
    Nothing -> pure Nothing
    Just keySet -> do
      elapsed <- keySetAge cache keySet
      let age = diffUTCTime now keySet.cachedAt
      pure $
        if age >= 0 && max age elapsed <= maxAge
          then Just keySet.cachedKeys
          else Nothing

-- | Stores a successfully fetched key set under its provider @jwks_uri@.
storeJwksCache :: JwksCache -> Text -> UTCTime -> JwkSet -> IO ()
storeJwksCache (JwksCache cache) uri now keySet = do
  since <- cacheClock cache
  void (storeKeySet cache uri now since keySet [])
