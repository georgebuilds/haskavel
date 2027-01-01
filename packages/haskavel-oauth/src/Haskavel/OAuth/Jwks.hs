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
  JwksCache,
  newJwksCache,
  lookupJwksCache,
  storeJwksCache,
) where

import Control.Concurrent.MVar (MVar, modifyMVar_, newMVar, withMVar)
import Data.Aeson (FromJSON (..), withObject, (.:), (.:?))
import Data.Aeson.Types (parseMaybe)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Time (NominalDiffTime, UTCTime, diffUTCTime)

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

instance FromJSON Jwk where
  parseJSON = withObject "Jwk" $ \obj ->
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
because the key is not in the set.
-}
newtype JwkSet = JwkSet {unJwkSet :: [Jwk]}
  deriving stock (Eq, Show)

instance FromJSON JwkSet where
  parseJSON = withObject "JwkSet" $ \obj ->
    JwkSet . mapMaybe (parseMaybe parseJSON) <$> obj .: "keys"

data CachedJwks = CachedJwks
  { cachedJwksAt :: !UTCTime
  , cachedJwksSet :: !JwkSet
  }

newtype JwksCache = JwksCache (MVar (Map Text CachedJwks))

-- | Creates an empty process-local cache.
newJwksCache :: IO JwksCache
newJwksCache = JwksCache <$> newMVar Map.empty

{- | Returns a cached key set only when it is younger than the supplied
maximum age. A missing or stale entry returns 'Nothing' so the caller fetches.
-}
lookupJwksCache ::
  JwksCache ->
  Text ->
  UTCTime ->
  NominalDiffTime ->
  IO (Maybe JwkSet)
lookupJwksCache (JwksCache cacheVar) uri now maxAge =
  withMVar cacheVar $ \cache ->
    pure $
      case Map.lookup uri cache of
        Just cached
          | let age = diffUTCTime now cached.cachedJwksAt
          , age >= 0
          , age <= maxAge ->
              Just cached.cachedJwksSet
        _ -> Nothing

-- | Stores a successfully fetched key set under its provider @jwks_uri@.
storeJwksCache :: JwksCache -> Text -> UTCTime -> JwkSet -> IO ()
storeJwksCache (JwksCache cacheVar) uri now keySet =
  modifyMVar_ cacheVar $ \cache ->
    pure (Map.insert uri (CachedJwks now keySet) cache)
