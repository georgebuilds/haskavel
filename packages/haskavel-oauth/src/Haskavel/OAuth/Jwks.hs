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
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Parser, parseMaybe)
import Data.ByteString (ByteString)
import Data.List (find, intersect, nub)
import Data.Maybe (isNothing, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (NominalDiffTime, UTCTime)
import Haskavel.OAuth.IdTokenAlgorithm (IdTokenAlgorithm (..))
import Haskavel.OAuth.IdTokenPolicy (idTokenAlgorithmName)
import Haskavel.OAuth.JwsEcdsa (JwsEcdsa (..), jwsEcdsaCurve)
import Haskavel.OAuth.JwsMlDsa (jwsMlDsaName)
import Haskavel.OAuth.JwsRsa (JwsRsa (..))
import Haskavel.OAuth.KeyMaterial (ecdsaCoordinates, mlDsaPublicKey, rsaPublicKey)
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
import Haskavel.Services (Clock, systemClock)

{- | One JSON Web Key with the fields needed for RSA (RS256 and PS256),
P-256 ECDSA (ES256), P-384 ECDSA (ES384), and ML-DSA signature verification. Unsupported
key types remain parseable so an unrelated key in a provider's set does not invalidate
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
  , jwkPublicKey :: !(Maybe Text)
  -- ^ The member @pub@ of an @AKP@ key (RFC 9964). Other key types do not have it.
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
absent member would remove a restriction. An @AKP@ key with the private member @priv@
is refused, because RFC 9964 does not allow it in a public key.
-}
instance FromJSON Jwk where
  parseJSON = withObject "Jwk" $ \obj -> do
    use <- obj .:! "use"
    obj .:! "key_ops" >>= mapM_ (checkKeyOperations use)
    keyType <- obj .: "kty"
    when (keyType == "AKP" && KeyMap.member "priv" obj) $
      fail "the published key has the private member priv"
    Jwk
      <$> obj .:! "kid"
      <*> pure keyType
      <*> obj .:! "alg"
      <*> pure use
      <*> obj .:? "n"
      <*> obj .:? "e"
      <*> obj .:? "crv"
      <*> obj .:? "x"
      <*> obj .:? "y"
      <*> if keyType == "AKP" then obj .:? "pub" else pure Nothing

{- | Checks that a key could verify an ID token: it has a key ID, it is not limited
to another use or algorithm, and its public key values are valid.
-}
instance VerificationKey Jwk where
  checkVerificationKey jwk = do
    when (isNothing jwk.jwkKeyId) $ Left "the key does not have a kid"
    unless (maybe True (== "sig") jwk.jwkUse) $ refuse "use" jwk.jwkUse
    case (jwk.jwkKeyType, jwk.jwkCurve) of
      ("RSA", _) -> do
        checkAlgorithm [IdTokenRsa JwsRs256, IdTokenRsa JwsPs256]
        void (rsaPublicKey jwk.jwkRsaModulus jwk.jwkRsaExponent)
      ("EC", Just curve)
        | Just ecdsa <- find ((== curve) . jwsEcdsaCurve) [JwsEs256, JwsEs384] -> do
            checkAlgorithm [IdTokenEcdsa ecdsa]
            void (ecdsaCoordinates ecdsa jwk.jwkX jwk.jwkY)
      ("EC", curve) -> refuse "crv" curve
      ("AKP", _) ->
        -- The algorithm defines what pub means, so RFC 9964 requires alg.
        case find ((== jwk.jwkAlgorithm) . Just . jwsMlDsaName) [minBound .. maxBound] of
          Just mlDsa -> void (mlDsaPublicKey mlDsa jwk.jwkPublicKey)
          Nothing -> refuse "alg" jwk.jwkAlgorithm
      (keyType, _) -> refuse "kty" (Just keyType)
    where
      refuse member value =
        Left (member <> " " <> maybe "(absent)" (T.pack . show) value <> " is not supported")
      checkAlgorithm algorithms =
        unless (maybe True (`elem` map idTokenAlgorithmName algorithms) jwk.jwkAlgorithm) $
          refuse "alg" jwk.jwkAlgorithm

{- | RFC 7517 @{ "keys": [...] }@ document. The 'FromJSON' instance checks only the
shape and the @key_ops@ of each entry. It skips an entry that does not decode as
a 'Jwk', as RFC 7517 section 5 recommends, and the result can be empty. Aeson
removes duplicate members before the instance runs. Use 'decodeJwkSet' for bytes
from a provider.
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

{- | A process-local cache of key sets, keyed by the provider @jwks_uri@ without
surrounding whitespace. Use a separate cache for each HTTP manager that trusts
different certificates.
-}
newtype JwksCache = JwksCache (KeySetCache JwkSet)

instance HasKeySetCache JwkSet JwksCache where
  keySetCache (JwksCache cache) = cache

-- | Creates an empty process-local cache that uses the system clock.
newJwksCache :: IO JwksCache
newJwksCache = newJwksCacheWithClock systemClock

{- | Creates an empty cache with another clock, such as the @clock@ of an
'Haskavel.Core.App.AppEnv' when you build a runtime yourself, or the clock of a test.
'Haskavel.OAuth.Provider.exchangeAuthorizationCode' reads this clock when it checks
the age of the keys and when it starts a key request. The @monotonicNsec@ of the
clock must not go backwards.

Both actions of the clock must return promptly and must not wait for anything. They
run while the cache is locked. An action that blocks holds up every sign-in that uses
the cache, and 'closeJwksCache', and therefore also the shutdown. 'systemClock' is safe.
-}
newJwksCacheWithClock :: Clock -> IO JwksCache
newJwksCacheWithClock clock = JwksCache <$> newKeySetCache clock

{- | Refuses new key requests and ends the running ones. Sign-ins that wait for a
key request fail at once. The call then waits up to one second for the requests to
end. A request that is in a DNS lookup can end later, and its result is ignored.
You can call this more than once.

'Haskavel.OAuth.Routes.defaultOAuthRuntime' closes its cache when Haskavel's server
shuts down, after it has tried to drain the open requests. In every other case, the
code that created the cache must close it after its last sign-in: when you build an 'Haskavel.OAuth.Routes.OAuthRuntime' yourself,
when you replace a runtime, or when you run the application in a server of your own.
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

{- | Stores a successfully fetched key set under its provider @jwks_uri@. Its age
counts from the supplied 'UTCTime' and from the elapsed time of the cache's own clock.
-}
storeJwksCache :: JwksCache -> Text -> UTCTime -> JwkSet -> IO ()
storeJwksCache (JwksCache cache) = storeKeySet cache
