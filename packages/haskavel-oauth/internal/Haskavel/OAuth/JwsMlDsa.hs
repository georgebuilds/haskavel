{-# OPTIONS_HADDOCK hide #-}

{- |
Module      : Haskavel.OAuth.JwsMlDsa
Description : ML-DSA signature verification for compact JWS (RFC 9964).
License     : MIT

Not exposed by the library. It is a separate module so that the published NIST
and Wycheproof vectors can run against it, because their messages are not JWTs.
-}
module Haskavel.OAuth.JwsMlDsa (
  JwsMlDsa (..),
  jwsMlDsaName,
  checkJwsMlDsaKey,
  verifyJwsMlDsa,
  verifyMlDsaWithContext,
) where

import Control.Monad (unless, when)
import Crypto.Error (maybeCryptoError)
import Crypto.PubKey.MLDSA (MLDSA, MLDSA44, MLDSA65, MLDSA87)
import Crypto.PubKey.MLDSA qualified as MLDSA
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Text qualified as T

-- | The ML-DSA algorithms of RFC 9964. Each name fixes the parameter set of FIPS 204.
data JwsMlDsa = JwsMlDsa44 | JwsMlDsa65 | JwsMlDsa87
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | The JOSE @alg@ value.
jwsMlDsaName :: JwsMlDsa -> Text
jwsMlDsaName JwsMlDsa44 = "ML-DSA-44"
jwsMlDsaName JwsMlDsa65 = "ML-DSA-65"
jwsMlDsaName JwsMlDsa87 = "ML-DSA-87"

{- | Checks the length of a raw public key. An ML-DSA key does not have any other
structure to check. Each algorithm has its own length, so a key fits only one.
-}
checkJwsMlDsaKey :: JwsMlDsa -> ByteString -> Either Text ()
checkJwsMlDsaKey algorithm publicKey =
  checkLength algorithm "public key" (sizes algorithm).publicKeyBytes publicKey

{- | Verifies a signature against a raw public key. RFC 9964 section 5 requires pure
ML-DSA with an empty context, so a signature for another context or for the
pre-hash variant is refused.
-}
verifyJwsMlDsa ::
  JwsMlDsa ->
  -- | Public key
  ByteString ->
  -- | Signed message
  ByteString ->
  -- | Signature
  ByteString ->
  Either Text ()
verifyJwsMlDsa = verifyMlDsaWithContext MLDSA.emptyContext

-- | The same check with another context. Only the published vectors use it.
verifyMlDsaWithContext ::
  MLDSA.Context -> JwsMlDsa -> ByteString -> ByteString -> ByteString -> Either Text ()
verifyMlDsaWithContext context algorithm publicKey message signature = do
  checkJwsMlDsaKey algorithm publicKey
  checkLength algorithm "signature" (sizes algorithm).signatureBytes signature
  unless verified $ Left "id_token signature is invalid"
  where
    verified = case algorithm of
      JwsMlDsa44 -> verifyWith (Proxy @MLDSA44)
      JwsMlDsa65 -> verifyWith (Proxy @MLDSA65)
      JwsMlDsa87 -> verifyWith (Proxy @MLDSA87)
    verifyWith :: forall p. MLDSA p => Proxy p -> Bool
    verifyWith _ =
      maybe False (\(key, sig) -> MLDSA.verify key context message sig) $ do
        key <- maybeCryptoError (MLDSA.verificationKey @p publicKey)
        sig <- maybeCryptoError (MLDSA.signature @p signature)
        Just (key, sig)

data Sizes = Sizes
  { publicKeyBytes :: !Int
  , signatureBytes :: !Int
  }

-- | FIPS 204 table 2, which RFC 9964 section 5 repeats.
sizes :: JwsMlDsa -> Sizes
sizes JwsMlDsa44 = Sizes {publicKeyBytes = 1312, signatureBytes = 2420}
sizes JwsMlDsa65 = Sizes {publicKeyBytes = 1952, signatureBytes = 3309}
sizes JwsMlDsa87 = Sizes {publicKeyBytes = 2592, signatureBytes = 4627}

checkLength :: JwsMlDsa -> Text -> Int -> ByteString -> Either Text ()
checkLength algorithm label expected bytes =
  when (BS.length bytes /= expected) $
    Left (jwsMlDsaName algorithm <> " " <> label <> " must be " <> T.pack (show expected) <> " bytes")
