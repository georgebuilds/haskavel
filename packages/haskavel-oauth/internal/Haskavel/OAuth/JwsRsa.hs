{-# OPTIONS_HADDOCK hide #-}

{- |
Module      : Haskavel.OAuth.JwsRsa
Description : RS256 and PS256 signature verification for compact JWS.
License     : MIT

Not exposed by the library. It is a separate module so that the published
Wycheproof vectors can run against it, because their messages are not JWTs.
-}
module Haskavel.OAuth.JwsRsa (
  JwsRsa (..),
  jwsRsaName,
  verifyJwsRsa,
) where

import Crypto.Hash (Digest, SHA256 (..), hash)
import Crypto.PubKey.RSA.PKCS15 qualified as PKCS15
import Crypto.PubKey.RSA.PSS qualified as PSS
import Crypto.PubKey.RSA.Types (PublicKey)
import Data.ByteString (ByteString)
import Data.Text (Text)

-- | The RSA signature algorithms that Haskavel verifies. Both use the same key type.
data JwsRsa = JwsRs256 | JwsPs256
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | The JOSE @alg@ value.
jwsRsaName :: JwsRsa -> Text
jwsRsaName JwsRs256 = "RS256"
jwsRsaName JwsPs256 = "PS256"

{- | Whether the signature of the message is valid. The key must have passed
'Haskavel.OAuth.KeyMaterial.rsaPublicKey'.

@PS256@ uses SHA-256 for the message and for MGF1, and a salt of exactly 32 bytes
(RFC 7518 section 3.5). These are crypton's default parameters for SHA-256. crypton
also refuses an RSA result that is wider than the encoded message, which is possible
when the modulus has 8k + 1 bits (RFC 8017 section 8.1.2). The tests check both.
-}
verifyJwsRsa :: JwsRsa -> PublicKey -> ByteString -> ByteString -> Bool
verifyJwsRsa algorithm publicKey message =
  case algorithm of
    JwsRs256 -> PKCS15.verifyDigest publicKey digest
    JwsPs256 -> PSS.verifyDigest (PSS.defaultPSSParams SHA256) publicKey digest
  where
    digest = hash message :: Digest SHA256
