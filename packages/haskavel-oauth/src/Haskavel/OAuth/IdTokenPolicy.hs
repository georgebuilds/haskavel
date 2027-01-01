{- |
Module      : Haskavel.OAuth.IdTokenPolicy
Description : Per-provider allowlist of ID token signature algorithms.
License     : MIT

Each OIDC provider has an 'IdTokenPolicy'. An ID token whose @alg@ header is
not in the policy is refused before a key is selected. To accept only @ES384@:

> provider {idTokenPolicy = allowOnly (es384 :| [])}
-}
module Haskavel.OAuth.IdTokenPolicy (
  -- * Algorithms
  IdTokenAlgorithm,
  rs256,
  ps256,
  es256,
  es384,
  mlDsa44,
  mlDsa65,
  mlDsa87,
  idTokenAlgorithmName,
  parseIdTokenAlgorithm,

  -- * Policies
  IdTokenPolicy,
  defaultIdTokenPolicy,
  allowOnly,
  allowsAlgorithm,
) where

import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Haskavel.OAuth.IdTokenAlgorithm (
  IdTokenAlgorithm (..),
  idTokenAlgorithmName,
  supportedIdTokenAlgorithms,
 )
import Haskavel.OAuth.JwsEcdsa (JwsEcdsa (..))
import Haskavel.OAuth.JwsMlDsa (JwsMlDsa (..))
import Haskavel.OAuth.JwsRsa (JwsRsa (..))

-- | RSA PKCS #1 v1.5 with SHA-256.
rs256 :: IdTokenAlgorithm
rs256 = IdTokenRsa JwsRs256

{- | RSASSA-PSS with SHA-256 for the message and for MGF1, and a salt of 32 bytes.
It is not in 'defaultIdTokenPolicy'.

A policy that allows both 'rs256' and 'ps256' needs to know which algorithm each RSA
key is for. With such a policy, Haskavel uses each RSA key that can verify for exactly
one of them. It does not use an RSA key without an @alg@, or one whose modulus the
'Haskavel.OAuth.Jwks.JwkSet' contains for both algorithms, also under two key IDs.

Every RSA entry in the 'Haskavel.OAuth.Jwks.JwkSet' counts, and an entry that was skipped
during decoding does not:

* 'Haskavel.OAuth.Jwks.decodeJwkSet', which the sign-in uses, skips every entry that
  could not verify an ID token.
* The @FromJSON@ instance skips an entry that is not well formed, or whose @key_ops@ does
  not allow @verify@. It can keep another entry that could not verify, for example one
  with @"use": "enc"@ and without @key_ops@.
* A set that is built by hand contains what the caller puts in it.

The check covers one key set under one policy. It does not compare providers, policies,
or earlier key sets.
-}
ps256 :: IdTokenAlgorithm
ps256 = IdTokenRsa JwsPs256

-- | ECDSA on P-256 with SHA-256.
es256 :: IdTokenAlgorithm
es256 = IdTokenEcdsa JwsEs256

-- | ECDSA on P-384 with SHA-384.
es384 :: IdTokenAlgorithm
es384 = IdTokenEcdsa JwsEs384

{- | ML-DSA-44 (FIPS 204, RFC 9964). It is not in 'defaultIdTokenPolicy'.

The implementation is @mldsa-native@, which is part of crypton. Its authors
prove the absence of specific classes of undefined behaviour in the C backend, and the
functional correctness and memory safety of individual assembly routines. This does not
prove the complete verifier as shipped in crypton. We did not find an independent formal
audit, and we did not test a real provider. Read the limits in the OAuth guide before you
allow it.

A provider's key must have the type @AKP@ and declare the same @alg@.
-}
mlDsa44 :: IdTokenAlgorithm
mlDsa44 = IdTokenMlDsa JwsMlDsa44

-- | ML-DSA-65. The limits of 'mlDsa44' apply, and it is not in 'defaultIdTokenPolicy'.
mlDsa65 :: IdTokenAlgorithm
mlDsa65 = IdTokenMlDsa JwsMlDsa65

-- | ML-DSA-87. The limits of 'mlDsa44' apply, and it is not in 'defaultIdTokenPolicy'.
mlDsa87 :: IdTokenAlgorithm
mlDsa87 = IdTokenMlDsa JwsMlDsa87

{- | Reads a JOSE @alg@ name. Names are case-sensitive, and an algorithm that
Haskavel does not verify (including @none@ and @HS256@) gives 'Nothing'.
-}
parseIdTokenAlgorithm :: Text -> Maybe IdTokenAlgorithm
parseIdTokenAlgorithm name =
  find ((== name) . idTokenAlgorithmName) supportedIdTokenAlgorithms

-- | The algorithms that a provider may sign ID tokens with. It is never empty.
newtype IdTokenPolicy = IdTokenPolicy (Set IdTokenAlgorithm)
  deriving stock (Eq)

-- | Shows the allowed JOSE names, for example @[RS256,ES256,ES384]@.
instance Show IdTokenPolicy where
  show (IdTokenPolicy allowed) = show (Set.toList allowed)

{- | Allows @RS256@, @ES256@, and @ES384@, and not @PS256@ or ML-DSA. An algorithm that
a later version adds does not join this policy automatically.
-}
defaultIdTokenPolicy :: IdTokenPolicy
defaultIdTokenPolicy = allowOnly (rs256 :| [es256, es384])

-- | Allows the listed algorithms and refuses every other one.
allowOnly :: NonEmpty IdTokenAlgorithm -> IdTokenPolicy
allowOnly (first :| rest) = IdTokenPolicy (Set.fromList (first : rest))

-- | Whether the policy allows the algorithm.
allowsAlgorithm :: IdTokenPolicy -> IdTokenAlgorithm -> Bool
allowsAlgorithm (IdTokenPolicy allowed) algorithm = Set.member algorithm allowed
