{-# OPTIONS_HADDOCK hide #-}

{- |
Module      : Haskavel.OAuth.IdTokenAlgorithm
Description : Constructors of the ID token algorithms that Haskavel verifies.
License     : MIT

Not exposed by the library. "Haskavel.OAuth.IdTokenPolicy" exports the type
without its constructors, so a later algorithm is not a breaking change.
-}
module Haskavel.OAuth.IdTokenAlgorithm (
  IdTokenAlgorithm (..),
  idTokenAlgorithmName,
  supportedIdTokenAlgorithms,
) where

import Data.Text (Text)
import Data.Text qualified as T
import Haskavel.OAuth.JwsEcdsa (JwsEcdsa (..), jwsEcdsaName)

{- | A signature algorithm that Haskavel can verify on an ID token. @none@ and
the @HS*@ family do not have a value of this type, so a policy cannot allow them.
-}
data IdTokenAlgorithm
  = IdTokenRs256
  | IdTokenEcdsa !JwsEcdsa
  deriving stock (Eq, Ord)

-- | Shows the JOSE name, for example @ES384@.
instance Show IdTokenAlgorithm where
  show = T.unpack . idTokenAlgorithmName

-- | The JOSE @alg@ value, for example @ES384@.
idTokenAlgorithmName :: IdTokenAlgorithm -> Text
idTokenAlgorithmName IdTokenRs256 = "RS256"
idTokenAlgorithmName (IdTokenEcdsa ecdsa) = jwsEcdsaName ecdsa

-- | Every algorithm that a policy can name. This is not the default policy.
supportedIdTokenAlgorithms :: [IdTokenAlgorithm]
supportedIdTokenAlgorithms = [IdTokenRs256, IdTokenEcdsa JwsEs256, IdTokenEcdsa JwsEs384]
