module Main (main) where

import Haskavel.OAuth.IdTokenEs384Spec qualified as IdTokenEs384Spec
import Haskavel.OAuth.IdTokenPolicySpec qualified as IdTokenPolicySpec
import Haskavel.OAuthSpec qualified as OAuthSpec
import Test.Hspec (hspec)

main :: IO ()
main = hspec $ do
  IdTokenEs384Spec.spec
  IdTokenPolicySpec.spec
  OAuthSpec.spec
