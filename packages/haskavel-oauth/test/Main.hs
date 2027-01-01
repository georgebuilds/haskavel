module Main (main) where

import Haskavel.OAuth.IdTokenEs384Spec qualified as IdTokenEs384Spec
import Haskavel.OAuth.IdTokenMlDsaSpec qualified as IdTokenMlDsaSpec
import Haskavel.OAuth.IdTokenPolicySpec qualified as IdTokenPolicySpec
import Haskavel.OAuth.IdTokenRsaSpec qualified as IdTokenRsaSpec
import Haskavel.OAuth.KeySetSpec qualified as KeySetSpec
import Haskavel.OAuthSpec qualified as OAuthSpec
import Test.Hspec (hspec)

main :: IO ()
main = hspec $ do
  IdTokenEs384Spec.spec
  IdTokenMlDsaSpec.spec
  IdTokenPolicySpec.spec
  IdTokenRsaSpec.spec
  KeySetSpec.spec
  OAuthSpec.spec
