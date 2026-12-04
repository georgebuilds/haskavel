module Main (main) where

import Laravel.ExtensionSpec qualified as ExtensionSpec
import Laravel.PreludeCompatSpec qualified as PreludeCompatSpec
import Laravel.QualifiedImportsSpec qualified as QualifiedImportsSpec
import Laravel.ServicesSpec qualified as ServicesSpec
import Test.Hspec (hspec)

main :: IO ()
main = hspec $ do
  ExtensionSpec.spec
  PreludeCompatSpec.spec
  QualifiedImportsSpec.spec
  ServicesSpec.spec
