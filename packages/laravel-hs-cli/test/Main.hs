module Main (main) where

import Laravel.Cli.CommandSpec qualified as CommandSpec
import Laravel.Cli.JsonSpec qualified as JsonSpec
import Laravel.Cli.ProjectSpec qualified as ProjectSpec
import Test.Hspec (hspec)

main :: IO ()
main = hspec $ do
  CommandSpec.spec
  JsonSpec.spec
  ProjectSpec.spec
