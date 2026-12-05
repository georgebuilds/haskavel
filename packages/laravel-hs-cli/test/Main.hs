module Main (main) where

import Laravel.Cli.CommandSpec qualified as CommandSpec
import Laravel.Cli.DevSupervisorSpec qualified as DevSupervisorSpec
import Laravel.Cli.JsonSpec qualified as JsonSpec
import Laravel.Cli.MigrateSpec qualified as MigrateSpec
import Laravel.Cli.ProjectSpec qualified as ProjectSpec
import Laravel.Cli.TinkerSpec qualified as TinkerSpec
import Test.Hspec (hspec)

main :: IO ()
main = hspec $ do
  CommandSpec.spec
  DevSupervisorSpec.spec
  JsonSpec.spec
  MigrateSpec.spec
  ProjectSpec.spec
  TinkerSpec.spec
