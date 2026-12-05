module Main (main) where

import Laravel.Cli.CommandSpec qualified as CommandSpec
import Laravel.Cli.DevSupervisorSpec qualified as DevSupervisorSpec
import Laravel.Cli.JsonSpec qualified as JsonSpec
import Laravel.Cli.MakeSpec qualified as MakeSpec
import Laravel.Cli.MigrateSpec qualified as MigrateSpec
import Laravel.Cli.NewSpec qualified as NewSpec
import Laravel.Cli.ProjectSpec qualified as ProjectSpec
import Laravel.Cli.QueueSpec qualified as QueueSpec
import Laravel.Cli.SkillsSpec qualified as SkillsSpec
import Laravel.Cli.TinkerSpec qualified as TinkerSpec
import Test.Hspec (hspec)

main :: IO ()
main = hspec $ do
  CommandSpec.spec
  DevSupervisorSpec.spec
  JsonSpec.spec
  MakeSpec.spec
  MigrateSpec.spec
  NewSpec.spec
  ProjectSpec.spec
  QueueSpec.spec
  SkillsSpec.spec
  TinkerSpec.spec
