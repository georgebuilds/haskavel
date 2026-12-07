module Main (main) where

import Haskavel.Cli.CommandSpec qualified as CommandSpec
import Haskavel.Cli.DevSupervisorSpec qualified as DevSupervisorSpec
import Haskavel.Cli.JsonSpec qualified as JsonSpec
import Haskavel.Cli.MakeSpec qualified as MakeSpec
import Haskavel.Cli.MigrateSpec qualified as MigrateSpec
import Haskavel.Cli.NewSpec qualified as NewSpec
import Haskavel.Cli.ProjectSpec qualified as ProjectSpec
import Haskavel.Cli.QueueSpec qualified as QueueSpec
import Haskavel.Cli.ScheduleSpec qualified as ScheduleSpec
import Haskavel.Cli.SkillsSpec qualified as SkillsSpec
import Haskavel.Cli.TinkerSpec qualified as TinkerSpec
import Haskavel.Cli.WorkflowSpec qualified as WorkflowSpec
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
  ScheduleSpec.spec
  SkillsSpec.spec
  TinkerSpec.spec
  WorkflowSpec.spec
