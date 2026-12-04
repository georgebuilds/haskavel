module Main (main) where

import Feature.ContractFixturesSpec qualified as ContractFixturesSpec
import Feature.InertiaProtocolSpec qualified as InertiaProtocolSpec
import Feature.JobQueueSpec qualified as JobQueueSpec
import Feature.MigrationRunnerSpec qualified as MigrationRunnerSpec
import Feature.ReloadLifecycleSpec qualified as ReloadLifecycleSpec
import Feature.SchemaDriftSpec qualified as SchemaDriftSpec
import Feature.TemplatesSpec qualified as TemplatesSpec
import Feature.TransactionSpec qualified as TransactionSpec
import Test.Hspec (hspec)
import Unit.Domain.PostsSpec qualified as PostsSpec

main :: IO ()
main =
  hspec $ do
    PostsSpec.spec
    ReloadLifecycleSpec.spec
    InertiaProtocolSpec.spec
    ContractFixturesSpec.spec
    TransactionSpec.spec
    JobQueueSpec.spec
    TemplatesSpec.spec
    MigrationRunnerSpec.spec
    SchemaDriftSpec.spec
