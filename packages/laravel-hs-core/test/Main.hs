module Main (main) where

import Laravel.AuthPasswordSpec qualified as AuthPasswordSpec
import Laravel.AuthThrottleSpec qualified as AuthThrottleSpec
import Laravel.AuthTokensSpec qualified as AuthTokensSpec
import Laravel.ConfigSpec qualified as ConfigSpec
import Laravel.Core.DevSpec qualified as DevSpec
import Laravel.DataHelpersSpec qualified as DataHelpersSpec
import Laravel.ExtensionSpec qualified as ExtensionSpec
import Laravel.JobsSpec qualified as JobsSpec
import Laravel.LifecycleSpec qualified as LifecycleSpec
import Laravel.MailSpec qualified as MailSpec
import Laravel.PolicySpec qualified as PolicySpec
import Laravel.PreludeCompatSpec qualified as PreludeCompatSpec
import Laravel.QualifiedImportsSpec qualified as QualifiedImportsSpec
import Laravel.SecuritySpec qualified as SecuritySpec
import Laravel.ServicesSpec qualified as ServicesSpec
import Laravel.SessionSpec qualified as SessionSpec
import Laravel.SqliteSpec qualified as SqliteSpec
import Laravel.Storage.UploadSpec qualified as UploadSpec
import Laravel.ValidationSpec qualified as ValidationSpec
import Laravel.ViewsSpec qualified as ViewsSpec
import Test.Hspec (hspec)

main :: IO ()
main = hspec $ do
  AuthPasswordSpec.spec
  AuthTokensSpec.spec
  AuthThrottleSpec.spec
  ConfigSpec.spec
  DevSpec.spec
  DataHelpersSpec.spec
  ExtensionSpec.spec
  JobsSpec.spec
  LifecycleSpec.spec
  MailSpec.spec
  PolicySpec.spec
  PreludeCompatSpec.spec
  QualifiedImportsSpec.spec
  SecuritySpec.spec
  ServicesSpec.spec
  SessionSpec.spec
  SqliteSpec.spec
  UploadSpec.spec
  ValidationSpec.spec
  ViewsSpec.spec
