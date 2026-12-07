module Main (main) where

import Haskavel.AuthPasswordSpec qualified as AuthPasswordSpec
import Haskavel.AuthThrottleSpec qualified as AuthThrottleSpec
import Haskavel.AuthTokensSpec qualified as AuthTokensSpec
import Haskavel.AuthTotpSpec qualified as AuthTotpSpec
import Haskavel.BroadcastSpec qualified as BroadcastSpec
import Haskavel.CacheSpec qualified as CacheSpec
import Haskavel.ConfigSpec qualified as ConfigSpec
import Haskavel.Core.DevSpec qualified as DevSpec
import Haskavel.DataHelpersSpec qualified as DataHelpersSpec
import Haskavel.ExtensionSpec qualified as ExtensionSpec
import Haskavel.FieldAeadSpec qualified as FieldAeadSpec
import Haskavel.JobsSpec qualified as JobsSpec
import Haskavel.LifecycleSpec qualified as LifecycleSpec
import Haskavel.MailSpec qualified as MailSpec
import Haskavel.NotificationsSpec qualified as NotificationsSpec
import Haskavel.ObservabilitySpec qualified as ObservabilitySpec
import Haskavel.PolicySpec qualified as PolicySpec
import Haskavel.PreludeCompatSpec qualified as PreludeCompatSpec
import Haskavel.QualifiedImportsSpec qualified as QualifiedImportsSpec
import Haskavel.RateLimitSpec qualified as RateLimitSpec
import Haskavel.ScheduleSpec qualified as ScheduleSpec
import Haskavel.SecuritySpec qualified as SecuritySpec
import Haskavel.ServicesSpec qualified as ServicesSpec
import Haskavel.SessionSpec qualified as SessionSpec
import Haskavel.SqliteSpec qualified as SqliteSpec
import Haskavel.Storage.UploadSpec qualified as UploadSpec
import Haskavel.ValidationSpec qualified as ValidationSpec
import Haskavel.ViewsSpec qualified as ViewsSpec
import Test.Hspec (hspec)

main :: IO ()
main = hspec $ do
  AuthPasswordSpec.spec
  AuthTokensSpec.spec
  AuthTotpSpec.spec
  AuthThrottleSpec.spec
  BroadcastSpec.spec
  CacheSpec.spec
  ConfigSpec.spec
  DevSpec.spec
  DataHelpersSpec.spec
  ExtensionSpec.spec
  FieldAeadSpec.spec
  JobsSpec.spec
  LifecycleSpec.spec
  MailSpec.spec
  NotificationsSpec.spec
  ObservabilitySpec.spec
  PolicySpec.spec
  PreludeCompatSpec.spec
  QualifiedImportsSpec.spec
  RateLimitSpec.spec
  ScheduleSpec.spec
  SecuritySpec.spec
  ServicesSpec.spec
  SessionSpec.spec
  SqliteSpec.spec
  UploadSpec.spec
  ValidationSpec.spec
  ViewsSpec.spec
