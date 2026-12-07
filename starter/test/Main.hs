{-# LANGUAGE CPP #-}

module Main (main) where

import AppMonadSpec qualified
import Application (
  mkStarterWaiApp,
  starterRegistry,
  withOAuthDriverEnabled,
  withRedisDriverEnabled,
  withS3DriverEnabled,
  withSmtpDriverEnabled,
 )
import Data.Text (Text)
import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime)
import Domain.Posts (
  DomainPost (..),
  PostId (..),
  PostStatus (..),
  UserId (..),
  mkPostSlug,
  mkPostTitle,
  mkWordBudget,
  publishPost,
 )
import Feature.ActionPolicySpec qualified
import Feature.AttachmentUploadSpec qualified
import Feature.AuthFeatureSpec qualified
import Feature.AuthorizationSpec qualified
import Feature.BroadcastNotificationsSpec qualified
import Feature.CompileFailSpec qualified
import Feature.CrossPathConsistencySpec qualified
import Feature.DataLayerSpec qualified
import Feature.DriverWiringSpec qualified
import Feature.HtmlCompanionSpec qualified
import Feature.InertiaProtocolSpec qualified
import Feature.InertiaSsrAndHistorySpec qualified
import Feature.InertiaStarterSpec qualified
import Feature.MailSpec qualified
import Feature.ManualOverrideSpec qualified
import Feature.MigrationRunnerSpec qualified
import Feature.ObservabilitySpec qualified
import Feature.OperationalChaosSpec qualified
import Feature.QualityRegressionSpec qualified
import Feature.QueueWorkerSpec qualified
import Feature.RoutingAndMountSpec qualified
import Feature.ScheduleCacheRateLimitSpec qualified
import Feature.SchemaDriftSpec qualified
import Feature.SecurityMiddlewareSpec qualified
import Feature.SqliteParitySpec qualified
import Feature.TransactionSpec qualified
import Feature.ValidationAndPatchSpec qualified
import Feature.WorkflowSpec qualified
import Haskavel.Auth (Principal (..), anonymousPrincipal)
import Haskavel.Auth.Policy (PolicyError (..))
import Haskavel.Extension (Extension (..), registryExtensions)
import Haskavel.Services (Clock (..))
import Haskavel.Test (advanceFakeClock, fakeClockCapability, mkTestAppEnv, newFakeClock)
import Policies.Post (canPublishPost)
import Policies.PostSpec qualified
import Properties.ContractPropertySpec qualified
import StarterBootSpec qualified
import Test.Hspec (describe, expectationFailure, hspec, it, shouldBe)
import Test.Hspec.Wai (get, shouldRespondWith, with)

expectedS3Enabled :: Bool
#ifdef WITH_S3_DRIVER
expectedS3Enabled = True
#else
expectedS3Enabled = False
#endif

expectedSmtpEnabled :: Bool
#ifdef WITH_SMTP_DRIVER
expectedSmtpEnabled = True
#else
expectedSmtpEnabled = False
#endif

expectedRedisEnabled :: Bool
#ifdef WITH_REDIS_DRIVER
expectedRedisEnabled = True
#else
expectedRedisEnabled = False
#endif

expectedOAuthEnabled :: Bool
#ifdef WITH_OAUTH_DRIVER
expectedOAuthEnabled = True
#else
expectedOAuthEnabled = False
#endif

expectedExtensionNames :: [Text]
expectedExtensionNames = s3Names <> smtpNames <> redisNames <> oauthNames
  where
#ifdef WITH_S3_DRIVER
    s3Names = ["driver-s3"]
#else
    s3Names = []
#endif
#ifdef WITH_SMTP_DRIVER
    smtpNames = ["driver-smtp"]
#else
    smtpNames = []
#endif
#ifdef WITH_REDIS_DRIVER
    redisNames = ["driver-redis"]
#else
    redisNames = []
#endif
#ifdef WITH_OAUTH_DRIVER
    oauthNames = ["oauth"]
#else
    oauthNames = []
#endif

main :: IO ()
main = hspec $ do
  describe "Starter domain and policies" $ do
    it "validates PostTitle and publishes drafts" $ do
      let pubAt = UTCTime (fromGregorian 2026 12 4) (secondsToDiffTime 3600)
          reviewer = UserId 7
      case (mkPostSlug "hello-haskavel", mkPostTitle "Hello Haskavel", mkWordBudget 1200) of
        (Right slugVal, Right titleVal, Right budgetVal) -> do
          let draft =
                DomainPost
                  { postId = PostId 1
                  , authorId = UserId 42
                  , slug = slugVal
                  , title = titleVal
                  , subtitle = Nothing
                  , body = "Published body copy"
                  , status = Draft
                  , embargoDate = Nothing
                  , wordBudget = budgetVal
                  , version = 1
                  , updatedAt = pubAt
                  }
          fmap (.status) (publishPost reviewer pubAt draft) `shouldBe` Right (Published pubAt (Just reviewer))
        other -> expectationFailure ("Unexpected domain constructor error: " <> show other)

    it "enforces editor or admin role in Policies.Post" $ do
      let pubAt = UTCTime (fromGregorian 2026 12 4) (secondsToDiffTime 3600)
          samplePost =
            DomainPost
              { postId = PostId 1
              , authorId = UserId 42
              , slug = either (error . show) id (mkPostSlug "policy-smoke-post")
              , title = either (error . show) id (mkPostTitle "Policy Smoke Post")
              , subtitle = Nothing
              , body = "Body"
              , status = Draft
              , embargoDate = Nothing
              , wordBudget = either (error . show) id (mkWordBudget 1000)
              , version = 1
              , updatedAt = pubAt
              }
      canPublishPost anonymousPrincipal samplePost `shouldBe` Left (PolicyUnauthenticated "posts.publish")
      canPublishPost
        Principal
          { principalId = "u1"
          , principalAccountId = Just 1
          , principalEmail = Just "editor@example.test"
          , principalDisplayName = Just "Editor"
          , principalRoles = ["editor"]
          , principalEmailVerified = True
          , principalSessionId = Nothing
          }
        samplePost
        `shouldBe` Right ()

    it "integrates with haskavel-test fake clock and clamps negative monotonic advances" $ do
      let t0 = UTCTime (fromGregorian 2026 12 4) (secondsToDiffTime 0)
      fc <- newFakeClock t0
      advanceFakeClock fc 60
      t1 <- (fakeClockCapability fc).nowUtc
      m1 <- (fakeClockCapability fc).monotonicNsec
      t1 `shouldBe` UTCTime (fromGregorian 2026 12 4) (secondsToDiffTime 60)
      m1 `shouldBe` 60_000_000_000
      advanceFakeClock fc (-5)
      t2 <- (fakeClockCapability fc).nowUtc
      m2 <- (fakeClockCapability fc).monotonicNsec
      t2 `shouldBe` UTCTime (fromGregorian 2026 12 4) (secondsToDiffTime 55)
      m2 `shouldBe` m1

  describe "Starter extension wiring" $ do
    it "composes starterExtensions cleanly for the active build flag" $ do
      case starterRegistry of
        Left errs -> expectationFailure ("Unexpected starterRegistry failure: " <> show errs)
        Right reg -> do
          let names = map (.extName) (registryExtensions reg)
          withS3DriverEnabled `shouldBe` expectedS3Enabled
          withSmtpDriverEnabled `shouldBe` expectedSmtpEnabled
          withRedisDriverEnabled `shouldBe` expectedRedisEnabled
          withOAuthDriverEnabled `shouldBe` expectedOAuthEnabled
          names `shouldBe` expectedExtensionNames

  with (mkTestAppEnv >>= mkStarterWaiApp . fst) $ describe "Starter HTTP smoke" $ do
    it "serves GET /healthz with 200 OK" $ do
      get "/healthz" `shouldRespondWith` 200
    it "serves GET /api/health with 200 OK" $ do
      get "/api/health" `shouldRespondWith` "{\"status\":\"ok\"}"

  AppMonadSpec.spec
  StarterBootSpec.spec
  Feature.ManualOverrideSpec.spec
  Feature.RoutingAndMountSpec.spec
  Feature.InertiaProtocolSpec.spec
  Feature.InertiaSsrAndHistorySpec.spec
  Feature.InertiaStarterSpec.spec
  Feature.MailSpec.spec
  Feature.HtmlCompanionSpec.spec
  Feature.CrossPathConsistencySpec.spec
  Feature.AuthFeatureSpec.spec
  Feature.CompileFailSpec.spec
  Feature.TransactionSpec.spec
  Feature.DataLayerSpec.spec
  Feature.MigrationRunnerSpec.spec
  Feature.SchemaDriftSpec.spec
  Feature.SqliteParitySpec.spec
  Feature.ValidationAndPatchSpec.spec
  Policies.PostSpec.spec
  Feature.AuthorizationSpec.spec
  Feature.ActionPolicySpec.spec
  Feature.BroadcastNotificationsSpec.spec
  Feature.AttachmentUploadSpec.spec
  Feature.SecurityMiddlewareSpec.spec
  Feature.QualityRegressionSpec.spec
  Feature.QueueWorkerSpec.spec
  Feature.ScheduleCacheRateLimitSpec.spec
  Feature.DriverWiringSpec.spec
  Feature.ObservabilitySpec.spec
  Feature.OperationalChaosSpec.spec
  Feature.WorkflowSpec.spec
  Properties.ContractPropertySpec.spec
