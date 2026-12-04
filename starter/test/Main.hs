{-# LANGUAGE CPP #-}

module Main (main) where

import Application (starterApp, starterRegistry, withS3DriverEnabled)
import Data.Text (Text)
import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime)
import Domain.Posts (Post (..), PostId (..), PostStatus (..), mkPostTitle, publishPost)
import Laravel.Auth (Principal (..), anonymousPrincipal)
import Laravel.Extension (Extension (..), registryExtensions)
import Laravel.Test (Clock (..), FakeClock (..), advanceFakeClock, newFakeClock)
import Policies.Post (canPublishPost)
import Test.Hspec (describe, expectationFailure, hspec, it, shouldBe)
import Test.Hspec.Wai (get, shouldRespondWith, with)

expectedS3Enabled :: Bool
#ifdef WITH_S3_DRIVER
expectedS3Enabled = True
#else
expectedS3Enabled = False
#endif

expectedExtensionNames :: [Text]
#ifdef WITH_S3_DRIVER
expectedExtensionNames = ["driver-s3"]
#else
expectedExtensionNames = []
#endif

main :: IO ()
main = hspec $ do
  describe "Starter domain and policies" $ do
    it "validates PostTitle and publishes drafts" $ do
      case mkPostTitle "Hello Laravel Haskell" of
        Left err -> expectationFailure ("Unexpected title error: " <> show err)
        Right title -> do
          let draft = Post {postId = PostId 1, postTitle = title, postStatus = Draft}
          (publishPost draft).postStatus `shouldBe` Published

    it "enforces editor or admin role in Policies.Post" $ do
      canPublishPost anonymousPrincipal `shouldBe` False
      canPublishPost Principal {principalId = "u1", principalRoles = ["editor"]} `shouldBe` True

    it "integrates with laravel-hs-test fake clock" $ do
      let t0 = UTCTime (fromGregorian 2026 12 4) (secondsToDiffTime 0)
      fc <- newFakeClock t0
      advanceFakeClock fc 60
      t1 <- fc.fakeClock.nowUtc
      t1 `shouldBe` UTCTime (fromGregorian 2026 12 4) (secondsToDiffTime 60)

  describe "Starter extension wiring" $ do
    it "composes starterExtensions cleanly for the active build flag" $ do
      case starterRegistry of
        Left errs -> expectationFailure ("Unexpected starterRegistry failure: " <> show errs)
        Right reg -> do
          let names = map (.extName) (registryExtensions reg)
          withS3DriverEnabled `shouldBe` expectedS3Enabled
          names `shouldBe` expectedExtensionNames

  with starterApp $ describe "Starter HTTP smoke" $ do
    it "serves GET /api/health with 200 OK" $ do
      get "/api/health" `shouldRespondWith` "{\"status\":\"ok\"}"
