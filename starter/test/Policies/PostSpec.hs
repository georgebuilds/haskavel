module Policies.PostSpec (spec) where

import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime)
import Domain.Posts (
  DomainPost (..),
  PostId (..),
  PostStatus (..),
  UserId (..),
  mkPostSlug,
  mkPostTitle,
  mkWordBudget,
 )
import Haskavel.Auth (Principal (..), anonymousPrincipal)
import Haskavel.Auth.Policy (PolicyError (..))
import Haskavel.Test (
  testAdminPrincipal,
  testAuthorPrincipal,
  testEditorPrincipal,
  testOtherAuthorPrincipal,
  testUnverifiedPrincipal,
 )
import Policies.Attachment (
  canDeleteAttachment,
  canDownloadAttachment,
  canUploadAttachment,
 )
import Policies.Post (
  canCreatePost,
  canDeletePost,
  canEditPost,
  canPublishPost,
  canViewPost,
 )
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

sampleTime :: UTCTime
sampleTime = UTCTime (fromGregorian 2026 12 4) (secondsToDiffTime 3600)

mkPost :: UserId -> PostStatus -> DomainPost
mkPost ownerId st =
  DomainPost
    { postId = PostId 100
    , authorId = ownerId
    , slug = either (error . show) id (mkPostSlug "policy-matrix-post")
    , title = either (error . show) id (mkPostTitle "Policy Matrix Post")
    , subtitle = Nothing
    , body = "Substantive body copy"
    , status = st
    , embargoDate = Nothing
    , wordBudget = either (error . show) id (mkWordBudget 1200)
    , version = 1
    , updatedAt = sampleTime
    }

isUnauth :: Either PolicyError () -> Bool
isUnauth (Left (PolicyUnauthenticated _)) = True
isUnauth _ = False

isForbidden :: Either PolicyError () -> Bool
isForbidden (Left (PolicyForbidden _ _)) = True
isForbidden _ = False

spec :: Spec
spec = describe "Policies.PostSpec (P-03, P-04)" $ do
  let authorId42 = UserId 42
      unverifiedOwner = testUnverifiedPrincipal {principalAccountId = Just 42, principalId = "42"}
      unverifiedOther = testUnverifiedPrincipal {principalAccountId = Just 99, principalId = "99"}
      draftPost = mkPost authorId42 Draft
      scheduledPost = mkPost authorId42 (Scheduled sampleTime)
      publishedPost = mkPost authorId42 (Published sampleTime (Just (UserId 50)))
      readerPrincipal =
        testAuthorPrincipal
          { principalId = "77"
          , principalAccountId = Just 77
          , principalRoles = ["reader"]
          }

  it "P-03: verifies canViewPost across Published, Draft, and Scheduled posts for every principal" $ do
    -- Published: everyone allowed
    map
      (`canViewPost` publishedPost)
      [ anonymousPrincipal
      , unverifiedOther
      , unverifiedOwner
      , testAuthorPrincipal
      , testOtherAuthorPrincipal
      , testEditorPrincipal
      , testAdminPrincipal
      ]
      `shouldBe` replicate 7 (Right ())

    -- Draft & Scheduled: anon -> Unauth, own (even unverified) / editor / admin -> Allow, other -> Forbidden
    mapM_
      ( \unpublished -> do
          canViewPost anonymousPrincipal unpublished `shouldSatisfy` isUnauth
          canViewPost unverifiedOwner unpublished `shouldBe` Right ()
          canViewPost unverifiedOther unpublished `shouldSatisfy` isForbidden
          canViewPost testAuthorPrincipal unpublished `shouldBe` Right ()
          canViewPost testOtherAuthorPrincipal unpublished `shouldSatisfy` isForbidden
          canViewPost testEditorPrincipal unpublished `shouldBe` Right ()
          canViewPost testAdminPrincipal unpublished `shouldBe` Right ()
      )
      [draftPost, scheduledPost]

  it
    "P-03: verifies canCreatePost, canEditPost, canDeletePost, and canPublishPost across the full matrix"
    $ do
      -- canCreatePost
      canCreatePost anonymousPrincipal `shouldSatisfy` isUnauth
      canCreatePost testUnverifiedPrincipal `shouldSatisfy` isForbidden
      canCreatePost readerPrincipal `shouldSatisfy` isForbidden
      canCreatePost testAuthorPrincipal `shouldBe` Right ()
      canCreatePost testOtherAuthorPrincipal `shouldBe` Right ()
      canCreatePost testEditorPrincipal `shouldBe` Right ()
      canCreatePost testAdminPrincipal `shouldBe` Right ()

      -- canEditPost
      canEditPost anonymousPrincipal draftPost `shouldSatisfy` isUnauth
      canEditPost unverifiedOwner draftPost `shouldSatisfy` isForbidden
      canEditPost testAuthorPrincipal draftPost `shouldBe` Right ()
      canEditPost testOtherAuthorPrincipal draftPost `shouldSatisfy` isForbidden
      canEditPost testEditorPrincipal draftPost `shouldBe` Right ()
      canEditPost testAdminPrincipal draftPost `shouldBe` Right ()

      -- canDeletePost (Draft)
      canDeletePost anonymousPrincipal draftPost `shouldSatisfy` isUnauth
      canDeletePost unverifiedOwner draftPost `shouldSatisfy` isForbidden
      canDeletePost testAuthorPrincipal draftPost `shouldBe` Right ()
      canDeletePost testOtherAuthorPrincipal draftPost `shouldSatisfy` isForbidden
      canDeletePost testEditorPrincipal draftPost `shouldSatisfy` isForbidden
      canDeletePost testEditorPrincipal (mkPost (UserId 50) Draft) `shouldBe` Right ()
      canDeletePost testAdminPrincipal draftPost `shouldBe` Right ()

      -- canDeletePost (Scheduled & Published): admin only
      mapM_
        ( \nonDraft -> do
            canDeletePost anonymousPrincipal nonDraft `shouldSatisfy` isUnauth
            canDeletePost unverifiedOwner nonDraft `shouldSatisfy` isForbidden
            canDeletePost testAuthorPrincipal nonDraft `shouldSatisfy` isForbidden
            canDeletePost testOtherAuthorPrincipal nonDraft `shouldSatisfy` isForbidden
            canDeletePost testEditorPrincipal nonDraft `shouldSatisfy` isForbidden
            canDeletePost testAdminPrincipal nonDraft `shouldBe` Right ()
        )
        [scheduledPost, publishedPost]

      -- canPublishPost: verified editor or admin only
      canPublishPost anonymousPrincipal draftPost `shouldSatisfy` isUnauth
      canPublishPost (testEditorPrincipal {principalEmailVerified = False}) draftPost
        `shouldSatisfy` isForbidden
      canPublishPost testAuthorPrincipal draftPost `shouldSatisfy` isForbidden
      canPublishPost testOtherAuthorPrincipal draftPost `shouldSatisfy` isForbidden
      canPublishPost testEditorPrincipal draftPost `shouldBe` Right ()
      canPublishPost testAdminPrincipal draftPost `shouldBe` Right ()

  it
    "P-04: verifies Policies.Attachment (canDownloadAttachment, canUploadAttachment, canDeleteAttachment)"
    $ do
      -- Published attachment download: everyone allowed
      canDownloadAttachment anonymousPrincipal publishedPost `shouldBe` Right ()
      canDownloadAttachment unverifiedOther publishedPost `shouldBe` Right ()
      canDownloadAttachment testOtherAuthorPrincipal publishedPost `shouldBe` Right ()

      -- Draft attachment download: anon -> Unauth, other -> Forbidden, own/editor/admin -> Allow
      canDownloadAttachment anonymousPrincipal draftPost `shouldSatisfy` isUnauth
      canDownloadAttachment unverifiedOwner draftPost `shouldBe` Right ()
      canDownloadAttachment unverifiedOther draftPost `shouldSatisfy` isForbidden
      canDownloadAttachment testAuthorPrincipal draftPost `shouldBe` Right ()
      canDownloadAttachment testOtherAuthorPrincipal draftPost `shouldSatisfy` isForbidden
      canDownloadAttachment testEditorPrincipal draftPost `shouldBe` Right ()
      canDownloadAttachment testAdminPrincipal draftPost `shouldBe` Right ()

      -- Upload and delete match canEditPost
      mapM_
        ( \fn -> do
            fn anonymousPrincipal draftPost `shouldSatisfy` isUnauth
            fn unverifiedOwner draftPost `shouldSatisfy` isForbidden
            fn testAuthorPrincipal draftPost `shouldBe` Right ()
            fn testOtherAuthorPrincipal draftPost `shouldSatisfy` isForbidden
            fn testEditorPrincipal draftPost `shouldBe` Right ()
            fn testAdminPrincipal draftPost `shouldBe` Right ()
        )
        [canUploadAttachment, canDeleteAttachment]
