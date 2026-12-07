module Feature.ActionPolicySpec (spec) where

import Actions.Posts (
  ActionError (..),
  createPostAction,
  deletePostAction,
  publishPostAction,
  updatePostAction,
 )
import Data.Int (Int64)
import Data.Text (Text)
import Database.Persist (get, insert)
import Database.Persist.Sql (fromSqlKey, toSqlKey)
import Domain.Posts (
  DomainPost (..),
  ExpectedVersion,
  PostId (..),
  PostSlug,
  PostStatus (..),
  PostSubtitle,
  PostTitle,
  PublishError (..),
  ValidatedPostPatch (..),
  WordBudget,
  mkExpectedVersion,
  mkPostSlug,
  mkPostSubtitle,
  mkPostTitle,
  mkWordBudget,
 )
import Haskavel.Auth (Principal (..), anonymousPrincipal)
import Haskavel.Auth.Password (emptyPasswordHash)
import Haskavel.Auth.Policy (PolicyError (..))
import Haskavel.Contract (Patch (..))
import Haskavel.Core.App (AppEnv (..), runAppM)
import Haskavel.Data (runSql, transaction_)
import Haskavel.Services (Clock (..))
import Haskavel.Test (
  TestDbEnv (..),
  defaultSqliteTestConfig,
  withIsolatedTestDb,
  withSqliteTestDb,
 )
import Http.Requests.StorePost (PostDto (..), ValidatedCreatePost (..))
import Models.Accounts (AccountRecord (..), accountRecordToPrincipal)
import Models.Publishing (PostRecord (..), PostRecordId, postRecordToDomain)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

mustTitle :: Text -> PostTitle
mustTitle t = either (error . show) id (mkPostTitle t)

mustSlug :: Text -> PostSlug
mustSlug t = either (error . show) id (mkPostSlug t)

mustSub :: Text -> PostSubtitle
mustSub t = either (error . show) id (mkPostSubtitle t)

mustBudget :: Int64 -> WordBudget
mustBudget n = either (error . show) id (mkWordBudget n)

mustVersion :: Int64 -> ExpectedVersion
mustVersion v = either (error . show) id (mkExpectedVersion v)

data SeededActors = SeededActors
  { ownerAuthor :: !Principal
  , otherAuthor :: !Principal
  , unverifiedAuthor :: !Principal
  , staffEditor :: !Principal
  , siteAdmin :: !Principal
  , seededPostId :: !PostId
  }

seedActorsAndDraft :: AppEnv -> IO SeededActors
seedActorsAndDraft env = do
  now <- env.clock.nowUtc
  runAppM env . transaction_ $ do
    let mkAcct emailTxt nameTxt roleTxt verified =
          AccountRecord
            { accountRecordEmail = emailTxt
            , accountRecordDisplayName = nameTxt
            , accountRecordRoleTag = roleTxt
            , accountRecordPasswordHash = emptyPasswordHash
            , accountRecordEmailVerifiedAt = if verified then Just now else Nothing
            , accountRecordUpdatedAt = now
            , accountRecordCreatedAt = now
            }
    ownerRec <- pure (mkAcct "owner@example.test" "Owner Author" "author" True)
    otherRec <- pure (mkAcct "other@example.test" "Other Author" "author" True)
    unverRec <- pure (mkAcct "unver@example.test" "Unverified Author" "author" False)
    editorRec <- pure (mkAcct "editor@example.test" "Staff Editor" "editor" True)
    adminRec <- pure (mkAcct "admin@example.test" "Site Admin" "admin" True)

    ownerKey <- runSql (insert ownerRec)
    otherKey <- runSql (insert otherRec)
    unverKey <- runSql (insert unverRec)
    editorKey <- runSql (insert editorRec)
    adminKey <- runSql (insert adminRec)

    postKey <-
      runSql . insert $
        PostRecord
          { postRecordAuthorId = ownerKey
          , postRecordSlug = "action-policy-draft"
          , postRecordTitle = "Original Draft Title"
          , postRecordSubtitle = Just "Original Sub"
          , postRecordEditorId = Nothing
          , postRecordBody = "Ready to publish body copy."
          , postRecordStatusTag = "Draft"
          , postRecordScheduledFor = Nothing
          , postRecordPublishedAt = Nothing
          , postRecordReviewerId = Nothing
          , postRecordEmbargoDate = Nothing
          , postRecordWordBudget = 1200
          , postRecordVersion = 1
          , postRecordUpdatedAt = now
          }
    pure
      SeededActors
        { ownerAuthor = accountRecordToPrincipal ownerKey ownerRec Nothing
        , otherAuthor = accountRecordToPrincipal otherKey otherRec Nothing
        , unverifiedAuthor = accountRecordToPrincipal unverKey unverRec Nothing
        , staffEditor = accountRecordToPrincipal editorKey editorRec Nothing
        , siteAdmin = accountRecordToPrincipal adminKey adminRec Nothing
        , seededPostId = PostId (fromSqlKey postKey)
        }

loadRawPost :: AppEnv -> PostId -> IO (Maybe PostRecord)
loadRawPost env pid =
  runAppM env . transaction_ $
    runSql (get (toSqlKey pid.unPostId :: PostRecordId))

verifyActionPolicySuite :: AppEnv -> IO ()
verifyActionPolicySuite env = do
  actors <- seedActorsAndDraft env
  let pid = actors.seededPostId
      patchTitle newTitle ver =
        ValidatedPostPatch
          { validSlug = mustSlug "action-policy-draft"
          , validTitle = mustTitle newTitle
          , validSubtitle = Keep
          , validEmbargoDate = Keep
          , validWordBudget = mustBudget 1300
          , validExpectedVersion = mustVersion ver
          , validBody = Keep
          }

  -- P-05: Direct AppM calls with unauthorized principals fail with ActionPolicyError and ZERO DB writes
  rAnonCreate <-
    runAppM env $
      createPostAction
        anonymousPrincipal
        (ValidatedCreatePost (mustTitle "Anon") Nothing Nothing "Body" (mustBudget 500))
  rAnonCreate `shouldBe` Left (ActionPolicyError (PolicyUnauthenticated "posts.create"))

  rUnverCreate <-
    runAppM env $
      createPostAction
        actors.unverifiedAuthor
        (ValidatedCreatePost (mustTitle "Unver") Nothing Nothing "Body" (mustBudget 500))
  rUnverCreate `shouldSatisfy` isActionForbidden

  rOtherEdit <-
    runAppM env (updatePostAction actors.otherAuthor pid (patchTitle "Tampered By Other" 1))
  rOtherEdit `shouldSatisfy` isActionForbidden

  rAuthorPublish <- runAppM env (publishPostAction actors.ownerAuthor pid)
  rAuthorPublish `shouldSatisfy` isActionForbidden

  rOtherDelete <- runAppM env (deletePostAction actors.otherAuthor pid)
  rOtherDelete `shouldSatisfy` isActionForbidden

  -- Confirm DB row is completely untouched after all denied direct AppM calls
  mRowAfterDenials <- loadRawPost env pid
  case mRowAfterDenials of
    Just rec -> do
      postRecordTitle rec `shouldBe` "Original Draft Title"
      postRecordStatusTag rec `shouldBe` "Draft"
      postRecordVersion rec `shouldBe` 1
    Nothing -> expectationFailure "Expected seeded post to remain intact"

  -- P-06: Authorized happy paths through Actions.Posts
  -- 1. Author edits own draft -> version 1 -> 2
  rOwnEdit <-
    runAppM env (updatePostAction actors.ownerAuthor pid (patchTitle "Author Updated Draft" 1))
  case rOwnEdit of
    Right dto -> do
      dto.title `shouldBe` "Author Updated Draft"
      dto.version `shouldBe` 2
    other -> expectationFailure ("Expected author update to succeed, got: " <> show other)

  -- 2. Editor publishes draft -> status becomes Published and version increments
  rEditorPublish <- runAppM env (publishPostAction actors.staffEditor pid)
  case rEditorPublish of
    Right dto -> do
      dto.version `shouldBe` 3
      case dto.status of
        Published _ (Just _) -> pure ()
        otherSt -> expectationFailure ("Expected Published status with reviewer, got: " <> show otherSt)
    other -> expectationFailure ("Expected editor publish to succeed, got: " <> show other)

  -- 2b. Pre-publish expectedVersion (2) is rejected as stale after publish incremented version to 3
  rStaleAfterPub <-
    runAppM env (updatePostAction actors.ownerAuthor pid (patchTitle "Stale Overwrite" 2))
  rStaleAfterPub `shouldBe` Left (ActionStaleVersion 3)

  -- 2c. Re-publishing returns AlreadyPublished
  rRepublish <- runAppM env (publishPostAction actors.staffEditor pid)
  case rRepublish of
    Left (ActionDomainError AlreadyPublished {}) -> pure ()
    other -> expectationFailure ("Expected AlreadyPublished on duplicate publish, got: " <> show other)

  -- 2d. Published post with deleted reviewer (reviewerId = Nothing) remains Published,
  --     and corrupt Published row missing publishedAt fails decoding instead of downgrading to Draft.
  mRawPub <- loadRawPost env pid
  case mRawPub of
    Nothing -> expectationFailure "Expected published row to exist"
    Just rawPub -> do
      let key :: PostRecordId
          key = toSqlKey pid.unPostId
      case postRecordToDomain key (rawPub {postRecordReviewerId = Nothing}) of
        Right dom ->
          case dom.status of
            Published _ Nothing -> pure ()
            otherSt -> expectationFailure ("Expected Published _ Nothing, got: " <> show otherSt)
        Left err -> expectationFailure ("Expected Published with null reviewer to decode, got: " <> show err)
      case postRecordToDomain key (rawPub {postRecordPublishedAt = Nothing}) of
        Left _ -> pure ()
        Right dom ->
          expectationFailure
            ("Expected corrupt Published row without publishedAt to fail, got: " <> show dom.status)

  -- 3. Author CANNOT delete a published post (even their own!) -> Forbidden and row persists
  rAuthorDelPublished <- runAppM env (deletePostAction actors.ownerAuthor pid)
  rAuthorDelPublished `shouldSatisfy` isActionForbidden
  loadRawPost env pid >>= (`shouldSatisfy` maybe False (\r -> postRecordStatusTag r == "Published"))

  -- 4. Editor CANNOT delete a published post -> Forbidden
  rEditorDelPublished <- runAppM env (deletePostAction actors.staffEditor pid)
  rEditorDelPublished `shouldSatisfy` isActionForbidden

  -- 5. Admin deletes published post -> Right () and row is removed
  rAdminDel <- runAppM env (deletePostAction actors.siteAdmin pid)
  rAdminDel `shouldBe` Right ()
  loadRawPost env pid >>= (`shouldBe` Nothing)

  -- 6. Author creates a brand-new draft via createPostAction and deletes their own draft
  rCreated <-
    runAppM env $
      createPostAction
        actors.ownerAuthor
        ( ValidatedCreatePost
            (mustTitle "Fresh Author Draft")
            (Just (mustSub "Clean Sub"))
            Nothing
            "Body text"
            (mustBudget 900)
        )
  case rCreated of
    Right createdDto -> do
      createdDto.title `shouldBe` "Fresh Author Draft"
      runAppM env (deletePostAction actors.ownerAuthor createdDto.id) >>= (`shouldBe` Right ())
      loadRawPost env createdDto.id >>= (`shouldBe` Nothing)
    other -> expectationFailure ("Expected author createPostAction to succeed, got: " <> show other)
  where
    isActionForbidden (Left (ActionPolicyError (PolicyForbidden _ _))) = True
    isActionForbidden _ = False

spec :: Spec
spec = do
  describe "Feature.ActionPolicySpec SQLite 3 (P-05, P-06)" $ do
    it "enforces direct AppM action-layer policies and authorized mutations on SQLite 3" $ do
      cfg <- defaultSqliteTestConfig
      withSqliteTestDb cfg $ \tenv ->
        verifyActionPolicySuite tenv.appEnv

  describe "Feature.ActionPolicySpec Postgres (P-05, P-06)" $ do
    it "enforces direct AppM action-layer policies and authorized mutations on PostgreSQL 16" $
      withIsolatedTestDb 4 $ \tenv ->
        verifyActionPolicySuite tenv.appEnv
