module Database.Seeders.Starter (
  SeedSummary (..),
  starterDevPassword,
  seedStarterData,
  seedStarterDataWithHash,
  runStarterSeeders,
) where

import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (asks)
import Data.Text (Text)
import Data.Time (UTCTime)
import Database.Persist (Entity (..), getBy, insert, selectFirst, (==.))
import Laravel.Auth.Password (PasswordHash, PasswordHasher (..), emptyPasswordHash)
import Laravel.Core.App (AppEnv (..), AppM)
import Laravel.Data (transaction_)
import Laravel.Data.Tx (TxM, runSql)
import Laravel.Services (Clock (..))
import Models.Accounts (AccountRecord (..), Unique (UniqueAccountEmail))
import Models.Publishing (EntityField (..), PostRecord (..))

data SeedSummary = SeedSummary
  { accountsInserted :: !Int
  , accountsSkipped :: !Int
  , postsInserted :: !Int
  , postsSkipped :: !Int
  }
  deriving stock (Eq, Show)

-- | Development-only password seeded for editor@example.test and author@example.test.
starterDevPassword :: Text
starterDevPassword = "laravel-hs-dev-password"

-- | Backwards-compatible pure TxM seeder using emptyPasswordHash when no Argon2 hash is supplied.
seedStarterData :: UTCTime -> TxM SeedSummary
seedStarterData = seedStarterDataWithHash emptyPasswordHash

{- | Idempotently inserts the default starter accounts (author and editor) with
the given Argon2id PasswordHash and verified email timestamps alongside initial sample posts.
-}
seedStarterDataWithHash :: PasswordHash -> UTCTime -> TxM SeedSummary
seedStarterDataWithHash pwdHash now = do
  (editorKey, edIns) <- upsertAccount "editor@example.test" "Ada Editor" "editor"
  (authorKey, auIns) <- upsertAccount "author@example.test" "Grace Author" "author"
  p1Ins <-
    upsertPost
      authorKey
      (Just editorKey)
      "welcome-to-laravel-haskell"
      "Welcome to Laravel Haskell"
      "Published"
      (Just now)
  p2Ins <-
    upsertPost
      authorKey
      Nothing
      "drafting-typed-workflows"
      "Drafting Typed Workflows"
      "Draft"
      Nothing
  let acctIns = fromEnum edIns + fromEnum auIns
      postIns = fromEnum p1Ins + fromEnum p2Ins
  pure
    SeedSummary
      { accountsInserted = acctIns
      , accountsSkipped = 2 - acctIns
      , postsInserted = postIns
      , postsSkipped = 2 - postIns
      }
  where
    upsertAccount email displayName roleTag = do
      mExisting <- runSql (getBy (UniqueAccountEmail email))
      case mExisting of
        Just (Entity key _) -> pure (key, False)
        Nothing -> do
          key <-
            runSql . insert $
              AccountRecord
                { accountRecordEmail = email
                , accountRecordDisplayName = displayName
                , accountRecordRoleTag = roleTag
                , accountRecordPasswordHash = pwdHash
                , accountRecordEmailVerifiedAt = Just now
                , accountRecordUpdatedAt = now
                , accountRecordCreatedAt = now
                }
          pure (key, True)

    upsertPost authorKey mEditorKey slug title statusTag mPubAt = do
      mExisting <-
        runSql $
          selectFirst [PostRecordAuthorId ==. authorKey, PostRecordTitle ==. title] []
      case mExisting of
        Just _ -> pure False
        Nothing -> do
          _ <-
            runSql . insert $
              PostRecord
                { postRecordAuthorId = authorKey
                , postRecordSlug = slug
                , postRecordTitle = title
                , postRecordSubtitle = Just "Starter seeded record"
                , postRecordEditorId = mEditorKey
                , postRecordBody = "Seeded sample content for local development and tests."
                , postRecordStatusTag = statusTag
                , postRecordScheduledFor = Nothing
                , postRecordPublishedAt = mPubAt
                , postRecordReviewerId = if statusTag == "Published" then mEditorKey else Nothing
                , postRecordEmbargoDate = Nothing
                , postRecordWordBudget = 1200
                , postRecordVersion = 1
                , postRecordUpdatedAt = now
                }
          pure True

runStarterSeeders :: AppM SeedSummary
runStarterSeeders = do
  clk <- asks (.clock)
  hasher <- asks (.passwordHasher)
  now <- liftIO clk.nowUtc
  hashRes <- liftIO (hasher.hashPassword starterDevPassword)
  pwdHash <- case hashRes of
    Right h -> pure h
    Left err -> liftIO (ioError (userError ("Failed to hash starter dev password: " <> show err)))
  transaction_ (seedStarterDataWithHash pwdHash now)
