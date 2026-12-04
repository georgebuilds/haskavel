module Database.Seeders.Starter (
  SeedSummary (..),
  seedStarterData,
  runStarterSeeders,
) where

import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (asks)
import Data.Time (UTCTime)
import Database.Persist (Entity (..), getBy, insert, selectFirst, (==.))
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

{- | Idempotently inserts the default starter accounts (author and editor) and
initial draft and published sample posts inside the caller's TxM transaction.
-}
seedStarterData :: UTCTime -> TxM SeedSummary
seedStarterData now = do
  (editorKey, edIns) <- upsertAccount "editor@example.test" "Ada Editor" "editor"
  (authorKey, auIns) <- upsertAccount "author@example.test" "Grace Author" "author"
  p1Ins <- upsertPost authorKey (Just editorKey) "Welcome to Laravel Haskell" "Published" (Just now)
  p2Ins <- upsertPost authorKey Nothing "Drafting Typed Workflows" "Draft" Nothing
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
                , accountRecordCreatedAt = now
                }
          pure (key, True)

    upsertPost authorKey mEditorKey title statusTag mPubAt = do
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
                , postRecordUpdatedAt = now
                }
          pure True

runStarterSeeders :: AppM SeedSummary
runStarterSeeders = do
  clk <- asks (.clock)
  now <- liftIO clk.nowUtc
  transaction_ (seedStarterData now)
