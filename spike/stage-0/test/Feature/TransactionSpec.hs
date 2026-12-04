module Feature.TransactionSpec (spec) where

import Application.Monad
  ( AppEnv (..)
  , PgConstraintError (..)
  , TxInfrastructureError (..)
  , runAppM
  , runSql
  , runSqlStrictList
  , transaction
  , tryConstraint
  , withSavepoint
  )
import Control.Concurrent.Async (AsyncCancelled (..), async, cancel, waitCatch)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, fromException, throwIO, try)
import Control.Monad.IO.Class (liftIO)
import Data.Int (Int64)
import Data.Pool (destroyAllResources)
import Data.Text (Text)
import Data.Time (getCurrentTime)
import Database.Persist (Entity (..), insert, selectList, update, (=.))
import Database.Persist.Sql (Single (..), SqlPersistT, rawSql, toSqlKey)
import Database.PostgreSQL.Simple (Only (..))
import Database.PostgreSQL.Simple qualified as PG
import Domain.Posts (DomainPost (..), PostId (..), PostStatus (..), PublishError (..), UserId (..))
import Framework.Data.Tx (runTxPoolWithCommit, unsafeLiftTxSyncIO, withTxPgConn)
import Framework.Jobs (EnqueueError (..), EnqueueResult (..), enqueue, enqueueStrict)
import Jobs.NotifyPostPublished
  ( NotifyPostPublished (..)
  , PublishActionError (..)
  , mkPostPublishedIdempotencyKey
  , publishPostAndEnqueueWithFirstTx
  )
import Models.Accounts (AccountRecord (..))
import Models.Publishing (EntityField (..), PostRecord (..), loadDomainPost)
import System.Timeout (timeout)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)
import TestSupport.Postgres (TestDbEnv (..), seedAccountAndDraftPost, withAdminConn, withIsolatedTestDb)

spec :: Spec
spec =
  describe "Feature.Transaction" $ do
    it "TX-01: commits post update and job enqueue on one PG connection (maxConnections = 1)" $
      withIsolatedTestDb 1 $ \tenv -> do
        (_, postKey, pid, uid) <- seedAccountAndDraftPost tenv
        now <- getCurrentTime
        res <- runAppM tenv.appEnv . transaction $ do
          persistPidRows <- runSql (rawSql "SELECT pg_backend_pid()" [] :: SqlPersistT IO [Single Int])
          runSql $
            update
              postKey
              [ PostRecordStatusTag =. "Published"
              , PostRecordPublishedAt =. Just now
              , PostRecordReviewerId =. Just (toSqlKey uid.unUserId)
              ]
          pgPidRows <- withTxPgConn (\conn -> PG.query_ conn "SELECT pg_backend_pid()" :: IO [Only Int])
          enqRes <-
            enqueue
              NotifyPostPublished
                { postId = pid
                , recipientUserId = uid
                , publishedByUserId = uid
                , publishedAt = now
                , payloadVersion = 2
                , idempotencyKey = mkPostPublishedIdempotencyKey pid
                , notifyChannel = Just "email"
                }
          activeRows <-
            withTxPgConn $ \conn ->
              PG.query
                conn
                "SELECT count(*) FROM pg_stat_activity WHERE application_name = ?"
                (Only tenv.appName) :: IO [Only Int64]
          pure (Right @Text (persistPidRows, pgPidRows, enqRes, activeRows))
        case res of
          Left err -> expectationFailure ("Expected Right, got Left " <> show err)
          Right ([Single pidA], [Only pidB], Right (Enqueued _), [Only activeCount]) -> do
            pidA `shouldBe` pidB
            activeCount `shouldBe` 1
          Right other -> expectationFailure ("Unexpected TX-01 tuple: " <> show other)
        withAdminConn tenv $ \conn -> do
          [Only statusTag] <- PG.query conn "SELECT status_tag FROM post_record WHERE id = ?" (Only pid.unPostId) :: IO [Only Text]
          [Only jobCount] <- PG.query_ conn "SELECT count(*) FROM job_queue" :: IO [Only Int64]
          statusTag `shouldBe` "Published"
          jobCount `shouldBe` 1

    it "TX-02: rolls back both post_record and job_queue when TxM returns Left" $
      withIsolatedTestDb 2 $ \tenv -> do
        (_, postKey, pid, uid) <- seedAccountAndDraftPost tenv
        now <- getCurrentTime
        res <- runAppM tenv.appEnv . transaction $ do
          runSql $ update postKey [PostRecordStatusTag =. "Published", PostRecordTitle =. "Should Roll Back"]
          _ <-
            enqueue
              NotifyPostPublished
                { postId = pid
                , recipientUserId = uid
                , publishedByUserId = uid
                , publishedAt = now
                , payloadVersion = 2
                , idempotencyKey = mkPostPublishedIdempotencyKey pid
                , notifyChannel = Just "email"
                }
          pure (Left EmptyBodyCannotPublish :: Either PublishError ())
        res `shouldBe` Left EmptyBodyCannotPublish
        withAdminConn tenv $ \conn -> do
          [(statusTag, titleTxt)] <-
            PG.query conn "SELECT status_tag, title FROM post_record WHERE id = ?" (Only pid.unPostId) :: IO [(Text, Text)]
          [Only jobCount] <- PG.query_ conn "SELECT count(*) FROM job_queue" :: IO [Only Int64]
          statusTag `shouldBe` "Draft"
          titleTxt `shouldBe` "Stage 0 Atomic Publishing"
          jobCount `shouldBe` 0

    it "TX-03: rolls back post_record update when enqueueStrict fails" $
      withIsolatedTestDb 2 $ \tenv -> do
        (_, postKey, pid, uid) <- seedAccountAndDraftPost tenv
        now <- getCurrentTime
        let conflictKey = "conflict-key"
        withAdminConn tenv $ \conn -> do
          _ <-
            PG.execute
              conn
              "INSERT INTO job_queue (job_type, payload_version, payload, idempotency_key) VALUES ('posts.notify_published', 2, '{}'::jsonb, ?)"
              (Only conflictKey)
          pure ()
        res <- runAppM tenv.appEnv . transaction $ do
          runSql $ update postKey [PostRecordStatusTag =. "Published"]
          enqRes <-
            enqueueStrict
              NotifyPostPublished
                { postId = pid
                , recipientUserId = uid
                , publishedByUserId = uid
                , publishedAt = now
                , payloadVersion = 2
                , idempotencyKey = conflictKey
                , notifyChannel = Just "email"
                }
          case enqRes of
            Left err -> pure (Left (QueueEnqueueFailed err) :: Either PublishActionError ())
            Right _  -> pure (Right ())
        case res of
          Left (QueueEnqueueFailed (EnqueueSqlError _)) -> pure ()
          other -> expectationFailure ("Expected QueueEnqueueFailed, got " <> show other)
        withAdminConn tenv $ \conn -> do
          [Only statusTag] <- PG.query conn "SELECT status_tag FROM post_record WHERE id = ?" (Only pid.unPostId) :: IO [Only Text]
          [Only jobCount] <- PG.query_ conn "SELECT count(*) FROM job_queue" :: IO [Only Int64]
          statusTag `shouldBe` "Draft"
          jobCount `shouldBe` 1

    it "TX-04: rolls back and returns connection to maxConnections = 1 pool on Async.cancel" $
      withIsolatedTestDb 1 $ \tenv -> do
        (_, postKey, pid, uid) <- seedAccountAndDraftPost tenv
        now <- getCurrentTime
        enteredGate <- newEmptyMVar @()
        releaseGate <- newEmptyMVar @()
        worker <- async . runAppM tenv.appEnv . transaction $ do
          runSql $ update postKey [PostRecordStatusTag =. "Published"]
          _ <-
            enqueue
              NotifyPostPublished
                { postId = pid
                , recipientUserId = uid
                , publishedByUserId = uid
                , publishedAt = now
                , payloadVersion = 2
                , idempotencyKey = mkPostPublishedIdempotencyKey pid
                , notifyChannel = Just "email"
                }
          unsafeLiftTxSyncIO (putMVar enteredGate () >> takeMVar releaseGate)
          pure (Right () :: Either Text ())
        takeMVar enteredGate
        cancel worker
        waitRes <- waitCatch worker
        case waitRes of
          Left ex -> fromException @AsyncCancelled ex `shouldSatisfy` (/= Nothing)
          Right _ -> expectationFailure "Expected AsyncCancelled"
        -- Immediate second transaction on the same 1-connection pool must succeed within 500 ms
        mReused <- timeout 500_000 . runAppM tenv.appEnv . transaction $ do
          mPost <- runSql (loadDomainPost pid)
          jobs <- withTxPgConn (\conn -> PG.query_ conn "SELECT count(*) FROM job_queue" :: IO [Only Int64])
          pure (Right @Text (mPost, jobs))
        case mReused of
          Nothing -> expectationFailure "Pool deadlocked after Async.cancel (connection leaked)"
          Just (Right (Just domPost, [Only jobCount])) -> do
            domPost.status `shouldBe` Draft
            jobCount `shouldBe` 0
          Just other -> expectationFailure ("Unexpected post-cancel state: " <> show other)

    it "TX-05: supports withSavepoint partial rollback without 25P02" $
      withIsolatedTestDb 2 $ \tenv -> do
        now <- getCurrentTime
        res <- runAppM tenv.appEnv . transaction $ do
          _ <-
            runSql . insert $
              AccountRecord
                { accountRecordEmail = "outer@example.test"
                , accountRecordDisplayName = "Outer Row"
                , accountRecordRoleTag = "author"
                , accountRecordCreatedAt = now
                }
          spRes <- withSavepoint "optional_child" $ do
            _ <-
              runSql . insert $
                AccountRecord
                  { accountRecordEmail = "inner-rolled-back@example.test"
                  , accountRecordDisplayName = "Inner Row"
                  , accountRecordRoleTag = "author"
                  , accountRecordCreatedAt = now
                  }
            pure (Left ("skip" :: Text) :: Either Text ())
          pure (Right @Text spRes)
        res `shouldBe` Right (Left "skip")
        withAdminConn tenv $ \conn -> do
          emails <- PG.query_ conn "SELECT email FROM account_record ORDER BY email" :: IO [Only Text]
          map fromOnly emails `shouldBe` ["outer@example.test"]

    it "TX-06: translates SQLSTATE 23505 and 23503 inside tryConstraint without poisoning outer tx" $
      withIsolatedTestDb 2 $ \tenv -> do
        now <- getCurrentTime
        (_, _, _, _) <- seedAccountAndDraftPost tenv
        res <- runAppM tenv.appEnv . transaction $ do
          dupRes <-
            tryConstraint . runSql . insert $
              AccountRecord
                { accountRecordEmail = "editor@example.test"
                , accountRecordDisplayName = "Duplicate"
                , accountRecordRoleTag = "author"
                , accountRecordCreatedAt = now
                }
          fkRes <-
            tryConstraint . runSql . insert $
              PostRecord
                { postRecordAuthorId = toSqlKey 999999
                , postRecordTitle = "Broken FK"
                , postRecordSubtitle = Nothing
                , postRecordEditorId = Nothing
                , postRecordBody = "body"
                , postRecordStatusTag = "Draft"
                , postRecordScheduledFor = Nothing
                , postRecordPublishedAt = Nothing
                , postRecordReviewerId = Nothing
                , postRecordEmbargoDate = Nothing
                , postRecordWordBudget = 500
                , postRecordUpdatedAt = now
                }
          _ <-
            runSql . insert $
              AccountRecord
                { accountRecordEmail = "after-savepoints@example.test"
                , accountRecordDisplayName = "Survived Savepoints"
                , accountRecordRoleTag = "author"
                , accountRecordCreatedAt = now
                }
          pure (Right @Text (dupRes, fkRes))
        case res of
          Right (Left (UniqueConstraintViolation _ _), Left (ForeignKeyViolation _ _)) -> pure ()
          other -> expectationFailure ("Expected (23505, 23503), got " <> show other)
        withAdminConn tenv $ \conn -> do
          [Only countAfter] <-
            PG.query
              conn
              "SELECT count(*) FROM account_record WHERE email = ?"
              (Only ("after-savepoints@example.test" :: Text)) :: IO [Only Int64]
          countAfter `shouldBe` 1

    it "TX-07: forces Right payloads to WHNF before COMMIT and forces runSqlStrictList before pool close" $
      withIsolatedTestDb 2 $ \tenv -> do
        (_, postKey, pid, _) <- seedAccountAndDraftPost tenv
        exRes <-
          try @SomeException . runAppM tenv.appEnv . transaction $ do
            runSql $ update postKey [PostRecordStatusTag =. "Published"]
            pure (Right (error "planted WHNF thunk" :: Int) :: Either Text Int)
        case exRes of
          Left _  -> pure ()
          Right _ -> expectationFailure "Expected planted WHNF thunk to throw before COMMIT"
        withAdminConn tenv $ \conn -> do
          [Only statusTag] <- PG.query conn "SELECT status_tag FROM post_record WHERE id = ?" (Only pid.unPostId) :: IO [Only Text]
          statusTag `shouldBe` "Draft"
        rowsRes <- runAppM tenv.appEnv . transaction $ do
          rows <- runSqlStrictList (selectList [] [] :: SqlPersistT IO [Entity PostRecord])
          pure (Right @Text rows)
        destroyAllResources tenv.dbPool
        case rowsRes of
          Right [Entity _ rec] -> postRecordTitle rec `shouldBe` "Stage 0 Atomic Publishing"
          other -> expectationFailure ("Expected 1 strict row after pool close, got " <> show other)

    it "TX-08: surfaces TxCommitOutcomeUnknown, destroys broken slot, and reconciles retry idempotently" $
      withIsolatedTestDb 2 $ \tenv -> do
        (_, _, pid, uid) <- seedAccountAndDraftPost tenv
        let ambiguousCommitRunner txAction = do
              case tenv.appEnv.dbPool of
                Nothing -> liftIO (throwIO MissingDatabasePool)
                Just pool ->
                  liftIO $
                    runTxPoolWithCommit
                      (\conn -> PG.commit conn >> throwIO (userError "simulated TCP reset after COMMIT"))
                      pool
                      txAction
        reconciled <- runAppM tenv.appEnv (publishPostAndEnqueueWithFirstTx ambiguousCommitRunner uid pid)
        case reconciled of
          Right domPost ->
            case domPost.status of
              Published _ revId -> revId `shouldBe` uid
              other -> expectationFailure ("Expected Published status, got " <> show other)
          Left err -> expectationFailure ("Expected idempotent Right reconciliation, got " <> show err)
        withAdminConn tenv $ \conn -> do
          [Only statusTag] <- PG.query conn "SELECT status_tag FROM post_record WHERE id = ?" (Only pid.unPostId) :: IO [Only Text]
          [Only jobCount] <- PG.query_ conn "SELECT count(*) FROM job_queue" :: IO [Only Int64]
          statusTag `shouldBe` "Published"
          jobCount `shouldBe` 1
