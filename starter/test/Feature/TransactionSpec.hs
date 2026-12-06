module Feature.TransactionSpec (spec) where

import Control.Concurrent.Async (AsyncCancelled (..), async, cancel, waitCatch)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, fromException, throwIO, try)
import Data.Int (Int64)
import Data.Pool (destroyAllResources)
import Data.Text (Text)
import Data.Time (UTCTime, getCurrentTime)
import Database.Persist (Entity (..), insert, selectList, update, (=.))
import Database.Persist.Sql (Single (..), SqlPersistT, fromSqlKey, rawSql, toSqlKey)
import Database.PostgreSQL.Simple (Only (..))
import Database.PostgreSQL.Simple qualified as PG
import Domain.Posts (DomainPost (..), PostId (..), PostStatus (..), PublishError (..), UserId (..))
import Factories.Publishing (accountFactory, draftPostFactory)
import Haskavel.Auth.Password (emptyPasswordHash)
import Haskavel.Core.App (runAppM)
import Haskavel.Data (
  DbConstraintError (..),
  TxInfrastructureError (..),
  runSql,
  runSqlStrictList,
  transaction,
  transaction_,
  tryConstraint,
  withSavepoint,
  withTxPgConn,
 )
import Haskavel.Data.Tx.Internal (runTxPoolWithCommit, unsafeLiftTxSyncIO)
import Haskavel.Test (
  GhcFixtureSpec (..),
  TestDbEnv (..),
  assertGhcCompileFails,
  createOne,
  mkTestAppEnv,
  withAdminConn,
  withIsolatedTestDb,
  withOverride,
 )
import Models.Accounts (AccountRecord (..), AccountRecordId)
import Models.Publishing (EntityField (..), PostRecord (..), PostRecordId, loadDomainPost)
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import System.Timeout (timeout)
import Test.Hspec (Spec, describe, expectationFailure, it, parallel, shouldBe, shouldSatisfy)

resolveStarterDir :: IO FilePath
resolveStarterDir = do
  here <- doesFileExist "application.cabal"
  pure (if here then "." else "starter")

txCompileFailPkgArgs :: [String]
txCompileFailPkgArgs =
  [ "-package"
  , "application"
  , "-package"
  , "haskavel-core"
  , "-package"
  , "haskavel-test"
  , "-package"
  , "text"
  ]

seedAccountAndDraftPost :: TestDbEnv -> IO (AccountRecordId, PostRecordId, PostId, UserId, UTCTime)
seedAccountAndDraftPost tenv = do
  now <- getCurrentTime
  (Entity acctKey _, Entity postKey _) <- runAppM tenv.appEnv . transaction_ $ do
    acctEnt@(Entity aKey _) <-
      createOne 1 $
        withOverride
          (\a -> a {accountRecordEmail = "editor@example.test", accountRecordRoleTag = "editor"})
          (accountFactory now)
    postEnt <-
      createOne 1 $
        withOverride
          (\p -> p {postRecordTitle = "Stage 1 Atomic Publishing"})
          (draftPostFactory aKey now)
    pure (acctEnt, postEnt)
  pure (acctKey, postKey, PostId (fromSqlKey postKey), UserId (fromSqlKey acctKey), now)

spec :: Spec
spec = do
  parallel $ describe "Feature.TransactionSpec pure and compile-fail (TX-10, TX-CF)" $ do
    it "TX-10: throws MissingDatabasePool when AppEnv.dbPool is Nothing" $ do
      (env, _) <- mkTestAppEnv
      res <- try @TxInfrastructureError (runAppM env (transaction (pure (Right () :: Either Text ()))))
      case res of
        Left MissingDatabasePool -> pure ()
        other -> expectationFailure ("Expected Left MissingDatabasePool, got " <> show other)

    it "TX-CFa: rejects NestedTxFail.hs (nested transaction inside TxM)" $ do
      dir <- resolveStarterDir
      assertGhcCompileFails
        GhcFixtureSpec
          { ghcFixturePath = dir </> "test" </> "Fixtures" </> "CompileFail" </> "NestedTxFail.hs"
          , ghcExtraArgs = txCompileFailPkgArgs
          , ghcExpectedSubstrings = ["AppM", "TxM"]
          }

    it "TX-CFb: rejects LiftIoInTxFail.hs (liftIO inside TxM)" $ do
      dir <- resolveStarterDir
      assertGhcCompileFails
        GhcFixtureSpec
          { ghcFixturePath = dir </> "test" </> "Fixtures" </> "CompileFail" </> "LiftIoInTxFail.hs"
          , ghcExtraArgs = txCompileFailPkgArgs
          , ghcExpectedSubstrings = ["MonadIO", "TxM"]
          }

    it "TX-CFc: rejects RollbackPoolFail.hs (pool or AppEnv access inside runRollbackTxTest)" $ do
      dir <- resolveStarterDir
      assertGhcCompileFails
        GhcFixtureSpec
          { ghcFixturePath = dir </> "test" </> "Fixtures" </> "CompileFail" </> "RollbackPoolFail.hs"
          , ghcExtraArgs = txCompileFailPkgArgs
          , ghcExpectedSubstrings = ["RollbackTestEnv", "TxM"]
          }

  describe "Postgres: Feature.TransactionSpec (TX-01..TX-09)" $ do
    it "TX-01: commits Persistent update and raw PG insert on one backend PID (maxConnections = 1)" $
      withIsolatedTestDb 1 $ \tenv -> do
        (_, postKey, pid, uid, now) <- seedAccountAndDraftPost tenv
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
          _ <-
            withTxPgConn $ \conn ->
              PG.execute
                conn
                "INSERT INTO job_queue (job_type, payload_version, payload, idempotency_key) VALUES ('posts.notify_published', 1, '{}'::jsonb, ?)"
                (Only ("post-published:" <> show pid.unPostId))
          activeRows <-
            withTxPgConn $ \conn ->
              PG.query
                conn
                "SELECT count(*) FROM pg_stat_activity WHERE application_name = ?"
                (Only tenv.appName) ::
                IO [Only Int64]
          pure (Right @Text (persistPidRows, pgPidRows, activeRows))
        case res of
          Left err -> expectationFailure ("Expected Right, got Left " <> show err)
          Right ([Single pidA], [Only pidB], [Only activeCount]) -> do
            pidA `shouldBe` pidB
            activeCount `shouldBe` 1
          Right other -> expectationFailure ("Unexpected TX-01 tuple: " <> show other)
        withAdminConn tenv $ \conn -> do
          [Only statusTag] <-
            PG.query conn "SELECT status_tag FROM post_record WHERE id = ?" (Only pid.unPostId) ::
              IO [Only Text]
          [Only jobCount] <- PG.query_ conn "SELECT count(*) FROM job_queue" :: IO [Only Int64]
          statusTag `shouldBe` "Published"
          jobCount `shouldBe` 1

    it "TX-02: rolls back both post_record and job_queue when TxM returns Left" $
      withIsolatedTestDb 2 $ \tenv -> do
        (_, postKey, pid, _, _) <- seedAccountAndDraftPost tenv
        res <- runAppM tenv.appEnv . transaction $ do
          runSql $ update postKey [PostRecordStatusTag =. "Published", PostRecordTitle =. "Should Roll Back"]
          _ <-
            withTxPgConn $ \conn ->
              PG.execute
                conn
                "INSERT INTO job_queue (job_type, payload_version, payload, idempotency_key) VALUES ('posts.notify_published', 1, '{}'::jsonb, ?)"
                (Only ("tx02:" <> show pid.unPostId))
          pure (Left EmptyBodyCannotPublish :: Either PublishError ())
        res `shouldBe` Left EmptyBodyCannotPublish
        withAdminConn tenv $ \conn -> do
          [(statusTag, titleTxt)] <-
            PG.query conn "SELECT status_tag, title FROM post_record WHERE id = ?" (Only pid.unPostId) ::
              IO [(Text, Text)]
          [Only jobCount] <- PG.query_ conn "SELECT count(*) FROM job_queue" :: IO [Only Int64]
          statusTag `shouldBe` "Draft"
          titleTxt `shouldBe` "Stage 1 Atomic Publishing"
          jobCount `shouldBe` 0

    it "TX-03: rolls back post_record update when follow-up write fails inside transaction" $
      withIsolatedTestDb 2 $ \tenv -> do
        (_, postKey, pid, _, _) <- seedAccountAndDraftPost tenv
        let conflictKey = "conflict-key" :: Text
        withAdminConn tenv $ \conn -> do
          _ <-
            PG.execute
              conn
              "INSERT INTO job_queue (job_type, payload_version, payload, idempotency_key) VALUES ('posts.notify_published', 1, '{}'::jsonb, ?)"
              (Only conflictKey)
          pure ()
        res <- runAppM tenv.appEnv . transaction $ do
          runSql $ update postKey [PostRecordStatusTag =. "Published"]
          dupRes <-
            tryConstraint . withTxPgConn $ \conn ->
              PG.execute
                conn
                "INSERT INTO job_queue (job_type, payload_version, payload, idempotency_key) VALUES ('posts.notify_published', 1, '{}'::jsonb, ?)"
                (Only conflictKey)
          case dupRes of
            Left err -> pure (Left err)
            Right _ -> pure (Right ())
        case res of
          Left (UniqueConstraintViolation _ _) -> pure ()
          other -> expectationFailure ("Expected Left UniqueConstraintViolation, got " <> show other)
        withAdminConn tenv $ \conn -> do
          [Only statusTag] <-
            PG.query conn "SELECT status_tag FROM post_record WHERE id = ?" (Only pid.unPostId) ::
              IO [Only Text]
          [Only jobCount] <- PG.query_ conn "SELECT count(*) FROM job_queue" :: IO [Only Int64]
          statusTag `shouldBe` "Draft"
          jobCount `shouldBe` 1

    it "TX-04: rolls back and returns connection to maxConnections = 1 pool on Async.cancel" $
      withIsolatedTestDb 1 $ \tenv -> do
        (_, postKey, pid, _, _) <- seedAccountAndDraftPost tenv
        enteredGate <- newEmptyMVar @()
        releaseGate <- newEmptyMVar @()
        worker <- async . runAppM tenv.appEnv . transaction $ do
          runSql $ update postKey [PostRecordStatusTag =. "Published"]
          _ <-
            withTxPgConn $ \conn ->
              PG.execute
                conn
                "INSERT INTO job_queue (job_type, payload_version, payload, idempotency_key) VALUES ('posts.notify_published', 1, '{}'::jsonb, ?)"
                (Only ("tx04:" <> show pid.unPostId))
          unsafeLiftTxSyncIO (putMVar enteredGate () >> takeMVar releaseGate)
          pure (Right () :: Either Text ())
        takeMVar enteredGate
        cancel worker
        waitRes <- waitCatch worker
        case waitRes of
          Left ex -> fromException @AsyncCancelled ex `shouldSatisfy` (/= Nothing)
          Right _ -> expectationFailure "Expected AsyncCancelled"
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
                , accountRecordPasswordHash = emptyPasswordHash
                , accountRecordEmailVerifiedAt = Just now
                , accountRecordUpdatedAt = now
                , accountRecordCreatedAt = now
                }
          spRes <- withSavepoint "optional_child" $ do
            _ <-
              runSql . insert $
                AccountRecord
                  { accountRecordEmail = "inner-rolled-back@example.test"
                  , accountRecordDisplayName = "Inner Row"
                  , accountRecordRoleTag = "author"
                  , accountRecordPasswordHash = emptyPasswordHash
                  , accountRecordEmailVerifiedAt = Just now
                  , accountRecordUpdatedAt = now
                  , accountRecordCreatedAt = now
                  }
            pure (Left ("skip" :: Text) :: Either Text ())
          _ <-
            runSql . insert $
              AccountRecord
                { accountRecordEmail = "outer-after@example.test"
                , accountRecordDisplayName = "Outer After Savepoint"
                , accountRecordRoleTag = "author"
                , accountRecordPasswordHash = emptyPasswordHash
                , accountRecordEmailVerifiedAt = Just now
                , accountRecordUpdatedAt = now
                , accountRecordCreatedAt = now
                }
          pure (Right @Text spRes)
        res `shouldBe` Right (Left "skip")
        withAdminConn tenv $ \conn -> do
          emails <- PG.query_ conn "SELECT email FROM account_record ORDER BY email" :: IO [Only Text]
          map fromOnly emails `shouldBe` ["outer-after@example.test", "outer@example.test"]

    it "TX-06: translates SQLSTATE 23505 and 23503 inside tryConstraint without poisoning outer tx" $
      withIsolatedTestDb 2 $ \tenv -> do
        (_, _, _, _, now) <- seedAccountAndDraftPost tenv
        res <- runAppM tenv.appEnv . transaction $ do
          dupRes <-
            tryConstraint . runSql . insert $
              AccountRecord
                { accountRecordEmail = "editor@example.test"
                , accountRecordDisplayName = "Duplicate"
                , accountRecordRoleTag = "author"
                , accountRecordPasswordHash = emptyPasswordHash
                , accountRecordEmailVerifiedAt = Just now
                , accountRecordUpdatedAt = now
                , accountRecordCreatedAt = now
                }
          fkRes <-
            tryConstraint . runSql . insert $
              PostRecord
                { postRecordAuthorId = toSqlKey 999999
                , postRecordSlug = "broken-fk-post"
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
                , postRecordVersion = 1
                , postRecordUpdatedAt = now
                }
          _ <-
            runSql . insert $
              AccountRecord
                { accountRecordEmail = "after-savepoints@example.test"
                , accountRecordDisplayName = "Survived Savepoints"
                , accountRecordRoleTag = "author"
                , accountRecordPasswordHash = emptyPasswordHash
                , accountRecordEmailVerifiedAt = Just now
                , accountRecordUpdatedAt = now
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
              (Only ("after-savepoints@example.test" :: Text)) ::
              IO [Only Int64]
          countAfter `shouldBe` 1

    it
      "TX-07: forces Right payloads to WHNF before COMMIT and forces runSqlStrictList before pool close"
      $ withIsolatedTestDb 2
      $ \tenv -> do
        (_, postKey, pid, _, _) <- seedAccountAndDraftPost tenv
        exRes <-
          try @SomeException . runAppM tenv.appEnv . transaction $ do
            runSql $ update postKey [PostRecordStatusTag =. "Published"]
            pure (Right (error "planted WHNF thunk" :: Int) :: Either Text Int)
        case exRes of
          Left _ -> pure ()
          Right _ -> expectationFailure "Expected planted WHNF thunk to throw before COMMIT"
        withAdminConn tenv $ \conn -> do
          [Only statusTag] <-
            PG.query conn "SELECT status_tag FROM post_record WHERE id = ?" (Only pid.unPostId) ::
              IO [Only Text]
          statusTag `shouldBe` "Draft"
        rowsRes <- runAppM tenv.appEnv . transaction $ do
          rows <- runSqlStrictList (selectList [] [] :: SqlPersistT IO [Entity PostRecord])
          pure (Right @Text rows)
        destroyAllResources tenv.dbPool
        case rowsRes of
          Right [Entity _ rec] -> postRecordTitle rec `shouldBe` "Stage 1 Atomic Publishing"
          other -> expectationFailure ("Expected 1 strict row after pool close, got " <> show other)

    it "TX-08: surfaces TxCommitOutcomeUnknown and destroys broken pool slot on sync commit error" $
      withIsolatedTestDb 1 $ \tenv -> do
        (_, postKey, pid, _, _) <- seedAccountAndDraftPost tenv
        commitEx <-
          try @TxInfrastructureError $
            runTxPoolWithCommit
              (\conn -> PG.commit conn >> throwIO (userError "simulated TCP reset after COMMIT"))
              tenv.dbPool
              ( do
                  runSql $ update postKey [PostRecordStatusTag =. "Published"]
                  pure (Right () :: Either Text ())
              )
        case commitEx of
          Left (TxCommitOutcomeUnknown _) -> pure ()
          other -> expectationFailure ("Expected Left TxCommitOutcomeUnknown, got " <> show other)
        -- Follow-up transaction on the 1-connection pool must succeed cleanly without deadlock
        mFollowUp <-
          timeout 500_000 . runAppM tenv.appEnv . transaction $ do
            mRows <-
              withTxPgConn
                ( \conn ->
                    PG.query conn "SELECT status_tag FROM post_record WHERE id = ?" (Only pid.unPostId) ::
                      IO [Only Text]
                )
            pure (Right @Text mRows)
        mFollowUp `shouldBe` Just (Right [Only "Published"])

    it "TX-09: propagates SomeAsyncException unmodified during COMMIT and destroys broken pool slot" $
      withIsolatedTestDb 1 $ \tenv -> do
        (_, postKey, _, _, _) <- seedAccountAndDraftPost tenv
        commitEx <-
          try @SomeException $
            runTxPoolWithCommit
              (\_ -> throwIO AsyncCancelled)
              tenv.dbPool
              ( do
                  runSql $ update postKey [PostRecordStatusTag =. "Published"]
                  pure (Right () :: Either Text ())
              )
        case commitEx of
          Left ex -> do
            fromException @AsyncCancelled ex `shouldSatisfy` (/= Nothing)
            case fromException @TxInfrastructureError ex of
              Nothing -> pure ()
              Just infraErr ->
                expectationFailure ("Expected AsyncCancelled untouched, got " <> show infraErr)
          Right _ -> expectationFailure "Expected AsyncCancelled to propagate unmodified"
        -- Confirm 1-connection pool recovered cleanly after destroying the cancelled slot
        mFollowUp <-
          timeout 500_000 . runAppM tenv.appEnv . transaction $ do
            rows <- withTxPgConn (\conn -> PG.query_ conn "SELECT 1" :: IO [Only Int])
            pure (Right @Text rows)
        mFollowUp `shouldBe` Just (Right [Only 1])
