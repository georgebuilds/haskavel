module Feature.DataLayerSpec (spec) where

import Application (allStarterEntityDefs)
import Control.Exception (SomeAsyncException, SomeException, bracket, fromException, throwIO, try)
import Data.Int (Int64)
import Data.List (isInfixOf, nub)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime (..), addUTCTime, fromGregorian, secondsToDiffTime)
import Database.Esqueleto.Experimental (from, select, table)
import Database.Persist (Entity (..), Key, get, insert, selectList)
import Database.Persist.Sql (SqlPersistT, toSqlKey)
import Database.PostgreSQL.Simple (Only (..))
import Database.PostgreSQL.Simple qualified as PG
import Database.Seeders.Starter (SeedSummary (..), runStarterSeeders)
import Factories.Publishing (accountFactory, draftPostFactory, publishedPostFactory)
import Haskavel.Auth.Password (emptyPasswordHash)
import Haskavel.Config (CoreConfig (..))
import Haskavel.Config.Secret (exposeDatabaseUrl)
import Haskavel.Core.App (AppEnv (..), AppHttpError (..), hoistAppMToHandler, runAppM)
import Haskavel.Data (
  CursorError (..),
  CursorPage (..),
  CursorParams (..),
  CursorToken (..),
  DbConstraintError (..),
  OffsetPage (..),
  OffsetParams (..),
  andScope,
  batchLoadByKey,
  batchLoadHasMany,
  constraintToConflict,
  defaultCursorParams,
  defaultOffsetParams,
  deriveCursorSigningKey,
  getOrNotFound,
  notScope,
  optionalScope,
  orScope,
  requireFoundOrThrow,
  runSql,
  runSqlStrictList,
  transaction,
  transaction_,
  tryConstraint,
  whereScopes,
  withTxPgConn,
 )
import Haskavel.Data.SchemaCheck (checkSchemaDrift)
import Haskavel.Test (
  TestDbConfig (..),
  TestDbEnv (..),
  TestDbIsolation (..),
  assertMaxQueries,
  assertQueryCount,
  buildMany,
  buildOne,
  createInApp,
  createMany,
  createManyInApp,
  createOne,
  defaultTestDbConfig,
  newFactorySeq,
  runRollbackTxTest,
  withAdminConn,
  withIsolatedDbTest,
  withIsolatedTestDb,
  withMigratedSchema,
  withOverride,
 )
import Models.Accounts (AccountRecord (..))
import Models.Publishing (
  EntityField (..),
  PostRecord (..),
  PostWithAuthor (..),
  listPostsCursor,
  listPostsOffset,
  loadAuthorsForPosts,
  postsByAuthorScope,
  postsSearchTitleScope,
  postsWithMinWordBudgetScope,
  postsWithStatusScope,
  publishedPostsScope,
 )
import Servant.Server (ServerError (..), runHandler)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

baseTime :: UTCTime
baseTime = UTCTime (fromGregorian 2026 12 4) (secondsToDiffTime 3600)

spec :: Spec
spec = describe "Postgres: Feature.DataLayerSpec (D1.4-01..D1.4-10)" $ do
  it "D1.4-01: maps missing rows via getOrNotFound and requireFoundOrThrow to HTTP 404" $
    withIsolatedTestDb 2 $ \tenv -> do
      Entity acctKey _ <-
        runAppM tenv.appEnv . transaction_ $
          createOne 1 (accountFactory baseTime)
      resFound <- runAppM tenv.appEnv . transaction $ getOrNotFound "Account not found" acctKey
      case resFound of
        Right (Entity k _) -> k `shouldBe` acctKey
        Left err -> expectationFailure ("Expected Right account, got " <> show err)
      resMissing <-
        runAppM tenv.appEnv . transaction $
          getOrNotFound "Account not found" (toSqlKey 999999 :: Key AccountRecord)
      resMissing `shouldBe` Left (NotFoundError "Account not found")
      httpRes <-
        runHandler . hoistAppMToHandler tenv.appEnv $ do
          mRec <- transaction_ (runSql (get (toSqlKey 999999 :: Key AccountRecord)))
          requireFoundOrThrow "Post not found" mRec
      case httpRes of
        Left srvErr -> errHTTPCode srvErr `shouldBe` 404
        Right _ -> expectationFailure "Expected Servant 404 error from requireFoundOrThrow"

  it
    "D1.4-02: classifies all four PostgreSQL SQLSTATE codes (23505, 23503, 23514, 23502) in tryConstraint"
    $ withIsolatedTestDb 2
    $ \tenv -> do
      Entity acctKey _ <-
        runAppM tenv.appEnv . transaction_ $
          createOne
            1
            (withOverride (\a -> a {accountRecordEmail = "dup@example.test"}) (accountFactory baseTime))
      res <- runAppM tenv.appEnv . transaction $ do
        r23505 <-
          tryConstraint . runSql . insert $
            AccountRecord "dup@example.test" "Dup" "author" emptyPasswordHash Nothing baseTime baseTime
        r23503 <-
          tryConstraint . runSql . insert $
            buildOne 1 (draftPostFactory (toSqlKey 999999) baseTime)
        r23514 <-
          tryConstraint . runSql . insert $
            buildOne
              2
              (withOverride (\p -> p {postRecordStatusTag = "InvalidStatus"}) (draftPostFactory acctKey baseTime))
        r23502 <-
          tryConstraint . withTxPgConn $ \conn ->
            PG.execute_ conn "INSERT INTO account_record (email, display_name) VALUES (NULL, 'Null Email')"
        Entity survivorKey _ <-
          createOne
            99
            (withOverride (\a -> a {accountRecordEmail = "survivor@example.test"}) (accountFactory baseTime))
        pure (Right @Text (r23505, r23503, r23514, r23502, survivorKey))
      case res of
        Right
          ( Left e23505@(UniqueConstraintViolation _ _)
            , Left (ForeignKeyViolation _ _)
            , Left (CheckConstraintViolation _ _)
            , Left (NotNullViolation _ _)
            , _
            ) ->
            constraintToConflict "Duplicate email" e23505 `shouldBe` ConflictError "Duplicate email"
        other -> expectationFailure ("Expected all four SQLSTATE mappings, got " <> show other)
      withAdminConn tenv $ \conn -> do
        [Only n] <-
          PG.query
            conn
            "SELECT count(*) FROM account_record WHERE email = ?"
            (Only ("survivor@example.test" :: Text)) ::
            IO [Only Int64]
        n `shouldBe` 1

  it
    "D1.4-03: paginates 12 posts with tied updated_at via signed keyset cursors in 1 query/page and rejects tampering"
    $ withIsolatedTestDb 2
    $ \tenv -> do
      let signingKey = deriveCursorSigningKey tenv.appEnv.config.sessionSecret
      Entity authorKey _ <- runAppM tenv.appEnv . transaction_ $ createOne 1 (accountFactory baseTime)
      -- 12 posts: 4 share baseTime, 4 share baseTime + 60s, 4 share baseTime + 120s
      let timestamps =
            [ addUTCTime (fromIntegral ((i `div` 4) * 60)) baseTime
            | i <- [0 :: Int .. 11]
            ]
      _ <-
        runAppM tenv.appEnv . transaction_ $
          traverse
            ( \(idx, ts) ->
                createOne
                  (fromIntegral idx)
                  ( withOverride
                      (\p -> p {postRecordTitle = "Post " <> T.pack (show idx), postRecordUpdatedAt = ts})
                      (draftPostFactory authorKey ts)
                  )
            )
            (zip [1 :: Int ..] timestamps)
      let p1Params = defaultCursorParams {cursorLimit = 5}
      p1Res <-
        assertQueryCount tenv.queryCounter 1 . runAppM tenv.appEnv . transaction_ $
          listPostsCursor signingKey [] p1Params
      p1 <-
        either
          (\e -> expectationFailure ("Page 1 error: " <> show e) >> throwIO (userError "p1"))
          pure
          p1Res
      length p1.items `shouldBe` 5
      p1.hasMore `shouldBe` True
      c1 <- maybe (expectationFailure "Missing cursor 1" >> throwIO (userError "c1")) pure p1.nextCursor

      p2Res <-
        assertQueryCount tenv.queryCounter 1 . runAppM tenv.appEnv . transaction_ $
          listPostsCursor signingKey [] (defaultCursorParams {cursorAfter = Just c1, cursorLimit = 5})
      p2 <-
        either
          (\e -> expectationFailure ("Page 2 error: " <> show e) >> throwIO (userError "p2"))
          pure
          p2Res
      length p2.items `shouldBe` 5
      p2.hasMore `shouldBe` True
      c2 <- maybe (expectationFailure "Missing cursor 2" >> throwIO (userError "c2")) pure p2.nextCursor

      p3Res <-
        assertQueryCount tenv.queryCounter 1 . runAppM tenv.appEnv . transaction_ $
          listPostsCursor signingKey [] (defaultCursorParams {cursorAfter = Just c2, cursorLimit = 5})
      p3 <-
        either
          (\e -> expectationFailure ("Page 3 error: " <> show e) >> throwIO (userError "p3"))
          pure
          p3Res
      length p3.items `shouldBe` 2
      p3.hasMore `shouldBe` False
      p3.nextCursor `shouldBe` Nothing

      let allCollected = p1.items <> p2.items <> p3.items
          allKeys = map entityKey allCollected
          allSortPairs = map (\ent -> (postRecordUpdatedAt (entityVal ent), entityKey ent)) allCollected
      length allKeys `shouldBe` 12
      length (nub allKeys) `shouldBe` 12
      -- Strictly descending by (updated_at, id)
      and (zipWith (>) allSortPairs (drop 1 allSortPairs)) `shouldBe` True

      -- Tamper test: flipping one character must return InvalidCursorSignature with 0 SQL queries
      let CursorToken rawTok = c1
          tamperedTok =
            CursorToken $
              case T.uncons rawTok of
                Just (ch, rest) -> T.cons (if ch == 'A' then 'B' else 'A') rest
                Nothing -> "x"
      tamperRes <-
        assertQueryCount tenv.queryCounter 0 . runAppM tenv.appEnv . transaction_ $
          listPostsCursor
            signingKey
            []
            (defaultCursorParams {cursorAfter = Just tamperedTok, cursorLimit = 5})
      tamperRes `shouldBe` Left InvalidCursorSignature

  it "D1.4-04: clamps bounded offset pagination parameters and computes exact totals" $
    withIsolatedTestDb 2 $ \tenv -> do
      Entity authorKey _ <- runAppM tenv.appEnv . transaction_ $ createOne 1 (accountFactory baseTime)
      _ <- runAppM tenv.appEnv . transaction_ $ createMany 1 7 (draftPostFactory authorKey baseTime)
      page1 <-
        runAppM tenv.appEnv . transaction_ $
          listPostsOffset
            []
            OffsetParams
              { offsetPage = 0
              , offsetPerPage = 5000
              , offsetMaxPerPage = 3
              }
      page1.currentPage `shouldBe` 1
      page1.perPage `shouldBe` 3
      page1.totalCount `shouldBe` 7
      page1.totalPages `shouldBe` 3
      page1.hasNextPage `shouldBe` True
      page1.hasPrevPage `shouldBe` False
      length page1.items `shouldBe` 3

      page3 <-
        runAppM tenv.appEnv . transaction_ $
          listPostsOffset
            []
            OffsetParams
              { offsetPage = 3
              , offsetPerPage = 3
              , offsetMaxPerPage = 10
              }
      page3.currentPage `shouldBe` 3
      page3.hasNextPage `shouldBe` False
      page3.hasPrevPage `shouldBe` True
      length page3.items `shouldBe` 1

      -- M-05: huge offsetPage must not overflow signed Int into negative SQL OFFSET
      pageHuge <-
        runAppM tenv.appEnv . transaction_ $
          listPostsOffset
            []
            OffsetParams
              { offsetPage = 1_000_000_000_000_000_000
              , offsetPerPage = 20
              , offsetMaxPerPage = 20
              }
      pageHuge.items `shouldBe` []
      pageHuge.totalCount `shouldBe` 7
      pageHuge.hasNextPage `shouldBe` False

  it "L-09: postsSearchTitleScope escapes SQL LIKE wildcards (%, _, \\)" $
    withIsolatedTestDb 2 $ \tenv -> do
      Entity authorKey _ <- runAppM tenv.appEnv . transaction_ $ createOne 1 (accountFactory baseTime)
      _ <-
        runAppM tenv.appEnv . transaction_ $ do
          _ <-
            createOne
              1
              ( withOverride
                  (\p -> p {postRecordTitle = "Plain Article Title"})
                  (draftPostFactory authorKey baseTime)
              )
          _ <-
            createOne
              2
              (withOverride (\p -> p {postRecordTitle = "100% Real Deal"}) (draftPostFactory authorKey baseTime))
          _ <-
            createOne
              3
              (withOverride (\p -> p {postRecordTitle = "snake_case_title"}) (draftPostFactory authorKey baseTime))
          pure ()
      pctPage <-
        runAppM tenv.appEnv . transaction_ $ listPostsOffset [postsSearchTitleScope "%"] defaultOffsetParams
      map (postRecordTitle . entityVal) pctPage.items `shouldBe` ["100% Real Deal"]
      underPage <-
        runAppM tenv.appEnv . transaction_ $ listPostsOffset [postsSearchTitleScope "_"] defaultOffsetParams
      map (postRecordTitle . entityVal) underPage.items `shouldBe` ["snake_case_title"]

  it "D1.4-05: composes Esqueleto QueryScope combinators cleanly inside direct queries" $
    withIsolatedTestDb 2 $ \tenv -> do
      (authorA, authorB, p1, p2, p3, p4) <- runAppM tenv.appEnv . transaction_ $ do
        Entity aKey _ <- createOne 1 (accountFactory baseTime)
        Entity bKey _ <- createOne 2 (accountFactory baseTime)
        Entity k1 _ <-
          createOne 1 $
            withOverride (\p -> p {postRecordWordBudget = 2000}) (publishedPostFactory aKey bKey baseTime)
        Entity k2 _ <-
          createOne 2 $
            withOverride (\p -> p {postRecordWordBudget = 500}) (draftPostFactory aKey baseTime)
        Entity k3 _ <-
          createOne 3 $
            withOverride (\p -> p {postRecordWordBudget = 1800}) (publishedPostFactory bKey aKey baseTime)
        Entity k4 _ <-
          createOne 4 $
            withOverride
              ( \p ->
                  p
                    { postRecordStatusTag = "Scheduled"
                    , postRecordScheduledFor = Just baseTime
                    , postRecordWordBudget = 1500
                    }
              )
              (draftPostFactory bKey baseTime)
        pure (aKey, bKey, k1, k2, k3, k4)

      let runScoped scopes =
            runAppM tenv.appEnv . transaction_ . runSqlStrictList . select $ do
              p <- from $ table @PostRecord
              whereScopes scopes p
              pure p

      -- Published by authorA with min word budget 1500 -> [p1]
      r1 <-
        runScoped
          [ andScope publishedPostsScope (postsByAuthorScope authorA)
          , optionalScope (Just 1500) postsWithMinWordBudgetScope
          , optionalScope Nothing postsWithStatusScope
          ]
      map entityKey r1 `shouldBe` [p1]

      -- (Draft OR Scheduled) AND NOT by authorA -> [p4]
      r2 <-
        runScoped
          [ orScope (postsWithStatusScope "Draft") (postsWithStatusScope "Scheduled")
          , notScope (postsByAuthorScope authorA)
          ]
      map entityKey r2 `shouldBe` [p4]

      -- Published by authorB -> [p3]
      r3 <- runScoped [publishedPostsScope, postsByAuthorScope authorB]
      map entityKey r3 `shouldBe` [p3]
      -- Confirm p2 is returned when filtering Drafts by authorA
      r4 <- runScoped [postsWithStatusScope "Draft", postsByAuthorScope authorA]
      map entityKey r4 `shouldBe` [p2]

  it
    "D1.4-06: loads PostWithAuthor in constant O(1) queries for 5 and 50 posts, and 0 for empty input"
    $ withIsolatedTestDb 2
    $ \tenv -> do
      -- Seed 5 distinct authors + 5 posts
      _ <- runAppM tenv.appEnv . transaction_ $ do
        Entity editorKey _ <- createOne 900 (accountFactory baseTime)
        authors <- createMany 1 5 (accountFactory baseTime)
        traverse
          ( \(idx, Entity aKey _) ->
              createOne (fromIntegral idx) (publishedPostFactory aKey editorKey baseTime)
          )
          (zip [1 :: Int ..] authors)
      res5 <-
        assertMaxQueries tenv.queryCounter 2 . runAppM tenv.appEnv . transaction_ $ do
          posts <- runSqlStrictList (selectList [] [] :: SqlPersistT IO [Entity PostRecord])
          loadAuthorsForPosts posts
      case res5 of
        Right loaded -> do
          length loaded `shouldBe` 5
          all (\pwa -> pwa.postEditor /= Nothing) loaded `shouldBe` True
        Left err -> expectationFailure ("Expected 5 loaded posts, got " <> show err)

      -- Add 45 more distinct authors + 45 more posts (total 50 posts across 50 distinct authors)
      _ <- runAppM tenv.appEnv . transaction_ $ do
        authors <- createMany 100 45 (accountFactory baseTime)
        traverse
          ( \(idx, Entity aKey _) ->
              createOne (fromIntegral idx) (draftPostFactory aKey baseTime)
          )
          (zip [100 :: Int ..] authors)
      res50 <-
        assertMaxQueries tenv.queryCounter 2 . runAppM tenv.appEnv . transaction_ $ do
          posts <- runSqlStrictList (selectList [] [] :: SqlPersistT IO [Entity PostRecord])
          loadAuthorsForPosts posts
      case res50 of
        Right loaded -> length loaded `shouldBe` 50
        Left err -> expectationFailure ("Expected 50 loaded posts, got " <> show err)

      -- Empty list must issue 0 SQL queries
      resEmpty <-
        assertQueryCount tenv.queryCounter 0 . runAppM tenv.appEnv . transaction_ $
          loadAuthorsForPosts []
      resEmpty `shouldBe` Right []

      -- Also verify batchLoadByKey and batchLoadHasMany short-circuit on [] with 0 queries
      (emptyByKey, emptyHasMany) <-
        assertQueryCount tenv.queryCounter 0 . runAppM tenv.appEnv . transaction_ $ do
          m1 <- batchLoadByKey AccountRecordId []
          m2 <- batchLoadHasMany PostRecordAuthorId postRecordAuthorId []
          pure (m1, m2)
      Map.null emptyByKey `shouldBe` True
      Map.null emptyHasMany `shouldBe` True

  it "D1.4-07: fails assertMaxQueries with offending SQL statements on a naive N+1 lookup loop" $
    withIsolatedTestDb 2 $ \tenv -> do
      _ <- runAppM tenv.appEnv . transaction_ $ do
        authors <- createMany 1 10 (accountFactory baseTime)
        traverse
          ( \(idx, Entity aKey _) ->
              createOne (fromIntegral idx) (draftPostFactory aKey baseTime)
          )
          (zip [1 :: Int ..] authors)
      nPlusOneOutcome <-
        try @SomeException $
          assertMaxQueries tenv.queryCounter 2 . runAppM tenv.appEnv . transaction_ $ do
            posts <- runSqlStrictList (selectList [] [] :: SqlPersistT IO [Entity PostRecord])
            traverse (\p -> runSql (get (postRecordAuthorId (entityVal p)))) posts
      case nPlusOneOutcome of
        Right _ -> expectationFailure "Expected assertMaxQueries to fail on naive N+1 loop"
        Left ex ->
          case fromException @SomeAsyncException ex of
            Just asyncEx -> throwIO asyncEx
            Nothing -> do
              let msg = show ex
              msg `shouldSatisfy` ("Expected at most 2 SQL queries, but executed 11" `isInfixOf`)
              msg `shouldSatisfy` ("account_record" `isInfixOf`)

  it
    "D1.4-08: isolates rollback tests with zero leakage and drops isolated schemas and databases on exit"
    $ do
      cfg <- defaultTestDbConfig
      -- Part A: Rollback-scoped isolation across two consecutive runs on one MigratedTestSchema
      withMigratedSchema cfg $ \migrated -> do
        countFirst <- runRollbackTxTest migrated $ \_ -> do
          _ <- createOne 1 (accountFactory baseTime)
          rows <- runSqlStrictList (selectList [] [] :: SqlPersistT IO [Entity AccountRecord])
          pure (length rows)
        countFirst `shouldBe` 1

        countSecond <- runRollbackTxTest migrated $ \_ -> do
          rows <- runSqlStrictList (selectList [] [] :: SqlPersistT IO [Entity AccountRecord])
          pure (length rows)
        countSecond `shouldBe` 0

      -- Part B: Multi-connection IsolatedSchema persists across withAdminConn and drops schema on exit
      createdSchema <- withIsolatedDbTest cfg $ \tenv -> do
        _ <- runAppM tenv.appEnv . transaction_ $ createOne 1 (accountFactory baseTime)
        withAdminConn tenv $ \conn -> do
          [Only cnt] <- PG.query_ conn "SELECT count(*) FROM account_record" :: IO [Only Int64]
          cnt `shouldBe` 1
        pure tenv.schemaName
      bracket (PG.connectPostgreSQL (exposeDatabaseUrl cfg.adminDatabaseUrl)) PG.close $ \conn -> do
        [Only nsCount] <-
          PG.query conn "SELECT count(*) FROM pg_namespace WHERE nspname = ?" (Only createdSchema) ::
            IO [Only Int64]
        nsCount `shouldBe` 0

      -- Part C: Multi-connection IsolatedDatabase persists across withAdminConn and drops database on exit
      let dbIsoCfg =
            TestDbConfig
              { adminDatabaseUrl = cfg.adminDatabaseUrl
              , migrationSources = cfg.migrationSources
              , isolation = IsolatedDatabase "test_s1_db_"
              , maxConnections = 2
              , lockTimeoutMs = cfg.lockTimeoutMs
              }
      createdDb <- withIsolatedDbTest dbIsoCfg $ \tenv -> do
        _ <- runAppM tenv.appEnv . transaction_ $ createOne 1 (accountFactory baseTime)
        withAdminConn tenv $ \conn -> do
          [Only cnt] <- PG.query_ conn "SELECT count(*) FROM account_record" :: IO [Only Int64]
          cnt `shouldBe` 1
        pure tenv.schemaName
      bracket (PG.connectPostgreSQL (exposeDatabaseUrl cfg.adminDatabaseUrl)) PG.close $ \conn -> do
        [Only dbCount] <-
          PG.query conn "SELECT count(*) FROM pg_database WHERE datname = ?" (Only createdDb) ::
            IO [Only Int64]
        dbCount `shouldBe` 0

  it "D1.4-09: builds and inserts deterministic factory records with overrides in TxM and AppM" $
    withIsolatedTestDb 2 $ \tenv -> do
      let pureBuilt = buildMany 1 3 (accountFactory baseTime)
      map accountRecordEmail pureBuilt
        `shouldBe` ["user-1@example.test", "user-2@example.test", "user-3@example.test"]

      seqCounter <- newFactorySeq
      Entity authorKey authorRec <-
        runAppM tenv.appEnv $
          createInApp
            seqCounter
            (withOverride (\a -> a {accountRecordRoleTag = "editor"}) (accountFactory baseTime))
      authorRec.accountRecordEmail `shouldBe` "user-1@example.test"
      authorRec.accountRecordRoleTag `shouldBe` "editor"

      createdPosts <-
        runAppM tenv.appEnv $
          createManyInApp seqCounter 3 (publishedPostFactory authorKey authorKey baseTime)
      length createdPosts `shouldBe` 3
      map (postRecordTitle . entityVal) createdPosts
        `shouldBe` ["Published Post 2", "Published Post 3", "Published Post 4"]

  it
    "D1.4-10: runs Database.Seeders.Starter idempotently and passes live checkSchemaDrift with zero findings"
    $ withIsolatedTestDb 2
    $ \tenv -> do
      firstRun <- runAppM tenv.appEnv runStarterSeeders
      firstRun
        `shouldBe` SeedSummary
          { accountsInserted = 2
          , accountsSkipped = 0
          , postsInserted = 2
          , postsSkipped = 0
          }
      secondRun <- runAppM tenv.appEnv runStarterSeeders
      secondRun
        `shouldBe` SeedSummary
          { accountsInserted = 0
          , accountsSkipped = 2
          , postsInserted = 0
          , postsSkipped = 2
          }
      withAdminConn tenv $ \conn -> do
        [Only acctCount] <- PG.query_ conn "SELECT count(*) FROM account_record" :: IO [Only Int64]
        [Only postCount] <- PG.query_ conn "SELECT count(*) FROM post_record" :: IO [Only Int64]
        acctCount `shouldBe` 2
        postCount `shouldBe` 2
      findings <- checkSchemaDrift tenv.migrationCfg allStarterEntityDefs
      findings `shouldBe` []
