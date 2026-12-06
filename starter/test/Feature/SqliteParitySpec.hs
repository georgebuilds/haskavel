module Feature.SqliteParitySpec (spec) where

import Application (allStarterEntityDefs)
import Data.Int (Int64)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime (..), addUTCTime, fromGregorian, secondsToDiffTime)
import Database.Persist (Entity (..), selectList)
import Database.Persist.Sql (Single (..), rawExecute, rawSql)
import Database.Seeders.Starter (SeedSummary (..), runStarterSeeders, seedStarterData)
import Domain.Accounts (mkDisplayName, mkEmailAddress)
import Haskavel.Auth.Password (emptyPasswordHash)
import Haskavel.Auth.Tokens (hashTokenSha256)
import Haskavel.Config (CoreConfig (..))
import Haskavel.Core.App (AppEnv (..), runAppM)
import Haskavel.Data (
  CursorError,
  CursorPage (..),
  CursorParams (..),
  OffsetPage (..),
  OffsetParams (..),
  defaultCursorParams,
  defaultOffsetParams,
  deriveCursorSigningKey,
  runSql,
 )
import Haskavel.Data.SchemaCheck (
  DraftSqlReport (..),
  DriftFinding (..),
  checkSchemaDrift,
  generateDraftSql,
 )
import Haskavel.Data.Tx (TxM, runTxPool)
import Haskavel.Test (
  RollbackTestEnv (..),
  SqliteTestConfig (..),
  SqliteTestTarget (..),
  TestDbEnv (..),
  assertMaxQueries,
  defaultSqliteTestConfig,
  runRollbackTxTest,
  withMigratedSqliteSchema,
  withSqliteRollbackTest,
  withSqliteTestDb,
 )
import Models.Accounts (
  AccountRecord,
  AuthTokenPurpose (..),
  RegisterAccountError (..),
  consumeAuthTokenTx,
  insertAccountTx,
  issueAuthTokenTx,
  revokeAccountSessionsTx,
 )
import Models.Publishing (
  PostRecord (..),
  PostWithAuthor (..),
  listPostsCursor,
  listPostsOffset,
  loadAuthorsForPosts,
  postsSearchTitleScope,
  publishedPostsScope,
 )
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "Starter SQLite Parity (SQ-07, SQ-08)" $ do
  it
    "SQ-07: passes zero-drift check against allStarterEntityDefs, detects injected drift, and drafts non-destructive SQLite DDL"
    $ do
      cfg <- defaultSqliteTestConfig
      withSqliteTestDb cfg $ \tenv -> do
        -- Freshly migrated SQLite starter matches allStarterEntityDefs with 0 drift findings
        findings0 <- checkSchemaDrift tenv.migrationCfg allStarterEntityDefs
        findings0 `shouldBe` []

        -- generateDraftSql reports hasChanges == False when aligned
        draftClean <- generateDraftSql tenv.migrationCfg allStarterEntityDefs
        draftClean.hasChanges `shouldBe` False
        draftClean.statementsCount `shouldBe` 0

        -- Inject UnmappedDatabaseTable, MissingUniqueConstraint, MissingDatabaseColumn,
        -- NullabilityMismatch, ForeignKeyDeleteRuleMismatch, and MissingDatabaseTable probes
        _ <- runTxPool tenv.dbPool $ do
          runSql $ rawExecute "CREATE TABLE rogue_table (id INTEGER PRIMARY KEY)" []
          pure (Right () :: Either Text ())
        fUnmapped <- checkSchemaDrift tenv.migrationCfg allStarterEntityDefs
        map (.kind) fUnmapped `shouldSatisfy` ("UnmappedDatabaseTable" `elem`)

        -- Drop rogue table and recreate post_record with missing subtitle column, nullable title, and wrong FK delete rule
        _ <- runTxPool tenv.dbPool $ do
          runSql $ rawExecute "DROP TABLE rogue_table" []
          runSql $ rawExecute "DROP TABLE post_record" []
          runSql $
            rawExecute
              "CREATE TABLE post_record (\
              \id INTEGER PRIMARY KEY AUTOINCREMENT, \
              \author_id INTEGER NOT NULL REFERENCES account_record(id) ON DELETE CASCADE, \
              \title TEXT NULL, \
              \editor_id INTEGER NULL REFERENCES account_record(id) ON DELETE SET NULL, \
              \body TEXT NOT NULL, \
              \status_tag TEXT NOT NULL, \
              \scheduled_for TIMESTAMP NULL, \
              \published_at TIMESTAMP NULL, \
              \reviewer_id INTEGER NULL REFERENCES account_record(id) ON DELETE SET NULL, \
              \embargo_date DATE NULL, \
              \word_budget INTEGER NOT NULL DEFAULT 1000, \
              \updated_at TIMESTAMP NOT NULL)"
              []
          pure (Right () :: Either Text ())
        fDrifted <- checkSchemaDrift tenv.migrationCfg allStarterEntityDefs
        let driftKinds = map (.kind) fDrifted
        driftKinds `shouldSatisfy` ("MissingDatabaseColumn" `elem`)
        driftKinds `shouldSatisfy` ("NullabilityMismatch" `elem`)
        driftKinds `shouldSatisfy` ("ForeignKeyDeleteRuleMismatch" `elem`)

        -- Draft SQL emits single-column ALTER TABLE ADD COLUMN for SQLite and does NOT mutate schema
        draftAltered <- generateDraftSql tenv.migrationCfg allStarterEntityDefs
        draftAltered.hasChanges `shouldBe` True
        draftAltered.draftSql
          `shouldSatisfy` T.isInfixOf "ALTER TABLE \"post_record\" ADD COLUMN \"subtitle\""
        fStillDrifted <- checkSchemaDrift tenv.migrationCfg allStarterEntityDefs
        fStillDrifted `shouldBe` fDrifted

        -- Drop post_record and account_record unique index check via recreated account_record without UNIQUE
        _ <- runTxPool tenv.dbPool $ do
          runSql $ rawExecute "DROP TABLE post_record" []
          runSql $ rawExecute "DROP TABLE auth_session" []
          runSql $ rawExecute "DROP TABLE auth_token" []
          runSql $ rawExecute "DROP TABLE account_record" []
          runSql $
            rawExecute
              "CREATE TABLE account_record (\
              \id INTEGER PRIMARY KEY AUTOINCREMENT, \
              \email TEXT NOT NULL, \
              \display_name TEXT NOT NULL, \
              \role_tag TEXT NOT NULL DEFAULT 'author', \
              \password_hash TEXT NOT NULL DEFAULT '', \
              \email_verified_at TIMESTAMP NULL, \
              \updated_at TIMESTAMP NOT NULL, \
              \created_at TIMESTAMP NOT NULL)"
              []
          pure (Right () :: Either Text ())
        fMissing <- checkSchemaDrift tenv.migrationCfg allStarterEntityDefs
        let missingKinds = map (.kind) fMissing
        missingKinds `shouldSatisfy` ("MissingDatabaseTable" `elem`)
        missingKinds `shouldSatisfy` ("MissingUniqueConstraint" `elem`)

        draftRecreated <- generateDraftSql tenv.migrationCfg allStarterEntityDefs
        draftRecreated.draftSql `shouldSatisfy` T.isInfixOf "CREATE TABLE \"post_record\""
        draftRecreated.draftSql `shouldSatisfy` T.isInfixOf "INTEGER PRIMARY KEY AUTOINCREMENT"
        draftRecreated.draftSql
          `shouldSatisfy` T.isInfixOf "CREATE UNIQUE INDEX \"uq_account_record_email\""

  it
    "SQ-08: runs starter CRUD, scopes, pagination, batch loaders under assertMaxQueries, seeders, and auth tokens on SQLite temp-file"
    $ do
      cfg <- defaultSqliteTestConfig
      withSqliteTestDb cfg $ \tenv -> do
        -- Seed via runStarterSeeders (Argon2id + TxM) and verify idempotence
        s1 <- runAppM tenv.appEnv runStarterSeeders
        s1 `shouldBe` SeedSummary 2 0 2 0
        s2 <- runAppM tenv.appEnv runStarterSeeders
        s2 `shouldBe` SeedSummary 0 2 0 2

        -- Esqueleto scopes, offset pagination, and cursor pagination
        let signingKey = deriveCursorSigningKey tenv.appEnv.config.sessionSecret
        pageRes <- runTxPool tenv.dbPool $ do
          offPub <- listPostsOffset [publishedPostsScope] (defaultOffsetParams {offsetPerPage = 10})
          offSearch <-
            listPostsOffset [postsSearchTitleScope "haskavel"] (defaultOffsetParams {offsetPerPage = 10})
          curPage <- listPostsCursor signingKey [] (defaultCursorParams {cursorLimit = 1})
          pure
            ( Right (offPub, offSearch, curPage) ::
                Either
                  Text
                  ( OffsetPage (Entity PostRecord)
                  , OffsetPage (Entity PostRecord)
                  , Either CursorError (CursorPage (Entity PostRecord))
                  )
            )
        case pageRes of
          Right (offPub, offSearch, Right curPage) -> do
            length offPub.items `shouldBe` 1
            length offSearch.items `shouldBe` 1
            length curPage.items `shouldBe` 1
            curPage.hasMore `shouldBe` True
          other -> expectationFailure ("Unexpected pagination outcome on SQLite: " <> show other)

        -- Batch loader under assertMaxQueries (proving PRAGMA filtering in isTxControlSql)
        postsRes <- runTxPool tenv.dbPool $ do
          posts <- runSql (selectList [] []) :: TxM [Entity PostRecord]
          pure (Right posts :: Either Text [Entity PostRecord])
        posts <- either (const (expectationFailure "Expected posts" >> error "unreachable")) pure postsRes
        loaded <- assertMaxQueries tenv.queryCounter 1 $ do
          res <- runTxPool tenv.dbPool (loadAuthorsForPosts posts)
          case res of
            Right xs -> pure xs
            Left err -> expectationFailure ("Expected batch-loaded authors, got: " <> show err) >> error "unreachable"
        length loaded `shouldBe` 2
        all (\pwa -> not (T.null (postRecordTitle (entityVal pwa.postEntity)))) loaded `shouldBe` True

        -- Square 2.1 Models.Accounts duplicate email constraint + token issue/consume/revoke on SQLite
        let t0 = UTCTime (fromGregorian 2026 12 4) (secondsToDiffTime 100)
            tExp = addUTCTime 3600 t0
            tokHash = hashTokenSha256 "raw-sqlite-verify-token"
        email <-
          either
            (expectationFailure . show >> error "unreachable")
            pure
            (mkEmailAddress "sqlite-user@example.test")
        disp <- either (expectationFailure . show >> error "unreachable") pure (mkDisplayName "SQLite User")
        authRes <- runTxPool tenv.dbPool $ do
          ins1 <- insertAccountTx email disp emptyPasswordHash t0
          insDup <- insertAccountTx email disp emptyPasswordHash t0
          case ins1 of
            Left err -> pure (Left (T.pack (show err)))
            Right acctKey -> do
              issueAuthTokenTx acctKey PurposeEmailVerification tokHash tExp t0
              consumed1 <- consumeAuthTokenTx PurposeEmailVerification tokHash t0
              consumed2 <- consumeAuthTokenTx PurposeEmailVerification tokHash t0
              revoked <- revokeAccountSessionsTx acctKey Nothing t0
              pure (Right (acctKey, insDup, consumed1, consumed2, revoked))
        case authRes of
          Right (acctKey, insDup, consumed1, consumed2, revoked) -> do
            insDup `shouldBe` Left EmailAlreadyTaken
            consumed1 `shouldBe` Just acctKey
            consumed2 `shouldBe` Nothing
            revoked `shouldBe` 0
          Left err -> expectationFailure ("Unexpected SQLite auth token error: " <> T.unpack err)

  it
    "SQ-08: supports SqliteInMemory target and rollback isolation across consecutive withSqliteRollbackTest runs"
    $ do
      baseCfg <- defaultSqliteTestConfig
      let memCfg = baseCfg {sqliteTarget = SqliteInMemory}
          t0 = UTCTime (fromGregorian 2026 12 4) (secondsToDiffTime 500)

      -- In-memory target migrates, seeds, and queries cleanly
      withSqliteTestDb memCfg $ \tenv -> do
        res <- runTxPool tenv.dbPool (Right @Text <$> seedStarterData t0)
        res `shouldBe` Right (SeedSummary 2 0 2 0)

      -- Consecutive rollback tests on one pre-migrated SQLite schema observe empty state each time
      withMigratedSqliteSchema baseCfg $ \schema -> do
        cnt1 <- runRollbackTxTest schema $ \_ -> do
          _ <- seedStarterData t0
          rows <- runSql (selectList [] []) :: TxM [Entity AccountRecord]
          pure (length rows)
        cnt1 `shouldBe` 2

        cnt2 <- runRollbackTxTest schema $ \_ -> do
          rows <- runSql (selectList [] []) :: TxM [Entity AccountRecord]
          pure (length rows)
        cnt2 `shouldBe` 0

      -- One-shot withSqliteRollbackTest works on :memory:
      cntMem <- withSqliteRollbackTest memCfg $ \renv -> do
        _ <- seedStarterData t0
        rows <- runSql (rawSql "SELECT count(*) FROM post_record" []) :: TxM [Single Int64]
        let _ = renv.rollbackSchemaName
        pure rows
      cntMem `shouldBe` [Single 2]
