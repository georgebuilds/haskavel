module Feature.ValidationAndPatchSpec (spec) where

import Application (allStarterEntityDefs, mkStarterWaiAppWithViews)
import Control.Concurrent.Async (async, wait)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (bracket, try)
import Data.Aeson (Value (..), eitherDecode, encode, object, (.=))
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Int (Int64)
import Data.List (partition)
import Data.Map.Strict qualified as Map
import Data.Pool (destroyAllResources)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (Day, UTCTime (..), fromGregorian)
import Database.Persist (Entity (..), Key, delete, get, insert)
import Database.Persist.Sql (
  Single (..),
  SqlPersistT,
  fromSqlKey,
  rawExecute,
  rawSql,
  toPersistValue,
  toSqlKey,
 )
import Database.PostgreSQL.Simple (Only (..))
import Database.PostgreSQL.Simple qualified as PG
import Domain.Accounts (
  EmailError (..),
  accountEmailUniqueRule,
  accountEmailUniqueRules,
  formatEmailError,
  mkEmailAddress,
  unEmailAddress,
  validateEmailField,
 )
import Domain.Posts (
  ExpectedVersion,
  PostId (..),
  PostSlug,
  PostSubtitle,
  PostTitle,
  SlugError (..),
  SubtitleError (..),
  TitleError (..),
  ValidatedPostPatch (..),
  VersionError (..),
  WordBudget,
  WordBudgetError (..),
  formatSlugError,
  formatSubtitleError,
  formatTitleError,
  formatVersionError,
  formatWordBudgetError,
  maxPostSlugLength,
  maxPostSubtitleLength,
  maxPostTitleLength,
  maxWordBudget,
  minPostSlugLength,
  minWordBudget,
  mkExpectedVersion,
  mkPostSlug,
  mkPostSubtitle,
  mkPostTitle,
  mkWordBudget,
  postSlugUniqueRule,
  unExpectedVersion,
  unPostSlug,
  unPostSubtitle,
  unPostTitle,
  unWordBudget,
 )
import Factories.Publishing (accountFactory, draftPostFactory)
import Haskavel.Auth.Password (emptyPasswordHash)
import Haskavel.Config (CoreConfig (..), PoolConfig (..), defaultCoreConfig)
import Haskavel.Config.Secret (mkDatabaseUrl)
import Haskavel.Contract (Patch (..))
import Haskavel.Core.App (AppEnv (..), runAppM)
import Haskavel.Data (
  applyPatchUpdate,
  applyPatchValue,
  runSql,
  transaction,
  transaction_,
  tryConstraint,
 )
import Haskavel.Data.Migrations (
  MigrationConfig (..),
  MigrationSource (..),
  applyMigrations,
  defaultMigrationConfig,
  withMigrationConnection,
 )
import Haskavel.Data.SchemaCheck (checkSchemaDrift)
import Haskavel.Data.Sqlite (createConfiguredSqlitePool, defaultSqliteBusyTimeoutMs)
import Haskavel.Data.Tx (runTxPool)
import Haskavel.Inertia (hXInertia)
import Haskavel.Services (Clock (..))
import Haskavel.Test (
  InertiaPageSnapshot (..),
  QueryRecord (..),
  TestDbEnv (..),
  actingAsPrincipal,
  assertHtmlContains,
  assertHtmlNotContains,
  assertInertiaErrors,
  assertInertiaRedirect,
  createOne,
  defaultSqliteTestConfig,
  defaultTestDbConfig,
  extractCookiePair,
  extractHiddenToken,
  extractInertiaPageJson,
  readExecutedQueries,
  resetQueryCounter,
  withCsrfHeader,
  withEmptyTestSchema,
  withHtmxHeaders,
  withInertiaHeaders,
  withIsolatedTestDb,
  withSqliteTestDb,
 )
import Haskavel.Validation (
  ConstraintRule (..),
  Validation (..),
  allFieldErrors,
  firstFieldErrors,
  mapConstraintToFieldErrors,
  singletonFieldError,
 )
import Http.Controllers.Posts (defaultStarterViewRuntime)
import Http.Requests.StorePost (
  UpdatePostInput (..),
  decodeHtmlPatchDay,
  decodeHtmlPatchText,
  validateUpdatePost,
 )
import Models.Accounts (AccountRecord (..), accountRecordToPrincipal)
import Models.Publishing (
  EntityField (..),
  PostPersistenceError (..),
  PostRecord (..),
  updatePostWithVersion,
 )
import Network.HTTP.Types (
  Header,
  hContentType,
  hCookie,
  methodGet,
  methodPatch,
  methodPost,
  methodPut,
  status200,
  status303,
  status404,
  status409,
  status422,
 )
import Network.HTTP.Types.URI (renderSimpleQuery)
import Network.Wai qualified as Wai
import Network.Wai.Test (
  SRequest (..),
  SResponse (..),
  defaultRequest,
  runSession,
  setPath,
  srequest,
 )
import Support.MigrationHarness (
  canonicalMigrationFiles,
  copyStarterMigrations,
  starterMigrationsDir,
  withDirConfig,
  withMigrationsCopy,
 )
import System.Directory (copyFile, createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)
import Test.QuickCheck (chooseInteger, elements, forAll, listOf1, property)

sendReq :: Wai.Application -> ByteString -> ByteString -> [Header] -> LazyByteString -> IO SResponse
sendReq app method path hdrs body =
  runSession
    ( srequest
        SRequest
          { simpleRequest =
              (setPath defaultRequest path)
                { Wai.requestMethod = method
                , Wai.requestHeaders = hdrs
                }
          , simpleRequestBody = body
          }
    )
    app

encodeForm :: [(Text, Text)] -> LazyByteString
encodeForm pairs =
  LBS.fromStrict (renderSimpleQuery False [(TE.encodeUtf8 k, TE.encodeUtf8 v) | (k, v) <- pairs])

decodeJsonObj :: LazyByteString -> IO (KM.KeyMap Value)
decodeJsonObj raw =
  case eitherDecode @Value raw of
    Right (Object o) -> pure o
    other -> fail ("Expected JSON object, got: " <> show other)

mustSlug :: Text -> PostSlug
mustSlug t = either (error . show) id (mkPostSlug t)

mustTitle :: Text -> PostTitle
mustTitle t = either (error . show) id (mkPostTitle t)

mustSubtitle :: Text -> PostSubtitle
mustSubtitle t = either (error . show) id (mkPostSubtitle t)

mustBudget :: Int64 -> WordBudget
mustBudget n = either (error . show) id (mkWordBudget n)

mustVersion :: Int64 -> ExpectedVersion
mustVersion v = either (error . show) id (mkExpectedVersion v)

seedAuthAndPost :: TestDbEnv -> IO (AppEnv, ByteString, ByteString, PostId, UTCTime)
seedAuthAndPost tenv = do
  now <- tenv.appEnv.clock.nowUtc
  (acctKey, acctRec, postKey) <- runAppM tenv.appEnv . transaction_ $ do
    let acctRec =
          AccountRecord
            { accountRecordEmail = "val-spec@example.test"
            , accountRecordDisplayName = "Validation Author"
            , accountRecordRoleTag = "author"
            , accountRecordPasswordHash = emptyPasswordHash
            , accountRecordEmailVerifiedAt = Just now
            , accountRecordUpdatedAt = now
            , accountRecordCreatedAt = now
            }
    acctKey <- runSql (insert acctRec)
    postKey <-
      runSql . insert $
        PostRecord
          { postRecordAuthorId = acctKey
          , postRecordSlug = "initial-slug"
          , postRecordTitle = "Initial Title"
          , postRecordSubtitle = Just "Initial Subtitle"
          , postRecordEditorId = Nothing
          , postRecordBody = "Initial Body"
          , postRecordStatusTag = "Draft"
          , postRecordScheduledFor = Nothing
          , postRecordPublishedAt = Nothing
          , postRecordReviewerId = Nothing
          , postRecordEmbargoDate = Just (fromGregorian 2026 12 20)
          , postRecordWordBudget = 1200
          , postRecordVersion = 1
          , postRecordUpdatedAt = now
          }
    pure (acctKey, acctRec, postKey)
  (authedEnv, authCookie, csrfTxt) <-
    actingAsPrincipal (accountRecordToPrincipal acctKey acctRec Nothing) tenv.appEnv
  pure (authedEnv, authCookie, TE.encodeUtf8 csrfTxt, PostId (fromSqlKey postKey), now)

spec :: Spec
spec = do
  describe "Feature.ValidationAndPatchSpec pure domain, validation, and HTML patch decoding" $ do
    it "S2.2-05: validates opaque smart constructors across boundaries and QuickCheck properties" $ do
      -- PostTitle
      mkPostTitle "   " `shouldBe` Left TitleBlank
      mkPostTitle "Bad\nTitle" `shouldBe` Left TitleContainsControlChars
      mkPostTitle "Bad\x00Title" `shouldBe` Left TitleContainsControlChars
      mkPostTitle (T.replicate (maxPostTitleLength + 1) "a")
        `shouldBe` Left (TitleTooLong (maxPostTitleLength + 1))
      fmap unPostTitle (mkPostTitle "  Valid Title  ") `shouldBe` Right "Valid Title"
      formatTitleError TitleBlank `shouldBe` "Title cannot be blank."

      -- PostSlug
      mkPostSlug "  " `shouldBe` Left SlugBlank
      mkPostSlug "ab" `shouldBe` Left (SlugTooShort 2)
      mkPostSlug (T.replicate (maxPostSlugLength + 1) "a")
        `shouldBe` Left (SlugTooLong (maxPostSlugLength + 1))
      mkPostSlug "-bad-edge" `shouldBe` Left SlugInvalidFormat
      mkPostSlug "bad-edge-" `shouldBe` Left SlugInvalidFormat
      mkPostSlug "bad--double" `shouldBe` Left SlugInvalidFormat
      mkPostSlug "bad_underscore" `shouldBe` Left SlugInvalidFormat
      fmap unPostSlug (mkPostSlug "  My-Slug-2026  ") `shouldBe` Right "my-slug-2026"
      formatSlugError (SlugTooShort 2) `shouldSatisfy` T.isInfixOf (T.pack (show minPostSlugLength))

      -- PostSubtitle
      mkPostSubtitle "   " `shouldBe` Left SubtitleBlank
      mkPostSubtitle "Sub\tTab" `shouldBe` Left SubtitleContainsControlChars
      mkPostSubtitle (T.replicate (maxPostSubtitleLength + 1) "b")
        `shouldBe` Left (SubtitleTooLong (maxPostSubtitleLength + 1))
      fmap unPostSubtitle (mkPostSubtitle "  Clean Subtitle  ") `shouldBe` Right "Clean Subtitle"
      formatSubtitleError SubtitleBlank `shouldSatisfy` T.isInfixOf "clear"

      -- WordBudget
      mkWordBudget 0 `shouldBe` Left (WordBudgetNonPositive 0)
      mkWordBudget (-10) `shouldBe` Left (WordBudgetNonPositive (-10))
      mkWordBudget (maxWordBudget + 1) `shouldBe` Left (WordBudgetTooLarge (maxWordBudget + 1))
      fmap unWordBudget (mkWordBudget minWordBudget) `shouldBe` Right minWordBudget
      fmap unWordBudget (mkWordBudget maxWordBudget) `shouldBe` Right maxWordBudget
      formatWordBudgetError (WordBudgetNonPositive 0) `shouldBe` "Word budget must be positive."

      -- ExpectedVersion
      mkExpectedVersion 0 `shouldBe` Left (VersionMustBePositive 0)
      mkExpectedVersion (-3) `shouldBe` Left (VersionMustBePositive (-3))
      fmap unExpectedVersion (mkExpectedVersion 1) `shouldBe` Right 1
      formatVersionError (VersionMustBePositive 0) `shouldSatisfy` T.isInfixOf "at least 1"

      -- EmailAddress
      mkEmailAddress "  " `shouldBe` Left EmailBlank
      mkEmailAddress "bad email@example.test" `shouldBe` Left EmailInvalidFormat
      mkEmailAddress "bad\n@example.test" `shouldBe` Left EmailInvalidFormat
      mkEmailAddress "user@localhost" `shouldBe` Left EmailInvalidFormat
      mkEmailAddress "user@-bad.test" `shouldBe` Left EmailInvalidFormat
      mkEmailAddress "a<b@example.test" `shouldBe` Left EmailInvalidFormat
      mkEmailAddress "a>b@example.test" `shouldBe` Left EmailInvalidFormat
      mkEmailAddress ".leading@example.test" `shouldBe` Left EmailInvalidFormat
      mkEmailAddress "double..dot@example.test" `shouldBe` Left EmailInvalidFormat
      mkEmailAddress (T.replicate 65 "a" <> "@example.test") `shouldBe` Left EmailInvalidFormat
      mkEmailAddress (T.replicate 250 "a" <> "@example.test")
        `shouldSatisfy` either (const True) (const False)
      fmap unEmailAddress (mkEmailAddress "  Ada@Example.TEST  ") `shouldBe` Right "ada@example.test"
      validateEmailField "email" "  Ada@Example.TEST  "
        `shouldBe` VSuccess (either (error . show) id (mkEmailAddress "ada@example.test"))
      formatEmailError EmailBlank `shouldBe` "Email address is required."
      postSlugUniqueRule.ruleFieldName `shouldBe` "slug"
      accountEmailUniqueRule.ruleFieldName `shouldBe` "email"

    it "S2.2-05 (QuickCheck): accepts valid generated budgets in range" $
      property $
        forAll (chooseInteger (toInteger minWordBudget, toInteger maxWordBudget)) $ \n ->
          fmap unWordBudget (mkWordBudget (fromInteger n)) `shouldBe` Right (fromInteger n)

    it "S2.2-05 (QuickCheck): normalizes generated alphanumeric slugs" $
      property $
        forAll (listOf1 (elements (['a' .. 'z'] <> ['0' .. '9']))) $ \chars ->
          let raw = T.pack (take 40 ("ab" <> chars))
           in fmap unPostSlug (mkPostSlug (" " <> T.toUpper raw <> " ")) `shouldBe` Right raw

    it "S2.2-03: accumulates all 5 invalid fields in validateUpdatePost in a single pass" $ do
      let badInput =
            UpdatePostInput
              { slug = "-BAD--"
              , title = "   "
              , subtitle = Set (T.replicate (maxPostSubtitleLength + 5) "x")
              , embargoDate = Keep
              , wordBudget = -10
              , expectedVersion = 0
              , body = Keep
              }
      case validateUpdatePost badInput of
        VSuccess _ -> expectationFailure "Expected VFailure with all 5 fields"
        VFailure fe -> do
          let errs = allFieldErrors fe
          Map.keys errs `shouldBe` ["expectedVersion", "slug", "subtitle", "title", "wordBudget"]
          Map.keys (firstFieldErrors fe)
            `shouldBe` ["expectedVersion", "slug", "subtitle", "title", "wordBudget"]

    it
      "S2.2-08 & S2.2-11: verifies applyPatchValue, applyPatchUpdate, decodeHtmlPatchText, and decodeHtmlPatchDay"
      $ do
        applyPatchValue (Keep :: Patch Text) (Just "kept") `shouldBe` Just "kept"
        applyPatchValue (Clear :: Patch Text) (Just "gone") `shouldBe` Nothing
        applyPatchValue (Set "new" :: Patch Text) (Just "old") `shouldBe` Just "new"
        length (applyPatchUpdate PostRecordSubtitle (Keep :: Patch Text)) `shouldBe` 0
        length (applyPatchUpdate PostRecordSubtitle (Clear :: Patch Text)) `shouldBe` 1
        length (applyPatchUpdate PostRecordSubtitle (Set "x" :: Patch Text)) `shouldBe` 1

        decodeHtmlPatchText
          (Map.fromList [("subtitle", "Same"), ("_initial_subtitle", "Same")])
          "subtitle"
          `shouldBe` Keep
        decodeHtmlPatchText
          (Map.fromList [("subtitle", "Ignored"), ("_initial_subtitle", "Old"), ("clear_subtitle", "1")])
          "subtitle"
          `shouldBe` Clear
        decodeHtmlPatchText
          (Map.fromList [("subtitle", "Edited"), ("_initial_subtitle", "Old")])
          "subtitle"
          `shouldBe` Set "Edited"

        let d0 :: Day
            d0 = fromGregorian 2026 12 20
        decodeHtmlPatchDay
          (Map.fromList [("embargoDate", "2026-12-20"), ("_initial_embargo_date", "2026-12-20")])
          "embargoDate"
          "embargo_date"
          `shouldBe` VSuccess Keep
        decodeHtmlPatchDay
          ( Map.fromList
              [ ("embargoDate", "2026-12-20")
              , ("_initial_embargo_date", "2026-12-20")
              , ("clear_embargo_date", "1")
              ]
          )
          "embargoDate"
          "embargo_date"
          `shouldBe` VSuccess Clear
        decodeHtmlPatchDay
          (Map.fromList [("embargoDate", "2026-12-20"), ("_initial_embargo_date", "")])
          "embargoDate"
          "embargo_date"
          `shouldBe` VSuccess (Set d0)
        decodeHtmlPatchDay
          (Map.fromList [("embargoDate", "not-a-date"), ("_initial_embargo_date", "")])
          "embargoDate"
          "embargo_date"
          `shouldBe` VFailure (singletonFieldError "embargoDate" "Embargo date must use YYYY-MM-DD format.")

  describe "Feature.ValidationAndPatchSpec SQLite 3 Parity (S2.2-02, S2.2-06, S2.2-08, S2.2-12)" $ do
    it "backfills legacy rows through SQLite migration 0006 with zero schema drift" $ do
      pgDir <- starterMigrationsDir
      let sqliteSrcDir = pgDir </> "sqlite"
          pre0006 = take 5 canonicalMigrationFiles
      withSystemTempDirectory "lh-sq-mig0006" $ \migRoot -> do
        let sqMigDir = migRoot </> "sqlite"
            dbPath = migRoot </> "upgrade.sqlite"
            dbUrl = mkDatabaseUrl (TE.encodeUtf8 ("sqlite://" <> T.pack dbPath))
            migCfg =
              (defaultMigrationConfig dbUrl)
                { migrationSources = [MigrationDirectory migRoot]
                }
        createDirectoryIfMissing True sqMigDir
        copyStarterMigrations pre0006 migRoot
        mapM_ (\f -> copyFile (sqliteSrcDir </> f) (sqMigDir </> f)) pre0006

        rPre <- applyMigrations migCfg
        either (expectationFailure . ("SQLite pre-0006 failed: " <>) . show) (const (pure ())) rPre

        bracket
          ( createConfiguredSqlitePool
              dbUrl
              (defaultCoreConfig.pool {maxConnections = 1})
              defaultSqliteBusyTimeoutMs
          )
          destroyAllResources
          $ \pool -> do
            idsRes <-
              runTxPool pool $ do
                runSql $
                  rawExecute
                    "INSERT INTO account_record (id, email, display_name) VALUES (1, 'sq-legacy@example.test', 'Legacy')"
                    []
                runSql $
                  rawExecute
                    "INSERT INTO post_record (author_id, title, body, status_tag) VALUES (1, 'Legacy A', 'Body A', 'Draft'), (1, 'Legacy B', 'Body B', 'Draft')"
                    []
                ids <-
                  runSql
                    (rawSql "SELECT id FROM post_record ORDER BY id" [] :: SqlPersistT IO [Single Int64])
                pure (Right @Text [i | Single i <- ids])
            (id1, id2) <-
              case idsRes of
                Right [a, b] -> pure (a, b)
                other -> fail ("Expected 2 legacy SQLite post IDs, got: " <> show other)

            -- Copy 0006 and 0007 (both PG and SQLite companions) and upgrade
            copyStarterMigrations
              ["0006_add_post_slug_and_version.sql", "0007_create_post_attachments.sql"]
              migRoot
            copyFile
              (sqliteSrcDir </> "0006_add_post_slug_and_version.sql")
              (sqMigDir </> "0006_add_post_slug_and_version.sql")
            copyFile
              (sqliteSrcDir </> "0007_create_post_attachments.sql")
              (sqMigDir </> "0007_create_post_attachments.sql")
            rPost <- applyMigrations migCfg
            either (expectationFailure . ("SQLite 0006 failed: " <>) . show) (const (pure ())) rPost

            verified <-
              runTxPool pool $ do
                rows <-
                  runSql
                    ( rawSql "SELECT id, slug, version FROM post_record ORDER BY id" [] ::
                        SqlPersistT IO [(Single Int64, Single Text, Single Int64)]
                    )
                badVer <-
                  tryConstraint . runSql $
                    rawExecute "UPDATE post_record SET version = 0 WHERE id = ?" [toPersistValue id1]
                dupSlug <-
                  tryConstraint . runSql $
                    rawExecute
                      "UPDATE post_record SET slug = ? WHERE id = ?"
                      [toPersistValue ("post-" <> T.pack (show id1)), toPersistValue id2]
                pure (Right @Text (rows, badVer, dupSlug))
            case verified of
              Right (rows, Left _, Left _) ->
                [(i, s, v) | (Single i, Single s, Single v) <- rows]
                  `shouldBe` [ (id1, "post-" <> T.pack (show id1), 1)
                             , (id2, "post-" <> T.pack (show id2), 1)
                             ]
              other -> expectationFailure ("Unexpected SQLite post-0006 state: " <> show other)

            findings <- checkSchemaDrift migCfg allStarterEntityDefs
            findings `shouldBe` []

    it
      "executes Patch Keep/Clear/Set, unique slug/email mapping, and atomic version locking on SQLite 3"
      $ do
        cfg <- defaultSqliteTestConfig
        withSqliteTestDb cfg $ \tenv -> do
          now <- tenv.appEnv.clock.nowUtc
          (p1Key, p2Key) <-
            runTxPool
              tenv.dbPool
              ( Right @Text <$> do
                  aKey <-
                    runSql . insert $
                      AccountRecord
                        { accountRecordEmail = "sqlite-race@example.test"
                        , accountRecordDisplayName = "SQLite Author"
                        , accountRecordRoleTag = "author"
                        , accountRecordPasswordHash = emptyPasswordHash
                        , accountRecordEmailVerifiedAt = Just now
                        , accountRecordUpdatedAt = now
                        , accountRecordCreatedAt = now
                        }
                  k1 <-
                    runSql . insert $
                      PostRecord
                        { postRecordAuthorId = aKey
                        , postRecordSlug = "sqlite-post-one"
                        , postRecordTitle = "SQLite Post One"
                        , postRecordSubtitle = Just "Original Subtitle"
                        , postRecordEditorId = Nothing
                        , postRecordBody = "Original Body"
                        , postRecordStatusTag = "Draft"
                        , postRecordScheduledFor = Nothing
                        , postRecordPublishedAt = Nothing
                        , postRecordReviewerId = Nothing
                        , postRecordEmbargoDate = Just (fromGregorian 2026 12 15)
                        , postRecordWordBudget = 1200
                        , postRecordVersion = 1
                        , postRecordUpdatedAt = now
                        }
                  k2 <-
                    runSql . insert $
                      PostRecord
                        { postRecordAuthorId = aKey
                        , postRecordSlug = "sqlite-post-two"
                        , postRecordTitle = "SQLite Post Two"
                        , postRecordSubtitle = Nothing
                        , postRecordEditorId = Nothing
                        , postRecordBody = "Body Two"
                        , postRecordStatusTag = "Draft"
                        , postRecordScheduledFor = Nothing
                        , postRecordPublishedAt = Nothing
                        , postRecordReviewerId = Nothing
                        , postRecordEmbargoDate = Nothing
                        , postRecordWordBudget = 900
                        , postRecordVersion = 1
                        , postRecordUpdatedAt = now
                        }
                  pure (k1, k2)
              )
              >>= either (fail . T.unpack) pure

          let pid1 = PostId (fromSqlKey p1Key)
              pid2 = PostId (fromSqlKey p2Key)

          -- 1. Keep preserves subtitle & embargoDate, increments version 1 -> 2
          resKeep <-
            runTxPool tenv.dbPool $
              updatePostWithVersion
                pid1
                ValidatedPostPatch
                  { validSlug = mustSlug "sqlite-post-one"
                  , validTitle = mustTitle "Updated Title Only"
                  , validSubtitle = Keep
                  , validEmbargoDate = Keep
                  , validWordBudget = mustBudget 1400
                  , validExpectedVersion = mustVersion 1
                  , validBody = Keep
                  }
                now
          case resKeep of
            Right (Entity _ rec) -> do
              postRecordTitle rec `shouldBe` "Updated Title Only"
              postRecordSubtitle rec `shouldBe` Just "Original Subtitle"
              postRecordEmbargoDate rec `shouldBe` Just (fromGregorian 2026 12 15)
              postRecordVersion rec `shouldBe` 2
            other -> expectationFailure ("Expected Right updated row, got: " <> show other)

          -- 2. Stale expectedVersion = 1 returns PostPersistStaleVersion 2
          resStale <-
            runTxPool tenv.dbPool $
              updatePostWithVersion
                pid1
                ValidatedPostPatch
                  { validSlug = mustSlug "sqlite-post-one"
                  , validTitle = mustTitle "Stale Overwrite"
                  , validSubtitle = Set (mustSubtitle "Should Not Save")
                  , validEmbargoDate = Keep
                  , validWordBudget = mustBudget 1400
                  , validExpectedVersion = mustVersion 1
                  , validBody = Keep
                  }
                now
          resStale `shouldBe` Left (PostPersistStaleVersion 2)

          -- 3. Clear writes NULL to subtitle and embargo_date at version 2 -> 3
          resClear <-
            runTxPool tenv.dbPool $
              updatePostWithVersion
                pid1
                ValidatedPostPatch
                  { validSlug = mustSlug "sqlite-post-one"
                  , validTitle = mustTitle "Cleared Nullables"
                  , validSubtitle = Clear
                  , validEmbargoDate = Clear
                  , validWordBudget = mustBudget 1500
                  , validExpectedVersion = mustVersion 2
                  , validBody = Keep
                  }
                now
          case resClear of
            Right (Entity _ rec) -> do
              postRecordSubtitle rec `shouldBe` Nothing
              postRecordEmbargoDate rec `shouldBe` Nothing
              postRecordVersion rec `shouldBe` 3
            other -> expectationFailure ("Expected Right cleared row, got: " <> show other)

          -- 4. Duplicate slug translates cleanly to PostPersistValidation on "slug"
          resDupSlug <-
            runTxPool tenv.dbPool $
              updatePostWithVersion
                pid2
                ValidatedPostPatch
                  { validSlug = mustSlug "sqlite-post-one"
                  , validTitle = mustTitle "Colliding Slug"
                  , validSubtitle = Keep
                  , validEmbargoDate = Keep
                  , validWordBudget = mustBudget 900
                  , validExpectedVersion = mustVersion 1
                  , validBody = Keep
                  }
                now
          case resDupSlug of
            Left (PostPersistValidation fe) -> do
              Map.keys (allFieldErrors fe) `shouldBe` ["slug"]
              let msg = Map.findWithDefault "" "slug" (firstFieldErrors fe)
              msg `shouldSatisfy` (not . T.isInfixOf "UNIQUE constraint failed")
            other -> expectationFailure ("Expected PostPersistValidation on slug, got: " <> show other)

          -- 5. Missing post returns PostPersistNotFound
          resMissing <-
            runTxPool tenv.dbPool $
              updatePostWithVersion
                (PostId 999999)
                ValidatedPostPatch
                  { validSlug = mustSlug "missing-slug"
                  , validTitle = mustTitle "Missing"
                  , validSubtitle = Keep
                  , validEmbargoDate = Keep
                  , validWordBudget = mustBudget 500
                  , validExpectedVersion = mustVersion 1
                  , validBody = Keep
                  }
                now
          resMissing `shouldBe` Left PostPersistNotFound

          -- 6. SQLite unique account email constraint maps via accountEmailUniqueRules
          dupEmailRes <-
            runTxPool tenv.dbPool $ do
              cRes <-
                tryConstraint . runSql . insert $
                  AccountRecord
                    { accountRecordEmail = "sqlite-race@example.test"
                    , accountRecordDisplayName = "Dup Email"
                    , accountRecordRoleTag = "author"
                    , accountRecordPasswordHash = emptyPasswordHash
                    , accountRecordEmailVerifiedAt = Just now
                    , accountRecordUpdatedAt = now
                    , accountRecordCreatedAt = now
                    }
              pure
                (Right @Text (either (mapConstraintToFieldErrors accountEmailUniqueRules) (const Nothing) cRes))
          case dupEmailRes of
            Right (Just fe) -> Map.keys (allFieldErrors fe) `shouldBe` ["email"]
            other -> expectationFailure ("Expected mapped email FieldErrors on SQLite, got: " <> show other)

  describe "Postgres Feature.ValidationAndPatchSpec (S2.2-02..S2.2-14)" $ do
    it
      "S2.2-02: upgrades pre-populated 0001..0005 schema through 0006 with deterministic backfill and zero drift"
      $ do
        cfg <- defaultTestDbConfig
        withEmptyTestSchema cfg $ \base _ ->
          withMigrationsCopy (take 5 canonicalMigrationFiles) $ \dir -> do
            let preCfg = withDirConfig base dir
            rPre <- applyMigrations preCfg
            either (expectationFailure . ("Pre-0006 migrate failed: " <>) . show) (const (pure ())) rPre

            -- Insert 2 legacy rows before migration 0006 exists
            (id1, id2) <-
              withMigrationConnection preCfg $ \conn -> do
                _ <-
                  PG.execute_
                    conn
                    "INSERT INTO account_record (id, email, display_name) VALUES (1, 'legacy@example.test', 'Legacy')"
                _ <-
                  PG.execute_
                    conn
                    "INSERT INTO post_record (author_id, title, body, status_tag) VALUES (1, 'Legacy A', 'Body A', 'Draft'), (1, 'Legacy B', 'Body B', 'Draft')"
                rows <- PG.query_ conn "SELECT id FROM post_record ORDER BY id" :: IO [Only Int64]
                case rows of
                  [Only a, Only b] -> pure (a, b)
                  other -> fail ("Expected 2 legacy rows, got: " <> show other)

            -- Apply 0006_add_post_slug_and_version.sql and 0007_create_post_attachments.sql
            copyStarterMigrations
              ["0006_add_post_slug_and_version.sql", "0007_create_post_attachments.sql"]
              dir
            let fullCfg = withDirConfig base dir
            rPost <- applyMigrations fullCfg
            either (expectationFailure . ("0006 migrate failed: " <>) . show) (const (pure ())) rPost

            -- Verify deterministic backfill, CHECK (version >= 1), and uq_post_record_slug
            withMigrationConnection fullCfg $ \conn -> do
              rows <-
                PG.query_ conn "SELECT id, slug, version FROM post_record ORDER BY id" ::
                  IO [(Int64, Text, Int64)]
              rows
                `shouldBe` [ (id1, "post-" <> T.pack (show id1), 1)
                           , (id2, "post-" <> T.pack (show id2), 1)
                           ]
              badVer <-
                try @PG.SqlError
                  (PG.execute conn "UPDATE post_record SET version = 0 WHERE id = ?" (Only id1))
              either
                (\e -> e.sqlState `shouldBe` "23514")
                (\_ -> expectationFailure "Expected 23514 on version = 0")
                badVer
              dupSlug <-
                try @PG.SqlError
                  ( PG.execute
                      conn
                      "UPDATE post_record SET slug = ? WHERE id = ?"
                      ("post-" <> T.pack (show id1), id2)
                  )
              either
                (\e -> e.sqlState `shouldBe` "23505")
                (\_ -> expectationFailure "Expected 23505 on duplicate slug")
                dupSlug

            findings <- checkSchemaDrift fullCfg allStarterEntityDefs
            findings `shouldBe` []

    it
      "S2.2-07: handles concurrent PostgreSQL 23505 races on post_record.slug and account_record.email with 0 preflight SELECTs and 0 25P02 errors"
      $ withIsolatedTestDb 4
      $ \tenv -> do
        now <- tenv.appEnv.clock.nowUtc
        (Entity p1Key _, Entity p2Key _) <-
          runAppM tenv.appEnv . transaction_ $ do
            Entity aKey _ <- createOne 1 (accountFactory now)
            p1 <- createOne 1 (draftPostFactory aKey now)
            p2 <- createOne 2 (draftPostFactory aKey now)
            pure (p1, p2)

        -- Part A: Concurrent race on post_record.slug (uq_post_record_slug)
        let pid1 = PostId (fromSqlKey p1Key)
            pid2 = PostId (fromSqlKey p2Key)
            racePatch =
              ValidatedPostPatch
                { validSlug = mustSlug "race-slug"
                , validTitle = mustTitle "Racing Post"
                , validSubtitle = Keep
                , validEmbargoDate = Keep
                , validWordBudget = mustBudget 1000
                , validExpectedVersion = mustVersion 1
                , validBody = Keep
                }
        ready1 <- newEmptyMVar @()
        ready2 <- newEmptyMVar @()
        goGate <- newEmptyMVar @()
        resetQueryCounter tenv.queryCounter

        let runSlugWriter readyVar pid = async $ do
              putMVar readyVar ()
              _ <- takeMVar goGate
              runAppM tenv.appEnv . transaction $ do
                res <- updatePostWithVersion pid racePatch now
                -- Prove outer transaction stays clean (zero 25P02) even after caught 23505
                _ <- runSql (rawSql "SELECT 1" [] :: SqlPersistT IO [Single Int])
                pure (Right @Text res)

        w1 <- runSlugWriter ready1 pid1
        w2 <- runSlugWriter ready2 pid2
        takeMVar ready1
        takeMVar ready2
        putMVar goGate ()
        putMVar goGate ()
        r1 <- wait w1 >>= either (fail . T.unpack) pure
        r2 <- wait w2 >>= either (fail . T.unpack) pure

        -- Confirm zero preflight SELECT queries filtering by slug
        recordedSlugQs <- map (.querySql) <$> readExecutedQueries tenv.queryCounter
        let hasPreflightSlugSelect q =
              let upper = T.toUpper (T.strip q)
                  (_, wherePart) = T.breakOn "WHERE" upper
               in "SELECT" `T.isPrefixOf` upper && "SLUG" `T.isInfixOf` wherePart
        any hasPreflightSlugSelect recordedSlugQs `shouldBe` False

        let (winners, losers) = partition isRightVal [r1, r2]
        length winners `shouldBe` 1
        length losers `shouldBe` 1
        case losers of
          [Left (PostPersistValidation fe)] -> do
            Map.keys (allFieldErrors fe) `shouldBe` ["slug"]
            let msg = Map.findWithDefault "" "slug" (firstFieldErrors fe)
            msg `shouldSatisfy` (not . T.isInfixOf "uq_post_record_slug")
            msg `shouldSatisfy` (not . T.isInfixOf "23505")
          other -> expectationFailure ("Expected 1 PostPersistValidation loser on slug, got: " <> show other)

        -- Part B: Concurrent race on account_record.email (account_record_email_key)
        eReady1 <- newEmptyMVar @()
        eReady2 <- newEmptyMVar @()
        eGo <- newEmptyMVar @()
        resetQueryCounter tenv.queryCounter

        let runEmailWriter readyVar label = async $ do
              putMVar readyVar ()
              _ <- takeMVar eGo
              runAppM tenv.appEnv . transaction $ do
                insRes <-
                  tryConstraint . runSql . insert $
                    AccountRecord
                      { accountRecordEmail = "race@example.test"
                      , accountRecordDisplayName = label
                      , accountRecordRoleTag = "author"
                      , accountRecordPasswordHash = emptyPasswordHash
                      , accountRecordEmailVerifiedAt = Just now
                      , accountRecordUpdatedAt = now
                      , accountRecordCreatedAt = now
                      }
                -- Prove outer transaction stays clean (zero 25P02) after savepoint rollback
                _ <- runSql (rawSql "SELECT 1" [] :: SqlPersistT IO [Single Int])
                let mapped =
                      case insRes of
                        Right k -> Right k
                        Left dbErr ->
                          Left (mapConstraintToFieldErrors accountEmailUniqueRules dbErr)
                pure (Right @Text mapped)

        ew1 <- runEmailWriter eReady1 "Racer One"
        ew2 <- runEmailWriter eReady2 "Racer Two"
        takeMVar eReady1
        takeMVar eReady2
        putMVar eGo ()
        putMVar eGo ()
        er1 <- wait ew1 >>= either (fail . T.unpack) pure
        er2 <- wait ew2 >>= either (fail . T.unpack) pure

        recordedEmailQs <- map (.querySql) <$> readExecutedQueries tenv.queryCounter
        any
          (\q -> "SELECT" `T.isPrefixOf` T.toUpper (T.strip q) && "account_record" `T.isInfixOf` T.toLower q)
          recordedEmailQs
          `shouldBe` False

        let (eWinners, eLosers) = partition isRightVal [er1, er2]
        length eWinners `shouldBe` 1
        length eLosers `shouldBe` 1
        case eLosers of
          [Left (Just fe)] -> do
            Map.keys (allFieldErrors fe) `shouldBe` ["email"]
            let msg = Map.findWithDefault "" "email" (firstFieldErrors fe)
            msg `shouldSatisfy` (not . T.isInfixOf "account_record_email_key")
            msg `shouldSatisfy` (not . T.isInfixOf "23505")
          other -> expectationFailure ("Expected 1 mapped email FieldErrors loser, got: " <> show other)

    it
      "S2.2-04, S2.2-08, S2.2-12: verifies API PATCH 200, 422 dual errors+fieldErrors, 409 stale_version, 404, and SQL Keep/Clear/Set"
      $ withIsolatedTestDb 4
      $ \tenv -> do
        (authedEnv, authCookie, authCsrf, pid, _) <- seedAuthAndPost tenv
        app <- mkStarterWaiAppWithViews authedEnv defaultStarterViewRuntime
        let apiPath = TE.encodeUtf8 ("/api/posts/" <> T.pack (show pid.unPostId))
            apiHdrs = withCsrfHeader authCsrf [(hCookie, authCookie), (hContentType, "application/json")]

        -- 1. API 422 returns both flat `errors` and full `fieldErrors` lists without Set-Cookie
        r422 <-
          sendReq
            app
            methodPatch
            apiPath
            apiHdrs
            ( encode $
                object
                  [ "slug" .= ("-bad--" :: Text)
                  , "title" .= ("   " :: Text)
                  , "subtitle" .= ("   " :: Text)
                  , "status" .= object ["tag" .= ("Draft" :: Text)]
                  , "wordBudget" .= ("0" :: Text)
                  , "expectedVersion" .= ("0" :: Text)
                  ]
            )
        simpleStatus r422 `shouldBe` status422
        lookup "Set-Cookie" (simpleHeaders r422) `shouldBe` Nothing
        obj422 <- decodeJsonObj (simpleBody r422)
        KM.lookup "error" obj422 `shouldBe` Just (String "Validation failed.")
        case (KM.lookup "errors" obj422, KM.lookup "fieldErrors" obj422) of
          (Just (Object flatErrs), Just (Object listErrs)) -> do
            KM.member "slug" flatErrs `shouldBe` True
            KM.member "title" flatErrs `shouldBe` True
            KM.member "subtitle" flatErrs `shouldBe` True
            KM.member "wordBudget" flatErrs `shouldBe` True
            KM.member "expectedVersion" flatErrs `shouldBe` True
            KM.member "slug" listErrs `shouldBe` True
            KM.member "title" listErrs `shouldBe` True
            KM.member "wordBudget" listErrs `shouldBe` True
          other -> expectationFailure ("Expected errors + fieldErrors objects, got: " <> show other)

        -- 2. API PATCH with omitted subtitle/embargoDate (Keep) advances version 1 -> 2 and preserves DB columns
        r200Keep <-
          sendReq
            app
            methodPatch
            apiPath
            apiHdrs
            ( encode $
                object
                  [ "slug" .= ("updated-slug" :: Text)
                  , "title" .= ("Client A Title" :: Text)
                  , "status" .= object ["tag" .= ("Draft" :: Text)]
                  , "wordBudget" .= ("1600" :: Text)
                  , "expectedVersion" .= ("1" :: Text)
                  ]
            )
        simpleStatus r200Keep `shouldBe` status200
        objKeep <- decodeJsonObj (simpleBody r200Keep)
        KM.lookup "slug" objKeep `shouldBe` Just (String "updated-slug")
        KM.lookup "title" objKeep `shouldBe` Just (String "Client A Title")
        KM.lookup "subtitle" objKeep `shouldBe` Just (String "Initial Subtitle")
        KM.lookup "embargoDate" objKeep `shouldBe` Just (String "2026-12-20")
        KM.lookup "version" objKeep `shouldBe` Just (String "2")

        -- 3. Stale Client B submits expectedVersion = 1 -> HTTP 409 with code: "stale_version" & currentVersion: "2"
        r409 <-
          sendReq
            app
            methodPatch
            apiPath
            apiHdrs
            ( encode $
                object
                  [ "slug" .= ("client-b-slug" :: Text)
                  , "title" .= ("Client B Overwrite" :: Text)
                  , "status" .= object ["tag" .= ("Draft" :: Text)]
                  , "wordBudget" .= ("2000" :: Text)
                  , "expectedVersion" .= ("1" :: Text)
                  ]
            )
        simpleStatus r409 `shouldBe` status409
        obj409 <- decodeJsonObj (simpleBody r409)
        KM.lookup "code" obj409 `shouldBe` Just (String "stale_version")
        KM.lookup "currentVersion" obj409 `shouldBe` Just (String "2")

        -- 4. API PATCH with explicit null (Clear) clears subtitle & embargoDate to NULL at version 2 -> 3
        r200Clear <-
          sendReq
            app
            methodPatch
            apiPath
            apiHdrs
            ( encode $
                object
                  [ "slug" .= ("updated-slug" :: Text)
                  , "title" .= ("Cleared Post" :: Text)
                  , "subtitle" .= Null
                  , "embargoDate" .= Null
                  , "status" .= object ["tag" .= ("Draft" :: Text)]
                  , "wordBudget" .= ("1600" :: Text)
                  , "expectedVersion" .= ("2" :: Text)
                  ]
            )
        simpleStatus r200Clear `shouldBe` status200
        objClear <- decodeJsonObj (simpleBody r200Clear)
        KM.lookup "subtitle" objClear `shouldBe` Just Null
        KM.lookup "embargoDate" objClear `shouldBe` Just Null
        KM.lookup "version" objClear `shouldBe` Just (String "3")

        -- 5. Delete post in DB and confirm PATCH returns 404 (not 409)
        runAppM tenv.appEnv . transaction_ $
          runSql (delete (toSqlKey pid.unPostId :: Key PostRecord))
        r404 <-
          sendReq
            app
            methodPatch
            apiPath
            apiHdrs
            ( encode $
                object
                  [ "slug" .= ("updated-slug" :: Text)
                  , "title" .= ("After Delete" :: Text)
                  , "status" .= object ["tag" .= ("Draft" :: Text)]
                  , "wordBudget" .= ("1600" :: Text)
                  , "expectedVersion" .= ("3" :: Text)
                  ]
            )
        simpleStatus r404 `shouldBe` status404

    it
      "S2.2-11, S2.2-13, S2.2-14: verifies Inertia & HTML/HTMX stale-version race, HTML clear sentinels, and secret-stripped oldInput"
      $ withIsolatedTestDb 4
      $ \tenv -> do
        (authedEnv, authCookie, _, pid, _) <- seedAuthAndPost tenv
        app <- mkStarterWaiAppWithViews authedEnv defaultStarterViewRuntime
        let editPath = TE.encodeUtf8 ("/posts/" <> T.pack (show pid.unPostId) <> "/edit")
            updatePath = TE.encodeUtf8 ("/posts/" <> T.pack (show pid.unPostId))
            htmlEditPath = "/html" <> editPath
            htmlUpdatePath = "/html" <> updatePath

        rInit <- sendReq app methodGet htmlEditPath [(hCookie, authCookie)] ""
        simpleStatus rInit `shouldBe` status200
        assertHtmlContains "name=\"expected_version\" value=\"1\"" rInit
        assertHtmlContains "name=\"_initial_subtitle\" value=\"Initial Subtitle\"" rInit
        assertHtmlContains "name=\"clear_subtitle\"" rInit
        assertHtmlContains "name=\"clear_embargo_date\"" rInit
        (cookieVal, xsrfVal, formTok) <-
          case ( extractCookiePair (simpleHeaders rInit)
               , extractHiddenToken (TE.decodeUtf8Lenient (LBS.toStrict (simpleBody rInit)))
               ) of
            ((Just c, Just x), Just t) -> pure (c, x, t)
            _ -> fail "Expected session cookie, XSRF token, and hidden _token"

        -- 1. Client A saves via Inertia PUT with version 1 -> advances DB to version 2
        rSaveA <-
          sendReq
            app
            methodPut
            updatePath
            ( withCsrfHeader
                xsrfVal
                [(hCookie, cookieVal), (hXInertia, "true"), (hContentType, "application/json")]
            )
            ( encode $
                object
                  [ "slug" .= ("winner-slug" :: Text)
                  , "title" .= ("Winner Title" :: Text)
                  , "status" .= object ["tag" .= ("Draft" :: Text)]
                  , "wordBudget" .= ("1300" :: Text)
                  , "expectedVersion" .= ("1" :: Text)
                  ]
            )
        assertInertiaRedirect (TE.decodeUtf8Lenient editPath) rSaveA
        _ <- sendReq app methodGet editPath (withInertiaHeaders Nothing [(hCookie, cookieVal)]) ""

        -- 2. Stale Client B submits via Inertia PUT with expectedVersion = 1 -> 303 with flash.error, errors.version, and preserved oldInput
        rStaleInertia <-
          sendReq
            app
            methodPut
            updatePath
            ( withCsrfHeader
                xsrfVal
                [(hCookie, cookieVal), (hXInertia, "true"), (hContentType, "application/json")]
            )
            ( encode $
                object
                  [ "slug" .= ("stale-b-slug" :: Text)
                  , "title" .= ("Stale Client B Draft" :: Text)
                  , "status" .= object ["tag" .= ("Draft" :: Text)]
                  , "wordBudget" .= ("1700" :: Text)
                  , "expectedVersion" .= ("1" :: Text)
                  ]
            )
        assertInertiaRedirect (TE.decodeUtf8Lenient editPath) rStaleInertia
        rFollowInertia <-
          sendReq app methodGet editPath (withInertiaHeaders Nothing [(hCookie, cookieVal)]) ""
        _ <- assertInertiaErrors Nothing ["version"] rFollowInertia
        snapStale <- extractInertiaPageJson rFollowInertia
        case KM.lookup "flash" snapStale.pageProps of
          Just (Object fl) -> do
            KM.lookup "error" fl `shouldSatisfy` maybe False (/= Null)
            case KM.lookup "oldInput" fl of
              Just (Object oldObj) ->
                KM.lookup "title" oldObj `shouldBe` Just (String "Stale Client B Draft")
              other -> expectationFailure ("Expected oldInput object, got: " <> show other)
          other -> expectationFailure ("Expected flash object, got: " <> show other)
        case KM.lookup "post" snapStale.pageProps of
          Just (Object pObj) -> do
            KM.lookup "title" pObj `shouldBe` Just (String "Winner Title")
            KM.lookup "version" pObj `shouldBe` Just (String "2")
          other -> expectationFailure ("Expected post object, got: " <> show other)

        -- 3. Stale Client C submits via HTMX POST /html/posts/:post with expected_version = 1 -> 409 fragment
        rStaleHtmx <-
          sendReq
            app
            methodPost
            htmlUpdatePath
            (withHtmxHeaders [(hCookie, cookieVal), (hContentType, "application/x-www-form-urlencoded")])
            ( encodeForm
                [ ("_token", formTok)
                , ("_method", "PUT")
                , ("slug", "stale-htmx-slug")
                , ("title", "Stale HTMX Draft")
                , ("subtitle", "Initial Subtitle")
                , ("_initial_subtitle", "Initial Subtitle")
                , ("wordBudget", "1400")
                , ("expected_version", "1")
                ]
            )
        simpleStatus rStaleHtmx `shouldBe` status409
        assertHtmlNotContains "<!DOCTYPE" rStaleHtmx
        assertHtmlContains "role=\"alert\"" rStaleHtmx
        assertHtmlContains "Stale HTMX Draft" rStaleHtmx
        assertHtmlContains "name=\"expected_version\" value=\"2\"" rStaleHtmx

        -- 4. Plain HTML stale submit -> 303 + flash.error + errors.version + preserved oldInput
        rStaleHtml <-
          sendReq
            app
            methodPost
            htmlUpdatePath
            [(hCookie, cookieVal), (hContentType, "application/x-www-form-urlencoded")]
            ( encodeForm
                [ ("_token", formTok)
                , ("_method", "PUT")
                , ("slug", "stale-plain-slug")
                , ("title", "Stale Plain Draft")
                , ("subtitle", "Initial Subtitle")
                , ("_initial_subtitle", "Initial Subtitle")
                , ("wordBudget", "1400")
                , ("expected_version", "1")
                ]
            )
        simpleStatus rStaleHtml `shouldBe` status303
        rFollowHtml <- sendReq app methodGet htmlEditPath [(hCookie, cookieVal)] ""
        simpleStatus rFollowHtml `shouldBe` status200
        assertHtmlContains "Stale version conflict" rFollowHtml
        assertHtmlContains "Stale Plain Draft" rFollowHtml
        assertHtmlContains "name=\"expected_version\" value=\"2\"" rFollowHtml

        -- 5. Plain HTML secret-stripping validation failure test (S2.2-14)
        rSecretHtml <-
          sendReq
            app
            methodPost
            htmlUpdatePath
            [(hCookie, cookieVal), (hContentType, "application/x-www-form-urlencoded")]
            ( encodeForm
                [ ("_token", formTok)
                , ("_method", "PUT")
                , ("slug", "kept-draft-slug")
                , ("title", "   ")
                , ("wordBudget", "1400")
                , ("expected_version", "2")
                , ("password", "super-secret-pass")
                , ("secret_note", "top-secret-note")
                , ("api_key", "sk-live-secret-123")
                ]
            )
        simpleStatus rSecretHtml `shouldBe` status303
        rCheckSecrets <-
          sendReq app methodGet editPath (withInertiaHeaders Nothing [(hCookie, cookieVal)]) ""
        snapSecrets <- extractInertiaPageJson rCheckSecrets
        case KM.lookup "flash" snapSecrets.pageProps of
          Just (Object fl) ->
            case KM.lookup "oldInput" fl of
              Just (Object oldObj) -> do
                KM.lookup "slug" oldObj `shouldBe` Just (String "kept-draft-slug")
                KM.member "password" oldObj `shouldBe` False
                KM.member "secret_note" oldObj `shouldBe` False
                KM.member "api_key" oldObj `shouldBe` False
                KM.member "_token" oldObj `shouldBe` False
              other -> expectationFailure ("Expected oldInput object, got: " <> show other)
          other -> expectationFailure ("Expected flash object, got: " <> show other)
        assertHtmlNotContains "super-secret-pass" rCheckSecrets
        assertHtmlNotContains "top-secret-note" rCheckSecrets
        assertHtmlNotContains "sk-live-secret-123" rCheckSecrets

        -- 6. Server HTML clear_subtitle=1 and clear_embargo_date=1 with current version 2 -> clears both in DB to NULL (version 3)
        rHtmlClear <-
          sendReq
            app
            methodPost
            htmlUpdatePath
            [(hCookie, cookieVal), (hContentType, "application/x-www-form-urlencoded")]
            ( encodeForm
                [ ("_token", formTok)
                , ("_method", "PUT")
                , ("slug", "winner-slug")
                , ("title", "HTML Cleared Title")
                , ("subtitle", "Initial Subtitle")
                , ("_initial_subtitle", "Initial Subtitle")
                , ("clear_subtitle", "1")
                , ("embargoDate", "2026-12-20")
                , ("_initial_embargo_date", "2026-12-20")
                , ("clear_embargo_date", "1")
                , ("wordBudget", "1300")
                , ("expected_version", "2")
                ]
            )
        simpleStatus rHtmlClear `shouldBe` status303
        mAfterClear <-
          runAppM tenv.appEnv . transaction_ $
            runSql (get (toSqlKey pid.unPostId :: Key PostRecord))
        case mAfterClear of
          Just rec -> do
            postRecordTitle rec `shouldBe` "HTML Cleared Title"
            postRecordSubtitle rec `shouldBe` Nothing
            postRecordEmbargoDate rec `shouldBe` Nothing
            postRecordVersion rec `shouldBe` 3
          Nothing -> expectationFailure "Expected post row after HTML clear update"
  where
    isRightVal (Right _) = True
    isRightVal (Left _) = False
