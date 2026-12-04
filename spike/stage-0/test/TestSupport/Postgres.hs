module TestSupport.Postgres
  ( TestDbEnv (..)
  , withIsolatedTestDb
  , withEmptyTestSchema
  , withAdminConn
  , seedAccountAndDraftPost
  ) where

import Application.Monad
  ( AppEnv (..)
  , CapturedMail
  , newSeededPostStore
  )
import Config (AppConfig (..), defaultAppConfig)
import Control.Applicative ((<|>))
import Control.Concurrent.STM (TVar, newTVarIO)
import Control.Exception (bracket, throwIO)
import Control.Monad (void)
import Control.Monad.Logger (runNoLoggingT)
import Data.ByteString (ByteString)
import Data.Pool (Pool, destroyAllResources)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (getCurrentTime)
import Data.Unique (hashUnique, newUnique)
import Database.Persist (insert)
import Database.Persist.Postgresql (SqlBackend, createPostgresqlPool, runSqlPool)
import Database.Persist.Sql (fromSqlKey)
import Database.PostgreSQL.Simple qualified as PG
import Database.PostgreSQL.Simple.Types (Identifier (..))
import Domain.Posts (PostId (..), UserId (..))
import Framework.Data.Migrations (MigrationConfig (..), defaultMigrationConfig, runPendingMigrations)
import Framework.Web.Session (newInMemorySessionStore)
import Models.Accounts (AccountRecord (..), AccountRecordId)
import Models.Publishing (PostRecord (..), PostRecordId)
import System.Environment (lookupEnv)

data TestDbEnv = TestDbEnv
  { schemaName  :: !Text
  , appName     :: !Text
  , adminUrl    :: !ByteString
  , scopedUrl   :: !ByteString
  , dbPool      :: !(Pool SqlBackend)
  , appEnv      :: !AppEnv
  , mailSink    :: !(TVar [CapturedMail])
  }

defaultTestDbUrl :: Text
defaultTestDbUrl = "postgresql://postgres:postgres@127.0.0.1:5432/laravel_hs_spike"

buildScopedConnUrl :: Text -> Text -> Text -> ByteString
buildScopedConnUrl baseUrl schema appTag =
  let isUri = "postgresql://" `T.isPrefixOf` baseUrl || "postgres://" `T.isPrefixOf` baseUrl
   in if isUri
        then
          let cleaned = stripAppNameParam baseUrl
              sep = if "?" `T.isInfixOf` cleaned then "&" else "?"
           in TE.encodeUtf8 $
                cleaned
                  <> sep
                  <> "options=-c%20search_path%3D"
                  <> schema
                  <> "%2Cpublic&application_name="
                  <> appTag
        else
          TE.encodeUtf8 $
            baseUrl
              <> " options='-c search_path="
              <> schema
              <> ",public' application_name="
              <> appTag

stripAppNameParam :: Text -> Text
stripAppNameParam url =
  case T.breakOn "?" url of
    (base, "") -> base
    (base, qWithMark) ->
      let params = filter (not . ("application_name=" `T.isPrefixOf`)) (T.splitOn "&" (T.drop 1 qWithMark))
       in if null params then base else base <> "?" <> T.intercalate "&" params

withEmptyTestSchema :: (MigrationConfig -> ByteString -> IO a) -> IO a
withEmptyTestSchema specBody = do
  mTestUrl <- lookupEnv "TEST_DATABASE_URL"
  mDbUrl <- lookupEnv "DATABASE_URL"
  let baseUrl = maybe defaultTestDbUrl T.pack (mTestUrl <|> mDbUrl)
      admin = TE.encodeUtf8 (stripAppNameParam baseUrl)
      withConn :: (PG.Connection -> IO b) -> IO b
      withConn action = bracket (PG.connectPostgreSQL admin) PG.close action
      create = withConn $ \conn -> do
        uniq <- hashUnique <$> newUnique
        [PG.Only pid] <- PG.query_ conn "SELECT pg_backend_pid()" :: IO [PG.Only Int]
        let schema = "test_stage0_" <> T.pack (show pid <> "_" <> show uniq)
        void $ PG.execute conn "CREATE SCHEMA ?" (PG.Only (Identifier schema))
        pure schema
      dropSchema schema = withConn $ \conn ->
        void $ PG.execute conn "DROP SCHEMA ? CASCADE" (PG.Only (Identifier schema))
  bracket create dropSchema $ \schema ->
    specBody ((defaultMigrationConfig admin) { targetSchema = schema }) (buildScopedConnUrl baseUrl schema ("spike-" <> schema))

withIsolatedTestDb :: Int -> (TestDbEnv -> IO a) -> IO a
withIsolatedTestDb maxConns specBody = withEmptyTestSchema $ \migration scoped -> do
  result <- runPendingMigrations migration
  either throwIO (const (pure ())) result
  bracket
    (runNoLoggingT (createPostgresqlPool scoped maxConns))
    destroyAllResources $ \pool -> do
      sessions <- newInMemorySessionStore
      posts <- newSeededPostStore
      sink <- newTVarIO []
      let cfg = defaultAppConfig { Config.databaseUrl = scoped }
          env = AppEnv
            { config = cfg
            , dbPool = Just pool
            , sessionStore = sessions
            , postStore = posts
            , mailSink = sink
            , assetVersion = cfg.assetVersion
            , nowUtc = getCurrentTime
            }
      specBody TestDbEnv
        { schemaName = migration.targetSchema
        , appName = "spike-" <> migration.targetSchema
        , adminUrl = migration.databaseUrl
        , scopedUrl = scoped
        , dbPool = pool
        , appEnv = env
        , mailSink = sink
        }

withAdminConn :: TestDbEnv -> (PG.Connection -> IO a) -> IO a
withAdminConn tenv action =
  bracket (PG.connectPostgreSQL tenv.scopedUrl) PG.close action

seedAccountAndDraftPost :: TestDbEnv -> IO (AccountRecordId, PostRecordId, PostId, UserId)
seedAccountAndDraftPost tenv = do
  now <- getCurrentTime
  runSqlPool
    (do
      acctKey <-
        insert
          AccountRecord
            { accountRecordEmail = "editor@example.test"
            , accountRecordDisplayName = "Ada Editor"
            , accountRecordRoleTag = "editor"
            , accountRecordCreatedAt = now
            }
      postKey <-
        insert
          PostRecord
            { postRecordAuthorId = acctKey
            , postRecordTitle = "Stage 0 Atomic Publishing"
            , postRecordSubtitle = Just "Single-connection proof"
            , postRecordEditorId = Nothing
            , postRecordBody = "Publishable body content."
            , postRecordStatusTag = "Draft"
            , postRecordScheduledFor = Nothing
            , postRecordPublishedAt = Nothing
            , postRecordReviewerId = Nothing
            , postRecordEmbargoDate = Nothing
            , postRecordWordBudget = 1200
            , postRecordUpdatedAt = now
            }
      pure (acctKey, postKey, PostId (fromSqlKey postKey), UserId (fromSqlKey acctKey))
    )
    tenv.dbPool
