module TestSupport.Postgres
  ( TestDbEnv (..)
  , withIsolatedTestDb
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
import Control.Exception (bracket)
import Control.Monad (forM_, void)
import Control.Monad.Logger (runNoLoggingT)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BS8
import Data.List (sort)
import Data.Pool (Pool, destroyAllResources)
import Data.String (fromString)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (getCurrentTime)
import Data.Unique (hashUnique, newUnique)
import Database.Persist (insert)
import Database.Persist.Postgresql (SqlBackend, createPostgresqlPool, runSqlPool)
import Database.Persist.Sql (fromSqlKey)
import Database.PostgreSQL.Simple qualified as PG
import Domain.Posts (PostId (..), UserId (..))
import Framework.Web.Session (newInMemorySessionStore)
import Models.Accounts (AccountRecord (..), AccountRecordId)
import Models.Publishing (PostRecord (..), PostRecordId)
import System.Directory (listDirectory)
import System.Environment (lookupEnv)
import System.FilePath ((</>))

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
          let sep = if "?" `T.isInfixOf` baseUrl then "&" else "?"
              -- Strip any existing application_name param from baseUrl if present
              cleaned = stripAppNameParam baseUrl
              sep' = if "?" `T.isInfixOf` cleaned then "&" else sep
           in TE.encodeUtf8 $
                cleaned
                  <> sep'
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

applyStage0Migrations :: PG.Connection -> Text -> FilePath -> IO ()
applyStage0Migrations conn schema dir = do
  void $ PG.execute_ conn (fromString ("SET search_path TO " <> T.unpack schema <> ", public"))
  entries <- sort . filter (".sql" `T.isSuffixOf`) . map T.pack <$> listDirectory dir
  forM_ entries $ \fname -> do
    rawSqlBytes <- BS8.readFile (dir </> T.unpack fname)
    let rawText = TE.decodeUtf8Lenient rawSqlBytes
        noTx = "-- migrate:no-transaction" `T.isPrefixOf` T.stripStart rawText
        q = fromString (BS8.unpack rawSqlBytes)
    if noTx
      then void (PG.execute_ conn q)
      else PG.withTransaction conn (void (PG.execute_ conn q))

withIsolatedTestDb :: Int -> (TestDbEnv -> IO a) -> IO a
withIsolatedTestDb maxConns specBody = do
  mTestUrl <- lookupEnv "TEST_DATABASE_URL"
  mDbUrl <- lookupEnv "DATABASE_URL"
  let baseUrl = maybe defaultTestDbUrl T.pack (mTestUrl <|> mDbUrl)
  uniq <- hashUnique <$> newUnique
  let schema = "test_sq04_" <> T.pack (show (abs uniq))
      appTag = "spike-sq04-" <> T.pack (show (abs uniq))
      adminBs = TE.encodeUtf8 (stripAppNameParam baseUrl)
      scopedBs = buildScopedConnUrl baseUrl schema appTag
  bracket
    (setupSchema adminBs scopedBs schema appTag maxConns)
    (teardownSchema adminBs schema)
    specBody
  where
    setupSchema adminBs scopedBs schema appTag conns = do
      bracket (PG.connectPostgreSQL adminBs) PG.close $ \adminConn -> do
        void $ PG.execute_ adminConn (fromString ("CREATE SCHEMA " <> T.unpack schema))
        applyStage0Migrations adminConn schema "database/migrations"
      pool <- runNoLoggingT (createPostgresqlPool scopedBs conns)
      sessions <- newInMemorySessionStore
      posts <- newSeededPostStore
      sink <- newTVarIO []
      let cfg = defaultAppConfig { databaseUrl = scopedBs }
          env =
            AppEnv
              { config = cfg
              , dbPool = Just pool
              , sessionStore = sessions
              , postStore = posts
              , mailSink = sink
              , assetVersion = cfg.assetVersion
              , nowUtc = getCurrentTime
              }
      pure
        TestDbEnv
          { schemaName = schema
          , appName = appTag
          , adminUrl = adminBs
          , scopedUrl = scopedBs
          , dbPool = pool
          , appEnv = env
          , mailSink = sink
          }

    teardownSchema adminBs schema tenv = do
      destroyAllResources tenv.dbPool
      bracket (PG.connectPostgreSQL adminBs) PG.close $ \adminConn ->
        void $ PG.execute_ adminConn (fromString ("DROP SCHEMA IF EXISTS " <> T.unpack schema <> " CASCADE"))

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
