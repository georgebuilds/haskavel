module Haskavel.Cache (
  CacheKey,
  mkCacheKey,
  unCacheKey,
  CacheBackendScope (..),
  CacheError (..),
  CacheStore (..),
  defaultLocalCacheMaxEntries,
  newLocalMemoryCache,
  postgresCacheStore,
  cacheRememberWith,
) where

import Control.Concurrent.STM (atomically, modifyTVar', newTVarIO, stateTVar)
import Control.Exception (Exception, throwIO)
import Control.Monad (void, when)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.Reader (runReaderT)
import Data.Aeson (FromJSON, ToJSON, Value)
import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy qualified as LBS
import Data.Char (isSpace, ord)
import Data.Int (Int64)
import Data.List (minimumBy)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Ord (comparing)
import Data.Pool (Pool, withResource)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (NominalDiffTime, UTCTime, addUTCTime)
import Database.Persist.Sql (
  Single (..),
  SqlBackend,
  rawExecute,
  rawExecuteCount,
  rawSql,
  toPersistValue,
 )
import Database.PostgreSQL.Simple qualified as PG
import Haskavel.Config.Secret (DbDialect (..))
import Haskavel.Data.Sqlite (sqlBackendDialect)
import Haskavel.Data.Tx (extractSimpleConn)
import Haskavel.Services (Clock (..), LogLevel (..), Logger, logWithLevel)

newtype CacheKey = CacheKey {rawCacheKey :: Text}
  deriving stock (Eq, Ord, Show)

mkCacheKey :: Text -> Either CacheError CacheKey
mkCacheKey raw
  | T.null raw = Left (InvalidCacheKey "Cache key must not be empty")
  | T.length raw > 250 = Left (InvalidCacheKey "Cache key must not exceed 250 characters")
  | T.any isSpace raw = Left (InvalidCacheKey "Cache key must not contain whitespace")
  | T.any isControlChar raw =
      Left (InvalidCacheKey "Cache key must not contain control characters")
  | otherwise = Right (CacheKey raw)
  where
    isControlChar c =
      let code = ord c
       in code < 0x20 || code == 0x7f

unCacheKey :: CacheKey -> Text
unCacheKey key = key.rawCacheKey

data CacheBackendScope
  = LocalProcessOnly
  | SharedPostgres
  | SharedExternal !Text
  deriving stock (Eq, Ord, Show)

data CacheError
  = InvalidCacheKey !Text
  | CacheInvalidTtl !NominalDiffTime
  | CachePayloadDecodeError !CacheKey !Text
  deriving stock (Eq, Show)

instance Exception CacheError

data CacheStore = CacheStore
  { cacheScope :: !CacheBackendScope
  , cacheGet :: CacheKey -> IO (Maybe Value)
  , cachePut :: CacheKey -> Value -> NominalDiffTime -> IO ()
  , cacheDelete :: CacheKey -> IO ()
  , cachePruneExpired :: IO Int64
  }

defaultLocalCacheMaxEntries :: Int
defaultLocalCacheMaxEntries = 10_000

{- | Process-local STM cache with bounded capacity and deterministic Clock expiry.
Explicitly tagged 'LocalProcessOnly' so production safety checks and operators
never confuse process-local memory with shared multi-instance state.
-}
newLocalMemoryCache :: Clock -> Int -> IO CacheStore
newLocalMemoryCache clock rawMaxEntries = do
  let maxEntries = max 1 rawMaxEntries
  storeVar <- newTVarIO (Map.empty :: Map CacheKey (Value, UTCTime))
  pure
    CacheStore
      { cacheScope = LocalProcessOnly
      , cacheGet = \key -> do
          now <- clock.nowUtc
          atomically $ stateTVar storeVar $ \m ->
            case Map.lookup key m of
              Nothing -> (Nothing, m)
              Just (val, expiresAt)
                | expiresAt <= now -> (Nothing, Map.delete key m)
                | otherwise -> (Just val, m)
      , cachePut = \key val ttl -> do
          when (ttl <= 0) $ throwIO (CacheInvalidTtl ttl)
          now <- clock.nowUtc
          let expiresAt = addUTCTime ttl now
          atomically $ modifyTVar' storeVar $ \m ->
            let baseMap =
                  if Map.member key m || Map.size m < maxEntries
                    then m
                    else
                      let swept = Map.filter (\(_, expAt) -> expAt > now) m
                       in if Map.size swept < maxEntries
                            then swept
                            else evictEarliest swept
             in Map.insert key (val, expiresAt) baseMap
      , cacheDelete = \key ->
          atomically $ modifyTVar' storeVar (Map.delete key)
      , cachePruneExpired = do
          now <- clock.nowUtc
          atomically $ stateTVar storeVar $ \m ->
            let (live, expired) = Map.partition (\(_, expAt) -> expAt > now) m
             in (fromIntegral (Map.size expired), live)
      }
  where
    evictEarliest :: Map CacheKey (Value, UTCTime) -> Map CacheKey (Value, UTCTime)
    evictEarliest m
      | Map.null m = m
      | otherwise =
          let (oldestKey, _) = minimumBy (comparing (snd . snd)) (Map.toList m)
           in Map.delete oldestKey m

{- | Atomic PostgreSQL 16 (and SQLite 3 dev/test companion) JSON cache store.
Every expiry comparison uses the injected 'Clock' timestamp as a bound parameter
instead of SQL @now()@, keeping TTL behavior deterministic in tests.
-}
postgresCacheStore :: Pool SqlBackend -> Clock -> CacheStore
postgresCacheStore pool clock =
  CacheStore
    { cacheScope = SharedPostgres
    , cacheGet = \key -> do
        now <- clock.nowUtc
        withResource pool $ \backend ->
          case sqlBackendDialect backend of
            DbPostgres -> do
              conn <- extractSimpleConn backend
              rows <-
                PG.query
                  conn
                  "SELECT payload::text FROM app_cache_entry WHERE cache_key = ? AND expires_at > ?"
                  (unCacheKey key, now) ::
                  IO [PG.Only Text]
              case rows of
                [PG.Only rawJson] -> decodePayload key rawJson
                _ -> pure Nothing
            DbSqlite -> do
              rows <-
                runReaderT
                  ( rawSql
                      "SELECT payload FROM app_cache_entry WHERE cache_key = ? AND expires_at > ?"
                      [toPersistValue (unCacheKey key), toPersistValue now]
                  )
                  backend ::
                  IO [Single Text]
              case rows of
                [Single rawJson] -> decodePayload key rawJson
                _ -> pure Nothing
    , cachePut = \key val ttl -> do
        when (ttl <= 0) $ throwIO (CacheInvalidTtl ttl)
        now <- clock.nowUtc
        let expiresAt = addUTCTime ttl now
            payloadBytes = LBS.toStrict (Aeson.encode val)
            payloadText = TE.decodeUtf8Lenient payloadBytes
        withResource pool $ \backend ->
          case sqlBackendDialect backend of
            DbPostgres -> do
              conn <- extractSimpleConn backend
              void $
                PG.execute
                  conn
                  "INSERT INTO app_cache_entry (cache_key, payload, expires_at, updated_at) \
                  \VALUES (?, ?::jsonb, ?, ?) \
                  \ON CONFLICT (cache_key) DO UPDATE \
                  \  SET payload = EXCLUDED.payload, \
                  \      expires_at = EXCLUDED.expires_at, \
                  \      updated_at = EXCLUDED.updated_at"
                  (unCacheKey key, payloadBytes, expiresAt, now)
            DbSqlite ->
              runReaderT
                ( rawExecute
                    "INSERT INTO app_cache_entry (cache_key, payload, expires_at, updated_at) \
                    \VALUES (?, ?, ?, ?) \
                    \ON CONFLICT (cache_key) DO UPDATE \
                    \  SET payload = EXCLUDED.payload, \
                    \      expires_at = EXCLUDED.expires_at, \
                    \      updated_at = EXCLUDED.updated_at"
                    [ toPersistValue (unCacheKey key)
                    , toPersistValue payloadText
                    , toPersistValue expiresAt
                    , toPersistValue now
                    ]
                )
                backend
    , cacheDelete = \key ->
        withResource pool $ \backend ->
          case sqlBackendDialect backend of
            DbPostgres -> do
              conn <- extractSimpleConn backend
              void $
                PG.execute
                  conn
                  "DELETE FROM app_cache_entry WHERE cache_key = ?"
                  (PG.Only (unCacheKey key))
            DbSqlite ->
              runReaderT
                ( rawExecute
                    "DELETE FROM app_cache_entry WHERE cache_key = ?"
                    [toPersistValue (unCacheKey key)]
                )
                backend
    , cachePruneExpired = do
        now <- clock.nowUtc
        withResource pool $ \backend ->
          case sqlBackendDialect backend of
            DbPostgres -> do
              conn <- extractSimpleConn backend
              PG.execute
                conn
                "DELETE FROM app_cache_entry WHERE expires_at <= ?"
                (PG.Only now)
            DbSqlite ->
              runReaderT
                ( rawExecuteCount
                    "DELETE FROM app_cache_entry WHERE expires_at <= ?"
                    [toPersistValue now]
                )
                backend
    }
  where
    decodePayload :: CacheKey -> Text -> IO (Maybe Value)
    decodePayload key rawJson =
      case Aeson.eitherDecodeStrict' @Value (TE.encodeUtf8 rawJson) of
        Right val -> pure (Just val)
        Left err -> throwIO (CachePayloadDecodeError key (T.pack err))

{- | Layer 2 polymorphic typed JSON cache helper.
Cannot run inside @Haskavel.Data.Tx.TxM@ because @TxM@ intentionally omits 'MonadIO'.
On a JSON schema decode mismatch, deletes the stale entry, emits a 'LogWarn'
recording only the cache key, recomputes the value, stores the refreshed payload,
and returns the fresh result.
-}
cacheRememberWith ::
  (MonadIO m, ToJSON a, FromJSON a) =>
  CacheStore ->
  Logger ->
  CacheKey ->
  NominalDiffTime ->
  m a ->
  m a
cacheRememberWith store logger key ttl compute = do
  when (ttl <= 0) $ liftIO (throwIO (CacheInvalidTtl ttl))
  mCached <- liftIO (store.cacheGet key)
  case mCached of
    Just val ->
      case Aeson.fromJSON val of
        Aeson.Success decoded -> pure decoded
        Aeson.Error decodeErr -> do
          liftIO $ do
            store.cacheDelete key
            logWithLevel
              logger
              LogWarn
              Nothing
              "cache.decode_miss"
              ( Map.fromList
                  [ ("key", Aeson.toJSON (unCacheKey key))
                  , ("reason", Aeson.toJSON (T.pack decodeErr))
                  ]
              )
          fresh <- compute
          liftIO (store.cachePut key (Aeson.toJSON fresh) ttl)
          pure fresh
    Nothing -> do
      fresh <- compute
      liftIO (store.cachePut key (Aeson.toJSON fresh) ttl)
      pure fresh
