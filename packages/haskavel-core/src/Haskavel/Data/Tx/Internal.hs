module Haskavel.Data.Tx.Internal (
  TxBackendHandle (..),
  TxEnv (..),
  TxM (..),
  TxInfrastructureError (..),
  DbConstraintError (..),
  validateSavepointLabel,
  extractSimpleConn,
  resolveTxBackendHandle,
  execControlSql,
  evaluateStrictEither,
  runTxPoolWithCommit,
  runRollbackTxOnBackend,
  registerTxPostCommitHook,
  unsafeLiftTxSyncIO,
) where

import Control.Exception (
  Exception,
  SomeAsyncException,
  SomeException,
  evaluate,
  fromException,
  mask,
  throwIO,
  try,
  uninterruptibleMask_,
 )
import Control.Monad.Reader (ReaderT (..), runReaderT)
import Data.ByteString (ByteString)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Pool (LocalPool, Pool, destroyResource, putResource, takeResource)
import Data.Text (Text)
import Data.Text qualified as T
import Database.Persist.Postgresql (SqlBackend, getSimpleConn)
import Database.Persist.Sql (rawExecute)
import Database.PostgreSQL.Simple qualified as PG
import Haskavel.Config.Secret (DbDialect (..))
import Haskavel.Data.Sqlite (sqlBackendDialect)

data TxBackendHandle
  = TxPostgres !PG.Connection
  | TxSqlite

data TxEnv = TxEnv
  { sqlBackend :: !SqlBackend
  , backendHandle :: !TxBackendHandle
  , savepointSeq :: !(IORef Word)
  , postCommitHooks :: !(IORef [IO ()])
  }

{- | Opaque single-connection transaction monad.
Intentionally does not provide MonadIO, MonadUnliftIO, or MonadTrans.
-}
newtype TxM a = TxM {unTxM :: ReaderT TxEnv IO a}
  deriving newtype (Functor, Applicative, Monad)

data TxInfrastructureError
  = MissingDatabasePool
  | MissingUnderlyingPostgresConnection
  | PostgresOnlyOperationInSqlite !Text
  | InvalidSavepointIdentifier !Text
  | TxCommitOutcomeUnknown !SomeException
  deriving stock (Show)

instance Exception TxInfrastructureError

data DbConstraintError
  = UniqueConstraintViolation !ByteString !ByteString
  | ForeignKeyViolation !ByteString !ByteString
  | CheckConstraintViolation !ByteString !ByteString
  | NotNullViolation !ByteString !ByteString
  deriving stock (Eq, Show)

validateSavepointLabel :: Text -> Either TxInfrastructureError Text
validateSavepointLabel raw =
  case T.uncons raw of
    Just (firstChar, rest)
      | (isAsciiAlpha firstChar || firstChar == '_')
          && T.all (\c -> isAsciiAlphaNum c || c == '_') rest
          && T.length raw <= 40 ->
          Right raw
    _ -> Left (InvalidSavepointIdentifier raw)
  where
    isAsciiAlpha c = (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z')
    isAsciiAlphaNum c = isAsciiAlpha c || (c >= '0' && c <= '9')

extractSimpleConn :: SqlBackend -> IO PG.Connection
extractSimpleConn backend =
  maybe (throwIO MissingUnderlyingPostgresConnection) pure (getSimpleConn backend)

resolveTxBackendHandle :: SqlBackend -> IO TxBackendHandle
resolveTxBackendHandle backend =
  case getSimpleConn backend of
    Just pgConn -> pure (TxPostgres pgConn)
    Nothing ->
      case sqlBackendDialect backend of
        DbSqlite -> pure TxSqlite
        DbPostgres -> throwIO MissingUnderlyingPostgresConnection

execControlSql :: SqlBackend -> Text -> IO ()
execControlSql backend stmt = runReaderT (rawExecute stmt []) backend

{- | Why BEGIN IMMEDIATE on SQLite:
Plain BEGIN (DEFERRED) starts as a read lock and upgrades lazily on the first write,
which fails immediately with SQLITE_BUSY without waiting for busy_timeout if another
writer holds the WAL write lock. BEGIN IMMEDIATE reserves the write lock upfront and
fully honors PRAGMA busy_timeout.
-}
beginTxHandle :: SqlBackend -> TxBackendHandle -> IO ()
beginTxHandle _ (TxPostgres conn) = PG.begin conn
beginTxHandle backend TxSqlite = execControlSql backend "BEGIN IMMEDIATE"

commitTxHandle :: (PG.Connection -> IO ()) -> SqlBackend -> TxBackendHandle -> IO ()
commitTxHandle pgCommit _ (TxPostgres conn) = pgCommit conn
commitTxHandle _ backend TxSqlite = execControlSql backend "COMMIT"

rollbackTxHandle :: SqlBackend -> TxBackendHandle -> IO ()
rollbackTxHandle _ (TxPostgres conn) = PG.rollback conn
rollbackTxHandle backend TxSqlite = execControlSql backend "ROLLBACK"

evaluateStrictEither :: Either e a -> IO (Either e a)
evaluateStrictEither (Left !e) = evaluate (Left e)
evaluateStrictEither (Right !a) = evaluate (Right a)

-- | Internal framework hook invoked in FIFO order strictly after COMMIT succeeds and the DB connection returns to the pool.
registerTxPostCommitHook :: IO () -> TxM ()
registerTxPostCommitHook hook = TxM . ReaderT $ \env ->
  atomicModifyIORef' env.postCommitHooks (\hooks -> (hook : hooks, ()))

-- | Test-only escape hatch for synchronizing pre-COMMIT cancellation drills (TX-04).
unsafeLiftTxSyncIO :: IO a -> TxM a
unsafeLiftTxSyncIO io = TxM (ReaderT (\_ -> io))

runPostCommitHooks :: [IO ()] -> IO ()
runPostCommitHooks [] = pure ()
runPostCommitHooks (h : hs) = do
  res <- try @SomeException h
  case res of
    Left ex
      | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
      | otherwise -> runPostCommitHooks hs
    Right () -> runPostCommitHooks hs

{- | Executes TxM on one checked-out connection with an injectable commit hook.
Rethrows SomeAsyncException directly on commit failure instead of wrapping
cancellation inside TxCommitOutcomeUnknown.
-}
runTxPoolWithCommit ::
  (PG.Connection -> IO ()) ->
  Pool SqlBackend ->
  TxM (Either e a) ->
  IO (Either e a)
runTxPoolWithCommit commitFn pool action = mask $ \restore -> do
  (backend, localPool) <- takeResource pool
  handleResult <- try (resolveTxBackendHandle backend)
  case handleResult of
    Left (err :: SomeException) ->
      uninterruptibleMask_ (destroyResource pool localPool backend) >> throwIO err
    Right handle -> do
      beginRes <- try (beginTxHandle backend handle)
      case beginRes of
        Left (beginErr :: SomeException) ->
          uninterruptibleMask_ (destroyResource pool localPool backend) >> throwIO beginErr
        Right () -> do
          spRef <- newIORef 0
          hooksRef <- newIORef []
          let env = TxEnv backend handle spRef hooksRef
          outcome <- try (restore (runReaderT action.unTxM env >>= evaluateStrictEither))
          case outcome of
            Left (ex :: SomeException) ->
              abortAndRelease pool localPool backend handle >> throwIO ex
            Right (Left domainErr) ->
              abortAndRelease pool localPool backend handle >> pure (Left domainErr)
            Right (Right value) -> do
              commitRes <- try (restore (commitTxHandle commitFn backend handle))
              case commitRes of
                Right () -> do
                  uninterruptibleMask_ (putResource localPool backend)
                  hooks <- reverse <$> readIORef hooksRef
                  restore (runPostCommitHooks hooks)
                  pure (Right value)
                Left (commitEx :: SomeException) -> do
                  uninterruptibleMask_ (destroyResource pool localPool backend)
                  case fromException @SomeAsyncException commitEx of
                    Just _ -> throwIO commitEx
                    Nothing -> throwIO (TxCommitOutcomeUnknown commitEx)

abortAndRelease ::
  Pool SqlBackend -> LocalPool SqlBackend -> SqlBackend -> TxBackendHandle -> IO ()
abortAndRelease pool localPool backend handle = uninterruptibleMask_ $ do
  rbRes <- try (rollbackTxHandle backend handle) :: IO (Either SomeException ())
  either
    (\_ -> destroyResource pool localPool backend)
    (\() -> putResource localPool backend)
    rbRes

{- | Rollback-scoped single-connection runner used exclusively by Haskavel.Test.Database.
Always rolls back the transaction on both normal return and exception.
-}
runRollbackTxOnBackend :: SqlBackend -> TxM a -> IO a
runRollbackTxOnBackend backend action = mask $ \restore -> do
  handle <- resolveTxBackendHandle backend
  beginTxHandle backend handle
  spRef <- newIORef 0
  hooksRef <- newIORef []
  let env = TxEnv backend handle spRef hooksRef
  outcome <- try (restore (runReaderT action.unTxM env >>= evaluate))
  rbRes <-
    uninterruptibleMask_ (try (rollbackTxHandle backend handle) :: IO (Either SomeException ()))
  case (outcome, rbRes) of
    (Left ex, _) -> throwIO @SomeException ex
    (Right _, Left rbEx) -> throwIO @SomeException rbEx
    (Right val, Right ()) -> pure val
