module Framework.Data.Tx
  ( TxM
  , TxInfrastructureError (..)
  , PgConstraintError (..)
  , runTxPool
  , runTxPoolWithCommit
  , withSavepoint
  , runSql
  , runSqlStrictList
  , withTxPgConn
  , extractSimpleConn
  , tryConstraint
  , unsafeLiftTxSyncIO
  ) where

import Control.Exception (Exception, SomeAsyncException (..), SomeException, evaluate, fromException, mask, throwIO, try, uninterruptibleMask_)
import Control.Monad (void)
import Control.Monad.Reader (ReaderT (..), runReaderT)
import Data.ByteString (ByteString)
import Data.Char (isAlpha, isAlphaNum)
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.Pool (LocalPool, Pool, destroyResource, putResource, takeResource)
import Data.String (fromString)
import Data.Text (Text)
import Data.Text qualified as T
import Database.Persist.Postgresql (SqlBackend, SqlPersistT, getSimpleConn)
import Database.PostgreSQL.Simple qualified as PG

data TxEnv = TxEnv
  { sqlBackend   :: !SqlBackend
  , pgConn       :: !PG.Connection
  , savepointSeq :: !(IORef Word)
  }

-- | Opaque single-connection transaction monad (no MonadIO or MonadTrans).
newtype TxM a = TxM { unTxM :: ReaderT TxEnv IO a }
  deriving newtype (Functor, Applicative, Monad)

data TxInfrastructureError
  = MissingDatabasePool
  | MissingUnderlyingPostgresConnection
  | InvalidSavepointIdentifier !Text
  | TxCommitOutcomeUnknown !SomeException
  deriving stock (Show)

instance Exception TxInfrastructureError

data PgConstraintError
  = UniqueConstraintViolation !ByteString !ByteString
  | ForeignKeyViolation !ByteString !ByteString
  | CheckConstraintViolation !ByteString !ByteString
  deriving stock (Eq, Show)

extractSimpleConn :: SqlBackend -> IO PG.Connection
extractSimpleConn backend =
  maybe (throwIO MissingUnderlyingPostgresConnection) pure (getSimpleConn backend)

runSql :: SqlPersistT IO a -> TxM a
runSql query = TxM . ReaderT $ \env -> runReaderT query env.sqlBackend >>= evaluate

runSqlStrictList :: SqlPersistT IO [a] -> TxM [a]
runSqlStrictList query = TxM . ReaderT $ \env -> do
  rows <- runReaderT query env.sqlBackend
  evaluate (foldr seq () rows)
  pure rows

withTxPgConn :: (PG.Connection -> IO a) -> TxM a
withTxPgConn action = TxM . ReaderT $ \env -> action env.pgConn >>= evaluate

-- | Internal synchronization hook for pre-COMMIT async cancellation tests only.
unsafeLiftTxSyncIO :: IO a -> TxM a
unsafeLiftTxSyncIO io = TxM (ReaderT (\_ -> io))

runTxPool :: Pool SqlBackend -> TxM (Either e a) -> IO (Either e a)
runTxPool = runTxPoolWithCommit PG.commit

runTxPoolWithCommit :: (PG.Connection -> IO ()) -> Pool SqlBackend -> TxM (Either e a) -> IO (Either e a)
runTxPoolWithCommit commitFn pool action = mask $ \restore -> do
  (backend, localPool) <- takeResource pool
  connResult <- try (extractSimpleConn backend)
  case connResult of
    Left (err :: SomeException) -> uninterruptibleMask_ (destroyResource pool localPool backend) >> throwIO err
    Right conn -> do
      beginRes <- try (PG.begin conn)
      case beginRes of
        Left (beginErr :: SomeException) -> uninterruptibleMask_ (destroyResource pool localPool backend) >> throwIO beginErr
        Right () -> do
          spRef <- newIORef 0
          let env = TxEnv backend conn spRef
          outcome <- try (restore (runReaderT action.unTxM env >>= evaluateStrictEither))
          case outcome of
            Left (ex :: SomeException) -> abortAndRelease pool localPool backend conn >> throwIO ex
            Right (Left domainErr)     -> abortAndRelease pool localPool backend conn >> pure (Left domainErr)
            Right (Right value) -> do
              commitRes <- try (restore (commitFn conn))
              case commitRes of
                Right () -> uninterruptibleMask_ (putResource localPool backend) >> pure (Right value)
                Left (commitEx :: SomeException) ->
                  uninterruptibleMask_ (destroyResource pool localPool backend) >> throwIO (TxCommitOutcomeUnknown commitEx)

evaluateStrictEither :: Either e a -> IO (Either e a)
evaluateStrictEither (Left !e)  = evaluate (Left e)
evaluateStrictEither (Right !a) = evaluate (Right a)

abortAndRelease :: Pool SqlBackend -> LocalPool SqlBackend -> SqlBackend -> PG.Connection -> IO ()
abortAndRelease pool localPool backend conn = uninterruptibleMask_ $ do
  rbRes <- try (PG.rollback conn) :: IO (Either SomeException ())
  either (\_ -> destroyResource pool localPool backend) (\() -> putResource localPool backend) rbRes

validateSavepointLabel :: Text -> Either TxInfrastructureError Text
validateSavepointLabel raw =
  case T.uncons raw of
    Just (first, rest)
      | (isAlpha first || first == '_') && T.all (\c -> isAlphaNum c || c == '_') rest && T.length raw <= 40 -> Right raw
    _ -> Left (InvalidSavepointIdentifier raw)

withSavepoint :: Text -> TxM (Either e a) -> TxM (Either e a)
withSavepoint label inner = TxM . ReaderT $ \env ->
  case validateSavepointLabel label of
    Left badLabel -> throwIO badLabel
    Right clean -> mask $ \restore -> do
      seqNum <- atomicModifyIORef' env.savepointSeq (\n -> let !n' = n + 1 in (n', n'))
      let spName = "sp_" <> T.pack (show seqNum) <> "_" <> clean
          qSave  = fromString ("SAVEPOINT " <> T.unpack spName)
          qRel   = fromString ("RELEASE SAVEPOINT " <> T.unpack spName)
          qRb    = fromString ("ROLLBACK TO SAVEPOINT " <> T.unpack spName)
      _ <- PG.execute_ env.pgConn qSave
      res <- try (restore (runReaderT inner.unTxM env >>= evaluateStrictEither))
      case res of
        Left (ex :: SomeException)
          | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
          | otherwise -> void (uninterruptibleMask_ (PG.execute_ env.pgConn qRb >> PG.execute_ env.pgConn qRel)) >> throwIO ex
        Right (Left err) ->
          void (uninterruptibleMask_ (PG.execute_ env.pgConn qRb >> PG.execute_ env.pgConn qRel)) >> pure (Left err)
        Right (Right val) ->
          void (PG.execute_ env.pgConn qRel) >> pure (Right val)

classifySqlError :: PG.SqlError -> Maybe PgConstraintError
classifySqlError err = case err.sqlState of
  "23505" -> Just (UniqueConstraintViolation err.sqlErrorMsg err.sqlErrorDetail)
  "23503" -> Just (ForeignKeyViolation err.sqlErrorMsg err.sqlErrorDetail)
  "23514" -> Just (CheckConstraintViolation err.sqlErrorMsg err.sqlErrorDetail)
  _       -> Nothing

tryConstraint :: TxM a -> TxM (Either PgConstraintError a)
tryConstraint writeAction =
  withSavepoint "constraint_guard" $ TxM . ReaderT $ \env -> do
    outcome <- try (runReaderT writeAction.unTxM env >>= evaluate)
    case outcome of
      Right val -> pure (Right val)
      Left sqlErr
        | Just mapped <- classifySqlError sqlErr -> pure (Left mapped)
        | otherwise                              -> throwIO sqlErr
