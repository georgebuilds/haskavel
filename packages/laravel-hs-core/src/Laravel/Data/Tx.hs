module Laravel.Data.Tx (
  TxM,
  TxInfrastructureError (..),
  DbConstraintError (..),
  runTxPool,
  withSavepoint,
  runSql,
  runSqlStrictList,
  withTxPgConn,
  extractSimpleConn,
  tryConstraint,
) where

import Control.Exception (
  SomeAsyncException,
  SomeException,
  evaluate,
  fromException,
  mask,
  throwIO,
  try,
  uninterruptibleMask_,
 )
import Control.Monad (void)
import Control.Monad.Reader (ReaderT (..), runReaderT)
import Data.IORef (atomicModifyIORef')
import Data.Pool (Pool)
import Data.String (fromString)
import Data.Text (Text)
import Data.Text qualified as T
import Database.Persist.Postgresql (SqlBackend, SqlPersistT)
import Database.PostgreSQL.Simple qualified as PG
import Laravel.Data.Tx.Internal (
  DbConstraintError (..),
  TxEnv (..),
  TxInfrastructureError (..),
  TxM (..),
  evaluateStrictEither,
  extractSimpleConn,
  runTxPoolWithCommit,
  validateSavepointLabel,
 )

runTxPool :: Pool SqlBackend -> TxM (Either e a) -> IO (Either e a)
runTxPool = runTxPoolWithCommit PG.commit

runSql :: SqlPersistT IO a -> TxM a
runSql query = TxM . ReaderT $ \env -> runReaderT query env.sqlBackend >>= evaluate

runSqlStrictList :: SqlPersistT IO [a] -> TxM [a]
runSqlStrictList query = TxM . ReaderT $ \env -> do
  rows <- runReaderT query env.sqlBackend
  evaluate (foldr seq () rows)
  pure rows

withTxPgConn :: (PG.Connection -> IO a) -> TxM a
withTxPgConn action = TxM . ReaderT $ \env -> action env.pgConn >>= evaluate

withSavepoint :: Text -> TxM (Either e a) -> TxM (Either e a)
withSavepoint label inner = TxM . ReaderT $ \env ->
  case validateSavepointLabel label of
    Left badLabel -> throwIO badLabel
    Right clean -> mask $ \restore -> do
      seqNum <- atomicModifyIORef' env.savepointSeq (\n -> let !n' = n + 1 in (n', n'))
      let spName = "sp_" <> T.pack (show seqNum) <> "_" <> clean
          qSave = fromString ("SAVEPOINT " <> T.unpack spName)
          qRel = fromString ("RELEASE SAVEPOINT " <> T.unpack spName)
          qRb = fromString ("ROLLBACK TO SAVEPOINT " <> T.unpack spName)
      _ <- PG.execute_ env.pgConn qSave
      res <- try (restore (runReaderT inner.unTxM env >>= evaluateStrictEither))
      case res of
        Left (ex :: SomeException)
          | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
          | otherwise ->
              void (uninterruptibleMask_ (PG.execute_ env.pgConn qRb >> PG.execute_ env.pgConn qRel))
                >> throwIO ex
        Right (Left err) ->
          void (uninterruptibleMask_ (PG.execute_ env.pgConn qRb >> PG.execute_ env.pgConn qRel))
            >> pure (Left err)
        Right (Right val) ->
          void (PG.execute_ env.pgConn qRel) >> pure (Right val)

classifySqlError :: PG.SqlError -> Maybe DbConstraintError
classifySqlError err = case err.sqlState of
  "23505" -> Just (UniqueConstraintViolation err.sqlErrorMsg err.sqlErrorDetail)
  "23503" -> Just (ForeignKeyViolation err.sqlErrorMsg err.sqlErrorDetail)
  "23514" -> Just (CheckConstraintViolation err.sqlErrorMsg err.sqlErrorDetail)
  "23502" -> Just (NotNullViolation err.sqlErrorMsg err.sqlErrorDetail)
  _ -> Nothing

tryConstraint :: TxM a -> TxM (Either DbConstraintError a)
tryConstraint writeAction =
  withSavepoint "constraint_guard" $ TxM . ReaderT $ \env -> do
    outcome <- try (runReaderT writeAction.unTxM env >>= evaluate)
    case outcome of
      Right val -> pure (Right val)
      Left sqlErr
        | Just mapped <- classifySqlError sqlErr -> pure (Left mapped)
        | otherwise -> throwIO sqlErr
