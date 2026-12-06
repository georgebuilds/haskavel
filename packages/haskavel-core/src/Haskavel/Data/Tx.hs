{- |
Module      : Haskavel.Data.Tx
Description : Single-connection TxM transaction monad, savepoints, and constraint mapping.
License     : MIT

Exposes the opaque 'TxM' monad without a 'Control.Monad.IO.Class.MonadIO'
instance so arbitrary side effects and nested connection checkouts are rejected
at compile time.
-}
module Haskavel.Data.Tx (
  TxM,
  TxInfrastructureError (..),
  DbConstraintError (..),
  runTxPool,
  withSavepoint,
  runSql,
  runSqlStrictList,
  withTxPgConn,
  extractSimpleConn,
  classifySqliteError,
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
import Data.IORef (atomicModifyIORef', readIORef, writeIORef)
import Data.Pool (Pool)
import Data.String (fromString)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Database.Persist.Postgresql (SqlBackend, SqlPersistT)
import Database.PostgreSQL.Simple qualified as PG
import Database.Sqlite qualified as Sqlite
import Haskavel.Data.Tx.Internal (
  DbConstraintError (..),
  TxBackendHandle (..),
  TxEnv (..),
  TxInfrastructureError (..),
  TxM (..),
  evaluateStrictEither,
  execControlSql,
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
withTxPgConn action = TxM . ReaderT $ \env ->
  case env.backendHandle of
    TxPostgres conn -> action conn >>= evaluate
    TxSqlite -> throwIO (PostgresOnlyOperationInSqlite "withTxPgConn requires PostgreSQL")

execSavepointStmt :: TxEnv -> Text -> IO ()
execSavepointStmt env stmt =
  case env.backendHandle of
    TxPostgres conn -> void (PG.execute_ conn (fromString (T.unpack stmt)))
    TxSqlite -> execControlSql env.sqlBackend stmt

withSavepoint :: Text -> TxM (Either e a) -> TxM (Either e a)
withSavepoint label inner = TxM . ReaderT $ \env ->
  case validateSavepointLabel label of
    Left badLabel -> throwIO badLabel
    Right clean -> mask $ \restore -> do
      seqNum <- atomicModifyIORef' env.savepointSeq (\n -> let !n' = n + 1 in (n', n'))
      savedHooks <- readIORef env.postCommitHooks
      let spName = "sp_" <> T.pack (show seqNum) <> "_" <> clean
          qSave = "SAVEPOINT " <> spName
          qRel = "RELEASE SAVEPOINT " <> spName
          qRb = "ROLLBACK TO SAVEPOINT " <> spName
      execSavepointStmt env qSave
      res <- try (restore (runReaderT inner.unTxM env >>= evaluateStrictEither))
      case res of
        Left (ex :: SomeException)
          | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
          | otherwise ->
              uninterruptibleMask_
                (writeIORef env.postCommitHooks savedHooks >> execSavepointStmt env qRb >> execSavepointStmt env qRel)
                >> throwIO ex
        Right (Left err) ->
          uninterruptibleMask_
            (writeIORef env.postCommitHooks savedHooks >> execSavepointStmt env qRb >> execSavepointStmt env qRel)
            >> pure (Left err)
        Right (Right val) ->
          execSavepointStmt env qRel >> pure (Right val)

classifySqlError :: PG.SqlError -> Maybe DbConstraintError
classifySqlError err = case err.sqlState of
  "23505" -> Just (UniqueConstraintViolation err.sqlErrorMsg err.sqlErrorDetail)
  "23503" -> Just (ForeignKeyViolation err.sqlErrorMsg err.sqlErrorDetail)
  "23514" -> Just (CheckConstraintViolation err.sqlErrorMsg err.sqlErrorDetail)
  "23502" -> Just (NotNullViolation err.sqlErrorMsg err.sqlErrorDetail)
  _ -> Nothing

{- | Classifies SQLite ErrorConstraint codes (SQLITE_CONSTRAINT_UNIQUE = 2067,
PRIMARYKEY = 1555, FOREIGNKEY = 787, CHECK = 275, NOTNULL = 1299) into Stage 1's
unchanged DbConstraintError constructors.
-}
classifySqliteError :: Sqlite.SqliteException -> Maybe DbConstraintError
classifySqliteError err
  | err.seError /= Sqlite.ErrorConstraint = Nothing
  | otherwise =
      let detailTxt = extractSqliteMessage err.seDetails
          detailBytes = TE.encodeUtf8 detailTxt
       in case T.stripPrefix "UNIQUE constraint failed: " detailTxt of
            Just cols -> Just (UniqueConstraintViolation detailBytes (TE.encodeUtf8 (T.strip cols)))
            Nothing ->
              case T.stripPrefix "PRIMARY KEY constraint failed" detailTxt of
                Just _ -> Just (UniqueConstraintViolation detailBytes "")
                Nothing ->
                  if "FOREIGN KEY constraint failed" `T.isPrefixOf` detailTxt
                    then Just (ForeignKeyViolation detailBytes "")
                    else
                      if "CHECK constraint failed" `T.isPrefixOf` detailTxt
                        then Just (CheckConstraintViolation detailBytes "")
                        else case T.stripPrefix "NOT NULL constraint failed: " detailTxt of
                          Just col -> Just (NotNullViolation detailBytes (TE.encodeUtf8 (T.strip col)))
                          Nothing -> Nothing
  where
    -- persistent-sqlite formats seDetails as "SQLite3 returned ErrorConstraint while attempting to perform step: UNIQUE constraint failed: ..."
    extractSqliteMessage raw =
      case T.breakOn ": " raw of
        (_, rest)
          | not (T.null rest) ->
              let afterColon = T.strip (T.drop 2 rest)
               in if isConstraintPhrase afterColon
                    then afterColon
                    else raw
        _ -> T.strip raw

    isConstraintPhrase txt =
      any
        (`T.isPrefixOf` txt)
        [ "UNIQUE constraint failed:"
        , "PRIMARY KEY constraint failed"
        , "FOREIGN KEY constraint failed"
        , "CHECK constraint failed"
        , "NOT NULL constraint failed:"
        ]

tryConstraint :: TxM a -> TxM (Either DbConstraintError a)
tryConstraint writeAction =
  withSavepoint "constraint_guard" $ TxM . ReaderT $ \env -> do
    outcome <- try @SomeException (runReaderT writeAction.unTxM env >>= evaluate)
    case outcome of
      Right val -> pure (Right val)
      Left ex
        | Just pgErr <- fromException @PG.SqlError ex
        , Just mapped <- classifySqlError pgErr ->
            pure (Left mapped)
        | Just sqErr <- fromException @Sqlite.SqliteException ex
        , Just mapped <- classifySqliteError sqErr ->
            pure (Left mapped)
        | otherwise -> throwIO ex
