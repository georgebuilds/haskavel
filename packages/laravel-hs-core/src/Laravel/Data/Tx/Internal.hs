module Laravel.Data.Tx.Internal (
  TxEnv (..),
  TxM (..),
  TxInfrastructureError (..),
  DbConstraintError (..),
  validateSavepointLabel,
  extractSimpleConn,
  evaluateStrictEither,
  runTxPoolWithCommit,
  runRollbackTxOnBackend,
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
import Data.IORef (IORef, newIORef)
import Data.Pool (LocalPool, Pool, destroyResource, putResource, takeResource)
import Data.Text (Text)
import Data.Text qualified as T
import Database.Persist.Postgresql (SqlBackend, getSimpleConn)
import Database.PostgreSQL.Simple qualified as PG

data TxEnv = TxEnv
  { sqlBackend :: !SqlBackend
  , pgConn :: !PG.Connection
  , savepointSeq :: !(IORef Word)
  }

{- | Opaque single-connection transaction monad.
Intentionally does not provide MonadIO, MonadUnliftIO, or MonadTrans.
-}
newtype TxM a = TxM {unTxM :: ReaderT TxEnv IO a}
  deriving newtype (Functor, Applicative, Monad)

data TxInfrastructureError
  = MissingDatabasePool
  | MissingUnderlyingPostgresConnection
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

evaluateStrictEither :: Either e a -> IO (Either e a)
evaluateStrictEither (Left !e) = evaluate (Left e)
evaluateStrictEither (Right !a) = evaluate (Right a)

-- | Test-only escape hatch for synchronizing pre-COMMIT cancellation drills (TX-04).
unsafeLiftTxSyncIO :: IO a -> TxM a
unsafeLiftTxSyncIO io = TxM (ReaderT (\_ -> io))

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
  connResult <- try (extractSimpleConn backend)
  case connResult of
    Left (err :: SomeException) ->
      uninterruptibleMask_ (destroyResource pool localPool backend) >> throwIO err
    Right conn -> do
      beginRes <- try (PG.begin conn)
      case beginRes of
        Left (beginErr :: SomeException) ->
          uninterruptibleMask_ (destroyResource pool localPool backend) >> throwIO beginErr
        Right () -> do
          spRef <- newIORef 0
          let env = TxEnv backend conn spRef
          outcome <- try (restore (runReaderT action.unTxM env >>= evaluateStrictEither))
          case outcome of
            Left (ex :: SomeException) ->
              abortAndRelease pool localPool backend conn >> throwIO ex
            Right (Left domainErr) ->
              abortAndRelease pool localPool backend conn >> pure (Left domainErr)
            Right (Right value) -> do
              commitRes <- try (restore (commitFn conn))
              case commitRes of
                Right () ->
                  uninterruptibleMask_ (putResource localPool backend) >> pure (Right value)
                Left (commitEx :: SomeException) -> do
                  uninterruptibleMask_ (destroyResource pool localPool backend)
                  case fromException @SomeAsyncException commitEx of
                    Just _ -> throwIO commitEx
                    Nothing -> throwIO (TxCommitOutcomeUnknown commitEx)

abortAndRelease :: Pool SqlBackend -> LocalPool SqlBackend -> SqlBackend -> PG.Connection -> IO ()
abortAndRelease pool localPool backend conn = uninterruptibleMask_ $ do
  rbRes <- try (PG.rollback conn) :: IO (Either SomeException ())
  either
    (\_ -> destroyResource pool localPool backend)
    (\() -> putResource localPool backend)
    rbRes

{- | Rollback-scoped single-connection runner used exclusively by Laravel.Test.Database.
Always rolls back the transaction on both normal return and exception.
-}
runRollbackTxOnBackend :: SqlBackend -> TxM a -> IO a
runRollbackTxOnBackend backend action = mask $ \restore -> do
  conn <- extractSimpleConn backend
  PG.begin conn
  spRef <- newIORef 0
  let env = TxEnv backend conn spRef
  outcome <- try (restore (runReaderT action.unTxM env >>= evaluate))
  uninterruptibleMask_ $ do
    _ <- try (PG.rollback conn) :: IO (Either SomeException ())
    pure ()
  either (throwIO @SomeException) pure outcome
