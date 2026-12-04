module Laravel.Core.Lifecycle (
  ResourceScope,
  registerCleanup,
  withResourceScope,
  ShutdownHandle,
  newShutdownHandle,
  requestShutdown,
  isShuttingDown,
) where

import Control.Concurrent.STM (TVar, atomically, newTVarIO, readTVarIO, writeTVar)
import Control.Exception (SomeException, bracket, catch, throwIO)
import Data.IORef (IORef, atomicModifyIORef', newIORef)

newtype ResourceScope = ResourceScope (IORef [IO ()])

registerCleanup :: ResourceScope -> IO () -> IO ()
registerCleanup (ResourceScope ref) action =
  atomicModifyIORef' ref (\actions -> (action : actions, ()))

withResourceScope :: (ResourceScope -> IO a) -> IO a
withResourceScope =
  bracket acquire release
  where
    acquire = ResourceScope <$> newIORef []
    release (ResourceScope ref) = do
      actions <- atomicModifyIORef' ref (\xs -> ([], xs))
      runCleanupsLifo actions Nothing

runCleanupsLifo :: [IO ()] -> Maybe SomeException -> IO ()
runCleanupsLifo [] firstErr =
  case firstErr of
    Nothing -> pure ()
    Just err -> throwIO err
runCleanupsLifo (action : rest) firstErr = do
  result <- (Right <$> action) `catch` (\err -> pure (Left (err :: SomeException)))
  let nextErr =
        case (firstErr, result) of
          (Just existing, _) -> Just existing
          (Nothing, Left err) -> Just err
          (Nothing, Right ()) -> Nothing
  runCleanupsLifo rest nextErr

newtype ShutdownHandle = ShutdownHandle (TVar Bool)

newShutdownHandle :: IO ShutdownHandle
newShutdownHandle = ShutdownHandle <$> newTVarIO False

requestShutdown :: ShutdownHandle -> IO ()
requestShutdown (ShutdownHandle var) =
  atomically (writeTVar var True)

isShuttingDown :: ShutdownHandle -> IO Bool
isShuttingDown (ShutdownHandle var) =
  readTVarIO var
