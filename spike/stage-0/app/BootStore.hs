module BootStore
  ( ReloadMode (..)
  , CompileDiagnostic (..)
  , ReloadStatus (..)
  , InnerShell (..)
  , bootStoreIndex
  , lookupInnerShell
  , writeInnerShell
  , clearInnerShell
  ) where

import Control.Concurrent (ThreadId)
import Control.Concurrent.STM (TVar)
import Data.ByteString (ByteString)
import Data.Text (Text)
import Foreign.Store (Store (..), deleteStore, lookupStore, readStore, writeStore)
import GHC.Word (Word32)
import Network.Wai qualified as Wai

data ReloadMode
  = InitialBoot
  | CompatibleSwap
  | DrainedRebuild
  deriving stock (Eq, Show)

data CompileDiagnostic = CompileDiagnostic
  { filePath :: Text
  , lineNum  :: Int
  , colNum   :: Int
  , message  :: Text
  }
  deriving stock (Eq, Show)

data ReloadStatus
  = Booting
  | ServingCurrent Int ReloadMode
  | Reloading Int
  | DrainingAndRebuilding Int
  | FailedPaused Int CompileDiagnostic
  | FailedServingStale Int CompileDiagnostic
  | BootFailed CompileDiagnostic
  | ShuttingDown
  deriving stock (Eq, Show)

data InnerShell = InnerShell
  { shellVersion      :: Int
  , appVar            :: TVar Wai.Application
  , statusVar         :: TVar ReloadStatus
  , configFingerprint :: TVar ByteString
  , schemaFingerprint :: TVar ByteString
  , innerThread       :: Maybe ThreadId
  , shutdownHook      :: IO ()
  }

bootStoreIndex :: Word32
bootStoreIndex = 0

lookupInnerShell :: IO (Maybe InnerShell)
lookupInnerShell = do
  mStore <- lookupStore bootStoreIndex
  case mStore of
    Nothing    -> pure Nothing
    Just store -> Just <$> readStore store

writeInnerShell :: InnerShell -> IO ()
writeInnerShell = writeStore (Store bootStoreIndex)

clearInnerShell :: IO ()
clearInnerShell = do
  mStore <- lookupStore bootStoreIndex
  case mStore of
    Nothing -> pure ()
    Just _  -> deleteStore (Store bootStoreIndex :: Store InnerShell)
