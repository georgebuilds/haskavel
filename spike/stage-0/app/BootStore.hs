module BootStore
  ( bootStoreLayoutVersion
  , bootStoreIndex
  , ReloadMode (..)
  , CompileDiagnostic (..)
  , ReloadStatus (..)
  , ReloadOutcome (..)
  , InnerShell (..)
  , readInnerShell
  , lookupInnerShell
  , writeInnerShell
  , clearInnerShell
  ) where

import Control.Concurrent.Async (Async)
import Control.Concurrent.STM (TVar)
import Data.ByteString (ByteString)
import Data.IORef (IORef)
import Data.Pool (Pool)
import Data.Text (Text)
import Data.Word (Word32)
import Database.Persist.Postgresql (SqlBackend)
import Foreign.Store (Store (..), deleteStore, lookupStore, readStore, writeStore)
import Network.Wai qualified as Wai

-- | Bump whenever InnerShell fields change. If BootStore.hs appears in GHCi's
-- recompiled module list, DevMain restarts the GHCi child cleanly instead of
-- calling readStore across a modified memory layout.
bootStoreLayoutVersion :: Word32
bootStoreLayoutVersion = 1

bootStoreIndex :: Word32
bootStoreIndex = 0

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

data ReloadOutcome = ReloadOutcome
  { outcomeGeneration        :: Word32
  , outcomeMode              :: ReloadMode
  , outcomeInnerPort         :: Int
  , outcomePoolRevision      :: Word32
  , outcomeSwapMs            :: Double
  , outcomeActiveWorkers     :: Int
  , outcomeConfigFingerprint :: ByteString
  , outcomeSchemaFingerprint :: ByteString
  }
  deriving stock (Eq, Show)

data InnerShell = InnerShell
  { layoutVersion     :: Word32
  , generation        :: TVar Word32
  , poolRevision      :: TVar Word32
  , inFlightRequests  :: TVar Int
  , statusVar         :: TVar ReloadStatus
  , configFingerprint :: TVar ByteString
  , schemaFingerprint :: TVar ByteString
  , dbPool            :: TVar (Pool SqlBackend)
  , scopedWorkers     :: TVar [Async ()]
  , currentWaiApp     :: IORef Wai.Application
  , innerPort         :: Int
  , innerWarpThread   :: Async ()
  }

storeSlot :: Store (Word32, InnerShell)
storeSlot = Store bootStoreIndex

readInnerShell :: IO (Maybe InnerShell)
readInnerShell = do
  mStore <- lookupStore bootStoreIndex
  case mStore of
    Nothing -> pure Nothing
    Just _  -> do
      (ver, shell) <- readStore storeSlot
      if ver == bootStoreLayoutVersion
        then pure (Just shell)
        else error "BootStore layout version mismatch; supervisor must restart GHCi."

lookupInnerShell :: IO (Maybe InnerShell)
lookupInnerShell = readInnerShell

writeInnerShell :: InnerShell -> IO ()
writeInnerShell shell = writeStore storeSlot (bootStoreLayoutVersion, shell)

clearInnerShell :: IO ()
clearInnerShell = do
  mStore <- lookupStore bootStoreIndex
  case mStore of
    Nothing -> pure ()
    Just _  -> deleteStore storeSlot
