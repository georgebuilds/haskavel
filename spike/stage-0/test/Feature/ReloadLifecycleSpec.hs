module Feature.ReloadLifecycleSpec (spec) where

import Application
  ( computeSchemaFingerprint
  , devReload
  , devShutdown
  , pingDatabase
  , runAppM
  , withDevApp
  )
import BootStore
  ( InnerShell (..)
  , ReloadMode (..)
  , ReloadOutcome (..)
  , ReloadStatus (..)
  , readInnerShell
  )
import Config (AppConfig (..), PoolConfig (..), computeConfigFingerprint, defaultAppConfig)
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (async, cancel, poll, wait)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.STM (atomically, modifyTVar', readTVarIO)
import Control.Exception (bracket_)
import Data.ByteString qualified as BS
import Data.Maybe (isJust, isNothing)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import Test.Hspec (Spec, describe, it, shouldBe, shouldNotBe)

withTempEnv :: String -> String -> IO a -> IO a
withTempEnv key val action = do
  prev <- lookupEnv key
  bracket_
    (setEnv key val)
    (maybe (unsetEnv key) (setEnv key) prev)
    action

spec :: Spec
spec =
  describe "Feature.ReloadLifecycleSpec (Gate 4)" $ do
    it "computes non-empty deterministic SHA-256 config and schema fingerprints" $ do
      let cfgFp = computeConfigFingerprint defaultAppConfig
          schFp = computeSchemaFingerprint
          pc = defaultAppConfig.poolConfig
          changedCfg = defaultAppConfig { poolConfig = pc { maxConnections = 8 } }
      BS.length cfgFp `shouldBe` 64
      BS.length schFp `shouldBe` 64
      computeConfigFingerprint defaultAppConfig `shouldBe` cfgFp
      computeConfigFingerprint changedCfg `shouldNotBe` cfgFp

    it "acquires and releases scoped PostgreSQL resources cleanly via withDevApp on normal return and async cancel" $ do
      mSkip <- lookupEnv "SPIKE_SKIP_PG_TESTS"
      case mSkip of
        Just "1" -> pure ()
        _ -> do
          -- Normal return
          res <- withDevApp (\env -> runAppM env pingDatabase)
          res `shouldBe` 1
          -- Async cancellation mid-action must run bracket releaseAppResources
          entered <- newEmptyMVar
          worker <- async $
            withDevApp $ \env -> do
              n <- runAppM env pingDatabase
              n `shouldBe` 1
              putMVar entered ()
              threadDelay 10_000_000
          takeMVar entered
          cancel worker
          -- Subsequent connection succeeds cleanly
          res2 <- withDevApp (\env -> runAppM env pingDatabase)
          res2 `shouldBe` 1

    it "preserves dbPool on compatible devReload and drains in-flight requests on incompatible config change" $ do
      mSkip <- lookupEnv "SPIKE_SKIP_PG_TESTS"
      case mSkip of
        Just "1" -> pure ()
        _ ->
          bracket_ devShutdown devShutdown $ do
            mBefore <- readInnerShell
            isNothing mBefore `shouldBe` True

            -- 1. Initial boot
            out1 <- devReload
            out1.outcomeGeneration `shouldBe` 1
            out1.outcomeMode `shouldBe` InitialBoot
            out1.outcomePoolRevision `shouldBe` 1
            out1.outcomeActiveWorkers `shouldBe` 1

            -- 2. Compatible swap (unchanged config & schema) preserves poolRevision and innerPort
            out2 <- devReload
            out2.outcomeGeneration `shouldBe` 2
            out2.outcomeMode `shouldBe` CompatibleSwap
            out2.outcomePoolRevision `shouldBe` 1
            out2.outcomeInnerPort `shouldBe` out1.outcomeInnerPort
            out2.outcomeActiveWorkers `shouldBe` 1

            -- 3. Incompatible config change waits for in-flight requests to drain, then rebuilds pool
            mShell <- readInnerShell
            shell <- maybe (fail "Expected InnerShell after devReload") pure mShell
            atomically (modifyTVar' shell.inFlightRequests (+ 1))

            rebuildAsync <- async $
              withTempEnv "DB_POOL_MAX_CONNECTIONS" "6" devReload

            -- Allow rebuildAsync to reach DrainingAndRebuilding gate
            threadDelay 80_000
            stDuring <- readTVarIO shell.statusVar
            stDuring `shouldBe` DrainingAndRebuilding 2
            mPolled <- poll rebuildAsync
            isNothing mPolled `shouldBe` True

            -- Release simulated in-flight request; drain should finish immediately
            atomically (modifyTVar' shell.inFlightRequests (subtract 1))
            out3 <- wait rebuildAsync
            out3.outcomeGeneration `shouldBe` 3
            out3.outcomeMode `shouldBe` DrainedRebuild
            out3.outcomePoolRevision `shouldBe` 2
            out3.outcomeInnerPort `shouldBe` out1.outcomeInnerPort
            out3.outcomeActiveWorkers `shouldBe` 1

            -- 4. Shutdown tears down shell cleanly
            devShutdown
            mAfter <- readInnerShell
            isJust mAfter `shouldBe` False
