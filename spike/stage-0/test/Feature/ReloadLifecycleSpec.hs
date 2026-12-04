module Feature.ReloadLifecycleSpec (spec) where

import Application (computeSchemaFingerprint, devReload, devShutdown)
import BootStore (ReloadMode (..), ReloadStatus (..), lookupInnerShell)
import Config (computeConfigFingerprint, defaultAppConfig)
import Data.ByteString qualified as BS
import Data.Maybe (isNothing)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec =
  describe "Feature.ReloadLifecycleSpec (baseline)" $ do
    it "computes non-empty deterministic SHA-256 config and schema fingerprints" $ do
      let cfgFp = computeConfigFingerprint defaultAppConfig
          schFp = computeSchemaFingerprint
      BS.length cfgFp `shouldBe` 64
      BS.length schFp `shouldBe` 64
      computeConfigFingerprint defaultAppConfig `shouldBe` cfgFp

    it "supports clean devReload and devShutdown when foreign-store is empty" $ do
      devShutdown
      mBefore <- lookupInnerShell
      isNothing mBefore `shouldBe` True
      status <- devReload
      status `shouldBe` ServingCurrent 1 InitialBoot
