module Haskavel.Cli.TinkerSpec (spec) where

import Data.List (isInfixOf)
import Haskavel.Cli.Tinker (
  TinkerOptions (..),
  defaultTinkerOptions,
  parseTinkerOptions,
 )
import System.Directory (createDirectory, findExecutable)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "Haskavel.Cli.Tinker" $ do
  describe "parseTinkerOptions" $ do
    it "parses valid tinker flags and rejects unknown options" $ do
      parseTinkerOptions [] `shouldBe` Right defaultTinkerOptions
      parseTinkerOptions ["--target", "lib:application", "--eval", "1 + 1"]
        `shouldBe` Right
          TinkerOptions
            { tinkerTarget = Just "lib:application"
            , tinkerEval = Just "1 + 1"
            , tinkerHelp = False
            }
      parseTinkerOptions ["--target=lib:my-blog", "-e", "pure ()"]
        `shouldBe` Right
          TinkerOptions
            { tinkerTarget = Just "lib:my-blog"
            , tinkerEval = Just "pure ()"
            , tinkerHelp = False
            }
      parseTinkerOptions ["--help"]
        `shouldBe` Right (defaultTinkerOptions {tinkerHelp = True})
      parseTinkerOptions ["--unknown"] `shouldSatisfy` isLeftVal
      parseTinkerOptions ["--eval"] `shouldSatisfy` isLeftVal
      parseTinkerOptions ["--target="] `shouldSatisfy` isLeftVal

  describe "offline one-shot evaluation" $ do
    it "evaluates pure domain expressions with an unreachable DATABASE_URL" $ do
      mExe <- findExecutable "haskavel"
      exePath <- case mExe of
        Just path -> pure path
        Nothing -> fail "Unable to locate 'haskavel' executable on PATH (check build-tool-depends)"
      withSystemTempDirectory "tinker-probe" $ \app -> do
        -- A base-only standalone domain application works with an empty registry.
        writeFile (app </> "cabal.project") "packages: .\nactive-repositories: :none\n"
        writeFile (app </> "tinker-probe.cabal") $
          unlines
            [ "cabal-version: 3.4"
            , "name: tinker-probe"
            , "version: 0.1.0.0"
            , "library"
            , "  exposed-modules: Domain.Fixture"
            , "  default-language: Haskell2010"
            , "  build-depends: base"
            , "executable tinker-probe-cli"
            , "  main-is: Main.hs"
            , "  default-language: Haskell2010"
            , "  build-depends: base"
            ]
        createDirectory (app </> "Domain")
        writeFile
          (app </> "Domain/Fixture.hs")
          "module Domain.Fixture where\nlabelBudget :: Int -> String\nlabelBudget n = show n ++ \" words\"\n"
        writeFile (app </> "Main.hs") "module Main where\nmain :: IO ()\nmain = pure ()\n"
        baseEnv <- getEnvironment
        let offlineEnv =
              ("DATABASE_URL", "postgresql://postgres:postgres@127.0.0.1:1/unreachable")
                : filter (\(k, _) -> k /= "DATABASE_URL") baseEnv
            cp =
              (proc exePath ["tinker", "--target", "lib:tinker-probe", "--eval", "Domain.Fixture.labelBudget 500"])
                { cwd = Just app
                , env = Just offlineEnv
                }
        (rc, outStr, errStr) <- readCreateProcessWithExitCode cp ""
        rc `shouldBe` ExitSuccess
        outStr `shouldSatisfy` ("500 words" `isInfixOf`)
        outStr `shouldSatisfy` (not . ("Ok," `isInfixOf`))
        errStr `shouldSatisfy` (not . ("*** Exception:" `isInfixOf`))
  where
    isLeftVal (Left _) = True
    isLeftVal (Right _) = False
