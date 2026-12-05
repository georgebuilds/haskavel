module Laravel.Cli.TinkerSpec (spec) where

import Data.List (isInfixOf)
import Laravel.Cli.Tinker (
  TinkerOptions (..),
  defaultTinkerOptions,
  parseTinkerOptions,
 )
import System.Directory (findExecutable)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "Laravel.Cli.Tinker" $ do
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
      mExe <- findExecutable "laravel-hs"
      exePath <- case mExe of
        Just path -> pure path
        Nothing -> fail "Unable to locate 'laravel-hs' executable on PATH (check build-tool-depends)"
      baseEnv <- getEnvironment
      let offlineEnv =
            ("DATABASE_URL", "postgresql://postgres:postgres@127.0.0.1:1/unreachable")
              : filter (\(k, _) -> k /= "DATABASE_URL") baseEnv
          cp =
            ( proc
                exePath
                [ "tinker"
                , "--eval"
                , "Domain.Posts.mkPostTitle \"Shipping Stage 1\""
                ]
            )
              { env = Just offlineEnv
              }
      (rc, outStr, errStr) <- readCreateProcessWithExitCode cp ""
      rc `shouldBe` ExitSuccess
      outStr `shouldSatisfy` ("Right" `isInfixOf`)
      outStr `shouldSatisfy` ("Shipping Stage 1" `isInfixOf`)
      -- Build noise must not leak onto stdout
      outStr `shouldSatisfy` (not . ("Ok," `isInfixOf`))
      errStr `shouldSatisfy` (not . ("*** Exception:" `isInfixOf`))
  where
    isLeftVal (Left _) = True
    isLeftVal (Right _) = False
