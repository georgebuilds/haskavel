module Laravel.Cli.NewSpec (spec) where

import Data.Aeson (Value (..), eitherDecode)
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Lazy.Char8 qualified as BL8
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Laravel.Cli.New (
  NewOptions (..),
  derivePackageNameFromPath,
  isValidCabalPackageName,
  parseNewOptions,
  runNewCommand,
 )
import System.Directory (createDirectoryIfMissing, doesFileExist, findExecutable)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (readProcessWithExitCode)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "Laravel.Cli.New" $ do
  describe "isValidCabalPackageName" $ do
    it "accepts valid lowercase hyphenated Cabal package names" $ do
      isValidCabalPackageName "my-blog" `shouldBe` True
      isValidCabalPackageName "app2" `shouldBe` True
      isValidCabalPackageName "acme-portal-2026" `shouldBe` True

    it "rejects invalid syntax and reserved package names" $ do
      isValidCabalPackageName "" `shouldBe` False
      isValidCabalPackageName "a" `shouldBe` False
      isValidCabalPackageName "MyBlog" `shouldBe` False
      isValidCabalPackageName "my_blog" `shouldBe` False
      isValidCabalPackageName "my--blog" `shouldBe` False
      isValidCabalPackageName "my-blog-" `shouldBe` False
      isValidCabalPackageName "2blog" `shouldBe` False
      isValidCabalPackageName "base" `shouldBe` False
      isValidCabalPackageName "main" `shouldBe` False
      isValidCabalPackageName "laravel-hs" `shouldBe` False
      isValidCabalPackageName "laravel-hs-core" `shouldBe` False
      isValidCabalPackageName "laravel-hs-cli" `shouldBe` False
      isValidCabalPackageName "laravel-hs-inertia" `shouldBe` False
      isValidCabalPackageName "laravel-hs-test" `shouldBe` False
      isValidCabalPackageName "laravel-hs-driver-s3" `shouldBe` False

  describe "derivePackageNameFromPath and parseNewOptions" $ do
    it "derives hyphenated lowercase names and parses CLI flags" $ do
      derivePackageNameFromPath "/tmp/My_Blog/" `shouldBe` "my-blog"
      parseNewOptions
        ["./my-blog", "--name", "custom-blog", "--framework-path", "/repo", "--force", "--json"]
        `shouldBe` Right
          NewOptions
            { newTargetDir = "./my-blog"
            , newPackageName = Just "custom-blog"
            , newFrameworkPath = Just "/repo"
            , newForce = True
            , newJson = True
            , newHelp = False
            }

  describe "runNewCommand safety and manifest emission" $ do
    it "rejects invalid package names and existing non-empty directories without --force (exit 2)" $ do
      withSystemTempDirectory "lh-new-safety" $ \tmpDir -> do
        let badDir = tmpDir </> "bad-pkg"
        rcBad <-
          runNewCommand
            NewOptions
              { newTargetDir = badDir
              , newPackageName = Just "Invalid_Name"
              , newFrameworkPath = Nothing
              , newForce = False
              , newJson = False
              , newHelp = False
              }
        rcBad `shouldBe` ExitFailure 2
        doesFileExist (badDir </> "cabal.project") >>= (`shouldBe` False)

        let existingDir = tmpDir </> "existing-app"
        createDirectoryIfMissing True existingDir
        let sentinel = existingDir </> "keep.txt"
        TIO.writeFile sentinel "preserved\n"
        rcExist <-
          runNewCommand
            NewOptions
              { newTargetDir = existingDir
              , newPackageName = Just "existing-app"
              , newFrameworkPath = Nothing
              , newForce = False
              , newJson = False
              , newHelp = False
              }
        rcExist `shouldBe` ExitFailure 2
        TIO.readFile sentinel >>= (`shouldBe` "preserved\n")

        let regularFile = tmpDir </> "not-a-dir"
        TIO.writeFile regularFile "file-bytes\n"
        rcFile <-
          runNewCommand
            NewOptions
              { newTargetDir = regularFile
              , newPackageName = Just "file-app"
              , newFrameworkPath = Nothing
              , newForce = True
              , newJson = False
              , newHelp = False
              }
        rcFile `shouldBe` ExitFailure 2

    it "rejects invalid --framework-path missing framework packages (exit 2)" $ do
      withSystemTempDirectory "lh-new-fw" $ \tmpDir -> do
        let targetDir = tmpDir </> "my-blog"
        rc <-
          runNewCommand
            NewOptions
              { newTargetDir = targetDir
              , newPackageName = Just "my-blog"
              , newFrameworkPath = Just tmpDir
              , newForce = False
              , newJson = False
              , newHelp = False
              }
        rc `shouldBe` ExitFailure 2

    it
      "emits complete standalone project layout including .agents/skills and valid JSON via exe:laravel-hs"
      $ do
        mExe <- findExecutable "laravel-hs"
        case mExe of
          Nothing -> expectationFailure "Expected laravel-hs executable on PATH"
          Just cliBin ->
            withSystemTempDirectory "lh-new-ok" $ \tmpDir -> do
              let targetDir = tmpDir </> "smoke-blog"
              (rc, outStr, errStr) <-
                readProcessWithExitCode cliBin ["new", targetDir, "--json"] ""
              rc `shouldBe` ExitSuccess
              errStr `shouldBe` ""
              case eitherDecode @Value (BL8.pack outStr) of
                Left err -> expectationFailure ("Invalid new --json output: " <> err <> "\n" <> outStr)
                Right (Object obj) -> do
                  KM.lookup "schemaVersion" obj `shouldBe` Just (Number 1)
                  KM.lookup "packageName" obj `shouldBe` Just (String "smoke-blog")
                Right other -> expectationFailure ("Expected JSON object, got: " <> show other)
              doesFileExist (targetDir </> "smoke-blog.cabal") >>= (`shouldBe` True)
              doesFileExist (targetDir </> "cabal.project") >>= (`shouldBe` True)
              doesFileExist (targetDir </> "hie.yaml") >>= (`shouldBe` True)
              doesFileExist (targetDir </> "fourmolu.yaml") >>= (`shouldBe` True)
              doesFileExist (targetDir </> "app/Application.hs") >>= (`shouldBe` True)
              doesFileExist (targetDir </> "app/Dev.hs") >>= (`shouldBe` True)
              doesFileExist (targetDir </> "app/Jobs/.gitkeep") >>= (`shouldBe` True)
              doesFileExist (targetDir </> "cmd/Main.hs") >>= (`shouldBe` True)
              doesFileExist (targetDir </> "cmd/CliMain.hs") >>= (`shouldBe` True)
              doesFileExist (targetDir </> "test/Feature/SmokeSpec.hs") >>= (`shouldBe` True)
              doesFileExist (targetDir </> ".agents/skills/appm-and-txm/SKILL.md") >>= (`shouldBe` True)
              doesFileExist (targetDir </> ".agents/skills/testing-and-cli/SKILL.md") >>= (`shouldBe` True)
              cabalProj <- TIO.readFile (targetDir </> "cabal.project")
              cabalProj `shouldSatisfy` T.isInfixOf "source-repository-package"
              cabalProj `shouldSatisfy` T.isInfixOf "with-compiler: ghc-9.10.3"
