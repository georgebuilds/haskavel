module Haskavel.Cli.ProjectSpec (spec) where

import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy.Char8 qualified as BL8
import Data.Text qualified as T
import Haskavel.Cli.Project (
  ProjectContext (..),
  ProjectDiscoveryError (..),
  delegateToProjectCliWith,
  discoverProject,
  execProjectBinary,
  runProjectCliCaptureJsonWith,
 )
import System.Directory (
  Permissions (..),
  createDirectoryIfMissing,
  getPermissions,
  setPermissions,
 )
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

writeExecutableScript :: FilePath -> String -> IO ()
writeExecutableScript path body = do
  writeFile path body
  perms <- getPermissions path
  setPermissions path perms {executable = True}

spec :: Spec
spec = describe "Haskavel.Cli.Project" $ do
  it "discovers starter/application.cabal from a monorepo root and from nested subdirectories" $ do
    withSystemTempDirectory "lh-mono" $ \rootDir -> do
      writeFile (rootDir </> "cabal.project") "packages:\n  starter\n"
      let starterDir = rootDir </> "starter"
          nestedDir = starterDir </> "app" </> "Domain"
      createDirectoryIfMissing True nestedDir
      writeFile
        (starterDir </> "application.cabal")
        ( unlines
            [ "cabal-version: 3.4"
            , "name: application"
            , "version: 0.1.0.0"
            , ""
            , "library"
            , "  hs-source-dirs: app"
            , ""
            , "executable application"
            , "  main-is: Main.hs"
            , ""
            , "executable starter-cli"
            , "  main-is: CliMain.hs"
            ]
        )
      rootRes <- discoverProject (Just rootDir)
      case rootRes of
        Left err -> expectationFailure ("Expected monorepo discovery, got: " <> show err)
        Right ctx -> do
          ctx.projPackageName `shouldBe` "application"
          ctx.projLibTarget `shouldBe` "lib:application"
          ctx.projCliTarget `shouldBe` "exe:starter-cli"
          ctx.projServerTarget `shouldBe` "exe:application"
          ctx.projHasVite `shouldBe` False

      subRes <- discoverProject (Just nestedDir)
      case subRes of
        Left err -> expectationFailure ("Expected nested discovery, got: " <> show err)
        Right ctx -> do
          ctx.projPackageName `shouldBe` "application"
          ctx.projCliTarget `shouldBe` "exe:starter-cli"

  it "reports MissingCliExecutable when a .cabal file declares no CLI executable" $ do
    withSystemTempDirectory "lh-nocli" $ \dir -> do
      writeFile
        (dir </> "plain.cabal")
        ( unlines
            [ "cabal-version: 3.4"
            , "name: plain"
            , "version: 0.1.0.0"
            , "library"
            , "  hs-source-dirs: src"
            ]
        )
      res <- discoverProject (Just dir)
      case res of
        Left (MissingCliExecutable _) -> pure ()
        other -> expectationFailure ("Expected MissingCliExecutable, got: " <> show other)

  it "preserves child exit codes 0 through 4 verbatim via execProjectBinary" $ do
    withSystemTempDirectory "lh-exitcodes" $ \dir -> do
      let scriptPath = dir </> "exit-echo.sh"
      writeExecutableScript
        scriptPath
        ( unlines
            [ "#!/bin/sh"
            , "exit \"$1\""
            ]
        )
      mapM_
        ( \code -> do
            rc <- execProjectBinary dir scriptPath [T.pack (show code)]
            let expected = if code == 0 then ExitSuccess else ExitFailure code
            rc `shouldBe` expected
        )
        ([0, 1, 2, 3, 4] :: [Int])

  it "routes build output to stderr and captures clean JSON on stdout in two-phase delegation" $ do
    withSystemTempDirectory "lh-delegate" $ \dir -> do
      let fakeBin = dir </> "fake-starter-cli.sh"
          fakeCabal = dir </> "fake-cabal.sh"
      writeExecutableScript
        fakeBin
        ( unlines
            [ "#!/bin/sh"
            , "if [ \"$1\" = \"list\" ] && [ \"$2\" = \"--json\" ]; then"
            , "  printf '{\"commands\":[],\"schemaVersion\":1}\\n'"
            , "  exit 0"
            , "fi"
            , "if [ \"$1\" = \"exit-code\" ]; then"
            , "  exit \"$2\""
            , "fi"
            , "exit 2"
            ]
        )
      writeExecutableScript
        fakeCabal
        ( unlines
            [ "#!/bin/sh"
            , "if [ \"$1\" = \"build\" ]; then"
            , "  echo \"Build profile: noisy stdout that must stay off JSON stdout\""
            , "  exit 0"
            , "fi"
            , "if [ \"$1\" = \"list-bin\" ]; then"
            , "  echo \"" <> fakeBin <> "\""
            , "  exit 0"
            , "fi"
            , "exit 1"
            ]
        )
      let ctx =
            ProjectContext
              { projRoot = dir
              , projCabalProjectRoot = dir
              , projCabalFile = dir </> "application.cabal"
              , projPackageName = "application"
              , projLibTarget = "lib:application"
              , projCliTarget = "exe:starter-cli"
              , projServerTarget = "exe:application"
              , projHasVite = False
              }
      captured <- runProjectCliCaptureJsonWith fakeCabal ctx ["list", "--json"]
      case captured of
        Left err -> expectationFailure ("Expected clean JSON capture, got: " <> show err)
        Right rawJson -> do
          BL8.unpack rawJson `shouldBe` "{\"commands\":[],\"schemaVersion\":1}\n"
          case Aeson.eitherDecode @Aeson.Value rawJson of
            Left err -> expectationFailure ("Expected valid JSON, got: " <> err)
            Right _ -> pure ()

      rc3 <- delegateToProjectCliWith fakeCabal ctx ["exit-code", "3"]
      rc3 `shouldBe` ExitFailure 3
      rc4 <- delegateToProjectCliWith fakeCabal ctx ["exit-code", "4"]
      rc4 `shouldBe` ExitFailure 4
