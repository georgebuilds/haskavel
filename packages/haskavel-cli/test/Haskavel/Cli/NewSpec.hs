module Haskavel.Cli.NewSpec (spec) where

import Data.Aeson (Value (..), eitherDecode)
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Lazy.Char8 qualified as BL8
import Data.Char (isHexDigit)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Haskavel.Cli.New (
  FrontendPreset (..),
  NewOptions (..),
  derivePackageNameFromPath,
  isValidCabalPackageName,
  parseNewOptions,
  runNewCommand,
 )
import Haskavel.Config.Secret (DbDialect (..))
import System.Directory (createDirectoryIfMissing, doesFileExist, findExecutable)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (readProcessWithExitCode)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "Haskavel.Cli.New" $ do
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
      isValidCabalPackageName "haskavel" `shouldBe` False
      isValidCabalPackageName "haskavel-core" `shouldBe` False
      isValidCabalPackageName "haskavel-cli" `shouldBe` False
      isValidCabalPackageName "haskavel-inertia" `shouldBe` False
      isValidCabalPackageName "haskavel-test" `shouldBe` False
      isValidCabalPackageName "haskavel-driver-s3" `shouldBe` False
      isValidCabalPackageName "haskavel-driver-smtp" `shouldBe` False

  describe "derivePackageNameFromPath and parseNewOptions" $ do
    it "derives hyphenated lowercase names and parses CLI flags" $ do
      derivePackageNameFromPath "/tmp/My_Blog/" `shouldBe` "my-blog"
      parseNewOptions
        ["./my-blog", "--name", "custom-blog", "--framework-path", "/repo", "--force", "--json"]
        `shouldBe` Right
          NewOptions
            { newTargetDir = "./my-blog"
            , newPackageName = Just "custom-blog"
            , newDbDialect = DbSqlite
            , newFrontend = FrontendVue
            , newFrameworkPath = Just "/repo"
            , newForce = True
            , newJson = True
            , newHelp = False
            }
      parseNewOptions ["./pg-blog", "--db", "postgres", "--frontend", "react"]
        `shouldBe` Right
          NewOptions
            { newTargetDir = "./pg-blog"
            , newPackageName = Nothing
            , newDbDialect = DbPostgres
            , newFrontend = FrontendReact
            , newFrameworkPath = Nothing
            , newForce = False
            , newJson = False
            , newHelp = False
            }
      parseNewOptions ["./react-eq", "--frontend=REACT"]
        `shouldBe` Right
          NewOptions
            { newTargetDir = "./react-eq"
            , newPackageName = Nothing
            , newDbDialect = DbSqlite
            , newFrontend = FrontendReact
            , newFrameworkPath = Nothing
            , newForce = False
            , newJson = False
            , newHelp = False
            }
      case parseNewOptions ["./bad-blog", "--db", "mysql"] of
        Left err -> err `shouldSatisfy` T.isInfixOf "Invalid --db"
        Right other -> expectationFailure ("Expected invalid --db rejection, got: " <> show other)
      case parseNewOptions ["./bad-fe", "--frontend", "angular"] of
        Left err -> err `shouldSatisfy` T.isInfixOf "Invalid --frontend"
        Right other -> expectationFailure ("Expected invalid --frontend rejection, got: " <> show other)

  describe "runNewCommand safety and manifest emission" $ do
    it "rejects invalid package names and existing non-empty directories without --force (exit 2)" $ do
      withSystemTempDirectory "lh-new-safety" $ \tmpDir -> do
        let badDir = tmpDir </> "bad-pkg"
        rcBad <-
          runNewCommand
            NewOptions
              { newTargetDir = badDir
              , newPackageName = Just "Invalid_Name"
              , newDbDialect = DbSqlite
              , newFrontend = FrontendVue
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
              , newDbDialect = DbSqlite
              , newFrontend = FrontendVue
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
              , newDbDialect = DbSqlite
              , newFrontend = FrontendVue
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
              , newDbDialect = DbSqlite
              , newFrontend = FrontendVue
              , newFrameworkPath = Just tmpDir
              , newForce = False
              , newJson = False
              , newHelp = False
              }
        rc `shouldBe` ExitFailure 2

    it
      "emits complete standalone project layout including .agents/skills and valid JSON via exe:haskavel"
      $ do
        mExe <- findExecutable "haskavel"
        case mExe of
          Nothing -> expectationFailure "Expected haskavel executable on PATH"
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
                  KM.lookup "database" obj `shouldBe` Just (String "sqlite")
                  KM.lookup "frontend" obj `shouldBe` Just (String "vue")
                Right other -> expectationFailure ("Expected JSON object, got: " <> show other)
              doesFileExist (targetDir </> "resources/js/app.ts") >>= (`shouldBe` True)
              doesFileExist (targetDir </> "resources/js/app.tsx") >>= (`shouldBe` False)
              doesFileExist (targetDir </> "resources/js/pages/Posts/Edit.vue") >>= (`shouldBe` True)
              doesFileExist (targetDir </> "resources/js/pages/Posts/Edit.tsx") >>= (`shouldBe` False)
              doesFileExist (targetDir </> "smoke-blog.cabal") >>= (`shouldBe` True)
              doesFileExist (targetDir </> "cabal.project") >>= (`shouldBe` True)
              doesFileExist (targetDir </> ".env") >>= (`shouldBe` True)
              doesFileExist (targetDir </> ".env.example") >>= (`shouldBe` True)
              doesFileExist (targetDir </> "database/.gitkeep") >>= (`shouldBe` True)
              doesFileExist (targetDir </> "database/migrations/0005_create_auth_sessions_and_tokens.sql")
                >>= (`shouldBe` True)
              doesFileExist (targetDir </> "database/migrations/0009_create_scheduler_cache_and_rate_limits.sql")
                >>= (`shouldBe` True)
              doesFileExist (targetDir </> "database/migrations/0010_create_notifications.sql")
                >>= (`shouldBe` True)
              doesFileExist (targetDir </> "database/migrations/0011_create_oauth_identities.sql")
                >>= (`shouldBe` True)
              doesFileExist (targetDir </> "database/migrations/0012_create_workflows.sql")
                >>= (`shouldBe` True)
              doesFileExist (targetDir </> "database/migrations/sqlite/0001_create_accounts_and_posts.sql")
                >>= (`shouldBe` True)
              doesFileExist (targetDir </> "database/migrations/sqlite/0005_create_auth_sessions_and_tokens.sql")
                >>= (`shouldBe` True)
              doesFileExist
                (targetDir </> "database/migrations/sqlite/0009_create_scheduler_cache_and_rate_limits.sql")
                >>= (`shouldBe` True)
              doesFileExist
                (targetDir </> "database/migrations/sqlite/0010_create_notifications.sql")
                >>= (`shouldBe` True)
              doesFileExist
                (targetDir </> "database/migrations/sqlite/0011_create_oauth_identities.sql")
                >>= (`shouldBe` True)
              doesFileExist
                (targetDir </> "database/migrations/sqlite/0012_create_workflows.sql")
                >>= (`shouldBe` True)
              licenseTxt <- TIO.readFile (targetDir </> "LICENSE")
              licenseTxt `shouldSatisfy` T.isInfixOf "Copyright (c) 2026 Application Author"
              appHs <- TIO.readFile (targetDir </> "app/Application.hs")
              appHs `shouldSatisfy` T.isInfixOf "withSecurityHeaders"
              appHs `shouldSatisfy` T.isInfixOf "withBrowserCsrfAndBodyLimits"
              appHs `shouldSatisfy` T.isInfixOf "withRateLimitMiddleware"
              appHs `shouldSatisfy` T.isInfixOf "withRequestObservabilityMiddleware"
              appHs `shouldSatisfy` T.isInfixOf "readyzWaiApp"
              appHs `shouldSatisfy` T.isInfixOf "assertAllRoutesDeclareAccess"
              cliMainHs <- TIO.readFile (targetDir </> "cmd/CliMain.hs")
              cliMainHs `shouldSatisfy` T.isInfixOf "queueCommands"
              cliMainHs `shouldSatisfy` T.isInfixOf "scheduleCommands"
              cliMainHs `shouldSatisfy` T.isInfixOf "assertAllRoutesDeclareAccess"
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
              cabalFile <- TIO.readFile (targetDir </> "smoke-blog.cabal")
              cabalFile `shouldSatisfy` T.isInfixOf "database/migrations/sqlite/*.sql"
              gitignore <- TIO.readFile (targetDir </> ".gitignore")
              gitignore `shouldSatisfy` T.isInfixOf "database/*.sqlite-wal"
              gitignore `shouldSatisfy` T.isInfixOf "database/*.migrate.lock"
              dotEnv <- TIO.readFile (targetDir </> ".env")
              dotEnv `shouldSatisfy` T.isInfixOf "DB_CONNECTION=sqlite"
              dotEnv `shouldSatisfy` T.isInfixOf "DB_DATABASE=database/database.sqlite"
              let secretLines = [T.drop 15 l | l <- T.lines dotEnv, "SESSION_SECRET=" `T.isPrefixOf` l]
              case secretLines of
                [sec] -> do
                  T.length sec `shouldBe` 64
                  sec `shouldSatisfy` T.all isHexDigit
                  sec `shouldSatisfy` (/= "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef")
                other -> expectationFailure ("Expected single SESSION_SECRET line, got: " <> show other)

    it "SQ-10: supports --db postgres and rejects invalid --db values with exit 2" $ do
      mExe <- findExecutable "haskavel"
      case mExe of
        Nothing -> expectationFailure "Expected haskavel executable on PATH"
        Just cliBin ->
          withSystemTempDirectory "lh-new-sq10" $ \tmpDir -> do
            let pgDir = tmpDir </> "pg-blog"
            (rcPg, outPg, errPg) <-
              readProcessWithExitCode cliBin ["new", pgDir, "--db", "postgres", "--json"] ""
            rcPg `shouldBe` ExitSuccess
            errPg `shouldBe` ""
            case eitherDecode @Value (BL8.pack outPg) of
              Left err -> expectationFailure ("Invalid --db postgres JSON: " <> err)
              Right (Object obj) ->
                KM.lookup "database" obj `shouldBe` Just (String "postgres")
              Right other -> expectationFailure ("Expected JSON object, got: " <> show other)
            pgEnv <- TIO.readFile (pgDir </> ".env")
            pgEnv `shouldSatisfy` T.isInfixOf "DB_CONNECTION=postgres"
            pgEnv
              `shouldSatisfy` T.isInfixOf "DATABASE_URL=postgresql://postgres:postgres@127.0.0.1:5432/pg_blog_dev"
            doesFileExist (pgDir </> "database/migrations/sqlite/0001_create_accounts_and_posts.sql")
              >>= (`shouldBe` True)

            let badDir = tmpDir </> "mysql-blog"
            (rcBad, _, _) <-
              readProcessWithExitCode cliBin ["new", badDir, "--db", "mysql"] ""
            rcBad `shouldBe` ExitFailure 2

    it
      "supports --frontend react with React 19 TSX, usePatchForm, and ViteDev preamble, rejecting invalid --frontend (exit 2)"
      $ do
        mExe <- findExecutable "haskavel"
        case mExe of
          Nothing -> expectationFailure "Expected haskavel executable on PATH"
          Just cliBin ->
            withSystemTempDirectory "lh-new-react" $ \tmpDir -> do
              let reactDir = tmpDir </> "react-blog"
              (rcReact, outReact, errReact) <-
                readProcessWithExitCode cliBin ["new", reactDir, "--frontend", "react", "--json"] ""
              rcReact `shouldBe` ExitSuccess
              errReact `shouldBe` ""
              case eitherDecode @Value (BL8.pack outReact) of
                Left err -> expectationFailure ("Invalid --frontend react JSON: " <> err)
                Right (Object obj) -> do
                  KM.lookup "schemaVersion" obj `shouldBe` Just (Number 1)
                  KM.lookup "packageName" obj `shouldBe` Just (String "react-blog")
                  KM.lookup "database" obj `shouldBe` Just (String "sqlite")
                  KM.lookup "frontend" obj `shouldBe` Just (String "react")
                Right other -> expectationFailure ("Expected JSON object, got: " <> show other)
              doesFileExist (reactDir </> "resources/js/app.tsx") >>= (`shouldBe` True)
              doesFileExist (reactDir </> "resources/js/app.ts") >>= (`shouldBe` False)
              doesFileExist (reactDir </> "resources/js/hooks/usePatchForm.ts") >>= (`shouldBe` True)
              doesFileExist (reactDir </> "resources/js/pages/Posts/Index.tsx") >>= (`shouldBe` True)
              doesFileExist (reactDir </> "resources/js/pages/Posts/Create.tsx") >>= (`shouldBe` True)
              doesFileExist (reactDir </> "resources/js/pages/Posts/Edit.tsx") >>= (`shouldBe` True)
              doesFileExist (reactDir </> "resources/js/pages/Errors/Status.tsx") >>= (`shouldBe` True)
              doesFileExist (reactDir </> "resources/js/pages/Posts/Edit.vue") >>= (`shouldBe` False)
              pkgJson <- TIO.readFile (reactDir </> "package.json")
              pkgJson `shouldSatisfy` T.isInfixOf "\"@inertiajs/react\""
              pkgJson `shouldSatisfy` T.isInfixOf "\"react\""
              pkgJson `shouldSatisfy` T.isInfixOf "\"tsc --noEmit\""
              pkgJson `shouldSatisfy` (not . T.isInfixOf "@inertiajs/vue3")
              tsCfg <- TIO.readFile (reactDir </> "tsconfig.json")
              tsCfg `shouldSatisfy` T.isInfixOf "\"resources/js/**/*.tsx\""
              tsCfg `shouldSatisfy` T.isInfixOf "\"jsx\": \"react-jsx\""
              cfgHs <- TIO.readFile (reactDir </> "app/Config.hs")
              cfgHs `shouldSatisfy` T.isInfixOf "viteEntry = \"resources/js/app.tsx\""
              rootHs <- TIO.readFile (reactDir </> "app/Views/InertiaRoot.hs")
              rootHs `shouldSatisfy` T.isInfixOf "/@react-refresh"
              editTsx <- TIO.readFile (reactDir </> "resources/js/pages/Posts/Edit.tsx")
              editTsx `shouldSatisfy` T.isInfixOf "usePatchForm"
              editTsx `shouldSatisfy` T.isInfixOf "resetFromServer"
              editTsx `shouldSatisfy` T.isInfixOf "preserveState: \"errors\""
              editTsx `shouldSatisfy` (not . T.isInfixOf "dangerouslySetInnerHTML")
              reactCabal <- TIO.readFile (reactDir </> "react-blog.cabal")
              reactCabal `shouldSatisfy` T.isInfixOf "Inertia v3 + React 19"
              contractsSkill <- TIO.readFile (reactDir </> ".agents/skills/contracts-and-ts/SKILL.md")
              contractsSkill `shouldSatisfy` T.isInfixOf "React TSX"
              contractsSkill `shouldSatisfy` (not . T.isInfixOf "Vue SFC")
              let badFeDir = tmpDir </> "angular-blog"
              (rcBadFe, _, _) <-
                readProcessWithExitCode cliBin ["new", badFeDir, "--frontend", "angular"] ""
              rcBadFe `shouldBe` ExitFailure 2
