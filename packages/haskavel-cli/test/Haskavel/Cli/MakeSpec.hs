module Haskavel.Cli.MakeSpec (spec) where

import Data.Aeson (Value (..), eitherDecode)
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Lazy.Char8 qualified as BL8
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Haskavel.Cli.Make (
  MakeControllerOptions (..),
  MakeJobOptions (..),
  MakeModelOptions (..),
  MakeRequestOptions (..),
  isValidHaskellTypeName,
  runMakeController,
  runMakeJob,
  runMakeModel,
  runMakeRequest,
  toKebabCase,
  toSnakeCase,
  toSnakePlural,
 )
import Haskavel.Cli.Project (ProjectContext (..))
import System.Directory (createDirectoryIfMissing, doesFileExist, findExecutable)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (readProcessWithExitCode)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

mkFakeCtx :: FilePath -> ProjectContext
mkFakeCtx root =
  ProjectContext
    { projRoot = root
    , projCabalProjectRoot = root
    , projCabalFile = root </> "demo-app.cabal"
    , projPackageName = "demo-app"
    , projLibTarget = "lib:demo-app"
    , projCliTarget = "exe:demo-app-cli"
    , projServerTarget = "exe:demo-app"
    , projHasVite = False
    }

spec :: Spec
spec = describe "Haskavel.Cli.Make" $ do
  describe "identifier validation and naming helpers" $ do
    it "validates PascalCase Haskell identifiers strictly" $ do
      isValidHaskellTypeName "Comments" `shouldBe` True
      isValidHaskellTypeName "SendCommentDigest" `shouldBe` True
      isValidHaskellTypeName "Post2" `shouldBe` True
      isValidHaskellTypeName "" `shouldBe` False
      isValidHaskellTypeName "comments" `shouldBe` False
      isValidHaskellTypeName "2Comments" `shouldBe` False
      isValidHaskellTypeName "../Evil" `shouldBe` False
      isValidHaskellTypeName "Foo/Bar" `shouldBe` False
      isValidHaskellTypeName "Foo Bar" `shouldBe` False
      isValidHaskellTypeName "True" `shouldBe` False
      isValidHaskellTypeName "Nothing" `shouldBe` False

    it "converts PascalCase names to snake_case, snake_plural, and kebab-case" $ do
      toSnakeCase "Comment" `shouldBe` "comment"
      toSnakeCase "BlogPost" `shouldBe` "blog_post"
      toSnakePlural "Comment" `shouldBe` "comments"
      toSnakePlural "Category" `shouldBe` "categories"
      toSnakePlural "Status" `shouldBe` "statuses"
      toKebabCase "BlogPosts" `shouldBe` "blog-posts"

  describe "all four generators and safety guards" $ do
    it "rejects invalid identifiers with exit 2 without touching disk" $ do
      withSystemTempDirectory "lh-make-invalid" $ \tmpDir -> do
        let ctx = mkFakeCtx tmpDir
        rc1 <- runMakeController ctx (MakeControllerOptions "badName" False False False False)
        rc1 `shouldBe` ExitFailure 2
        rc2 <- runMakeRequest ctx (MakeRequestOptions "../Escape" False False)
        rc2 `shouldBe` ExitFailure 2
        rc3 <- runMakeModel ctx (MakeModelOptions "Comment" (Just "badGroup") False False False False)
        rc3 `shouldBe` ExitFailure 2
        rc4 <- runMakeJob ctx (MakeJobOptions "123Job" False False)
        rc4 `shouldBe` ExitFailure 2
        doesFileExist (tmpDir </> "app/Http/Controllers/badName.hs") >>= (`shouldBe` False)

    it
      "generates controller, request, new model, existing-group draft + migration, and job while blocking overwrites"
      $ do
        withSystemTempDirectory "lh-make-all" $ \tmpDir -> do
          let ctx = mkFakeCtx tmpDir
          createDirectoryIfMissing True (tmpDir </> "app/Models")
          createDirectoryIfMissing True (tmpDir </> "database/migrations")
          TIO.writeFile (tmpDir </> "app/Models/Publishing.hs") "-- hand edited model group\n"
          TIO.writeFile (tmpDir </> "database/migrations/0001_init.sql") "-- init\n"
          TIO.writeFile (tmpDir </> "database/migrations/0004_idx.sql") "-- idx\n"

          -- 1. Controller with --resource and --html
          rcCtrl <- runMakeController ctx (MakeControllerOptions "Comments" True True False False)
          rcCtrl `shouldBe` ExitSuccess
          ctrlTxt <- TIO.readFile (tmpDir </> "app/Http/Controllers/Comments.hs")
          ctrlTxt `shouldSatisfy` T.isInfixOf "module Http.Controllers.Comments"
          ctrlTxt `shouldSatisfy` T.isInfixOf "store :: WebM BrowserAction"
          ctrlTxt `shouldSatisfy` T.isInfixOf "htmlIndex :: WebM HtmlResponse"

          -- Duplicate controller without --force -> exit 2 and preserves content
          TIO.writeFile (tmpDir </> "app/Http/Controllers/Comments.hs") "-- custom\n"
          rcDup <- runMakeController ctx (MakeControllerOptions "Comments" True True False False)
          rcDup `shouldBe` ExitFailure 2
          TIO.readFile (tmpDir </> "app/Http/Controllers/Comments.hs") >>= (`shouldBe` "-- custom\n")

          -- 2. Request with HasContract + ViaContract + Patch Text
          rcReq <- runMakeRequest ctx (MakeRequestOptions "StoreComment" False False)
          rcReq `shouldBe` ExitSuccess
          reqTxt <- TIO.readFile (tmpDir </> "app/Http/Requests/StoreComment.hs")
          reqTxt `shouldSatisfy` T.isInfixOf "ViaContract StoreCommentInput"
          reqTxt `shouldSatisfy` T.isInfixOf "Patch Text"
          reqTxt `shouldSatisfy` T.isInfixOf "validateStoreComment"

          -- 3a. New model group
          rcNewMod <- runMakeModel ctx (MakeModelOptions "Tag" Nothing False False False False)
          rcNewMod `shouldBe` ExitSuccess
          tagTxt <- TIO.readFile (tmpDir </> "app/Models/Tag.hs")
          tagTxt `shouldSatisfy` T.isInfixOf "module Models.Tag"
          tagTxt `shouldSatisfy` T.isInfixOf "TagRecord sql=tags"

          -- 3b. Existing model group -> non-destructive .draft.hs + sequential 0005 migration
          rcDraft <- runMakeModel ctx (MakeModelOptions "Comment" (Just "Publishing") True False False False)
          rcDraft `shouldBe` ExitSuccess
          TIO.readFile (tmpDir </> "app/Models/Publishing.hs")
            >>= (`shouldBe` "-- hand edited model group\n")
          draftTxt <- TIO.readFile (tmpDir </> "app/Models/Publishing.Comment.draft.hs")
          draftTxt `shouldSatisfy` T.isInfixOf "CommentRecord sql=comments"
          migTxt <- TIO.readFile (tmpDir </> "database/migrations/0005_create_comments.sql")
          migTxt `shouldSatisfy` T.isInfixOf "-- DRAFT: review before running haskavel migrate"
          migTxt `shouldSatisfy` T.isInfixOf "CREATE TABLE comments"

          -- 3c. Re-running make:model --migration --force reuses existing 0005 migration without creating 0006
          rcForce <- runMakeModel ctx (MakeModelOptions "Comment" (Just "Publishing") True False True False)
          rcForce `shouldBe` ExitSuccess
          doesFileExist (tmpDir </> "database/migrations/0005_create_comments.sql") >>= (`shouldBe` True)
          doesFileExist (tmpDir </> "database/migrations/0006_create_comments.sql") >>= (`shouldBe` False)

          -- 4. Job with versioned ID payload and runnable JobDefinition
          rcJob <- runMakeJob ctx (MakeJobOptions "SendCommentDigest" False False)
          rcJob `shouldBe` ExitSuccess
          jobTxt <- TIO.readFile (tmpDir </> "app/Jobs/SendCommentDigest.hs")
          jobTxt `shouldSatisfy` T.isInfixOf "jobPayloadVersion = 1"
          jobTxt
            `shouldSatisfy` T.isInfixOf "handleSendCommentDigest :: JobContext -> SendCommentDigestPayload -> AppM ()"
          jobTxt `shouldSatisfy` T.isInfixOf "jobDefinition :: JobDefinition SendCommentDigestPayload"
          jobTxt `shouldSatisfy` T.isInfixOf "JobUnsupportedPayloadVersion"

    it "emits canonical schemaVersion 1 JSON via exe:haskavel make:model --json" $ do
      mExe <- findExecutable "haskavel"
      case mExe of
        Nothing -> expectationFailure "Expected haskavel executable on PATH"
        Just cliBin ->
          withSystemTempDirectory "lh-make-json" $ \tmpDir -> do
            TIO.writeFile
              (tmpDir </> "demo-app.cabal")
              "cabal-version: 3.4\nname: demo-app\nexecutable demo-app-cli\n  main-is: CliMain.hs\n"
            createDirectoryIfMissing True (tmpDir </> "app/Models")
            TIO.writeFile (tmpDir </> "app/Models/Publishing.hs") "-- existing\n"
            (rc, outStr, errStr) <-
              readProcessWithExitCode
                cliBin
                ["--project", tmpDir, "make:model", "Comment", "--group", "Publishing", "--migration", "--json"]
                ""
            rc `shouldBe` ExitSuccess
            errStr `shouldBe` ""
            case eitherDecode @Value (BL8.pack outStr) of
              Left err -> expectationFailure ("Invalid JSON: " <> err <> "\n" <> outStr)
              Right (Object obj) -> do
                KM.lookup "schemaVersion" obj `shouldBe` Just (Number 1)
                KM.lookup "command" obj `shouldBe` Just (String "make:model")
                KM.lookup "nonDestructiveDraft" obj `shouldBe` Just (Bool True)
              Right other -> expectationFailure ("Expected JSON object, got: " <> show other)
