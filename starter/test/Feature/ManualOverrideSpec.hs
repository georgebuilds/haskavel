module Feature.ManualOverrideSpec (spec) where

import Data.Aeson (Value (..), withText)
import Data.ByteString.Lazy qualified as LBS
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Domain.Posts (ExternalPermalink (..), externalPermalinkMeta)
import Haskavel.Cli.Command (ContractGenConfig (..), contractGenerateCommand)
import Haskavel.Contract (
  ManualContractMeta (..),
  SomeManualContract (..),
  TsDecl (..),
  decodeContract,
 )
import Haskavel.Contract.TypeScript (
  ManualFixtureError (..),
  renderContractManifestJson,
  renderTypeScriptModule,
  verifyManualFixtures,
 )
import Haskavel.Extension (CliCommand (..))
import Haskavel.Inertia (emptyPageRegistry)
import Haskavel.Test (assertManualFixturesValid)
import Http.Requests.StorePost (starterExtraDecls, starterManualContracts)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

resolveStarterDir :: IO FilePath
resolveStarterDir = do
  here <- doesFileExist "application.cabal"
  pure (if here then "." else "starter")

spec :: Spec
spec = describe "Feature.ManualOverrideSpec (S1.3-08)" $ do
  it
    "validates ExternalPermalink against its golden JSON fixture, flags types.ts, and flags manifest.json"
    $ do
      starterDir <- resolveStarterDir
      assertManualFixturesValid starterDir starterExtraDecls starterManualContracts
      let sample = ExternalPermalink "https://example.test/posts/starter"
      goldenBytes <-
        LBS.readFile (starterDir </> "test" </> "Fixtures" </> "Contracts" </> "ExternalPermalink.json")
      decodeContract @ExternalPermalink goldenBytes `shouldBe` Right sample
      decodeContract @ExternalPermalink "\"http://insecure.example/x\""
        `shouldSatisfy` either (const True) (const False)

      let tsOut = renderTypeScriptModule (Set.fromList ["PostsIndexProps", "PostEditProps"]) starterExtraDecls
          manifestOut =
            TE.decodeUtf8Lenient
              ( LBS.toStrict
                  ( renderContractManifestJson
                      [("Posts/Index", "PostsIndexProps"), ("Posts/Edit", "PostEditProps")]
                      starterExtraDecls
                  )
              )
      tsOut
        `shouldSatisfy` T.isInfixOf
          "// MANUAL CONTRACT OVERRIDE (verified by golden fixture: test/Fixtures/Contracts/ExternalPermalink.json)"
      manifestOut `shouldSatisfy` T.isInfixOf "\"manualOverride\": true"
      manifestOut `shouldSatisfy` T.isInfixOf "\"ExternalPermalink\""

  it "fails with MissingManualFixture when golden JSON file does not exist and exits 2 via CLI" $ do
    withSystemTempDirectory "lh-manual-missing" $ \tmpDir -> do
      let missingMeta =
            externalPermalinkMeta
              { fixtureRelPath = "test/Fixtures/Contracts/DoesNotExist.json"
              }
          decls = [TsManualOverride "ExternalPermalink" "`https://${string}`" missingMeta.fixtureRelPath]
          manuals = [SomeManualContract missingMeta]
      res <- verifyManualFixtures tmpDir decls manuals
      case res of
        Left [MissingManualFixture "ExternalPermalink" "test/Fixtures/Contracts/DoesNotExist.json"] -> pure ()
        other -> expectationFailure ("Expected MissingManualFixture, got: " <> show other)

      let cmd =
            contractGenerateCommand
              ContractGenConfig
                { cgProjectRoot = tmpDir
                , cgDefaultOutDir = tmpDir </> "out"
                , cgRoutes = []
                , cgPageRegistry = Right emptyPageRegistry
                , cgExtraDecls = decls
                , cgManualContracts = manuals
                }
      rc <- cmd.cmdRun ["--check"]
      rc `shouldBe` ExitFailure 2

  it "fails with ManualRoundTripMismatch when encodeManual disagrees with golden fixture JSON" $ do
    withSystemTempDirectory "lh-manual-mismatch" $ \tmpDir -> do
      let fixtureDir = tmpDir </> "test" </> "Fixtures" </> "Contracts"
          relPath = "test/Fixtures/Contracts/Mismatch.json"
      createDirectoryIfMissing True fixtureDir
      LBS.writeFile (tmpDir </> relPath) "\"https://example.test/from-disk\""
      let mismatchMeta =
            ManualContractMeta
              { tsTypeName = "MismatchUrl"
              , tsDefinition = "`https://${string}`"
              , encodeManual = \_ -> String "https://example.test/different-encoded"
              , decodeManual = withText "MismatchUrl" (pure . ExternalPermalink)
              , fixtureRelPath = relPath
              , goldenSamples = [ExternalPermalink "https://example.test/from-disk"]
              }
          decls = [TsManualOverride "MismatchUrl" "`https://${string}`" relPath]
      res <- verifyManualFixtures tmpDir decls [SomeManualContract mismatchMeta]
      case res of
        Left [ManualRoundTripMismatch "MismatchUrl" _ _ _] -> pure ()
        other -> expectationFailure ("Expected ManualRoundTripMismatch, got: " <> show other)

  it
    "fails with UnregisteredManualDecl when AST manual override is omitted from SomeManualContract list"
    $ do
      withSystemTempDirectory "lh-manual-unreg" $ \tmpDir -> do
        let decls = [TsManualOverride "OrphanManual" "string" "test/Fixtures/Contracts/Orphan.json"]
        res <- verifyManualFixtures tmpDir decls []
        case res of
          Left [UnregisteredManualDecl "OrphanManual" "test/Fixtures/Contracts/Orphan.json"] -> pure ()
          other -> expectationFailure ("Expected UnregisteredManualDecl, got: " <> show other)

  it "fails with EmptyGoldenSamples when goldenSamples is empty" $ do
    withSystemTempDirectory "lh-manual-empty" $ \tmpDir -> do
      let relPath = "test/Fixtures/Contracts/Empty.json"
          fixtureDir = tmpDir </> "test" </> "Fixtures" </> "Contracts"
      createDirectoryIfMissing True fixtureDir
      LBS.writeFile (tmpDir </> relPath) "\"https://example.test/posts/starter\""
      let emptyMeta = externalPermalinkMeta {fixtureRelPath = relPath, goldenSamples = []}
          decls = [TsManualOverride "ExternalPermalink" "`https://${string}`" relPath]
      res <- verifyManualFixtures tmpDir decls [SomeManualContract emptyMeta]
      case res of
        Left [EmptyGoldenSamples "ExternalPermalink" _] -> pure ()
        other -> expectationFailure ("Expected EmptyGoldenSamples, got: " <> show other)
