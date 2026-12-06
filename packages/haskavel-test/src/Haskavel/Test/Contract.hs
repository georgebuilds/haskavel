module Haskavel.Test.Contract (
  assertContractRoundTrip,
  assertManualFixturesValid,
  assertGeneratedFilesFresh,
  emitTsFixtureCheckFile,
) where

import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Haskavel.Contract (HasContract, SomeManualContract, TsDecl, decodeContract, encodeContract)
import Haskavel.Contract.TypeScript (
  GeneratedFiles,
  checkGeneratedFiles,
  verifyManualFixtures,
 )
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory)
import Test.Hspec (Expectation, expectationFailure, shouldBe)

-- | Encodes and decodes a contract value through Aeson and asserts exact equality.
assertContractRoundTrip :: (HasContract a, Eq a, Show a) => a -> Expectation
assertContractRoundTrip sample =
  decodeContract (encodeContract sample) `shouldBe` Right sample

-- | Verifies every registered manual override contract against its golden JSON fixture on disk.
assertManualFixturesValid :: FilePath -> [TsDecl] -> [SomeManualContract] -> Expectation
assertManualFixturesValid baseDir decls manuals = do
  res <- verifyManualFixtures baseDir decls manuals
  case res of
    Right () -> pure ()
    Left errs -> expectationFailure ("Manual fixture verification failed: " <> show errs)

-- | Asserts all four generated contract files on disk match GeneratedFiles byte-for-byte.
assertGeneratedFilesFresh :: FilePath -> GeneratedFiles -> Expectation
assertGeneratedFilesFresh outDir expected = do
  drifts <- checkGeneratedFiles outDir expected
  case drifts of
    [] -> pure ()
    _ -> expectationFailure ("Generated contract files are out of date: " <> show drifts)

-- | Writes a UTF-8 LF TypeScript fixture check file, creating parent directories if needed.
emitTsFixtureCheckFile :: FilePath -> Text -> IO ()
emitTsFixtureCheckFile path content = do
  createDirectoryIfMissing True (takeDirectory path)
  BS.writeFile path (TE.encodeUtf8 content)
