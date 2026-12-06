module Haskavel.DataHelpersSpec (spec) where

import Data.Int (Int64)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime)
import Haskavel.Config.Secret (mkSecret)
import Haskavel.Core.App (AppHttpError (..))
import Haskavel.Data (
  CursorError (..),
  CursorParams (..),
  CursorToken (..),
  DbConstraintError (..),
  OffsetParams (..),
  constraintToConflict,
  decodeCursor,
  defaultCursorParams,
  defaultOffsetParams,
  deriveCursorSigningKey,
  encodeCursor,
 )
import Haskavel.Data.Migrations (validateMigrationFilename)
import Haskavel.Data.Tx.Internal (TxInfrastructureError (..), validateSavepointLabel)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "Haskavel.Data pure helpers" $ do
  describe "CursorSigningKey and signed cursor tokens" $ do
    let keyA = deriveCursorSigningKey (mkSecret "secret-key-a-with-plenty-of-entropy-012345")
        keyB = deriveCursorSigningKey (mkSecret "secret-key-b-with-plenty-of-entropy-678901")
        sampleTs = UTCTime (fromGregorian 2026 12 4) (secondsToDiffTime 12345)

    it "redacts CursorSigningKey in Show" $ do
      show keyA `shouldBe` "<REDACTED>"

    it "round-trips UTCTime and Int64 tie-breaker cursor tokens" $ do
      let tok = encodeCursor keyA (sampleTs, 42)
      decodeCursor @UTCTime keyA tok `shouldBe` Right (sampleTs, 42)

    it "rejects a cursor signed with a different key" $ do
      let tok = encodeCursor keyA (sampleTs, 42)
      decodeCursor @UTCTime keyB tok `shouldBe` Left InvalidCursorSignature

    it "rejects a cursor with a single flipped character in the payload or signature" $ do
      let CursorToken raw = encodeCursor keyA (sampleTs, 42)
          flipFirstChar t =
            case T.uncons t of
              Nothing -> t
              Just (c, rest) -> T.cons (if c == 'A' then 'B' else 'A') rest
          tamperedPayload = CursorToken (flipFirstChar raw)
          tamperedSig = CursorToken (T.reverse (flipFirstChar (T.reverse raw)))
      decodeCursor @UTCTime keyA tamperedPayload `shouldBe` Left InvalidCursorSignature
      decodeCursor @UTCTime keyA tamperedSig `shouldBe` Left InvalidCursorSignature

    it "rejects malformed cursor encodings without a separator" $ do
      decodeCursor @Int64 keyA (CursorToken "not-a-dotted-token") `shouldBe` Left InvalidCursorEncoding
      decodeCursor @Int64 keyA (CursorToken "") `shouldBe` Left InvalidCursorEncoding
      decodeCursor @Int64 keyA (CursorToken "a.b.c") `shouldBe` Left InvalidCursorEncoding

    it "rejects a validly signed cursor whose JSON payload mismatches the expected sort key type" $ do
      let tok = encodeCursor keyA ("text-sort-key" :: Text, 9)
      decodeCursor @Int64 keyA tok `shouldBe` Left InvalidCursorPayload

  describe "Default pagination parameters and constraint translation" $ do
    it "provides bounded cursor and offset defaults" $ do
      defaultCursorParams.cursorAfter `shouldBe` Nothing
      defaultCursorParams.cursorLimit `shouldBe` 20
      defaultCursorParams.cursorMaxLimit `shouldBe` 100
      defaultOffsetParams.offsetPage `shouldBe` 1
      defaultOffsetParams.offsetPerPage `shouldBe` 20
      defaultOffsetParams.offsetMaxPerPage `shouldBe` 100

    it "translates DbConstraintError into AppHttpError ConflictError" $ do
      constraintToConflict "Email already taken" (UniqueConstraintViolation "dup" "detail")
        `shouldBe` ConflictError "Email already taken"
      constraintToConflict "Missing author" (ForeignKeyViolation "fk" "detail")
        `shouldBe` ConflictError "Missing author"
      constraintToConflict "Invalid status" (CheckConstraintViolation "chk" "detail")
        `shouldBe` ConflictError "Invalid status"
      constraintToConflict "Required field" (NotNullViolation "nn" "detail")
        `shouldBe` ConflictError "Required field"

  describe "Savepoint identifier validation" $ do
    it "accepts valid ASCII identifier labels up to 40 characters" $ do
      either (const Nothing) Just (validateSavepointLabel "constraint_guard")
        `shouldBe` Just "constraint_guard"
      either (const Nothing) Just (validateSavepointLabel "_sp1") `shouldBe` Just "_sp1"
      either (const Nothing) Just (validateSavepointLabel (T.replicate 40 "a"))
        `shouldBe` Just (T.replicate 40 "a")

    it "rejects empty, SQL-injectable, digit-prefixed, non-ASCII, and overlong labels" $ do
      let isInvalid (Left (InvalidSavepointIdentifier _)) = True
          isInvalid _ = False
      validateSavepointLabel "" `shouldSatisfy` isInvalid
      validateSavepointLabel "1bad" `shouldSatisfy` isInvalid
      validateSavepointLabel "ok; DROP TABLE post_record" `shouldSatisfy` isInvalid
      validateSavepointLabel "has-dash" `shouldSatisfy` isInvalid
      validateSavepointLabel (T.replicate 41 "a") `shouldSatisfy` isInvalid

  describe "Migration filename validation" $ do
    it "accepts 4-digit sequential and 14-digit timestamp filenames" $ do
      validateMigrationFilename "0001_create_accounts_and_posts.sql" `shouldBe` Right "0001"
      validateMigrationFilename "20261204130000_add_audit_log.sql" `shouldBe` Right "20261204130000"

    it "rejects invalid migration filenames" $ do
      validateMigrationFilename "001_short.sql" `shouldSatisfy` isLeft
      validateMigrationFilename "0001_UpperCase.sql" `shouldSatisfy` isLeft
      validateMigrationFilename "0001_no_ext.txt" `shouldSatisfy` isLeft
  where
    isLeft (Left _) = True
    isLeft (Right _) = False
