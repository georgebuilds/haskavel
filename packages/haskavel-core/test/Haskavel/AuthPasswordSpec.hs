module Haskavel.AuthPasswordSpec (spec) where

import Control.Concurrent.Async (mapConcurrently)
import Data.Either (isLeft, isRight)
import Data.Text qualified as T
import Database.Persist (PersistValue (..), fromPersistValue, toPersistValue)
import Haskavel.Auth.Password (
  Argon2Params (..),
  PasswordHasher (..),
  emptyPasswordHash,
  hashPasswordWithParams,
  needsRehash,
  newPasswordHasher,
  parsePhc,
  productionArgon2Params,
  testArgon2Params,
  validateProductionArgon2Params,
  verifyPasswordPure,
 )
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "Haskavel.Auth.Password (AU-01, S2.1-02, S2.1-04)" $ do
  it "AU-01: hashes and verifies Argon2id v19 PHC strings, detects rehash, and redacts Show" $ do
    -- Verify default production parameters match OWASP Argon2id baseline
    productionArgon2Params.memoryKiB `shouldBe` 19456
    productionArgon2Params.iterations `shouldBe` 2
    productionArgon2Params.parallelism `shouldBe` 1
    productionArgon2Params.hashLengthBytes `shouldBe` 32
    productionArgon2Params.saltLengthBytes `shouldBe` 16
    validateProductionArgon2Params productionArgon2Params `shouldBe` Right ()

    -- Production validator rejects weak parameters
    validateProductionArgon2Params testArgon2Params `shouldSatisfy` isLeft
    validateProductionArgon2Params (productionArgon2Params {memoryKiB = 1024}) `shouldSatisfy` isLeft
    validateProductionArgon2Params (productionArgon2Params {iterations = 1}) `shouldSatisfy` isLeft
    validateProductionArgon2Params (productionArgon2Params {parallelism = 0}) `shouldSatisfy` isLeft

    -- Real Argon2id hash with production params
    prodRes <- hashPasswordWithParams productionArgon2Params "correct-horse-battery-staple"
    case prodRes of
      Left err -> expectationFailure ("Expected Argon2id hash, got: " <> show err)
      Right h -> do
        show h `shouldBe` "<REDACTED:PasswordHash>"
        case toPersistValue h of
          PersistText phcTxt -> do
            phcTxt `shouldSatisfy` T.isPrefixOf "$argon2id$v=19$m=19456,t=2,p=1$"
            -- Unpadded base64 requirement on salt and digest segments
            case T.splitOn "$" phcTxt of
              ["", "argon2id", "v=19", _, saltSeg, digestSeg] -> do
                saltSeg `shouldSatisfy` (not . T.isInfixOf "=")
                digestSeg `shouldSatisfy` (not . T.isInfixOf "=")
              _ -> expectationFailure ("Unexpected PHC segment count: " <> T.unpack phcTxt)
          other -> expectationFailure ("Expected PersistText, got: " <> show other)
        verifyPasswordPure "correct-horse-battery-staple" h `shouldBe` True
        verifyPasswordPure "wrong-password" h `shouldBe` False
        verifyPasswordPure "correct-horse-battery-staple" emptyPasswordHash `shouldBe` False
        needsRehash productionArgon2Params h `shouldBe` False
        needsRehash (productionArgon2Params {iterations = 3}) h `shouldBe` True

        -- Tampered PHC digest fails verification cleanly
        case toPersistValue h of
          PersistText phcTxt ->
            let tamperedTxt = T.dropEnd 1 phcTxt <> (if T.isSuffixOf "A" phcTxt then "B" else "A")
             in case fromPersistValue (PersistText tamperedTxt) of
                  Right tamperedHash -> verifyPasswordPure "correct-horse-battery-staple" tamperedHash `shouldBe` False
                  Left err -> expectationFailure ("Unexpected PersistField error: " <> T.unpack err)
          _ -> expectationFailure "Expected PersistText"

        -- Parsed PHC round-trips parameters
        case parsePhc h of
          Just (parsedParams, _, _) -> parsedParams `shouldBe` productionArgon2Params
          Nothing -> expectationFailure "Expected parsePhc to succeed"

  it "gates concurrent hashing and dummy verification via BoundedRunner" $ do
    hasher <- newPasswordHasher 2 testArgon2Params
    results <-
      mapConcurrently (\i -> hasher.hashPassword ("password-number-" <> T.pack (show i))) [1 :: Int .. 6]
    all isRight results `shouldBe` True
    case results of
      (Right h1 : _) -> do
        hasher.verifyPassword "password-number-1" h1 >>= (`shouldBe` True)
        hasher.verifyPasswordOrDummy "password-number-1" (Just h1) >>= (`shouldBe` True)
        hasher.verifyPasswordOrDummy "wrong" (Just h1) >>= (`shouldBe` False)
        hasher.verifyPasswordOrDummy "anything" Nothing >>= (`shouldBe` False)
        hasher.verifyPasswordOrDummy "anything" (Just emptyPasswordHash) >>= (`shouldBe` False)
        hasher.checkNeedsRehash h1 `shouldBe` False
        needsRehash productionArgon2Params h1 `shouldBe` True
      _ -> expectationFailure "Expected non-empty hash results"
