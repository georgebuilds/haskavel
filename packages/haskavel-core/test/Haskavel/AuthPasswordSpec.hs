module Haskavel.AuthPasswordSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (mapConcurrently)
import Data.Either (isLeft, isRight)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.Text qualified as T
import Database.Persist (PersistValue (..), fromPersistValue, toPersistValue)
import Haskavel.Auth.Password (
  Argon2Params (..),
  LegacyPasswordVerifier (..),
  PasswordHasher (..),
  emptyPasswordHash,
  hashPasswordWithParams,
  mkLegacyPasswordHash,
  needsRehash,
  newPasswordHasher,
  newPasswordHasherWithLegacy,
  parsePhc,
  productionArgon2Params,
  testArgon2Params,
  validateProductionArgon2Params,
  verifyPasswordPure,
 )
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "Haskavel.Auth.Password (AU-01, S2.1-02, S2.1-04)" $ do
  it "verifies a stored password hash written with crypton 2.3.3" $ do
    let stored =
          fromPersistValue
            ( PersistText
                "$argon2id$v=19$m=19456,t=2,p=1$TNhX4xylw7Iv524aryNjcg$zwSn7hNluOATw4MJ2QAlSupmUddMVrea7pmAWkzYElI"
            )
    case stored of
      Left err -> expectationFailure ("Unexpected PersistField error: " <> T.unpack err)
      Right h -> do
        verifyPasswordPure "correct-horse-battery-staple" h `shouldBe` True
        verifyPasswordPure "wrong-password" h `shouldBe` False
        needsRehash productionArgon2Params h `shouldBe` False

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

  it
    "verifies legacy hashes via LegacyPasswordVerifier inside BoundedRunner and transparently upgrades on rehash"
    $ do
      -- mkLegacyPasswordHash rejects empty and Argon2id PHC strings
      mkLegacyPasswordHash "" `shouldSatisfy` isLeft
      mkLegacyPasswordHash "$argon2id$v=19$m=1024,t=1,p=1$c2FsdHNhbHQ$ZGlnZXN0" `shouldSatisfy` isLeft
      legacyHash <- either (fail . show) pure (mkLegacyPasswordHash "$2y$10$legacy-marker:my-old-pass")
      show legacyHash `shouldBe` "<REDACTED:PasswordHash>"

      -- Without a legacy hook, legacy hashes fail cleanly while still flagging needsRehash
      plainHasher <- newPasswordHasher 2 testArgon2Params
      plainHasher.verifyPassword "my-old-pass" legacyHash >>= (`shouldBe` False)
      plainHasher.verifyPasswordOrDummy "my-old-pass" (Just legacyHash) >>= (`shouldBe` False)
      plainHasher.checkNeedsRehash legacyHash `shouldBe` True

      -- Track invocation count and peak concurrency inside BoundedRunner (limit = 1)
      callCountRef <- newIORef (0 :: Int)
      activeRef <- newIORef (0 :: Int)
      maxActiveRef <- newIORef (0 :: Int)
      let legacyHook =
            LegacyPasswordVerifier
              { verifyLegacyPassword = \plain storedRaw -> do
                  _ <- atomicModifyIORef' callCountRef (\n -> (n + 1, ()))
                  cur <- atomicModifyIORef' activeRef (\n -> (n + 1, n + 1))
                  _ <- atomicModifyIORef' maxActiveRef (\m -> (max m cur, ()))
                  threadDelay 5000
                  _ <- atomicModifyIORef' activeRef (\n -> (n - 1, ()))
                  pure (storedRaw == "$2y$10$legacy-marker:" <> plain)
              }

      hasher <- newPasswordHasherWithLegacy 1 testArgon2Params (Just legacyHook)

      -- Empty hash and Nothing never invoke the legacy verifier
      hasher.verifyPassword "my-old-pass" emptyPasswordHash >>= (`shouldBe` False)
      hasher.verifyPasswordOrDummy "my-old-pass" (Just emptyPasswordHash) >>= (`shouldBe` False)
      hasher.verifyPasswordOrDummy "my-old-pass" Nothing >>= (`shouldBe` False)
      readIORef callCountRef >>= (`shouldBe` 0)

      -- Matching and non-matching legacy verifications work through both entry points
      hasher.verifyPassword "my-old-pass" legacyHash >>= (`shouldBe` True)
      hasher.verifyPassword "wrong-pass" legacyHash >>= (`shouldBe` False)
      hasher.verifyPasswordOrDummy "my-old-pass" (Just legacyHash) >>= (`shouldBe` True)
      hasher.verifyPasswordOrDummy "wrong-pass" (Just legacyHash) >>= (`shouldBe` False)
      readIORef callCountRef >>= (`shouldBe` 4)

      -- Concurrent legacy verifications are serialized by BoundedRunner (maxConcurrency = 1)
      concurrentRes <-
        mapConcurrently
          (\_ -> hasher.verifyPasswordOrDummy "my-old-pass" (Just legacyHash))
          [1 :: Int .. 4]
      concurrentRes `shouldBe` [True, True, True, True]
      readIORef maxActiveRef >>= (`shouldBe` 1)

      -- Transparent login rehash workflow: checkNeedsRehash -> hashPassword -> Argon2id without legacy hook
      hasher.checkNeedsRehash legacyHash `shouldBe` True
      upgradedHash <- either (fail . show) pure =<< hasher.hashPassword "my-old-pass"
      hasher.checkNeedsRehash upgradedHash `shouldBe` False
      callsBeforeArgon2 <- readIORef callCountRef
      hasher.verifyPasswordOrDummy "my-old-pass" (Just upgradedHash) >>= (`shouldBe` True)
      hasher.verifyPasswordOrDummy "wrong-pass" (Just upgradedHash) >>= (`shouldBe` False)
      readIORef callCountRef >>= (`shouldBe` callsBeforeArgon2)
