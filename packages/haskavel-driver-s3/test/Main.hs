module Main (main) where

import Data.List (isInfixOf)
import Data.Map.Strict qualified as Map
import Haskavel.Config (ConfigError (..), ConfigErrorKind (..), configSourceFromList)
import Haskavel.Config.Secret (mkSecret)
import Haskavel.Core.Lifecycle (withResourceScope)
import Haskavel.Driver.S3 (
  S3Config (..),
  newS3Storage,
  parseS3Config,
  s3Extension,
 )
import Haskavel.Extension (
  CliCommand (..),
  composeExtensions,
  registryCommands,
  validateExtensionConfigs,
 )
import Haskavel.Services (Storage (..), StorageError (..), mkObjectKey)
import System.Exit (ExitCode (..))
import Test.Hspec (describe, expectationFailure, hspec, it, shouldBe, shouldSatisfy)

sampleConfig :: S3Config
sampleConfig =
  S3Config
    { s3Endpoint = "http://127.0.0.1:9000"
    , s3Region = "us-east-1"
    , s3Bucket = "haskavel-dev"
    , s3AccessKey = mkSecret "ACCESS-KEY-SECRET-123"
    , s3SecretKey = mkSecret "SUPER-SECRET-VALUE-999"
    }

main :: IO ()
main = hspec $ describe "Haskavel.Driver.S3" $ do
  it "accumulates all missing S3 config keys deterministically" $ do
    case parseS3Config (configSourceFromList []) of
      Right _ -> expectationFailure "Expected Left errors for missing S3 keys"
      Left errs -> do
        map (.errKind) errs `shouldBe` replicate 5 MissingEnvVar
        map (.errKey) errs
          `shouldBe` [ "S3_ENDPOINT"
                     , "S3_REGION"
                     , "S3_BUCKET"
                     , "S3_ACCESS_KEY_ID"
                     , "S3_SECRET_ACCESS_KEY"
                     ]

  it "parses valid S3 config and redacts credentials in Show" $ do
    let src =
          configSourceFromList
            [ ("S3_ENDPOINT", "http://127.0.0.1:9000")
            , ("S3_REGION", "us-east-1")
            , ("S3_BUCKET", "haskavel-dev")
            , ("S3_ACCESS_KEY_ID", "ACCESS-KEY-SECRET-123")
            , ("S3_SECRET_ACCESS_KEY", "SUPER-SECRET-VALUE-999")
            ]
    case parseS3Config src of
      Left errs -> expectationFailure ("Expected valid S3Config, got: " <> show errs)
      Right cfg -> do
        cfg `shouldBe` sampleConfig
        let rendered = show cfg
        rendered `shouldSatisfy` ("<REDACTED>" `isInfixOf`)
        rendered `shouldSatisfy` (not . ("ACCESS-KEY-SECRET-123" `isInfixOf`))
        rendered `shouldSatisfy` (not . ("SUPER-SECRET-VALUE-999" `isInfixOf`))

  it "constructs Storage within ResourceScope without global state" $ do
    withResourceScope $ \scope -> do
      storage <- newS3Storage scope sampleConfig
      case mkObjectKey "uploads/test.txt" of
        Left err -> expectationFailure ("Unexpected key error: " <> show err)
        Right key -> do
          storage.storageExists key >>= (`shouldBe` Right False)
          storage.storageGet key >>= (`shouldBe` Left (ObjectNotFound key))

  it "registers s3Extension and executes storage:s3-status cleanly" $ do
    case composeExtensions [s3Extension sampleConfig] of
      Left errs -> expectationFailure ("Unexpected extension error: " <> show errs)
      Right reg -> do
        validateExtensionConfigs reg (configSourceFromList [])
          `shouldSatisfy` either (not . null) (const False)
        case Map.lookup "storage:s3-status" (registryCommands reg) of
          Nothing -> expectationFailure "Expected storage:s3-status command"
          Just cmd -> do
            rc <- cmd.cmdRun []
            rc `shouldBe` ExitSuccess
