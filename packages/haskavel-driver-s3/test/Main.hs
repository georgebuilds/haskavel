module Main (main) where

import Conduit ((.|))
import Conduit qualified as C
import Control.Monad (unless)
import Crypto.Hash (SHA256 (..), hashWith)
import Data.Aeson (Value (..), eitherDecodeStrict')
import Data.Aeson.KeyMap qualified as KM
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as LBS
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Haskavel.Config (
  AppEnvMode (..),
  ConfigError (..),
  ConfigErrorKind (..),
  configSourceFromList,
 )
import Haskavel.Config.Secret (mkSecret)
import Haskavel.Core.Lifecycle (withResourceScope)
import Haskavel.Driver.S3 (
  S3Config (..),
  buildConnectInfo,
  checkS3BucketReachable,
  newS3Storage,
  normalizeEndpointForSsl,
  parseS3Config,
  parseS3ConfigForMode,
  redactS3SecretsFromText,
  resolveS3ObjectName,
  s3Extension,
  s3ExtensionWithConfig,
  validateS3PathStyle,
 )
import Haskavel.Extension (
  CliCommand (..),
  composeExtensions,
  registryCommands,
  validateExtensionConfigs,
 )
import Haskavel.Services (
  Storage (..),
  StorageError (..),
  StoredObjectMeta (..),
  mkObjectKey,
  runStorageGetStream,
 )
import Network.HTTP.Client.TLS (newTlsManager)
import Network.Minio (
  bucketExists,
  listIncompleteUploads,
  makeBucket,
  mkMinioConn,
  runMinioWith,
 )
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.IO.Silently (capture)
import Test.Hspec (Spec, describe, expectationFailure, hspec, it, shouldBe, shouldSatisfy)

sampleConfig :: S3Config
sampleConfig =
  S3Config
    { s3Endpoint = "http://127.0.0.1:9000"
    , s3Region = "us-east-1"
    , s3Bucket = "haskavel-dev"
    , s3AccessKey = mkSecret "ACCESS-KEY-SECRET-123"
    , s3SecretKey = mkSecret "SUPER-SECRET-VALUE-999"
    , s3UseSsl = False
    , s3PathStyle = True
    , s3KeyPrefix = Just "tenant-a/uploads"
    }

baseEnvList :: [(Text, Text)]
baseEnvList =
  [ ("S3_ENDPOINT", "http://127.0.0.1:9000")
  , ("S3_REGION", "us-east-1")
  , ("S3_BUCKET", "haskavel-dev")
  , ("S3_ACCESS_KEY_ID", "ACCESS-KEY-SECRET-123")
  , ("S3_SECRET_ACCESS_KEY", "SUPER-SECRET-VALUE-999")
  ]

sha256Hex :: ByteString -> Text
sha256Hex bs = TE.decodeUtf8Lenient (convertToBase Base16 (hashWith SHA256 bs))

mkChunkProducer :: [ByteString] -> IO (IO ByteString)
mkChunkProducer chunks = do
  ref <- newIORef chunks
  pure $
    atomicModifyIORef' ref $ \xs ->
      case xs of
        [] -> ([], BS.empty)
        (c : cs) -> (cs, c)

loadLiveMinioConfig :: IO (Maybe S3Config)
loadLiveMinioConfig = do
  mEndpoint <- lookupEnv "S3_TEST_ENDPOINT"
  case mEndpoint of
    Nothing -> pure Nothing
    Just endpoint -> do
      region <- maybe "us-east-1" T.pack <$> lookupEnv "S3_TEST_REGION"
      bucket <- maybe "haskavel-test" T.pack <$> lookupEnv "S3_TEST_BUCKET"
      accessKey <- maybe "minioadmin" T.pack <$> lookupEnv "S3_TEST_ACCESS_KEY"
      secretKey <- maybe "minioadmin" T.pack <$> lookupEnv "S3_TEST_SECRET_KEY"
      let epTxt = T.pack endpoint
          useSsl = "https://" `T.isPrefixOf` T.toLower epTxt
      pure $
        Just
          S3Config
            { s3Endpoint = normalizeEndpointForSsl useSsl epTxt
            , s3Region = region
            , s3Bucket = bucket
            , s3AccessKey = mkSecret accessKey
            , s3SecretKey = mkSecret secretKey
            , s3UseSsl = useSsl
            , s3PathStyle = True
            , s3KeyPrefix = Just "s3-driver-spec"
            }

ensureTestBucket :: S3Config -> IO ()
ensureTestBucket cfg = do
  mgr <- newTlsManager
  conn <- mkMinioConn (buildConnectInfo cfg) mgr
  existsRes <- runMinioWith conn (bucketExists cfg.s3Bucket)
  case existsRes of
    Left err -> fail ("MinIO bucketExists failed: " <> show err)
    Right True -> pure ()
    Right False -> do
      mkRes <- runMinioWith conn (makeBucket cfg.s3Bucket (Just cfg.s3Region))
      case mkRes of
        Left err -> fail ("MinIO makeBucket failed: " <> show err)
        Right () -> pure ()

liveMinioSpec :: S3Config -> Spec
liveMinioSpec cfg = describe "Haskavel.Driver.S3 live MinIO integration (S3-I01..S3-I04, S3-I06)" $ do
  it
    "S3-I01, S3-I02, S3-I04: streams multi-chunk upload with SHA-256, streams download via Wai.StreamingBody, maps ObjectNotFound, and deletes idempotently"
    $ do
      ensureTestBucket cfg
      withResourceScope $ \scope -> do
        storage <- newS3Storage scope cfg
        key <- either (fail . show) pure (mkObjectKey "attachments/live-stream-test.bin")
        let chunks =
              [ BS.replicate 4096 0x41
              , BS.replicate 8192 0x42
              , "hello-haskavel-s3-stream-end"
              ]
            fullPayload = BS.concat chunks
        producer <- mkChunkProducer chunks
        putRes <- storage.storagePutStream key (fromIntegral (BS.length fullPayload) + 64) producer
        case putRes of
          Left err -> expectationFailure ("Expected streaming put to succeed, got: " <> show err)
          Right meta -> do
            meta.storedObjectKey `shouldBe` key
            meta.storedByteSize `shouldBe` fromIntegral (BS.length fullPayload)
            meta.storedSha256Hex `shouldBe` sha256Hex fullPayload

        -- S3-I02: storageExists + streaming download via Wai.StreamingBody + storageGet
        storage.storageExists key >>= (`shouldBe` Right True)
        getStreamRes <-
          runStorageGetStream storage key $ \streamingBody -> do
            bRef <- newIORef mempty
            streamingBody (\b -> modifyIORef' bRef (<> b)) (pure ())
            LBS.toStrict . Builder.toLazyByteString <$> readIORef bRef
        getStreamRes `shouldBe` Right fullPayload
        storage.storageGet key >>= (`shouldBe` Right fullPayload)

        -- S3-I04: missing key -> ObjectNotFound, delete is idempotent
        missingKey <- either (fail . show) pure (mkObjectKey "attachments/definitely-missing.bin")
        storage.storageGet missingKey >>= (`shouldBe` Left (ObjectNotFound missingKey))
        missingStreamRes <- runStorageGetStream storage missingKey (\_ -> pure ())
        missingStreamRes `shouldBe` Left (ObjectNotFound missingKey)
        storage.storageDelete key >>= (`shouldBe` Right ())
        storage.storageDelete key >>= (`shouldBe` Right ())
        storage.storageExists key >>= (`shouldBe` Right False)

  it
    "S3-I03: aborts oversized stream with StorageLimitExceeded, commits zero object, and leaves zero incomplete multipart uploads"
    $ do
      ensureTestBucket cfg
      withResourceScope $ \scope -> do
        storage <- newS3Storage scope cfg
        key <- either (fail . show) pure (mkObjectKey "attachments/oversized-abort.bin")
        -- First chunk fits within maxBytes (forcing multipart upload start), second chunk overflows
        let maxBytes = 60000
            chunks =
              [ BS.replicate 40000 0x58
              , BS.replicate 40000 0x59
              ]
        producer <- mkChunkProducer chunks
        putRes <- storage.storagePutStream key maxBytes producer
        putRes `shouldBe` Left (StorageLimitExceeded maxBytes)
        storage.storageExists key >>= (`shouldBe` Right False)

        -- Query MinIO directly to verify 0 incomplete multipart uploads survive
        mgr <- newTlsManager
        conn <- mkMinioConn (buildConnectInfo cfg) mgr
        let s3ObjName = resolveS3ObjectName cfg key
        uploadsRes <-
          runMinioWith conn $
            C.runConduit (listIncompleteUploads cfg.s3Bucket (Just s3ObjName) False .| C.sinkList)
        case uploadsRes of
          Left err -> expectationFailure ("listIncompleteUploads failed: " <> show err)
          Right uploads -> length uploads `shouldBe` 0

  it
    "S3-I06: storage:s3-check --json exits 0 on live bucket and exits 1 on missing bucket or unreachable port"
    $ do
      ensureTestBucket cfg
      checkReach <- checkS3BucketReachable 10 cfg
      checkReach `shouldBe` Right True

      case composeExtensions [s3ExtensionWithConfig cfg] of
        Left errs -> expectationFailure ("Unexpected extension error: " <> show errs)
        Right reg ->
          case Map.lookup "storage:s3-check" (registryCommands reg) of
            Nothing -> expectationFailure "Expected storage:s3-check command"
            Just cmd -> do
              (outStr, rc) <- capture (cmd.cmdRun ["--json"])
              rc `shouldBe` ExitSuccess
              case eitherDecodeStrict' @Value (TE.encodeUtf8 (T.pack outStr)) of
                Left err -> expectationFailure ("Invalid JSON from storage:s3-check: " <> err)
                Right (Object obj) -> do
                  KM.lookup "schemaVersion" obj `shouldBe` Just (Number 1)
                  KM.lookup "ok" obj `shouldBe` Just (Bool True)
                  KM.lookup "bucketExists" obj `shouldBe` Just (Bool True)
                Right other -> expectationFailure ("Expected JSON object, got: " <> show other)

      -- Missing bucket exits 1
      let missingBucketCfg = cfg {s3Bucket = "haskavel-definitely-nonexistent-bucket-999"}
      case composeExtensions [s3ExtensionWithConfig missingBucketCfg] of
        Left errs -> expectationFailure (show errs)
        Right reg ->
          case Map.lookup "storage:s3-check" (registryCommands reg) of
            Nothing -> expectationFailure "Expected storage:s3-check command"
            Just cmd -> do
              (outStr, rc) <- capture (cmd.cmdRun ["--json"])
              rc `shouldBe` ExitFailure 1
              case eitherDecodeStrict' @Value (TE.encodeUtf8 (T.pack outStr)) of
                Left err -> expectationFailure ("Invalid JSON: " <> err)
                Right (Object obj) -> do
                  KM.lookup "ok" obj `shouldBe` Just (Bool False)
                  KM.lookup "bucketExists" obj `shouldBe` Just (Bool False)
                Right other -> expectationFailure ("Expected JSON object, got: " <> show other)

      -- Unreachable port exits 1
      let unreachableCfg = cfg {s3Endpoint = "http://127.0.0.1:1"}
      case composeExtensions [s3ExtensionWithConfig unreachableCfg] of
        Left errs -> expectationFailure (show errs)
        Right reg ->
          case Map.lookup "storage:s3-check" (registryCommands reg) of
            Nothing -> expectationFailure "Expected storage:s3-check command"
            Just cmd -> do
              (outStr, rc) <- capture (cmd.cmdRun ["--json"])
              rc `shouldBe` ExitFailure 1
              case eitherDecodeStrict' @Value (TE.encodeUtf8 (T.pack outStr)) of
                Left err -> expectationFailure ("Invalid JSON: " <> err)
                Right (Object obj) ->
                  KM.lookup "ok" obj `shouldBe` Just (Bool False)
                Right other -> expectationFailure ("Expected JSON object, got: " <> show other)

main :: IO ()
main = do
  mLiveCfg <- loadLiveMinioConfig
  hspec $ do
    describe "Haskavel.Driver.S3 unit tests (S3-U01..S3-U08)" $ do
      it "S3-U01: accumulates all 5 missing required S3_* keys applicatively" $ do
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
            let secretErrs = filter (\e -> e.errKey `elem` ["S3_ACCESS_KEY_ID", "S3_SECRET_ACCESS_KEY"]) errs
            map (.errRedacted) secretErrs `shouldBe` [True, True]

      it "S3-U02: redacts credentials in Show S3Config and uses constant-time Eq" $ do
        let src = configSourceFromList (baseEnvList <> [("S3_KEY_PREFIX", "/tenant-a/uploads/")])
        case parseS3Config src of
          Left errs -> expectationFailure ("Expected valid S3Config, got: " <> show errs)
          Right cfg -> do
            cfg `shouldBe` sampleConfig
            let diffSecret = cfg {s3SecretKey = mkSecret "OTHER-SECRET"}
            (cfg == diffSecret) `shouldBe` False
            let rendered = show cfg
            rendered `shouldSatisfy` ("<REDACTED>" `isInfixOf`)
            rendered `shouldSatisfy` (not . ("ACCESS-KEY-SECRET-123" `isInfixOf`))
            rendered `shouldSatisfy` (not . ("SUPER-SECRET-VALUE-999" `isInfixOf`))

      it "S3-U03: derives s3UseSsl from https:// vs http:// and honors explicit S3_USE_SSL override" $ do
        let httpsSrc =
              configSourceFromList
                ( ("S3_ENDPOINT", "https://s3.example.com/")
                    : filter ((/= "S3_ENDPOINT") . fst) baseEnvList
                )
        case parseS3Config httpsSrc of
          Left errs -> expectationFailure (show errs)
          Right cfg -> do
            cfg.s3UseSsl `shouldBe` True
            cfg.s3Endpoint `shouldBe` "https://s3.example.com"
            cfg.s3PathStyle `shouldBe` True

        let overrideToHttps = configSourceFromList (baseEnvList <> [("S3_USE_SSL", "true")])
        case parseS3Config overrideToHttps of
          Left errs -> expectationFailure (show errs)
          Right cfg -> do
            cfg.s3UseSsl `shouldBe` True
            cfg.s3Endpoint `shouldBe` "https://127.0.0.1:9000"
            cfg.s3PathStyle `shouldBe` True

        -- M-02: AWS *.amazonaws.com honors S3_PATH_STYLE=false; non-AWS endpoints reject S3_PATH_STYLE=false fast
        let awsSrc =
              configSourceFromList
                ( ("S3_ENDPOINT", "https://s3.amazonaws.com")
                    : ("S3_PATH_STYLE", "false")
                    : filter ((/= "S3_ENDPOINT") . fst) baseEnvList
                )
        case parseS3Config awsSrc of
          Left errs -> expectationFailure (show errs)
          Right cfg -> do
            cfg.s3PathStyle `shouldBe` False
            validateS3PathStyle cfg.s3Endpoint cfg.s3Bucket cfg.s3PathStyle `shouldBe` Right ()

        let nonAwsVirtualSrc = configSourceFromList (baseEnvList <> [("S3_PATH_STYLE", "false")])
        case parseS3Config nonAwsVirtualSrc of
          Right cfg ->
            expectationFailure ("Expected S3_PATH_STYLE=false on non-AWS endpoint to fail, got: " <> show cfg)
          Left errs ->
            [(e.errKey, e.errKind) | e <- errs]
              `shouldSatisfy` (("S3_PATH_STYLE", InvalidEnvValue) `elem`)

        let awsPathStyleSrc =
              configSourceFromList
                ( ("S3_ENDPOINT", "https://s3.amazonaws.com")
                    : ("S3_PATH_STYLE", "true")
                    : filter ((/= "S3_ENDPOINT") . fst) baseEnvList
                )
        case parseS3Config awsPathStyleSrc of
          Right cfg ->
            expectationFailure
              ("Expected S3_PATH_STYLE=true on dot-free AWS endpoint to fail, got: " <> show cfg)
          Left errs ->
            [(e.errKey, e.errKind) | e <- errs]
              `shouldSatisfy` (("S3_PATH_STYLE", InvalidEnvValue) `elem`)

      it "L-07: redactS3SecretsFromText scrubs access key and secret key from wrapped errors" $ do
        let rawErr = "MinIO error using ACCESS-KEY-SECRET-123 and SUPER-SECRET-VALUE-999"
            scrubbed = redactS3SecretsFromText sampleConfig rawErr
        scrubbed `shouldSatisfy` (not . T.isInfixOf "ACCESS-KEY-SECRET-123")
        scrubbed `shouldSatisfy` (not . T.isInfixOf "SUPER-SECRET-VALUE-999")
        scrubbed `shouldBe` "MinIO error using <REDACTED> and <REDACTED>"

      it "S3-U04: rejects http:// and S3_USE_SSL=false in Production unless S3_ALLOW_INSECURE_HTTP=true" $ do
        case parseS3ConfigForMode Production (configSourceFromList baseEnvList) of
          Right _ -> expectationFailure "Expected UnsafeProductionDefault for http:// in Production"
          Left errs ->
            map (.errKind) errs `shouldSatisfy` (UnsafeProductionDefault `elem`)

        let httpsWithFalseSsl =
              configSourceFromList
                ( ("S3_ENDPOINT", "https://s3.example.com")
                    : ("S3_USE_SSL", "false")
                    : filter ((/= "S3_ENDPOINT") . fst) baseEnvList
                )
        case parseS3ConfigForMode Production httpsWithFalseSsl of
          Right _ -> expectationFailure "Expected UnsafeProductionDefault for S3_USE_SSL=false in Production"
          Left errs ->
            [(e.errKey, e.errKind) | e <- errs]
              `shouldSatisfy` (("S3_USE_SSL", UnsafeProductionDefault) `elem`)

        let allowedInsecure =
              configSourceFromList (baseEnvList <> [("S3_ALLOW_INSECURE_HTTP", "true")])
        case parseS3ConfigForMode Production allowedInsecure of
          Left errs -> expectationFailure ("Expected S3_ALLOW_INSECURE_HTTP=true to succeed, got: " <> show errs)
          Right cfg -> cfg.s3UseSsl `shouldBe` False

      it
        "S3-U05: normalizes outer slashes on S3_KEY_PREFIX and rejects .., NUL, control chars, backslashes, and .tmp"
        $ do
          case parseS3Config (configSourceFromList (baseEnvList <> [("S3_KEY_PREFIX", "///app/prod///")])) of
            Left errs -> expectationFailure (show errs)
            Right cfg -> cfg.s3KeyPrefix `shouldBe` Just "app/prod"

          let badPrefixes = ["../escape", "a/../b", "bad\0null", "bad\nctrl", "a\\b", ".tmp/staged"]
          mapM_
            ( \bad ->
                case parseS3Config (configSourceFromList (baseEnvList <> [("S3_KEY_PREFIX", bad)])) of
                  Right cfg -> expectationFailure ("Expected bad prefix " <> show bad <> " to fail, got: " <> show cfg)
                  Left errs ->
                    [(e.errKey, e.errKind) | e <- errs]
                      `shouldSatisfy` (("S3_KEY_PREFIX", InvalidEnvValue) `elem`)
            )
            badPrefixes

      it "S3-U06: resolveS3ObjectName prepends validated prefix without mutating ObjectKey" $ do
        key <- either (fail . show) pure (mkObjectKey "attachments/42/file.png")
        resolveS3ObjectName sampleConfig key `shouldBe` "tenant-a/uploads/attachments/42/file.png"
        resolveS3ObjectName sampleConfig {s3KeyPrefix = Nothing} key `shouldBe` "attachments/42/file.png"

      it
        "S3-U07: s3Extension.extConfig skips validation when STORAGE_DRIVER=local and validates when STORAGE_DRIVER=s3"
        $ do
          case composeExtensions [s3Extension] of
            Left errs -> expectationFailure (show errs)
            Right reg -> do
              validateExtensionConfigs reg (configSourceFromList []) `shouldBe` Right ()
              validateExtensionConfigs reg (configSourceFromList [("STORAGE_DRIVER", "local")])
                `shouldBe` Right ()
              validateExtensionConfigs reg (configSourceFromList [("STORAGE_DRIVER", "s3")])
                `shouldSatisfy` either (not . null) (const False)
              validateExtensionConfigs reg (configSourceFromList (("STORAGE_DRIVER", "s3") : baseEnvList))
                `shouldBe` Right ()

      it "S3-U08: storage:s3-status --json emits canonical schemaVersion 1 JSON with zero secret exposure" $ do
        case composeExtensions [s3ExtensionWithConfig sampleConfig] of
          Left errs -> expectationFailure (show errs)
          Right reg ->
            case Map.lookup "storage:s3-status" (registryCommands reg) of
              Nothing -> expectationFailure "Expected storage:s3-status command"
              Just cmd -> do
                (outStr, rc) <- capture (cmd.cmdRun ["--json"])
                rc `shouldBe` ExitSuccess
                outStr `shouldSatisfy` (not . ("ACCESS-KEY-SECRET-123" `isInfixOf`))
                outStr `shouldSatisfy` (not . ("SUPER-SECRET-VALUE-999" `isInfixOf`))
                case eitherDecodeStrict' @Value (TE.encodeUtf8 (T.pack outStr)) of
                  Left err -> expectationFailure ("Invalid JSON: " <> err)
                  Right (Object obj) -> do
                    KM.lookup "schemaVersion" obj `shouldBe` Just (Number 1)
                    KM.lookup "endpoint" obj `shouldBe` Just (String "http://127.0.0.1:9000")
                    KM.lookup "region" obj `shouldBe` Just (String "us-east-1")
                    KM.lookup "bucket" obj `shouldBe` Just (String "haskavel-dev")
                    KM.lookup "useSsl" obj `shouldBe` Just (Bool False)
                    KM.lookup "pathStyle" obj `shouldBe` Just (Bool True)
                    KM.lookup "keyPrefix" obj `shouldBe` Just (String "tenant-a/uploads")
                  Right other -> expectationFailure ("Expected JSON object, got: " <> show other)

    case mLiveCfg of
      Nothing -> pure ()
      Just liveCfg -> do
        unless (T.null liveCfg.s3Endpoint) (liveMinioSpec liveCfg)
