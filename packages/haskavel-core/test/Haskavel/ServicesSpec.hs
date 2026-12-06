module Haskavel.ServicesSpec (spec) where

import Control.Concurrent (newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.Async (AsyncCancelled, async, cancel, waitCatch)
import Control.Concurrent.STM (atomically, modifyTVar', newTVarIO, readTVarIO)
import Control.Exception (IOException, fromException, try)
import Data.Aeson (Value (String))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as LBS
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime)
import Haskavel.Config.Secret (exposeSecret, mkSecret)
import Haskavel.Services (
  Clock (..),
  LogEntry (..),
  LogLevel (..),
  Logger (..),
  MailMessage (..),
  Mailer (..),
  ObjectKey,
  Storage (..),
  StorageError (..),
  StoredObjectMeta (..),
  localDiskStorage,
  logCaptureMailer,
  logInfo,
  logWithClock,
  mkObjectKey,
  runStorageGetStream,
  unObjectKey,
 )
import System.Directory (
  createFileLink,
  doesDirectoryExist,
  doesFileExist,
  listDirectory,
 )
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

fixedTime :: UTCTime
fixedTime = UTCTime (fromGregorian 2026 12 4) (secondsToDiffTime 0)

listTmpParts :: FilePath -> IO [FilePath]
listTmpParts rootDir = do
  let tmpDir = rootDir </> ".tmp"
  exists <- doesDirectoryExist tmpDir
  if exists then listDirectory tmpDir else pure []

spec :: Spec
spec = describe "Haskavel.Services" $ do
  it "supports fake Clock, capturing Logger, and logCaptureMailer" $ do
    capturedLogs <- newTVarIO ([] :: [LogEntry])
    let fakeClock =
          Clock
            { nowUtc = pure fixedTime
            , monotonicNsec = pure 1000
            }
        capturingLogger =
          Logger
            { minLogLevel = LogInfo
            , writeLog = \entry -> atomically (modifyTVar' capturedLogs (<> [entry]))
            }
        mailer = logCaptureMailer capturingLogger
    logWithClock fakeClock capturingLogger LogInfo Nothing "boot.clock" Map.empty
    logInfo capturingLogger Nothing "boot.ready"
    mailer.sendMail
      MailMessage
        { mailTo = ["ada@example.com"]
        , mailFrom = Just "noreply@example.com"
        , mailSubject = "Welcome"
        , mailHtmlBody = "<p>Hello</p>"
        , mailTextBody = "Hello"
        , mailIdempotencyKey = Just "welcome-1"
        }
    entries <- readTVarIO capturedLogs
    map (.logMessage) entries `shouldBe` ["boot.clock", "boot.ready", "mail.captured"]
    case entries of
      (firstEntry : _) -> firstEntry.logTimestamp `shouldBe` fixedTime
      [] -> expectationFailure "Expected captured log entries"

  it
    "ST-04: validates ObjectKey against unsafe paths, NUL bytes, control chars, length, and .tmp prefix"
    $ do
      (unObjectKey <$> mkObjectKey "avatars/42.png") `shouldBe` Right "avatars/42.png"
      mkObjectKey "" `shouldBe` Left (InvalidObjectKey "Object key must not be empty")
      mkObjectKey "/etc/passwd" `shouldBe` Left (InvalidObjectKey "Object key must be relative")
      mkObjectKey "a/../b" `shouldBe` Left (InvalidObjectKey "Unsafe path segment in object key: a/../b")
      mkObjectKey "a//b" `shouldBe` Left (InvalidObjectKey "Unsafe path segment in object key: a//b")
      mkObjectKey "./file.txt"
        `shouldBe` Left (InvalidObjectKey "Unsafe path segment in object key: ./file.txt")
      mkObjectKey "uploads/bad\0name.png"
        `shouldBe` Left (InvalidObjectKey "Object key must not contain NUL bytes")
      mkObjectKey "uploads\\windows.png"
        `shouldBe` Left (InvalidObjectKey "Unsafe backslash in object key: uploads\\windows.png")
      mkObjectKey "uploads/bad\r\nname.png"
        `shouldBe` Left (InvalidObjectKey "Object key must not contain control characters")
      mkObjectKey "uploads/del\x7fname.png"
        `shouldBe` Left (InvalidObjectKey "Object key must not contain control characters")
      mkObjectKey ".tmp/staging.part"
        `shouldBe` Left (InvalidObjectKey "Object key must not use reserved .tmp prefix")
      mkObjectKey (T.replicate 513 "a")
        `shouldBe` Left (InvalidObjectKey "Object key must not exceed 512 characters")

  it "supports an in-memory Storage implementation" $ do
    storeVar <- newTVarIO (Map.empty :: Map.Map ObjectKey ByteString)
    let memStorage =
          Storage
            { storagePut = \k v -> do
                atomically (modifyTVar' storeVar (Map.insert k v))
                pure (Right ())
            , storagePutStream = \k _lim _nextChunk ->
                pure (Left (StorageBackendError ("unused in smoke stub: " <> unObjectKey k)))
            , storageGet = \k -> do
                m <- readTVarIO storeVar
                pure (maybe (Left (ObjectNotFound k)) Right (Map.lookup k m))
            , storageGetStream = \k _consume ->
                pure (Left (ObjectNotFound k))
            , storageDelete = \k -> do
                atomically (modifyTVar' storeVar (Map.delete k))
                pure (Right ())
            , storageExists = \k -> do
                m <- readTVarIO storeVar
                pure (Right (Map.member k m))
            }
    case mkObjectKey "docs/hello.txt" of
      Left err -> expectationFailure ("Unexpected key error: " <> show err)
      Right key -> do
        memStorage.storageExists key >>= (`shouldBe` Right False)
        memStorage.storagePut key "hello" >>= (`shouldBe` Right ())
        memStorage.storageExists key >>= (`shouldBe` Right True)
        memStorage.storageGet key >>= (`shouldBe` Right "hello")
        memStorage.storageDelete key >>= (`shouldBe` Right ())
        memStorage.storageGet key >>= (`shouldBe` Left (ObjectNotFound key))

  it
    "ST-01: localDiskStorage.storagePutStream streams multi-chunk data with SHA-256 and atomic rename"
    $ do
      withSystemTempDirectory "lh-storage-st01" $ \rootDir -> do
        storage <- localDiskStorage rootDir
        key <- either (fail . show) pure (mkObjectKey "attachments/7/streamed.txt")
        chunksRef <- newIORef (["hello ", "streaming ", "world"] :: [ByteString])
        let nextChunk =
              atomicModifyIORef' chunksRef $ \xs ->
                case xs of
                  [] -> ([], BS.empty)
                  (c : cs) -> (cs, c)
        res <- storage.storagePutStream key 1024 nextChunk
        res
          `shouldBe` Right
            StoredObjectMeta
              { storedObjectKey = key
              , storedByteSize = 21
              , storedSha256Hex = "e8dae0d48f17602939549198221e9b273b9dd4a20d5c391e39a165a9c7c5830d"
              }
        storage.storageGet key >>= (`shouldBe` Right "hello streaming world")
        listTmpParts rootDir >>= (`shouldBe` [])

  it
    "ST-02: localDiskStorage.storagePutStream cleans up .part files on limit overflow and cancellation"
    $ do
      withSystemTempDirectory "lh-storage-st02" $ \rootDir -> do
        storage <- localDiskStorage rootDir
        keyOverflow <- either (fail . show) pure (mkObjectKey "attachments/7/too-big.bin")
        chunksRef <- newIORef (["12345678", "90abcdef"] :: [ByteString])
        let nextChunk =
              atomicModifyIORef' chunksRef $ \xs ->
                case xs of
                  [] -> ([], BS.empty)
                  (c : cs) -> (cs, c)
        overRes <- storage.storagePutStream keyOverflow 10 nextChunk
        overRes `shouldBe` Left (StorageLimitExceeded 10)
        storage.storageExists keyOverflow >>= (`shouldBe` Right False)
        listTmpParts rootDir >>= (`shouldBe` [])

        -- Async cancellation mid-stream removes temp file and never creates target
        keyCancel <- either (fail . show) pure (mkObjectKey "attachments/7/cancelled.bin")
        wroteFirst <- newEmptyMVar
        blockForever <- newEmptyMVar
        stepRef <- newIORef (0 :: Int)
        let blockingChunk = do
              step <- atomicModifyIORef' stepRef (\n -> (n + 1, n))
              if step == 0
                then pure "first-chunk"
                else do
                  putMVar wroteFirst ()
                  takeMVar blockForever
        worker <- async (storage.storagePutStream keyCancel 1024 blockingChunk)
        takeMVar wroteFirst
        cancel worker
        outcome <- waitCatch worker
        case outcome of
          Right other -> expectationFailure ("Expected AsyncCancelled, got: " <> show other)
          Left ex ->
            case fromException @AsyncCancelled ex of
              Nothing -> expectationFailure ("Expected AsyncCancelled, got: " <> show ex)
              Just _ -> pure ()
        storage.storageExists keyCancel >>= (`shouldBe` Right False)
        doesFileExist (rootDir </> "attachments" </> "7" </> "cancelled.bin") >>= (`shouldBe` False)
        listTmpParts rootDir >>= (`shouldBe` [])

  it
    "ST-03: localDiskStorage.storageGetStream streams chunks, handles ObjectNotFound, and blocks symlinks"
    $ do
      withSystemTempDirectory "lh-storage-st03-outer" $ \outerDir -> do
        let rootDir = outerDir </> "root"
            outsideFile = outerDir </> "secret.txt"
        BS.writeFile outsideFile "top-secret-outside-root"
        storage <- localDiskStorage rootDir

        -- Multi-chunk streaming (> 64 KiB)
        let payload = BS.replicate (150 * 1024) 0x41
        key <- either (fail . show) pure (mkObjectKey "attachments/9/large.bin")
        storage.storagePut key payload >>= (`shouldBe` Right ())

        chunkCountRef <- newIORef (0 :: Int)
        builderRef <- newIORef mempty
        streamRes <-
          runStorageGetStream storage key $ \streamingBody -> do
            streamingBody
              (\b -> modifyIORef' chunkCountRef (+ 1) >> modifyIORef' builderRef (<> b))
              (pure ())
            LBS.toStrict . Builder.toLazyByteString <$> readIORef builderRef
        streamRes `shouldBe` Right payload
        chunkCount <- readIORef chunkCountRef
        chunkCount `shouldSatisfy` (>= 2)

        -- Missing key returns ObjectNotFound
        missingKey <- either (fail . show) pure (mkObjectKey "attachments/9/missing.bin")
        missingRes <- runStorageGetStream storage missingKey (\_ -> pure ())
        missingRes `shouldBe` Left (ObjectNotFound missingKey)

        -- Escaping symlink is rejected on both storageGet and storageGetStream
        let linkPath = rootDir </> "escaped.txt"
        createFileLink outsideFile linkPath
        escKey <- either (fail . show) pure (mkObjectKey "escaped.txt")
        getEsc <- storage.storageGet escKey
        case getEsc of
          Left (StorageBackendError msg) -> msg `shouldSatisfy` T.isInfixOf "escapes storage root"
          other -> expectationFailure ("Expected symlink escape error, got: " <> show other)
        streamEsc <- runStorageGetStream storage escKey (\_ -> pure ())
        case streamEsc of
          Left (StorageBackendError msg) -> msg `shouldSatisfy` T.isInfixOf "escapes storage root"
          other -> expectationFailure ("Expected symlink escape error on stream, got: " <> show other)

  it "redacts Secret values in Show while allowing explicit exposure" $ do
    let secret = mkSecret ("top-secret-token" :: String)
    show secret `shouldBe` "<REDACTED>"
    exposeSecret secret `shouldBe` "top-secret-token"

  it "L-07: logCaptureMailer rejects header injection and redacts sensitive query params in subject" $ do
    capturedLogs <- newTVarIO ([] :: [LogEntry])
    let capturingLogger =
          Logger
            { minLogLevel = LogInfo
            , writeLog = \entry -> atomically (modifyTVar' capturedLogs (<> [entry]))
            }
        mailer = logCaptureMailer capturingLogger
        poisoned =
          MailMessage
            { mailTo = ["victim@example.test\r\nBcc: evil@example.test"]
            , mailFrom = Just "noreply@example.test"
            , mailSubject = "Hi"
            , mailHtmlBody = "<p>Hi</p>"
            , mailTextBody = "Hi"
            , mailIdempotencyKey = Nothing
            }
    res <- try @IOException (mailer.sendMail poisoned)
    res `shouldSatisfy` (\r -> case r of Left _ -> True; Right _ -> False)
    readTVarIO capturedLogs >>= (`shouldBe` [])

    mailer.sendMail
      MailMessage
        { mailTo = ["ada@example.test"]
        , mailFrom = Just "noreply@example.test"
        , mailSubject = "Reset https://app.example.test/reset?token=secret123&keep=ok"
        , mailHtmlBody = "<p>Reset</p>"
        , mailTextBody = "Reset"
        , mailIdempotencyKey = Just "key?sig=abc"
        }
    entries <- readTVarIO capturedLogs
    case entries of
      [e] -> do
        Map.lookup "subject" e.logFields
          `shouldBe` Just (String "Reset https://app.example.test/reset?token=<REDACTED>&keep=ok")
        Map.lookup "idempotencyKey" e.logFields
          `shouldBe` Just (String "key?sig=<REDACTED>")
      other -> expectationFailure ("Expected 1 log entry, got: " <> show (length other))
