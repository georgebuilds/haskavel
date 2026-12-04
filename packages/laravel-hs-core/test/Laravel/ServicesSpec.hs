module Laravel.ServicesSpec (spec) where

import Control.Concurrent.STM (atomically, modifyTVar', newTVarIO, readTVarIO)
import Data.ByteString (ByteString)
import Data.Map.Strict qualified as Map
import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime)
import Laravel.Config.Secret (exposeSecret, mkSecret)
import Laravel.Services (
  Clock (..),
  LogEntry (..),
  LogLevel (..),
  Logger (..),
  MailMessage (..),
  Mailer (..),
  ObjectKey,
  Storage (..),
  StorageError (..),
  logCaptureMailer,
  logInfo,
  logWithClock,
  mkObjectKey,
  unObjectKey,
 )
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

fixedTime :: UTCTime
fixedTime = UTCTime (fromGregorian 2026 12 4) (secondsToDiffTime 0)

spec :: Spec
spec = describe "Laravel.Services" $ do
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

  it "validates ObjectKey against unsafe paths and NUL bytes" $ do
    (unObjectKey <$> mkObjectKey "avatars/42.png") `shouldBe` Right "avatars/42.png"
    mkObjectKey "" `shouldBe` Left (InvalidObjectKey "Object key must not be empty")
    mkObjectKey "/etc/passwd" `shouldBe` Left (InvalidObjectKey "Object key must be relative")
    mkObjectKey "a/../b" `shouldBe` Left (InvalidObjectKey "Unsafe path segment in object key: a/../b")
    mkObjectKey "a//b" `shouldBe` Left (InvalidObjectKey "Unsafe path segment in object key: a//b")
    mkObjectKey "./file.txt"
      `shouldBe` Left (InvalidObjectKey "Unsafe path segment in object key: ./file.txt")
    mkObjectKey "uploads/bad\0name.png"
      `shouldBe` Left (InvalidObjectKey "Object key must not contain NUL bytes")

  it "supports an in-memory Storage implementation" $ do
    storeVar <- newTVarIO (Map.empty :: Map.Map ObjectKey ByteString)
    let memStorage =
          Storage
            { storagePut = \k v -> do
                atomically (modifyTVar' storeVar (Map.insert k v))
                pure (Right ())
            , storageGet = \k -> do
                m <- readTVarIO storeVar
                pure (maybe (Left (ObjectNotFound k)) Right (Map.lookup k m))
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

  it "redacts Secret values in Show while allowing explicit exposure" $ do
    let secret = mkSecret ("top-secret-token" :: String)
    show secret `shouldBe` "<REDACTED>"
    exposeSecret secret `shouldBe` "top-secret-token"
