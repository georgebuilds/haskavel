module Laravel.Services (
  -- * Clock
  Clock (..),
  systemClock,

  -- * Structured Logger
  LogLevel (..),
  LogEntry (..),
  Logger (..),
  stderrJsonLogger,
  noopLogger,
  logInfo,

  -- * Mailer
  MailMessage (..),
  Mailer (..),
  logCaptureMailer,

  -- * Storage
  ObjectKey (..),
  mkObjectKey,
  unObjectKey,
  StorageError (..),
  Storage (..),
  localDiskStorage,
) where

import Control.Exception (IOException, try)
import Control.Monad (when)
import Data.Aeson (Value, (.=))
import Data.Aeson qualified as Aeson
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy.Char8 qualified as BL8
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime, getCurrentTime)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile)
import System.FilePath (takeDirectory, (</>))
import System.IO (hFlush, stderr)

data Clock = Clock
  { nowUtc :: IO UTCTime
  , monotonicNsec :: IO Word64
  }

systemClock :: Clock
systemClock = Clock {nowUtc = getCurrentTime, monotonicNsec = getMonotonicTimeNSec}

data LogLevel
  = LogDebug
  | LogInfo
  | LogWarn
  | LogError
  deriving stock (Eq, Ord, Show)

logLevelText :: LogLevel -> Text
logLevelText level =
  case level of
    LogDebug -> "debug"
    LogInfo -> "info"
    LogWarn -> "warn"
    LogError -> "error"

data LogEntry = LogEntry
  { logTimestamp :: !UTCTime
  , logLevel :: !LogLevel
  , logMessage :: !Text
  , logRequestId :: !(Maybe Text)
  , logFields :: !(Map Text Value)
  }
  deriving stock (Eq, Show)

data Logger = Logger
  { minLogLevel :: !LogLevel
  , writeLog :: LogEntry -> IO ()
  }

stderrJsonLogger :: LogLevel -> Logger
stderrJsonLogger minLevel =
  Logger
    { minLogLevel = minLevel
    , writeLog = \entry ->
        when (entry.logLevel >= minLevel) $ do
          let payload =
                Aeson.object
                  [ "fields" .= entry.logFields
                  , "level" .= logLevelText entry.logLevel
                  , "message" .= entry.logMessage
                  , "requestId" .= entry.logRequestId
                  , "timestamp" .= entry.logTimestamp
                  ]
          BL8.hPutStrLn stderr (Aeson.encode payload)
          hFlush stderr
    }

noopLogger :: Logger
noopLogger =
  Logger
    { minLogLevel = LogError
    , writeLog = \_ -> pure ()
    }

logInfo :: Clock -> Logger -> Text -> Map Text Value -> IO ()
logInfo clock logger msg fields =
  when (LogInfo >= logger.minLogLevel) $ do
    now <- clock.nowUtc
    logger.writeLog
      LogEntry
        { logTimestamp = now
        , logLevel = LogInfo
        , logMessage = msg
        , logRequestId = Nothing
        , logFields = fields
        }

data MailMessage = MailMessage
  { mailTo :: ![Text]
  , mailFrom :: !(Maybe Text)
  , mailSubject :: !Text
  , mailHtmlBody :: !LazyByteString
  , mailTextBody :: !Text
  , mailIdempotencyKey :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

newtype Mailer = Mailer
  { sendMail :: MailMessage -> IO ()
  }

logCaptureMailer :: Clock -> Logger -> Mailer
logCaptureMailer clock logger =
  Mailer
    { sendMail = \msg ->
        logInfo
          clock
          logger
          "mail.captured"
          ( Map.fromList
              [ ("subject", Aeson.toJSON msg.mailSubject)
              , ("to", Aeson.toJSON msg.mailTo)
              ]
          )
    }

newtype ObjectKey = ObjectKey {unObjectKey :: Text}
  deriving stock (Eq, Ord, Show)

unObjectKey :: ObjectKey -> Text
unObjectKey (ObjectKey key) = key

data StorageError
  = ObjectNotFound !ObjectKey
  | InvalidObjectKey !Text
  | StorageLimitExceeded !Int64
  | StorageBackendError !Text
  deriving stock (Eq, Show)

mkObjectKey :: Text -> Either StorageError ObjectKey
mkObjectKey raw
  | T.null stripped = Left (InvalidObjectKey "Object key must not be empty")
  | T.isPrefixOf "/" stripped = Left (InvalidObjectKey "Object key must be relative")
  | any (\seg -> T.null seg || seg == "." || seg == "..") (T.splitOn "/" stripped) =
      Left (InvalidObjectKey ("Unsafe path segment in object key: " <> raw))
  | otherwise = Right (ObjectKey stripped)
  where
    stripped = T.strip raw

data Storage = Storage
  { storagePut :: ObjectKey -> ByteString -> IO (Either StorageError ())
  , storageGet :: ObjectKey -> IO (Either StorageError ByteString)
  , storageDelete :: ObjectKey -> IO (Either StorageError ())
  , storageExists :: ObjectKey -> IO (Either StorageError Bool)
  }

localDiskStorage :: FilePath -> IO Storage
localDiskStorage rootDir = do
  createDirectoryIfMissing True rootDir
  pure
    Storage
      { storagePut = \key content -> do
          let target = resolvePath rootDir key
          res <- try $ do
            createDirectoryIfMissing True (takeDirectory target)
            BS.writeFile target content
          pure (mapIoErr res)
      , storageGet = \key -> do
          let target = resolvePath rootDir key
          exists <- doesFileExist target
          if not exists
            then pure (Left (ObjectNotFound key))
            else mapIoErr <$> try (BS.readFile target)
      , storageDelete = \key -> do
          let target = resolvePath rootDir key
          exists <- doesFileExist target
          if not exists
            then pure (Right ())
            else mapIoErr <$> try (removeFile target)
      , storageExists = \key -> do
          let target = resolvePath rootDir key
          mapIoErr <$> try (doesFileExist target)
      }
  where
    resolvePath base (ObjectKey key) =
      foldl (</>) base (map T.unpack (T.splitOn "/" key))
    mapIoErr :: Either IOException a -> Either StorageError a
    mapIoErr =
      either (Left . StorageBackendError . T.pack . show) Right
