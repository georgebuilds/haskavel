{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

module Haskavel.Services (
  -- * Clock
  Clock (..),
  systemClock,

  -- * Structured Logger
  LogLevel (..),
  LogCorrelation (..),
  emptyLogCorrelation,
  LogEntry (..),
  encodeLogEntryJson,
  Logger (..),
  stderrJsonLogger,
  noopLogger,
  logWithCorrelation,
  logWithLevel,
  logWithClock,
  logDebug,
  logInfo,
  logWarn,
  logError,

  -- * Mailer
  MailMessage (..),
  Mailer (..),
  redactSensitiveQueryParams,
  logCaptureMailer,

  -- * Storage
  ObjectKey,
  mkObjectKey,
  unObjectKey,
  StorageError (..),
  StoredObjectMeta (..),
  Storage (..),
  runStorageGetStream,
  localDiskStorage,
) where

import Control.Exception (
  IOException,
  evaluate,
  mask,
  onException,
  try,
 )
import Control.Monad (when)
import Crypto.Hash (Context, SHA256, hashFinalize, hashInit, hashUpdate)
import Crypto.Random (getRandomBytes)
import Data.Aeson (ToJSON (..), Value, (.=))
import Data.Aeson qualified as Aeson
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.ByteString.Lazy.Char8 qualified as BL8
import Data.Char (isAsciiLower, isAsciiUpper, isDigit, isSpace, ord)
import Data.IORef (atomicModifyIORef', newIORef)
import Data.Int (Int64)
import Data.List (isPrefixOf)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime, getCurrentTime)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.TypeLits (ErrorMessage (..), TypeError)
import Haskavel.Contract (HasContract (..))
import Network.Wai qualified as Wai
import System.Directory (
  canonicalizePath,
  createDirectoryIfMissing,
  doesFileExist,
  doesPathExist,
  pathIsSymbolicLink,
  removeFile,
  renameFile,
 )
import System.FilePath (dropTrailingPathSeparator, splitDirectories, takeDirectory, (</>))
import System.IO (
  IOMode (ReadMode, WriteMode),
  hClose,
  hFlush,
  openBinaryFile,
  stderr,
  withBinaryFile,
 )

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

{- | Cross-boundary correlation fields carried as plain text values.
Keeping corrJobId as Text preserves Haskavel.Services strictly at Layer 0.
-}
data LogCorrelation = LogCorrelation
  { corrRequestId :: !(Maybe Text)
  , corrJobId :: !(Maybe Text)
  , corrTraceId :: !(Maybe Text)
  , corrSpanId :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

emptyLogCorrelation :: LogCorrelation
emptyLogCorrelation =
  LogCorrelation
    { corrRequestId = Nothing
    , corrJobId = Nothing
    , corrTraceId = Nothing
    , corrSpanId = Nothing
    }

data LogEntry = LogEntry
  { logTimestamp :: !UTCTime
  , logLevel :: !LogLevel
  , logMessage :: !Text
  , logRequestId :: !(Maybe Text)
  , logJobId :: !(Maybe Text)
  , logTraceId :: !(Maybe Text)
  , logFields :: !(Map Text Value)
  }
  deriving stock (Eq, Show)

data Logger = Logger
  { minLogLevel :: !LogLevel
  , writeLog :: LogEntry -> IO ()
  }

encodeLogEntryJson :: LogEntry -> LazyByteString
encodeLogEntryJson entry =
  Aeson.encode $
    Aeson.object
      [ "fields" .= entry.logFields
      , "jobId" .= entry.logJobId
      , "level" .= logLevelText entry.logLevel
      , "message" .= entry.logMessage
      , "requestId" .= entry.logRequestId
      , "timestamp" .= entry.logTimestamp
      , "traceId" .= entry.logTraceId
      ]

stderrJsonLogger :: LogLevel -> Logger
stderrJsonLogger minLevel =
  Logger
    { minLogLevel = minLevel
    , writeLog = \entry ->
        when (entry.logLevel >= minLevel) $ do
          BL8.hPutStrLn stderr (encodeLogEntryJson entry)
          hFlush stderr
    }

noopLogger :: Logger
noopLogger =
  Logger
    { minLogLevel = LogError
    , writeLog = \_ -> pure ()
    }

{- | Correlated structured log helper consumed by HTTP middleware, workers, and scheduler.
When @corrSpanId@ is @Just sid@ and @"spanId"@ is not already in @fields@, inserts @("spanId", toJSON sid)@.
-}
logWithCorrelation ::
  Clock ->
  Logger ->
  LogLevel ->
  LogCorrelation ->
  Text ->
  Map Text Value ->
  IO ()
logWithCorrelation clock logger level corr msg fields =
  when (level >= logger.minLogLevel) $ do
    now <- clock.nowUtc
    let enrichedFields =
          case corr.corrSpanId of
            Nothing -> fields
            Just sid -> Map.insertWith (\_new old -> old) "spanId" (Aeson.toJSON sid) fields
    logger.writeLog
      LogEntry
        { logTimestamp = now
        , logLevel = level
        , logMessage = msg
        , logRequestId = corr.corrRequestId
        , logJobId = corr.corrJobId
        , logTraceId = corr.corrTraceId
        , logFields = enrichedFields
        }

logWithClock :: Clock -> Logger -> LogLevel -> Maybe Text -> Text -> Map Text Value -> IO ()
logWithClock clock logger level reqId =
  logWithCorrelation clock logger level (emptyLogCorrelation {corrRequestId = reqId})

logWithLevel :: Logger -> LogLevel -> Maybe Text -> Text -> Map Text Value -> IO ()
logWithLevel = logWithClock systemClock

logDebug :: Logger -> Maybe Text -> Text -> IO ()
logDebug logger reqId msg = logWithLevel logger LogDebug reqId msg Map.empty

logInfo :: Logger -> Maybe Text -> Text -> IO ()
logInfo logger reqId msg = logWithLevel logger LogInfo reqId msg Map.empty

logWarn :: Logger -> Maybe Text -> Text -> IO ()
logWarn logger reqId msg = logWithLevel logger LogWarn reqId msg Map.empty

logError :: Logger -> Maybe Text -> Text -> IO ()
logError logger reqId msg = logWithLevel logger LogError reqId msg Map.empty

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

sensitiveMailQueryKeys :: Set.Set Text
sensitiveMailQueryKeys =
  Set.fromList ["token", "signature", "sig", "code", "secret", "key", "reset", "verify"]

{- | Redacts sensitive query parameter values (token, signature, sig, code,
secret, key, reset, verify; case-insensitive) to @\<REDACTED\>@ for structured logs.
-}
redactSensitiveQueryParams :: Text -> Text
redactSensitiveQueryParams input = go True input
  where
    isParamBoundaryChar c = c == '?' || c == '&'
    isValueTerminator c =
      c == '&' || c == '#' || isSpace c || c == '"' || c == '\'' || c == ')' || c == '>' || c == ';'
    isKeyChar c =
      isAsciiLower c || isAsciiUpper c || isDigit c || c == '_' || c == '-'

    go :: Bool -> Text -> Text
    go atBoundary txt
      | T.null txt = T.empty
      | atBoundary =
          let (keyPart, afterKey) = T.span isKeyChar txt
           in case T.uncons afterKey of
                Just ('=', afterEq)
                  | not (T.null keyPart) && Set.member (T.toLower keyPart) sensitiveMailQueryKeys ->
                      let (_, remainder) = T.break isValueTerminator afterEq
                       in keyPart <> "=<REDACTED>" <> go False remainder
                _ -> stepOne txt
      | otherwise = stepOne txt

    stepOne txt =
      case T.uncons txt of
        Nothing -> T.empty
        Just (c, rest) -> T.cons c (go (isParamBoundaryChar c) rest)

hasMailHeaderControlChar :: Text -> Bool
hasMailHeaderControlChar =
  T.any (\c -> c == '\r' || c == '\n' || c == '\0' || ord c < 0x20 || ord c == 0x7f)

validateLogCaptureHeaders :: MailMessage -> IO ()
validateLogCaptureHeaders msg = do
  when (null msg.mailTo) $
    ioError (userError "MailMessage must specify at least one recipient")
  when (any (\t -> T.null (T.strip t) || hasMailHeaderControlChar t) msg.mailTo) $
    ioError (userError "MailMessage To header contains blank address or forbidden control characters")
  case msg.mailFrom of
    Just f
      | hasMailHeaderControlChar f ->
          ioError (userError "MailMessage From header contains forbidden control characters")
    _ -> pure ()
  when (T.null (T.strip msg.mailSubject) || hasMailHeaderControlChar msg.mailSubject) $
    ioError (userError "MailMessage Subject header is blank or contains forbidden control characters")
  case msg.mailIdempotencyKey of
    Just k
      | hasMailHeaderControlChar k ->
          ioError (userError "MailMessage Idempotency-Key header contains forbidden control characters")
    _ -> pure ()

logCaptureMailer :: Logger -> Mailer
logCaptureMailer logger =
  Mailer
    { sendMail = \msg -> do
        validateLogCaptureHeaders msg
        logWithLevel
          logger
          LogInfo
          Nothing
          "mail.captured"
          ( Map.fromList
              [ ("from", Aeson.toJSON msg.mailFrom)
              , ("htmlBytes", Aeson.toJSON (LBS.length msg.mailHtmlBody))
              , ("idempotencyKey", Aeson.toJSON (fmap redactSensitiveQueryParams msg.mailIdempotencyKey))
              , ("subject", Aeson.toJSON (redactSensitiveQueryParams msg.mailSubject))
              , ("textBytes", Aeson.toJSON (BS.length (TE.encodeUtf8 msg.mailTextBody)))
              , ("to", Aeson.toJSON msg.mailTo)
              ]
          )
    }

-- | Opaque validated storage key rejecting "..", leading "/", control characters, and NUL bytes.
newtype ObjectKey = ObjectKey {unObjectKey :: Text}
  deriving stock (Eq, Ord, Show)

-- | Compile-time guard: internal storage keys must not serialize into Inertia props or JSON DTOs.
instance
  TypeError
    ( 'Text "ObjectKey values cannot be serialized via ToJSON."
        ':$$: 'Text "Expose a public downloadUrl in AttachmentDto instead of internal storage keys."
    ) =>
  ToJSON ObjectKey
  where
  toJSON = error "unreachable: ToJSON ObjectKey is rejected at compile time"

instance
  {-# OVERLAPPING #-}
  TypeError
    ( 'Text
        "ObjectKey values cannot be used in a Haskavel contract (`HasContract ObjectKey` is forbidden)."
        ':$$: 'Text "Expose a public downloadUrl in AttachmentDto instead of internal storage keys."
    ) =>
  HasContract ObjectKey
  where
  contract = error "unreachable: HasContract ObjectKey is rejected at compile time"

unObjectKey :: ObjectKey -> Text
unObjectKey (ObjectKey key) = key

data StorageError
  = ObjectNotFound !ObjectKey
  | InvalidObjectKey !Text
  | StorageLimitExceeded !Int64
  | StorageBackendError !Text
  deriving stock (Eq, Show)

data StoredObjectMeta = StoredObjectMeta
  { storedObjectKey :: !ObjectKey
  , storedByteSize :: !Int64
  , storedSha256Hex :: !Text
  }
  deriving stock (Eq, Show)

mkObjectKey :: Text -> Either StorageError ObjectKey
mkObjectKey raw
  | T.any (== '\0') raw = Left (InvalidObjectKey "Object key must not contain NUL bytes")
  | T.any isControlChar raw = Left (InvalidObjectKey "Object key must not contain control characters")
  | T.null stripped = Left (InvalidObjectKey "Object key must not be empty")
  | T.length stripped > 512 = Left (InvalidObjectKey "Object key must not exceed 512 characters")
  | T.isPrefixOf "/" stripped = Left (InvalidObjectKey "Object key must be relative")
  | T.any (== '\\') stripped = Left (InvalidObjectKey ("Unsafe backslash in object key: " <> raw))
  | any (\seg -> T.null seg || seg == "." || seg == "..") segments =
      Left (InvalidObjectKey ("Unsafe path segment in object key: " <> raw))
  | isReservedTmpPrefix segments =
      Left (InvalidObjectKey "Object key must not use reserved .tmp prefix")
  | otherwise = Right (ObjectKey stripped)
  where
    stripped = T.strip raw
    segments = T.splitOn "/" stripped
    isControlChar c = let code = ord c in code < 0x20 || code == 0x7f
    isReservedTmpPrefix (".tmp" : _) = True
    isReservedTmpPrefix _ = False

data Storage = Storage
  { storagePut :: ObjectKey -> ByteString -> IO (Either StorageError ())
  , storagePutStream :: ObjectKey -> Int64 -> IO ByteString -> IO (Either StorageError StoredObjectMeta)
  , storageGet :: ObjectKey -> IO (Either StorageError ByteString)
  , storageGetStream :: forall a. ObjectKey -> (Wai.StreamingBody -> IO a) -> IO (Either StorageError a)
  , storageDelete :: ObjectKey -> IO (Either StorageError ())
  , storageExists :: ObjectKey -> IO (Either StorageError Bool)
  }

-- | Helper to invoke the rank-2 storageGetStream field cleanly under NoFieldSelectors.
runStorageGetStream ::
  Storage -> ObjectKey -> (Wai.StreamingBody -> IO a) -> IO (Either StorageError a)
runStorageGetStream Storage {storageGetStream = fn} = fn

localDiskStorage :: FilePath -> IO Storage
localDiskStorage rootDir = do
  createDirectoryIfMissing True rootDir
  canonRoot <- canonicalizePath rootDir
  let rootDirs = splitDirectories (dropTrailingPathSeparator canonRoot)
      isWithinRootStrict canonTarget =
        let targetDirs = splitDirectories (dropTrailingPathSeparator canonTarget)
         in rootDirs `isPrefixOf` targetDirs && length targetDirs > length rootDirs
      isWithinRootOrSelf canonDir =
        let dirParts = splitDirectories (dropTrailingPathSeparator canonDir)
         in rootDirs `isPrefixOf` dirParts

      resolvePath (ObjectKey key) =
        foldl (</>) canonRoot (map T.unpack (T.splitOn "/" key))

      mapIoErr :: Either IOException a -> Either StorageError a
      mapIoErr =
        either (Left . StorageBackendError . T.pack . show) Right

      ignoringIoErrors :: IO () -> IO ()
      ignoringIoErrors act = do
        _ <- try @IOException act
        pure ()

      checkReadableTarget key = do
        let target = resolvePath key
        linkRes <- try @IOException (doesPathExist target)
        case linkRes of
          Left ioErr -> pure (Left (StorageBackendError (T.pack (show ioErr))))
          Right False -> do
            -- Also check if target is a dangling symlink pointing outside root
            symRes <- try @IOException (pathIsSymbolicLink target)
            case symRes of
              Right True -> pure (Left (StorageBackendError "Resolved storage path escapes storage root"))
              _ -> pure (Left (ObjectNotFound key))
          Right True -> do
            fileExistsRes <- try @IOException (doesFileExist target)
            case fileExistsRes of
              Left ioErr -> pure (Left (StorageBackendError (T.pack (show ioErr))))
              Right False -> pure (Left (ObjectNotFound key))
              Right True -> do
                canonRes <- try @IOException (canonicalizePath target)
                case canonRes of
                  Left ioErr -> pure (Left (StorageBackendError (T.pack (show ioErr))))
                  Right canonTarget ->
                    if isWithinRootStrict canonTarget
                      then pure (Right canonTarget)
                      else pure (Left (StorageBackendError "Resolved storage path escapes storage root"))

      putStreamImpl key maxBytes nextChunk
        | maxBytes <= 0 = pure (Left (StorageLimitExceeded 0))
        | otherwise = do
            let target = resolvePath key
                tmpDir = canonRoot </> ".tmp"
            ioRes <- try @IOException $ do
              createDirectoryIfMissing True tmpDir
              randBytes <- getRandomBytes 16 :: IO ByteString
              let tmpHex = T.unpack (TE.decodeUtf8Lenient (convertToBase Base16 randBytes))
                  tmpPath = tmpDir </> (tmpHex <> ".part")
              mask $ \restore -> do
                handle <- openBinaryFile tmpPath WriteMode
                let cleanupOpen = do
                      ignoringIoErrors (hClose handle)
                      ignoringIoErrors (removeFile tmpPath)
                    streamLoop :: Int64 -> Context SHA256 -> IO (Either StorageError StoredObjectMeta)
                    streamLoop !totalBytes !hashCtx = do
                      chunk <- restore nextChunk
                      if BS.null chunk
                        then do
                          hFlush handle
                          hClose handle
                          let targetDir = takeDirectory target
                          createDirectoryIfMissing True targetDir
                          canonTargetDir <- canonicalizePath targetDir
                          targetIsSymlink <-
                            either (const False) id <$> try @IOException (pathIsSymbolicLink target)
                          if not (isWithinRootOrSelf canonTargetDir) || targetIsSymlink
                            then do
                              ignoringIoErrors (removeFile tmpPath)
                              pure (Left (StorageBackendError "Resolved storage path escapes storage root"))
                            else do
                              renameFile tmpPath target
                              let digest = hashFinalize hashCtx
                                  hexText = TE.decodeUtf8Lenient (convertToBase Base16 digest)
                              pure
                                ( Right
                                    StoredObjectMeta
                                      { storedObjectKey = key
                                      , storedByteSize = totalBytes
                                      , storedSha256Hex = hexText
                                      }
                                )
                        else
                          let !nextTotal = totalBytes + fromIntegral (BS.length chunk)
                           in if nextTotal > maxBytes
                                then do
                                  cleanupOpen
                                  pure (Left (StorageLimitExceeded maxBytes))
                                else do
                                  BS.hPut handle chunk
                                  let !nextCtx = hashUpdate hashCtx chunk
                                  streamLoop nextTotal nextCtx
                streamLoop 0 hashInit `onException` cleanupOpen
            case ioRes of
              Left ioErr -> pure (Left (StorageBackendError (T.pack (show ioErr))))
              Right result -> pure result

  pure
    Storage
      { storagePut = \key content -> do
          sentRef <- newIORef False
          let singleChunk =
                atomicModifyIORef' sentRef $ \sent ->
                  if sent then (True, BS.empty) else (True, content)
              limit = max 1 (fromIntegral (BS.length content))
          res <- putStreamImpl key limit singleChunk
          pure (const () <$> res)
      , storagePutStream = putStreamImpl
      , storageGet = \key -> do
          checked <- checkReadableTarget key
          case checked of
            Left err -> pure (Left err)
            Right canonTarget -> mapIoErr <$> try (BS.readFile canonTarget >>= evaluate)
      , storageGetStream = \key consume -> do
          checked <- checkReadableTarget key
          case checked of
            Left err -> pure (Left err)
            Right canonTarget -> do
              let streamingBody :: Wai.StreamingBody
                  streamingBody sendChunk flush =
                    withBinaryFile canonTarget ReadMode $ \h ->
                      let loop = do
                            chunk <- BS.hGetSome h 65536
                            if BS.null chunk
                              then flush
                              else do
                                sendChunk (Builder.byteString chunk)
                                flush
                                loop
                       in loop
              Right <$> consume streamingBody
      , storageDelete = \key -> do
          let target = resolvePath key
          existsRes <- try @IOException (doesFileExist target)
          case existsRes of
            Left ioErr -> pure (Left (StorageBackendError (T.pack (show ioErr))))
            Right False -> pure (Right ())
            Right True -> do
              canonRes <- try @IOException (canonicalizePath target)
              case canonRes of
                Left ioErr -> pure (Left (StorageBackendError (T.pack (show ioErr))))
                Right canonTarget
                  | not (isWithinRootStrict canonTarget) ->
                      pure (Left (StorageBackendError "Resolved storage path escapes storage root"))
                  | otherwise -> mapIoErr <$> try (removeFile target)
      , storageExists = \key -> do
          checked <- checkReadableTarget key
          case checked of
            Left (ObjectNotFound _) -> pure (Right False)
            Left err -> pure (Left err)
            Right _ -> pure (Right True)
      }
