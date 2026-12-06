module Haskavel.Config (
  AppEnvMode (..),
  AppMode,
  DbDialect (..),
  detectDatabaseDialect,
  mkSqliteDatabaseUrl,
  sqliteFilePathFromUrl,
  ConfigSourceKind (..),
  ConfigSource (..),
  emptyConfigSource,
  configSourceFromList,
  configSourceFromMap,
  lookupConfigText,
  ConfigErrorKind (..),
  ConfigError (..),
  EnvReader (..),
  runEnvReader,
  reqText,
  optText,
  defText,
  reqInt,
  defInt,
  defPositiveInt,
  defSeconds,
  defBytes,
  defBool,
  reqSecretBytes,
  reqDatabaseUrl,
  loadConfigSource,
  parseDotEnv,
  ServerConfig (..),
  PoolConfig (..),
  SessionDriver (..),
  AuthConfig (..),
  defaultAuthConfig,
  MailDriverMode (..),
  MailConfig (..),
  defaultMailConfig,
  QueueConfig (..),
  defaultQueueConfig,
  ScheduleConfig (..),
  defaultScheduleConfig,
  CacheDriverMode (..),
  CacheConfig (..),
  defaultCacheConfig,
  RateLimitDriverMode (..),
  RateLimitConfig (..),
  defaultRateLimitConfig,
  ObservabilityConfig (..),
  defaultObservabilityConfig,
  slugifyServiceName,
  CoreConfig (..),
  ConfigFingerprint (..),
  defaultCoreConfig,
  decodeCoreConfig,
  loadCoreConfig,
  loadCoreConfigOrExit,
  computeConfigFingerprint,
  renderConfigErrors,
  renderRedactedSummary,
) where

import Control.DeepSeq (force)
import Control.Exception (IOException, evaluate, try)
import Crypto.Hash (SHA256 (..), hashWith)
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.Char (isAsciiLower, isDigit, isHexDigit, isSpace, ord)
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Data.Time (NominalDiffTime)
import Data.Word (Word32)
import Haskavel.Config.Secret (
  DatabaseUrl,
  DbDialect (..),
  Secret,
  detectDatabaseDialect,
  exposeDatabaseUrl,
  exposeSecret,
  isMemorySqliteTarget,
  mkDatabaseUrl,
  mkSecret,
  mkSqliteDatabaseUrl,
  redactDatabaseUrl,
  sqliteFilePathFromUrl,
 )
import Haskavel.Services (LogLevel (..))
import System.Directory (doesFileExist)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (ExitFailure), exitWith)
import System.IO (hFlush, stderr)
import Text.Read (readMaybe)

data AppEnvMode
  = Development
  | Test
  | Production
  deriving stock (Eq, Ord, Show)

type AppMode = AppEnvMode

data ConfigSourceKind
  = SourceProcessEnv
  | SourceDotEnv !FilePath
  | SourceDefault
  deriving stock (Eq, Show)

newtype ConfigSource = ConfigSource
  { lookupConfigKey :: Text -> Maybe (ConfigSourceKind, Text)
  }

emptyConfigSource :: ConfigSource
emptyConfigSource = configSourceFromMap Map.empty

configSourceFromList :: [(Text, Text)] -> ConfigSource
configSourceFromList = configSourceFromMap . Map.fromList

configSourceFromMap :: Map Text Text -> ConfigSource
configSourceFromMap envMap =
  ConfigSource
    { lookupConfigKey = \key -> (SourceProcessEnv,) <$> Map.lookup key envMap
    }

data ConfigErrorKind
  = MissingEnvVar
  | InvalidEnvValue
  | UnsafeProductionDefault
  | ExtensionConfigError
  | DotEnvParseError
  deriving stock (Eq, Show)

{- | Structured field error. Raw values for secret keys are omitted so diagnostics
printed to stderr do not expose credentials.
-}
data ConfigError = ConfigError
  { errKind :: !ConfigErrorKind
  , errKey :: !Text
  , errSource :: !ConfigSourceKind
  , errExpected :: !Text
  , errMessage :: !Text
  , errRedacted :: !Bool
  }
  deriving stock (Eq, Show)

{- | Applicative validation reader: combines independent field checks and
accumulates every ConfigError instead of stopping on the first failure.
-}
newtype EnvReader a = EnvReader
  { unEnvReader :: ConfigSource -> Either [ConfigError] a
  }

instance Functor EnvReader where
  fmap f (EnvReader run) = EnvReader (fmap f . run)

instance Applicative EnvReader where
  pure a = EnvReader (\_ -> Right a)
  EnvReader rf <*> EnvReader ra =
    EnvReader $ \src ->
      case (rf src, ra src) of
        (Right f, Right a) -> Right (f a)
        (Left e1, Left e2) -> Left (e1 <> e2)
        (Left e1, Right _) -> Left e1
        (Right _, Left e2) -> Left e2

runEnvReader :: ConfigSource -> EnvReader a -> Either [ConfigError] a
runEnvReader src reader = reader.unEnvReader src

lookupConfigText :: Text -> ConfigSource -> Either ConfigError Text
lookupConfigText key src =
  case src.lookupConfigKey key of
    Nothing ->
      Left
        ConfigError
          { errKind = MissingEnvVar
          , errKey = key
          , errSource = SourceProcessEnv
          , errExpected = "non-blank text"
          , errMessage = "Missing required environment variable"
          , errRedacted = False
          }
    Just (kind, raw) ->
      let trimmed = T.strip raw
       in if T.null trimmed
            then
              Left
                ConfigError
                  { errKind = InvalidEnvValue
                  , errKey = key
                  , errSource = kind
                  , errExpected = "non-blank text"
                  , errMessage = "Value must not be blank"
                  , errRedacted = False
                  }
            else Right trimmed

mkErr :: ConfigErrorKind -> Text -> ConfigSourceKind -> Text -> Text -> Bool -> [ConfigError]
mkErr kind key srcKind expected msg redacted =
  [ ConfigError
      { errKind = kind
      , errKey = key
      , errSource = srcKind
      , errExpected = expected
      , errMessage = msg
      , errRedacted = redacted
      }
  ]

reqText :: Text -> EnvReader Text
reqText key = EnvReader $ \src ->
  case lookupConfigText key src of
    Left err -> Left [err]
    Right val -> Right val

optText :: Text -> EnvReader (Maybe Text)
optText key = EnvReader $ \src ->
  case src.lookupConfigKey key of
    Nothing -> Right Nothing
    Just (_, raw) ->
      let trimmed = T.strip raw
       in if T.null trimmed then Right Nothing else Right (Just trimmed)

defText :: Text -> Text -> EnvReader Text
defText key fallback = EnvReader $ \src ->
  case src.lookupConfigKey key of
    Nothing -> Right fallback
    Just (kind, raw) ->
      let trimmed = T.strip raw
       in if T.null trimmed
            then Left (mkErr InvalidEnvValue key kind "non-blank text" "Value must not be blank" False)
            else Right trimmed

reqInt :: Text -> EnvReader Int
reqInt key = EnvReader $ \src ->
  case src.lookupConfigKey key of
    Nothing ->
      Left
        ( mkErr
            MissingEnvVar
            key
            SourceProcessEnv
            "integer"
            "Missing required integer environment variable"
            False
        )
    Just (kind, raw) ->
      parseIntField key kind raw

defInt :: Text -> Int -> EnvReader Int
defInt key fallback = EnvReader $ \src ->
  case src.lookupConfigKey key of
    Nothing -> Right fallback
    Just (kind, raw) ->
      parseIntField key kind raw

defPositiveInt :: Text -> Int -> EnvReader Int
defPositiveInt key fallback = EnvReader $ \src ->
  case src.lookupConfigKey key of
    Nothing -> Right fallback
    Just (kind, raw) ->
      case parseIntField key kind raw of
        Left errs -> Left errs
        Right n
          | n > 0 -> Right n
          | otherwise ->
              Left
                ( mkErr
                    InvalidEnvValue
                    key
                    kind
                    "positive integer (> 0)"
                    ("Expected positive integer, got " <> T.pack (show n))
                    False
                )

readBoundedIntegral :: forall a. (Bounded a, Integral a) => Text -> Maybe a
readBoundedIntegral raw = do
  n <- readMaybe @Integer (T.unpack (T.strip raw))
  let lo = toInteger (minBound @a)
      hi = toInteger (maxBound @a)
  if n >= lo && n <= hi
    then Just (fromIntegral n)
    else Nothing

parseIntField :: Text -> ConfigSourceKind -> Text -> Either [ConfigError] Int
parseIntField key kind raw =
  let trimmed = T.strip raw
   in case readBoundedIntegral @Int trimmed of
        Just n -> Right n
        Nothing ->
          Left
            ( mkErr
                InvalidEnvValue
                key
                kind
                "integer"
                ("Could not parse integer from " <> T.pack (show trimmed))
                False
            )

defSeconds :: Text -> NominalDiffTime -> EnvReader NominalDiffTime
defSeconds key fallback = EnvReader $ \src ->
  case src.lookupConfigKey key of
    Nothing -> Right fallback
    Just (kind, raw) ->
      parsePositiveSeconds key kind raw

parsePositiveSeconds :: Text -> ConfigSourceKind -> Text -> Either [ConfigError] NominalDiffTime
parsePositiveSeconds key kind raw =
  let trimmed = T.strip raw
   in case readMaybe @Double (T.unpack trimmed) of
        Just d | not (isNaN d) && not (isInfinite d) && d > 0 -> Right (realToFrac d)
        _ ->
          Left
            ( mkErr
                InvalidEnvValue
                key
                kind
                "positive seconds (> 0)"
                ("Expected positive number of seconds, got " <> T.pack (show trimmed))
                False
            )

defBytes :: Text -> Int64 -> EnvReader Int64
defBytes key fallback = EnvReader $ \src ->
  case src.lookupConfigKey key of
    Nothing -> Right fallback
    Just (kind, raw) ->
      let trimmed = T.strip raw
       in case readBoundedIntegral @Int64 trimmed of
            Just n | n > 0 -> Right n
            _ ->
              Left
                ( mkErr
                    InvalidEnvValue
                    key
                    kind
                    "positive byte count (> 0)"
                    ("Expected positive byte count, got " <> T.pack (show trimmed))
                    False
                )

defBool :: Text -> Bool -> EnvReader Bool
defBool key fallback = EnvReader $ \src ->
  case src.lookupConfigKey key of
    Nothing -> Right fallback
    Just (kind, raw) ->
      parseBoolField key kind raw

parseBoolField :: Text -> ConfigSourceKind -> Text -> Either [ConfigError] Bool
parseBoolField key kind raw =
  case T.toLower (T.strip raw) of
    "true" -> Right True
    "1" -> Right True
    "yes" -> Right True
    "false" -> Right False
    "0" -> Right False
    "no" -> Right False
    other ->
      Left
        ( mkErr
            InvalidEnvValue
            key
            kind
            "true | false | 1 | 0 | yes | no"
            ("Invalid boolean value: " <> T.pack (show other))
            False
        )

reqSecretBytes :: Text -> EnvReader (Secret ByteString)
reqSecretBytes key = EnvReader $ \src ->
  case src.lookupConfigKey key of
    Nothing ->
      Left (mkErr MissingEnvVar key SourceProcessEnv "non-empty secret" "Missing required secret" True)
    Just (kind, raw) ->
      let bs = TE.encodeUtf8 raw
       in if BS.null (TE.encodeUtf8 (T.strip raw))
            then
              Left
                ( mkErr
                    InvalidEnvValue
                    key
                    kind
                    "non-empty secret"
                    "Secret value must not be empty"
                    True
                )
            else Right (mkSecret bs)

reqDatabaseUrl :: Text -> EnvReader DatabaseUrl
reqDatabaseUrl key = EnvReader $ \src ->
  case src.lookupConfigKey key of
    Nothing ->
      Left
        ( mkErr
            MissingEnvVar
            key
            SourceProcessEnv
            "PostgreSQL URI or libpq connection string"
            "Missing required database URL"
            True
        )
    Just (kind, raw) ->
      validateDatabaseUrlValue key kind raw

validateDatabaseUrlValue :: Text -> ConfigSourceKind -> Text -> Either [ConfigError] DatabaseUrl
validateDatabaseUrlValue key kind raw =
  let trimmed = T.strip raw
   in if T.null trimmed
        then
          Left
            ( mkErr
                InvalidEnvValue
                key
                kind
                "PostgreSQL URI or libpq connection string"
                "Database URL must not be empty"
                True
            )
        else
          if isPlausiblePostgresConn trimmed
            then Right (mkDatabaseUrl (TE.encodeUtf8 trimmed))
            else
              Left
                ( mkErr
                    InvalidEnvValue
                    key
                    kind
                    "postgresql://... URI or libpq key=value connection string"
                    "Invalid PostgreSQL connection string format (value redacted)"
                    True
                )

isPlausiblePostgresConn :: Text -> Bool
isPlausiblePostgresConn txt =
  "postgresql://" `T.isPrefixOf` txt
    || "postgres://" `T.isPrefixOf` txt
    || "=" `T.isInfixOf` txt

isSqliteScheme :: Text -> Bool
isSqliteScheme txt = "sqlite:" `T.isPrefixOf` T.toLower (T.strip txt)

{- | Load live process environment merged over an optional .env file.
Live process variables always take precedence over .env values (including
explicit empty strings in the live environment).
-}
loadConfigSource :: Maybe FilePath -> IO (Either [ConfigError] ConfigSource)
loadConfigSource mExplicitPath = do
  rawEnv <- getEnvironment
  let liveMap = Map.fromList [(T.pack k, T.pack v) | (k, v) <- rawEnv]
      (envPath, isRequired) =
        case mExplicitPath of
          Just path -> (path, True)
          Nothing ->
            case Map.lookup "HASKAVEL_ENV_FILE" liveMap of
              Just rawPath | not (T.null (T.strip rawPath)) -> (T.unpack (T.strip rawPath), True)
              _ -> (".env", False)
  exists <- doesFileExist envPath
  if not exists
    then
      if isRequired
        then
          pure $
            Left
              ( mkErr
                  DotEnvParseError
                  "HASKAVEL_ENV_FILE"
                  (SourceDotEnv envPath)
                  "existing readable .env file"
                  ("Specified environment file does not exist: " <> T.pack envPath)
                  False
              )
        else pure (Right (mkMergedConfigSource liveMap Nothing))
    else do
      readResult <- try @IOException (BS.readFile envPath)
      case readResult of
        Left ioErr ->
          pure $
            Left
              ( mkErr
                  DotEnvParseError
                  "HASKAVEL_ENV_FILE"
                  (SourceDotEnv envPath)
                  "readable UTF-8 .env file"
                  ("Failed to read environment file: " <> T.pack (show ioErr))
                  False
              )
        Right bytes ->
          case TE.decodeUtf8' bytes of
            Left utf8Err ->
              pure $
                Left
                  ( mkErr
                      DotEnvParseError
                      "HASKAVEL_ENV_FILE"
                      (SourceDotEnv envPath)
                      "valid UTF-8 .env file"
                      ("Invalid UTF-8 in environment file: " <> T.pack (show utf8Err))
                      False
                  )
            Right content ->
              case parseDotEnv envPath content of
                Left errs -> pure (Left errs)
                Right dotMap -> do
                  forcedDotMap <- evaluate (force dotMap)
                  pure (Right (mkMergedConfigSource liveMap (Just (envPath, forcedDotMap))))

mkMergedConfigSource :: Map Text Text -> Maybe (FilePath, Map Text Text) -> ConfigSource
mkMergedConfigSource liveMap mDotEnv =
  ConfigSource
    { lookupConfigKey = \key ->
        case Map.lookup key liveMap of
          Just val -> Just (SourceProcessEnv, val)
          Nothing ->
            case mDotEnv of
              Nothing -> Nothing
              Just (path, dotMap) -> (SourceDotEnv path,) <$> Map.lookup key dotMap
    }

-- | Parse a .env file into a key/value map, accumulating all syntax errors.
parseDotEnv :: FilePath -> Text -> Either [ConfigError] (Map Text Text)
parseDotEnv path content =
  let numberedLines = zip [1 :: Int ..] (map stripCR (T.lines content))
      results = map (parseDotEnvLine path) numberedLines
      errs = [e | Left e <- results]
      pairs = [kv | Right (Just kv) <- results]
   in if null errs
        then Right (Map.fromList pairs)
        else Left errs
  where
    stripCR line =
      case T.unsnoc line of
        Just (prefix, '\r') -> prefix
        _ -> line

parseDotEnvLine :: FilePath -> (Int, Text) -> Either ConfigError (Maybe (Text, Text))
parseDotEnvLine path (lineNum, rawLine) =
  let trimmedStart = T.dropWhile isHorizontalSpace rawLine
   in if T.null trimmedStart || "#" `T.isPrefixOf` trimmedStart
        then Right Nothing
        else do
          let withoutExport = stripExportPrefix trimmedStart
          case T.breakOn "=" withoutExport of
            (_, rest)
              | T.null rest ->
                  Left (lineErr "KEY=VALUE assignment" "Missing '=' separator")
            (rawKey, eqAndVal) -> do
              let key = T.strip rawKey
                  rawVal = T.drop 1 eqAndVal
              if T.null key || T.any isSpace key
                then Left (lineErr "valid environment variable name" ("Invalid key name: " <> T.pack (show key)))
                else do
                  val <- parseDotEnvValue path lineNum key rawVal
                  Right (Just (key, val))
  where
    lineErr expected msg =
      ConfigError
        { errKind = DotEnvParseError
        , errKey = T.pack path <> ":" <> T.pack (show lineNum)
        , errSource = SourceDotEnv path
        , errExpected = expected
        , errMessage = msg
        , errRedacted = False
        }

stripExportPrefix :: Text -> Text
stripExportPrefix txt =
  case T.stripPrefix "export" txt of
    Just rest
      | Just (c, _) <- T.uncons rest
      , isHorizontalSpace c ->
          T.dropWhile isHorizontalSpace rest
    _ -> txt

isHorizontalSpace :: Char -> Bool
isHorizontalSpace c = c == ' ' || c == '\t'

parseDotEnvValue :: FilePath -> Int -> Text -> Text -> Either ConfigError Text
parseDotEnvValue path lineNum key rawVal =
  let leadingTrimmed = T.dropWhile isHorizontalSpace rawVal
   in case T.uncons leadingTrimmed of
        Nothing -> Right ""
        Just ('\'', rest) -> parseSingleQuoted rest
        Just ('"', rest) -> parseDoubleQuoted rest
        Just _ -> Right (T.strip (stripUnquotedComment leadingTrimmed))
  where
    valErr msg =
      ConfigError
        { errKind = DotEnvParseError
        , errKey = key
        , errSource = SourceDotEnv path
        , errExpected = "valid .env value on line " <> T.pack (show lineNum)
        , errMessage = msg
        , errRedacted = False
        }

    parseSingleQuoted txt =
      case T.breakOn "'" txt of
        (_, afterQuote)
          | T.null afterQuote -> Left (valErr "Unclosed single-quoted string")
        (inner, afterQuote) ->
          let trailing = T.dropWhile isHorizontalSpace (T.drop 1 afterQuote)
           in if T.null trailing || "#" `T.isPrefixOf` trailing
                then Right inner
                else Left (valErr "Unexpected characters after closing single quote")

    parseDoubleQuoted = go []
      where
        go acc txt =
          case T.uncons txt of
            Nothing -> Left (valErr "Unclosed double-quoted string")
            Just ('"', rest) ->
              let trailing = T.dropWhile isHorizontalSpace rest
               in if T.null trailing || "#" `T.isPrefixOf` trailing
                    then Right (T.pack (reverse acc))
                    else Left (valErr "Unexpected characters after closing double quote")
            Just ('\\', rest) ->
              case T.uncons rest of
                Nothing -> Left (valErr "Unclosed escape sequence in double-quoted string")
                Just ('n', more) -> go ('\n' : acc) more
                Just ('r', more) -> go ('\r' : acc) more
                Just ('t', more) -> go ('\t' : acc) more
                Just ('"', more) -> go ('"' : acc) more
                Just ('\\', more) -> go ('\\' : acc) more
                Just (other, more) -> go (other : acc) more
            Just (c, rest) -> go (c : acc) rest

    stripUnquotedComment txt = T.takeWhile (/= '#') txt

data ServerConfig = ServerConfig
  { host :: !Text
  , port :: !Int
  , requestTimeout :: !NominalDiffTime
  , maxRequestBodyBytes :: !Int64
  , gracefulShutdownTimeout :: !NominalDiffTime
  , trustProxyHeaders :: !Bool
  , trustedProxyCidrs :: ![Text]
  }
  deriving stock (Eq, Show)

data PoolConfig = PoolConfig
  { maxConnections :: !Int
  , idleSeconds :: !NominalDiffTime
  , stripeCount :: !(Maybe Int)
  }
  deriving stock (Eq, Show)

data SessionDriver
  = SessionDriverPostgres
  | SessionDriverMemory
  | SessionDriverExternal !Text
  deriving stock (Eq, Show)

data AuthConfig = AuthConfig
  { sessionDriver :: !SessionDriver
  , sessionIdleTimeout :: !NominalDiffTime
  , sessionAbsoluteLifetime :: !NominalDiffTime
  , sessionTouchInterval :: !NominalDiffTime
  , argon2MemoryKiB :: !Word32
  , argon2Iterations :: !Word32
  , argon2Parallelism :: !Word32
  , hashConcurrency :: !Int
  , loginMaxAttempts :: !Int
  , loginIpMaxAttempts :: !Int
  , loginWindowSeconds :: !NominalDiffTime
  , verifyTokenTtl :: !NominalDiffTime
  , resetTokenTtl :: !NominalDiffTime
  }
  deriving stock (Eq, Show)

defaultAuthConfig :: AppEnvMode -> AuthConfig
defaultAuthConfig mode =
  AuthConfig
    { sessionDriver = if mode == Test then SessionDriverMemory else SessionDriverPostgres
    , sessionIdleTimeout = 7200
    , sessionAbsoluteLifetime = 604800
    , sessionTouchInterval = 60
    , argon2MemoryKiB = if mode == Test then 1024 else 19456
    , argon2Iterations = if mode == Test then 1 else 2
    , argon2Parallelism = 1
    , hashConcurrency = 2
    , loginMaxAttempts = 5
    , loginIpMaxAttempts = 25
    , loginWindowSeconds = 900
    , verifyTokenTtl = 3600
    , resetTokenTtl = 3600
    }

data MailDriverMode
  = MailLog
  | MailCaptureDir !FilePath
  | MailExternal !Text
  deriving stock (Eq, Show)

data MailConfig = MailConfig
  { mailDriver :: !MailDriverMode
  , mailFromAddress :: !Text
  , mailFromName :: !Text
  , mailCaptureDir :: !FilePath
  }
  deriving stock (Eq, Show)

defaultMailCaptureDir :: FilePath
defaultMailCaptureDir = "storage/mail-capture"

defaultMailFromAddress :: Text
defaultMailFromAddress = "noreply@example.test"

defaultMailConfig :: AppEnvMode -> MailConfig
defaultMailConfig mode =
  MailConfig
    { mailDriver =
        case mode of
          Development -> MailCaptureDir defaultMailCaptureDir
          Test -> MailLog
          Production -> MailLog
    , mailFromAddress = defaultMailFromAddress
    , mailFromName = "Haskavel"
    , mailCaptureDir = defaultMailCaptureDir
    }

data QueueConfig = QueueConfig
  { queueWorkersEnabled :: !Bool
  , queueNames :: ![Text]
  , queueWorkerConcurrency :: !Int
  , queuePollIntervalMs :: !Int
  , queueLeaseSeconds :: !NominalDiffTime
  , queueHeartbeatSeconds :: !NominalDiffTime
  , queueDefaultMaxAttempts :: !Int
  , queueDefaultTimeoutSeconds :: !NominalDiffTime
  , queueBackoffBaseSeconds :: !NominalDiffTime
  , queueBackoffMaxSeconds :: !NominalDiffTime
  , queueDrainTimeoutSeconds :: !NominalDiffTime
  }
  deriving stock (Eq, Show)

defaultQueueConfig :: QueueConfig
defaultQueueConfig =
  QueueConfig
    { queueWorkersEnabled = False
    , queueNames = ["default", "mail"]
    , queueWorkerConcurrency = 4
    , queuePollIntervalMs = 500
    , queueLeaseSeconds = 60
    , queueHeartbeatSeconds = 20
    , queueDefaultMaxAttempts = 5
    , queueDefaultTimeoutSeconds = 60
    , queueBackoffBaseSeconds = 2
    , queueBackoffMaxSeconds = 300
    , queueDrainTimeoutSeconds = 25
    }

data ScheduleConfig = ScheduleConfig
  { schedulerDistributedLocks :: !Bool
  , schedulerTickSeconds :: !NominalDiffTime
  , schedulerLeaseSeconds :: !NominalDiffTime
  }
  deriving stock (Eq, Show)

defaultScheduleConfig :: AppEnvMode -> DbDialect -> ScheduleConfig
defaultScheduleConfig mode dialect =
  ScheduleConfig
    { schedulerDistributedLocks = mode == Production && dialect == DbPostgres
    , schedulerTickSeconds = 15
    , schedulerLeaseSeconds = 120
    }

data CacheDriverMode
  = CacheDriverMemory
  | CacheDriverPostgres
  | CacheDriverExternal !Text
  deriving stock (Eq, Show)

data CacheConfig = CacheConfig
  { cacheDriver :: !CacheDriverMode
  , cacheDefaultTtlSeconds :: !NominalDiffTime
  }
  deriving stock (Eq, Show)

defaultCacheConfig :: AppEnvMode -> CacheConfig
defaultCacheConfig mode =
  CacheConfig
    { cacheDriver = if mode == Production then CacheDriverPostgres else CacheDriverMemory
    , cacheDefaultTtlSeconds = 300
    }

data RateLimitDriverMode
  = RateLimitDriverMemory
  | RateLimitDriverPostgres
  | RateLimitDriverExternal !Text
  deriving stock (Eq, Show)

data RateLimitConfig = RateLimitConfig
  { rateLimitDriver :: !RateLimitDriverMode
  , apiMaxRequests :: !Int
  , apiWindowSeconds :: !NominalDiffTime
  , webMaxRequests :: !Int
  , webWindowSeconds :: !NominalDiffTime
  , rateLimitFailClosed :: !Bool
  }
  deriving stock (Eq, Show)

defaultRateLimitConfig :: AppEnvMode -> RateLimitConfig
defaultRateLimitConfig mode =
  RateLimitConfig
    { rateLimitDriver = if mode == Production then RateLimitDriverPostgres else RateLimitDriverMemory
    , apiMaxRequests = 60
    , apiWindowSeconds = 60
    , webMaxRequests = 120
    , webWindowSeconds = 60
    , rateLimitFailClosed = False
    }

data ObservabilityConfig = ObservabilityConfig
  { obsServiceName :: !Text
  , obsRequestLogs :: !Bool
  , obsTracingEnabled :: !Bool
  , obsReadinessTimeoutMs :: !Int
  , obsExposeDebugErrors :: !Bool
  }
  deriving stock (Eq, Show)

slugifyServiceName :: Text -> Text
slugifyServiceName raw =
  let lower = T.toLower (T.strip raw)
      mapped =
        T.map
          (\c -> if isAsciiLower c || isDigit c || c == '.' || c == '_' || c == '-' then c else '-')
          lower
      collapsed = T.intercalate "-" (filter (not . T.null) (T.splitOn "-" mapped))
      trimmed = T.take 64 (T.dropWhileEnd (== '-') (T.dropWhile (== '-') collapsed))
   in if T.null trimmed then "haskavel" else trimmed

defaultObservabilityConfig :: AppEnvMode -> Text -> ObservabilityConfig
defaultObservabilityConfig mode appNameVal =
  ObservabilityConfig
    { obsServiceName = slugifyServiceName appNameVal
    , obsRequestLogs = True
    , obsTracingEnabled = True
    , obsReadinessTimeoutMs = 1500
    , obsExposeDebugErrors = mode /= Production
    }

data CoreConfig = CoreConfig
  { appEnv :: !AppEnvMode
  , appName :: !Text
  , appBaseUrl :: !Text
  , server :: !ServerConfig
  , dbDialect :: !DbDialect
  , databaseUrl :: !DatabaseUrl
  , dbBusyTimeoutMs :: !Int
  , allowSqliteInProduction :: !Bool
  , sessionSecret :: !(Secret ByteString)
  , assetVersion :: !Text
  , pool :: !PoolConfig
  , logLevel :: !LogLevel
  , auth :: !AuthConfig
  , mail :: !MailConfig
  , queue :: !QueueConfig
  , schedule :: !ScheduleConfig
  , cache :: !CacheConfig
  , rateLimit :: !RateLimitConfig
  , allowLocalStateInProduction :: !Bool
  , observability :: !ObservabilityConfig
  }
  deriving stock (Show)

newtype ConfigFingerprint = ConfigFingerprint {unConfigFingerprint :: ByteString}
  deriving stock (Eq, Ord, Show)

defaultDevDatabaseUrl :: ByteString
defaultDevDatabaseUrl = "postgresql://postgres:postgres@127.0.0.1:5432/haskavel_dev"

defaultDevSessionSecret :: ByteString
defaultDevSessionSecret = "haskavel-dev-only-session-secret-0123456789abcdef"

knownPlaceholderSecrets :: [ByteString]
knownPlaceholderSecrets =
  [ defaultDevSessionSecret
  , "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"
  , "9f86d081884c7d659a2feaa0c55ad015a3bf4f1b2b0b822cd15d6c15b0f00a08"
  , "development-placeholder-secret"
  , "changeme"
  , "secret"
  ]

defaultCoreConfig :: CoreConfig
defaultCoreConfig =
  CoreConfig
    { appEnv = Development
    , appName = "Haskavel"
    , appBaseUrl = "http://127.0.0.1:3000"
    , server =
        ServerConfig
          { host = "127.0.0.1"
          , port = 3000
          , requestTimeout = 30
          , maxRequestBodyBytes = 1048576
          , gracefulShutdownTimeout = 15
          , trustProxyHeaders = False
          , trustedProxyCidrs = []
          }
    , dbDialect = DbPostgres
    , databaseUrl = mkDatabaseUrl defaultDevDatabaseUrl
    , dbBusyTimeoutMs = 5000
    , allowSqliteInProduction = False
    , sessionSecret = mkSecret defaultDevSessionSecret
    , assetVersion = "dev"
    , pool =
        PoolConfig
          { maxConnections = 4
          , idleSeconds = 30
          , stripeCount = Nothing
          }
    , logLevel = LogDebug
    , auth = defaultAuthConfig Development
    , mail = defaultMailConfig Development
    , queue = defaultQueueConfig
    , schedule = defaultScheduleConfig Development DbPostgres
    , cache = defaultCacheConfig Development
    , rateLimit = defaultRateLimitConfig Development
    , allowLocalStateInProduction = False
    , observability = defaultObservabilityConfig Development "Haskavel"
    }

decodeCoreConfig :: EnvReader CoreConfig
decodeCoreConfig = EnvReader $ \src ->
  let appEnvResult = decodeAppEnv src
      effectiveMode = either (const Development) id appEnvResult
      restResult = runEnvReader src (decodeCoreFields effectiveMode)
   in case (appEnvResult, restResult) of
        (Right _, Right cfg) -> Right cfg
        (Left e1, Left e2) -> Left (e1 <> e2)
        (Left e1, Right _) -> Left e1
        (Right _, Left e2) -> Left e2

decodeAppEnv :: ConfigSource -> Either [ConfigError] AppEnvMode
decodeAppEnv src =
  case src.lookupConfigKey "APP_ENV" of
    Nothing -> Right Development
    Just (kind, raw) ->
      case T.toLower (T.strip raw) of
        "development" -> Right Development
        "test" -> Right Test
        "production" -> Right Production
        other ->
          Left
            ( mkErr
                InvalidEnvValue
                "APP_ENV"
                kind
                "development | test | production"
                ("Unknown APP_ENV value: " <> T.pack (show other))
                False
            )

decodeCoreFields :: AppEnvMode -> EnvReader CoreConfig
decodeCoreFields mode = EnvReader $ \src ->
  let effectiveDialect = inferDialectForDefaults src
      appNameRes = runEnvReader src (defText "APP_NAME" "Haskavel")
      effectiveAppName = either (const "Haskavel") id appNameRes
      allowLocalRes = runEnvReader src (defBool "ALLOW_LOCAL_STATE_IN_PRODUCTION" False)
      effectiveAllowLocal = either (const False) id allowLocalRes
      buildCore
        name
        baseUrl
        srv
        (dialect, dbUrl, busyMs, allowSqliteProd)
        sessSec
        assetVer
        poolCfg
        lvl
        authCfg
        mailCfg
        queueCfg
        schedCfg
        cacheCfg
        rlCfg
        allowLocalProd
        obsCfg =
          CoreConfig
            { appEnv = mode
            , appName = name
            , appBaseUrl = baseUrl
            , server = srv
            , dbDialect = dialect
            , databaseUrl = dbUrl
            , dbBusyTimeoutMs = busyMs
            , allowSqliteInProduction = allowSqliteProd
            , sessionSecret = sessSec
            , assetVersion = assetVer
            , pool = poolCfg
            , logLevel = lvl
            , auth = authCfg
            , mail =
                if T.null mailCfg.mailFromName
                  then mailCfg {mailFromName = name}
                  else mailCfg
            , queue = queueCfg
            , schedule = schedCfg
            , cache = cacheCfg
            , rateLimit = rlCfg
            , allowLocalStateInProduction = allowLocalProd
            , observability = obsCfg
            }
   in case runEnvReader src $
        buildCore
          <$> EnvReader (const appNameRes)
          <*> decodeAppBaseUrl mode
          <*> decodeServerConfig mode
          <*> decodeDatabaseSettings mode
          <*> decodeSessionSecret mode
          <*> defText "ASSET_VERSION" (if mode == Production then "v1" else "dev")
          <*> decodePoolConfig mode effectiveDialect
          <*> decodeLogLevel mode
          <*> decodeAuthConfig mode
          <*> decodeMailConfig mode
          <*> decodeQueueConfig effectiveDialect
          <*> decodeScheduleConfig mode effectiveDialect
          <*> decodeCacheConfig mode effectiveAllowLocal
          <*> decodeRateLimitConfig mode effectiveAllowLocal
          <*> EnvReader (const allowLocalRes)
          <*> decodeObservabilityConfig mode effectiveAppName of
        Left errs -> Left errs
        Right cfg
          | cfg.schedule.schedulerDistributedLocks && cfg.pool.maxConnections < 2 ->
              let srcKind =
                    maybe
                      SourceDefault
                      (\(_, k, _) -> k)
                      (lookupWithAlias src "DB_POOL_MAX_CONNECTIONS" "DB_POOL_MAX")
               in Left
                    ( mkErr
                        InvalidEnvValue
                        "DB_POOL_MAX_CONNECTIONS"
                        srcKind
                        "integer >= 2 when SCHEDULER_DISTRIBUTED_LOCKS=true"
                        "SCHEDULER_DISTRIBUTED_LOCKS=true requires DB_POOL_MAX_CONNECTIONS >= 2 so the advisory-lock connection and scheduled task queries do not deadlock"
                        False
                    )
          | otherwise -> Right cfg

inferDialectForDefaults :: ConfigSource -> DbDialect
inferDialectForDefaults src =
  case src.lookupConfigKey "DB_CONNECTION" of
    Just (_, raw)
      | T.toLower (T.strip raw) == "sqlite" -> DbSqlite
      | T.toLower (T.strip raw) `elem` ["postgres", "postgresql"] -> DbPostgres
    _ ->
      case src.lookupConfigKey "DATABASE_URL" of
        Just (_, rawUrl)
          | isSqliteScheme rawUrl -> DbSqlite
          | otherwise -> DbPostgres
        Nothing ->
          case src.lookupConfigKey "DB_DATABASE" of
            Just (_, rawDb) | not (T.null (T.strip rawDb)) -> DbSqlite
            _ -> DbPostgres

decodeAppBaseUrl :: AppEnvMode -> EnvReader Text
decodeAppBaseUrl mode = EnvReader $ \src ->
  let allowInsecureRes = runEnvReader src (defBool "APP_ALLOW_INSECURE_BASE_URL" False)
      baseUrlRes =
        case lookupWithAlias src "APP_BASE_URL" "APP_URL" of
          Nothing ->
            case mode of
              Production ->
                Left
                  ( mkErr
                      MissingEnvVar
                      "APP_BASE_URL"
                      SourceProcessEnv
                      "https:// origin without trailing slash"
                      "APP_BASE_URL is required in Production"
                      False
                  )
              _ -> Right "http://127.0.0.1:3000"
          Just (usedKey, kind, raw) ->
            let trimmed = T.strip raw
             in if T.null trimmed
                  then
                    Left
                      ( mkErr
                          InvalidEnvValue
                          usedKey
                          kind
                          "http:// or https:// origin without trailing slash"
                          "Base URL must not be blank"
                          False
                      )
                  else
                    if not ("http://" `T.isPrefixOf` trimmed || "https://" `T.isPrefixOf` trimmed)
                      then
                        Left
                          ( mkErr
                              InvalidEnvValue
                              usedKey
                              kind
                              "http:// or https:// origin without trailing slash"
                              ("Base URL must start with http:// or https://, got " <> T.pack (show trimmed))
                              False
                          )
                      else
                        if T.isSuffixOf "/" trimmed
                          then
                            Left
                              ( mkErr
                                  InvalidEnvValue
                                  usedKey
                                  kind
                                  "http:// or https:// origin without trailing slash"
                                  "Base URL must not end with a trailing slash"
                                  False
                              )
                          else Right trimmed
   in case (allowInsecureRes, baseUrlRes) of
        (Left e1, Left e2) -> Left (e1 <> e2)
        (Left e1, Right _) -> Left e1
        (Right _, Left e2) -> Left e2
        (Right allowInsecure, Right url) ->
          if mode == Production && not allowInsecure && not ("https://" `T.isPrefixOf` url)
            then
              Left
                ( mkErr
                    UnsafeProductionDefault
                    "APP_BASE_URL"
                    SourceProcessEnv
                    "https:// origin (or set APP_ALLOW_INSECURE_BASE_URL=true)"
                    "APP_BASE_URL must use https:// in Production unless APP_ALLOW_INSECURE_BASE_URL=true"
                    False
                )
            else Right url

lookupWithAlias :: ConfigSource -> Text -> Text -> Maybe (Text, ConfigSourceKind, Text)
lookupWithAlias src primary alias =
  case src.lookupConfigKey primary of
    Just (kind, val) -> Just (primary, kind, val)
    Nothing ->
      case src.lookupConfigKey alias of
        Just (kind, val) -> Just (alias, kind, val)
        Nothing -> Nothing

decodeServerConfig :: AppEnvMode -> EnvReader ServerConfig
decodeServerConfig mode = EnvReader $ \src ->
  let baseRes =
        runEnvReader src $
          (,,,,,,)
            <$> defText "HTTP_HOST" (if mode == Production then "0.0.0.0" else "127.0.0.1")
            <*> decodePort
            <*> defSeconds "HTTP_REQUEST_TIMEOUT_SECONDS" 30
            <*> decodeMaxBodyBytes
            <*> defSeconds "SHUTDOWN_TIMEOUT_SECONDS" 15
            <*> defBool "TRUST_PROXY_HEADERS" False
            <*> decodeTrustedProxyCidrs
   in case baseRes of
        Left errs -> Left errs
        Right (h, p, reqTo, maxBody, shutTo, trustProxy, cidrs)
          | mode == Production && trustProxy && null cidrs ->
              let srcKind = maybe SourceDefault fst (src.lookupConfigKey "TRUSTED_PROXY_CIDRS")
               in Left
                    ( mkErr
                        UnsafeProductionDefault
                        "TRUSTED_PROXY_CIDRS"
                        srcKind
                        "non-empty comma-separated IPv4/IPv6 CIDR list when TRUST_PROXY_HEADERS=true"
                        "TRUST_PROXY_HEADERS=true in Production requires a non-empty TRUSTED_PROXY_CIDRS allowlist"
                        False
                    )
          | otherwise ->
              Right
                ServerConfig
                  { host = h
                  , port = p
                  , requestTimeout = reqTo
                  , maxRequestBodyBytes = maxBody
                  , gracefulShutdownTimeout = shutTo
                  , trustProxyHeaders = trustProxy
                  , trustedProxyCidrs = cidrs
                  }

decodeTrustedProxyCidrs :: EnvReader [Text]
decodeTrustedProxyCidrs = EnvReader $ \src ->
  case src.lookupConfigKey "TRUSTED_PROXY_CIDRS" of
    Nothing -> Right []
    Just (kind, raw) ->
      let trimmed = T.strip raw
       in if T.null trimmed
            then Right []
            else
              let entries = map T.strip (T.splitOn "," trimmed)
                  validateOne entry
                    | isValidCidrText entry = Right entry
                    | otherwise =
                        Left
                          ( mkErr
                              InvalidEnvValue
                              "TRUSTED_PROXY_CIDRS"
                              kind
                              "comma-separated IPv4 (a.b.c.d/0..32) or IPv6 (addr/0..128) CIDRs"
                              ("Invalid CIDR entry: " <> T.pack (show entry))
                              False
                          )
                  results = map validateOne entries
                  errs = concat [e | Left e <- results]
                  ok = [c | Right c <- results]
               in if null errs then Right ok else Left errs

isValidCidrText :: Text -> Bool
isValidCidrText raw =
  case T.splitOn "/" (T.strip raw) of
    [addrPart, prefixPart]
      | not (T.null addrPart) && not (T.null prefixPart) && T.all isDigit prefixPart ->
          case readMaybe @Int (T.unpack prefixPart) of
            Nothing -> False
            Just prefixLen ->
              if ":" `T.isInfixOf` addrPart
                then prefixLen >= 0 && prefixLen <= 128 && isValidIpv6Text addrPart
                else prefixLen >= 0 && prefixLen <= 32 && isValidIpv4Text addrPart
    _ -> False

isValidIpv4Text :: Text -> Bool
isValidIpv4Text txt =
  case T.splitOn "." txt of
    [a, b, c, d] -> all isValidOctet [a, b, c, d]
    _ -> False
  where
    isValidOctet seg =
      not (T.null seg)
        && T.length seg <= 3
        && T.all isDigit seg
        && case readMaybe @Int (T.unpack seg) of
          Just n -> n >= 0 && n <= 255
          Nothing -> False

isValidIpv6Text :: Text -> Bool
isValidIpv6Text txt =
  case T.splitOn "::" txt of
    [single] ->
      case parseHextetGroups single of
        Just (cnt, _) -> cnt == 8
        Nothing -> False
    [leftPart, rightPart] ->
      case (parseOptionalGroups leftPart, parseOptionalGroups rightPart) of
        (Just (lCnt, False), Just (rCnt, _)) -> lCnt + rCnt < 8
        _ -> False
    _ -> False
  where
    parseOptionalGroups part
      | T.null part = Just (0, False)
      | otherwise = parseHextetGroups part

    parseHextetGroups part =
      let segs = T.splitOn ":" part
       in case reverse segs of
            [] -> Nothing
            (lastSeg : revInit)
              | "." `T.isInfixOf` lastSeg ->
                  if isValidIpv4Text lastSeg && all isValidHextet revInit
                    then Just (length revInit + 2, True)
                    else Nothing
            _ ->
              if all isValidHextet segs
                then Just (length segs, False)
                else Nothing

    isValidHextet seg =
      not (T.null seg) && T.length seg <= 4 && T.all isHexDigit seg

decodePort :: EnvReader Int
decodePort = EnvReader $ \src ->
  case src.lookupConfigKey "PORT" of
    Nothing -> Right 3000
    Just (kind, raw) ->
      case parseIntField "PORT" kind raw of
        Left errs -> Left errs
        Right p
          | p >= 1 && p <= 65535 -> Right p
          | otherwise ->
              Left
                ( mkErr
                    InvalidEnvValue
                    "PORT"
                    kind
                    "integer in 1..65535"
                    ("Port out of range: " <> T.pack (show p))
                    False
                )

decodeMaxBodyBytes :: EnvReader Int64
decodeMaxBodyBytes = EnvReader $ \src ->
  case src.lookupConfigKey "HTTP_MAX_BODY_BYTES" of
    Nothing -> Right 1048576
    Just (kind, raw) ->
      let trimmed = T.strip raw
       in case readBoundedIntegral @Int64 trimmed of
            Just n | n >= 1024 -> Right n
            _ ->
              Left
                ( mkErr
                    InvalidEnvValue
                    "HTTP_MAX_BODY_BYTES"
                    kind
                    "integer >= 1024 bytes"
                    ("Expected byte limit >= 1024, got " <> T.pack (show trimmed))
                    False
                )

decodeDbConnection :: ConfigSource -> Either [ConfigError] (Maybe (ConfigSourceKind, DbDialect))
decodeDbConnection src =
  case src.lookupConfigKey "DB_CONNECTION" of
    Nothing -> Right Nothing
    Just (kind, raw) ->
      case T.toLower (T.strip raw) of
        "sqlite" -> Right (Just (kind, DbSqlite))
        "postgres" -> Right (Just (kind, DbPostgres))
        "postgresql" -> Right (Just (kind, DbPostgres))
        other ->
          Left
            ( mkErr
                InvalidEnvValue
                "DB_CONNECTION"
                kind
                "sqlite | postgres | postgresql"
                ("Unknown DB_CONNECTION value: " <> T.pack (show other))
                False
            )

decodeDatabaseSettings :: AppEnvMode -> EnvReader (DbDialect, DatabaseUrl, Int, Bool)
decodeDatabaseSettings mode = EnvReader $ \src ->
  let connRes = decodeDbConnection src
      allowProdRes = runEnvReader src (defBool "ALLOW_SQLITE_PRODUCTION" False)
      busyRes = runEnvReader src (decodeBoundedInt "DB_SQLITE_BUSY_TIMEOUT_MS" 100 60000 5000)
      effectiveDialect =
        case connRes of
          Right (Just (_, d)) -> d
          _ -> inferDialectForDefaults src
      urlRes =
        case effectiveDialect of
          DbPostgres -> decodePostgresDatabaseUrl mode src
          DbSqlite -> decodeSqliteDatabaseUrl mode src
      guardErrs =
        case effectiveDialect of
          DbPostgres -> []
          DbSqlite ->
            let prodOptInErr =
                  case allowProdRes of
                    Right False
                      | mode == Production ->
                          mkErr
                            UnsafeProductionDefault
                            "ALLOW_SQLITE_PRODUCTION"
                            SourceDefault
                            "ALLOW_SQLITE_PRODUCTION=true (or switch to PostgreSQL 16)"
                            "Refusing to boot Production with SQLite unless ALLOW_SQLITE_PRODUCTION=true is explicitly set"
                            False
                    _ -> []
                memErr =
                  case urlRes of
                    Right dbUrl
                      | mode == Production
                      , Just target <- sqliteFilePathFromUrl dbUrl
                      , isMemorySqliteTarget target ->
                          let keyName =
                                case src.lookupConfigKey "DATABASE_URL" of
                                  Just _ -> "DATABASE_URL"
                                  Nothing -> "DB_DATABASE"
                           in mkErr
                                UnsafeProductionDefault
                                keyName
                                SourceProcessEnv
                                "persistent SQLite file path"
                                "In-memory SQLite (:memory:) is forbidden in Production"
                                False
                    _ -> []
             in prodOptInErr <> memErr
      allFieldErrs =
        either id (const []) connRes
          <> either id (const []) urlRes
          <> either id (const []) allowProdRes
          <> either id (const []) busyRes
          <> guardErrs
   in case (connRes, urlRes, busyRes, allowProdRes) of
        (Right _, Right dbUrl, Right busyMs, Right allowProd)
          | null allFieldErrs -> Right (effectiveDialect, dbUrl, busyMs, allowProd)
        _ -> Left allFieldErrs

decodePostgresDatabaseUrl :: AppEnvMode -> ConfigSource -> Either [ConfigError] DatabaseUrl
decodePostgresDatabaseUrl mode src =
  case src.lookupConfigKey "DATABASE_URL" of
    Nothing ->
      case mode of
        Production ->
          Left
            ( mkErr
                UnsafeProductionDefault
                "DATABASE_URL"
                SourceDefault
                "explicit PostgreSQL connection string"
                "DATABASE_URL must be explicitly configured in Production (defaults are forbidden)"
                True
            )
        _ -> Right (mkDatabaseUrl defaultDevDatabaseUrl)
    Just (kind, raw) ->
      if isSqliteScheme raw
        then
          Left
            ( mkErr
                InvalidEnvValue
                "DB_CONNECTION"
                kind
                "sqlite when DATABASE_URL uses sqlite: scheme"
                "DB_CONNECTION=postgres conflicts with sqlite: DATABASE_URL"
                False
            )
        else case validateDatabaseUrlValue "DATABASE_URL" kind raw of
          Left errs -> Left errs
          Right dbUrl ->
            if mode == Production && exposeDatabaseUrl dbUrl == defaultDevDatabaseUrl
              then
                Left
                  ( mkErr
                      UnsafeProductionDefault
                      "DATABASE_URL"
                      kind
                      "production PostgreSQL connection string"
                      "Refusing to boot Production with the local development DATABASE_URL placeholder"
                      True
                  )
              else Right dbUrl

decodeSqliteDatabaseUrl :: AppEnvMode -> ConfigSource -> Either [ConfigError] DatabaseUrl
decodeSqliteDatabaseUrl mode src =
  case src.lookupConfigKey "DATABASE_URL" of
    Just (kind, raw) ->
      let trimmed = T.strip raw
       in if T.null trimmed
            then
              Left
                ( mkErr
                    InvalidEnvValue
                    "DATABASE_URL"
                    kind
                    "sqlite:<path> or sqlite::memory:"
                    "DATABASE_URL must not be empty"
                    True
                )
            else
              if not (isSqliteScheme trimmed)
                then
                  Left
                    ( mkErr
                        InvalidEnvValue
                        "DATABASE_URL"
                        kind
                        "sqlite:<path> URI when DB_CONNECTION=sqlite"
                        "DB_CONNECTION=sqlite conflicts with non-sqlite DATABASE_URL (value redacted)"
                        True
                    )
                else
                  let dbUrl = mkDatabaseUrl (TE.encodeUtf8 trimmed)
                   in case sqliteFilePathFromUrl dbUrl of
                        Just target | not (T.null (T.strip target)) -> Right dbUrl
                        _ ->
                          Left
                            ( mkErr
                                InvalidEnvValue
                                "DATABASE_URL"
                                kind
                                "sqlite:<file-path> or sqlite::memory:"
                                "SQLite DATABASE_URL must include a file path or :memory:"
                                False
                            )
    Nothing ->
      case src.lookupConfigKey "DB_DATABASE" of
        Just (kind, rawPath) ->
          let trimmed = T.strip rawPath
           in if T.null trimmed
                then
                  Left
                    ( mkErr
                        InvalidEnvValue
                        "DB_DATABASE"
                        kind
                        "SQLite file path or :memory:"
                        "DB_DATABASE must not be blank"
                        False
                    )
                else Right (mkSqliteDatabaseUrl trimmed)
        Nothing ->
          case mode of
            Production ->
              Left
                ( mkErr
                    UnsafeProductionDefault
                    "DB_DATABASE"
                    SourceDefault
                    "explicit persistent SQLite file path"
                    "DB_DATABASE (or sqlite: DATABASE_URL) must be explicitly configured in Production"
                    False
                )
            _ -> Right (mkSqliteDatabaseUrl "database/database.sqlite")

decodeSessionSecret :: AppEnvMode -> EnvReader (Secret ByteString)
decodeSessionSecret mode = EnvReader $ \src ->
  case src.lookupConfigKey "SESSION_SECRET" of
    Nothing ->
      case mode of
        Production ->
          Left
            ( mkErr
                UnsafeProductionDefault
                "SESSION_SECRET"
                SourceDefault
                "secret with at least 32 UTF-8 bytes"
                "SESSION_SECRET must be explicitly configured in Production (defaults are forbidden)"
                True
            )
        _ -> Right (mkSecret defaultDevSessionSecret)
    Just (kind, raw) ->
      let bytes = TE.encodeUtf8 raw
       in if mode == Production && bytes `elem` knownPlaceholderSecrets
            then
              Left
                ( mkErr
                    UnsafeProductionDefault
                    "SESSION_SECRET"
                    kind
                    "unique production secret (>= 32 UTF-8 bytes)"
                    "Refusing to boot Production with a known development SESSION_SECRET placeholder"
                    True
                )
            else
              if BS.length bytes < 32
                then
                  Left
                    ( mkErr
                        InvalidEnvValue
                        "SESSION_SECRET"
                        kind
                        "at least 32 UTF-8 bytes"
                        "SESSION_SECRET must be at least 32 UTF-8 bytes (value redacted)"
                        True
                    )
                else Right (mkSecret bytes)

decodePoolConfig :: AppEnvMode -> DbDialect -> EnvReader PoolConfig
decodePoolConfig mode dialect =
  PoolConfig
    <$> decodePoolMaxConnections mode dialect
    <*> decodePoolIdleSeconds mode
    <*> decodePoolStripes

decodePoolMaxConnections :: AppEnvMode -> DbDialect -> EnvReader Int
decodePoolMaxConnections mode dialect = EnvReader $ \src ->
  let fallback =
        case (dialect, mode) of
          (DbSqlite, Development) -> 2
          (DbSqlite, Test) -> 1
          (DbSqlite, Production) -> 2
          (DbPostgres, Development) -> 4
          (DbPostgres, Test) -> 2
          (DbPostgres, Production) -> 10
   in case lookupWithAlias src "DB_POOL_MAX_CONNECTIONS" "DB_POOL_MAX" of
        Nothing -> Right fallback
        Just (usedKey, kind, raw) ->
          case parseIntField usedKey kind raw of
            Left errs -> Left errs
            Right n
              | n >= 1 && n <= 200 -> Right n
              | otherwise ->
                  Left
                    ( mkErr
                        InvalidEnvValue
                        usedKey
                        kind
                        "integer in 1..200"
                        ("Pool max connections out of range: " <> T.pack (show n))
                        False
                    )

decodePoolIdleSeconds :: AppEnvMode -> EnvReader NominalDiffTime
decodePoolIdleSeconds mode = EnvReader $ \src ->
  let fallback = if mode == Production then 60 else 30
   in case src.lookupConfigKey "DB_POOL_IDLE_SECONDS" of
        Nothing -> Right fallback
        Just (kind, raw) ->
          case parsePositiveSeconds "DB_POOL_IDLE_SECONDS" kind raw of
            Left errs -> Left errs
            Right secs
              | secs >= 1 -> Right secs
              | otherwise ->
                  Left
                    ( mkErr
                        InvalidEnvValue
                        "DB_POOL_IDLE_SECONDS"
                        kind
                        "seconds >= 1"
                        ("Idle timeout must be >= 1 second, got " <> T.pack (show secs))
                        False
                    )

decodePoolStripes :: EnvReader (Maybe Int)
decodePoolStripes = EnvReader $ \src ->
  case src.lookupConfigKey "DB_POOL_STRIPES" of
    Nothing -> Right Nothing
    Just (kind, raw) ->
      let trimmed = T.strip raw
       in if T.null trimmed
            then Right Nothing
            else case parseIntField "DB_POOL_STRIPES" kind trimmed of
              Left errs -> Left errs
              Right n
                | n >= 1 && n <= 64 -> Right (Just n)
                | otherwise ->
                    Left
                      ( mkErr
                          InvalidEnvValue
                          "DB_POOL_STRIPES"
                          kind
                          "optional integer in 1..64"
                          ("Pool stripe count out of range: " <> T.pack (show n))
                          False
                      )

decodeLogLevel :: AppEnvMode -> EnvReader LogLevel
decodeLogLevel mode = EnvReader $ \src ->
  let fallback =
        case mode of
          Development -> LogDebug
          Test -> LogWarn
          Production -> LogInfo
   in case src.lookupConfigKey "LOG_LEVEL" of
        Nothing -> Right fallback
        Just (kind, raw) ->
          case T.toLower (T.strip raw) of
            "debug" -> Right LogDebug
            "info" -> Right LogInfo
            "warn" -> Right LogWarn
            "error" -> Right LogError
            other ->
              Left
                ( mkErr
                    InvalidEnvValue
                    "LOG_LEVEL"
                    kind
                    "debug | info | warn | error"
                    ("Unknown LOG_LEVEL value: " <> T.pack (show other))
                    False
                )

decodeAuthConfig :: AppEnvMode -> EnvReader AuthConfig
decodeAuthConfig mode = EnvReader $ \src ->
  let defaults = defaultAuthConfig mode
      rawRes =
        runEnvReader src $
          (,,,,,,,,,,,,)
            <$> decodeSessionDriver mode defaults.sessionDriver
            <*> decodeMinutesField "SESSION_IDLE_MINUTES" 1 525600 120
            <*> decodeHoursField "SESSION_ABSOLUTE_HOURS" 1 8760 168
            <*> defSeconds "SESSION_TOUCH_INTERVAL_SECONDS" defaults.sessionTouchInterval
            <*> decodeArgon2Memory mode defaults.argon2MemoryKiB
            <*> decodeArgon2Iterations mode defaults.argon2Iterations
            <*> decodeBoundedWord32 "AUTH_ARGON2_PARALLELISM" 1 4 defaults.argon2Parallelism
            <*> decodeBoundedInt "AUTH_HASH_CONCURRENCY" 1 16 defaults.hashConcurrency
            <*> decodeBoundedInt "AUTH_LOGIN_MAX_ATTEMPTS" 1 100 defaults.loginMaxAttempts
            <*> decodeBoundedInt "AUTH_LOGIN_IP_MAX_ATTEMPTS" 1 500 defaults.loginIpMaxAttempts
            <*> decodeMinSeconds "AUTH_LOGIN_WINDOW_SECONDS" 10 defaults.loginWindowSeconds
            <*> decodeMinutesField "AUTH_VERIFY_TOKEN_TTL_MINUTES" 5 1440 60
            <*> decodeMinutesField "AUTH_RESET_TOKEN_TTL_MINUTES" 5 1440 60
   in case rawRes of
        Left errs -> Left errs
        Right
          ( drv
            , idleSecs
            , absSecs
            , touchSecs
            , memKiB
            , iters
            , par
            , conc
            , maxEmailIp
            , maxIp
            , winSecs
            , verifyTtl
            , resetTtl
            )
            | absSecs < idleSecs ->
                let srcKind = maybe SourceDefault fst (src.lookupConfigKey "SESSION_ABSOLUTE_HOURS")
                 in Left
                      ( mkErr
                          InvalidEnvValue
                          "SESSION_ABSOLUTE_HOURS"
                          srcKind
                          "lifetime >= SESSION_IDLE_MINUTES"
                          "SESSION_ABSOLUTE_HOURS must be greater than or equal to SESSION_IDLE_MINUTES"
                          False
                      )
            | otherwise ->
                Right
                  AuthConfig
                    { sessionDriver = drv
                    , sessionIdleTimeout = idleSecs
                    , sessionAbsoluteLifetime = absSecs
                    , sessionTouchInterval = touchSecs
                    , argon2MemoryKiB = memKiB
                    , argon2Iterations = iters
                    , argon2Parallelism = par
                    , hashConcurrency = conc
                    , loginMaxAttempts = maxEmailIp
                    , loginIpMaxAttempts = maxIp
                    , loginWindowSeconds = winSecs
                    , verifyTokenTtl = verifyTtl
                    , resetTokenTtl = resetTtl
                    }

decodeSessionDriver :: AppEnvMode -> SessionDriver -> EnvReader SessionDriver
decodeSessionDriver mode fallback = EnvReader $ \src ->
  case src.lookupConfigKey "SESSION_DRIVER" of
    Nothing -> Right fallback
    Just (kind, raw) ->
      case T.toLower (T.strip raw) of
        "postgres" -> Right SessionDriverPostgres
        "redis" -> Right (SessionDriverExternal "redis")
        "memory"
          | mode == Production ->
              Left
                ( mkErr
                    UnsafeProductionDefault
                    "SESSION_DRIVER"
                    kind
                    "postgres or redis in Production"
                    "SESSION_DRIVER=memory is not allowed in Production; use postgres or redis"
                    False
                )
          | otherwise -> Right SessionDriverMemory
        other ->
          Left
            ( mkErr
                InvalidEnvValue
                "SESSION_DRIVER"
                kind
                "postgres | memory | redis"
                ("Unknown SESSION_DRIVER value: " <> T.pack (show other))
                False
            )

decodeArgon2Memory :: AppEnvMode -> Word32 -> EnvReader Word32
decodeArgon2Memory mode fallback = EnvReader $ \src ->
  case src.lookupConfigKey "AUTH_ARGON2_MEMORY_KIB" of
    Nothing -> Right fallback
    Just (kind, raw) ->
      case readBoundedIntegral @Word32 raw of
        Just n
          | n < 1024 ->
              Left
                ( mkErr
                    InvalidEnvValue
                    "AUTH_ARGON2_MEMORY_KIB"
                    kind
                    "Word32 >= 1024 (and >= 19456 in Production)"
                    ("AUTH_ARGON2_MEMORY_KIB is too low: " <> T.pack (show n))
                    False
                )
          | mode == Production && n < 19456 ->
              Left
                ( mkErr
                    UnsafeProductionDefault
                    "AUTH_ARGON2_MEMORY_KIB"
                    kind
                    "at least 19456 KiB in Production"
                    "AUTH_ARGON2_MEMORY_KIB must be at least 19456 KiB in Production"
                    False
                )
          | otherwise -> Right n
        Nothing ->
          Left
            ( mkErr
                InvalidEnvValue
                "AUTH_ARGON2_MEMORY_KIB"
                kind
                "positive integer KiB"
                ("Could not parse AUTH_ARGON2_MEMORY_KIB from " <> T.pack (show (T.strip raw)))
                False
            )

decodeArgon2Iterations :: AppEnvMode -> Word32 -> EnvReader Word32
decodeArgon2Iterations mode fallback = EnvReader $ \src ->
  case src.lookupConfigKey "AUTH_ARGON2_ITERATIONS" of
    Nothing -> Right fallback
    Just (kind, raw) ->
      case readBoundedIntegral @Word32 raw of
        Just n
          | n < 1 ->
              Left
                ( mkErr
                    InvalidEnvValue
                    "AUTH_ARGON2_ITERATIONS"
                    kind
                    "positive integer (>= 2 in Production)"
                    "AUTH_ARGON2_ITERATIONS must be at least 1"
                    False
                )
          | mode == Production && n < 2 ->
              Left
                ( mkErr
                    UnsafeProductionDefault
                    "AUTH_ARGON2_ITERATIONS"
                    kind
                    "at least 2 in Production"
                    "AUTH_ARGON2_ITERATIONS must be at least 2 in Production"
                    False
                )
          | otherwise -> Right n
        Nothing ->
          Left
            ( mkErr
                InvalidEnvValue
                "AUTH_ARGON2_ITERATIONS"
                kind
                "positive integer"
                ("Could not parse AUTH_ARGON2_ITERATIONS from " <> T.pack (show (T.strip raw)))
                False
            )

decodeBoundedWord32 :: Text -> Word32 -> Word32 -> Word32 -> EnvReader Word32
decodeBoundedWord32 key lo hi fallback = EnvReader $ \src ->
  case src.lookupConfigKey key of
    Nothing -> Right fallback
    Just (kind, raw) ->
      case readBoundedIntegral @Word32 raw of
        Just n | n >= lo && n <= hi -> Right n
        _ ->
          Left
            ( mkErr
                InvalidEnvValue
                key
                kind
                ("integer in " <> T.pack (show lo) <> ".." <> T.pack (show hi))
                ("Invalid value for " <> key <> ": " <> T.pack (show (T.strip raw)))
                False
            )

decodeBoundedInt :: Text -> Int -> Int -> Int -> EnvReader Int
decodeBoundedInt key lo hi fallback = EnvReader $ \src ->
  case src.lookupConfigKey key of
    Nothing -> Right fallback
    Just (kind, raw) ->
      case parseIntField key kind raw of
        Left errs -> Left errs
        Right n
          | n >= lo && n <= hi -> Right n
          | otherwise ->
              Left
                ( mkErr
                    InvalidEnvValue
                    key
                    kind
                    ("integer in " <> T.pack (show lo) <> ".." <> T.pack (show hi))
                    (key <> " out of range: " <> T.pack (show n))
                    False
                )

decodeMinutesField :: Text -> Int -> Int -> Int -> EnvReader NominalDiffTime
decodeMinutesField key lo hi fallbackMins =
  (\m -> fromIntegral (m * 60)) <$> decodeBoundedInt key lo hi fallbackMins

decodeHoursField :: Text -> Int -> Int -> Int -> EnvReader NominalDiffTime
decodeHoursField key lo hi fallbackHours =
  (\h -> fromIntegral (h * 3600)) <$> decodeBoundedInt key lo hi fallbackHours

decodeMinSeconds :: Text -> NominalDiffTime -> NominalDiffTime -> EnvReader NominalDiffTime
decodeMinSeconds key minSecs fallback = EnvReader $ \src ->
  case src.lookupConfigKey key of
    Nothing -> Right fallback
    Just (kind, raw) ->
      case parsePositiveSeconds key kind raw of
        Left errs -> Left errs
        Right secs
          | secs >= minSecs -> Right secs
          | otherwise ->
              Left
                ( mkErr
                    InvalidEnvValue
                    key
                    kind
                    ("seconds >= " <> T.pack (show minSecs))
                    (key <> " must be >= " <> T.pack (show minSecs))
                    False
                )

decodeBoundedSeconds ::
  Text -> NominalDiffTime -> NominalDiffTime -> NominalDiffTime -> EnvReader NominalDiffTime
decodeBoundedSeconds key lo hi fallback = EnvReader $ \src ->
  case src.lookupConfigKey key of
    Nothing -> Right fallback
    Just (kind, raw) ->
      case parsePositiveSeconds key kind raw of
        Left errs -> Left errs
        Right secs
          | secs >= lo && secs <= hi -> Right secs
          | otherwise ->
              Left
                ( mkErr
                    InvalidEnvValue
                    key
                    kind
                    ("seconds in " <> T.pack (show lo) <> ".." <> T.pack (show hi))
                    (key <> " out of range: " <> T.pack (show secs))
                    False
                )

decodeMailConfig :: AppEnvMode -> EnvReader MailConfig
decodeMailConfig mode = EnvReader $ \src ->
  let dirRes = runEnvReader src decodeMailCaptureDir
      effectiveDir = either (const defaultMailCaptureDir) id dirRes
      drvRes = runEnvReader src (decodeMailDriver mode effectiveDir)
      fromAddrRes = runEnvReader src (decodeMailFromAddress mode)
      fromNameRes = runEnvReader src decodeMailFromName
      allErrs =
        either id (const []) dirRes
          <> either id (const []) drvRes
          <> either id (const []) fromAddrRes
          <> either id (const []) fromNameRes
   in case (drvRes, fromAddrRes, fromNameRes, dirRes) of
        (Right drv, Right fromAddr, Right fromName, Right captureDir)
          | null allErrs ->
              Right
                MailConfig
                  { mailDriver = drv
                  , mailFromAddress = fromAddr
                  , mailFromName = fromName
                  , mailCaptureDir = captureDir
                  }
        _ -> Left allErrs

hasMailControlChar :: Text -> Bool
hasMailControlChar = T.any (\c -> let code = ord c in code < 0x20 || code == 0x7f)

decodeMailCaptureDir :: EnvReader FilePath
decodeMailCaptureDir = EnvReader $ \src ->
  case src.lookupConfigKey "MAIL_CAPTURE_DIR" of
    Nothing -> Right defaultMailCaptureDir
    Just (kind, raw)
      | hasMailControlChar raw ->
          Left
            ( mkErr
                InvalidEnvValue
                "MAIL_CAPTURE_DIR"
                kind
                "relative or absolute directory path without control characters or '..'"
                "MAIL_CAPTURE_DIR must not contain NUL bytes or control characters"
                False
            )
      | otherwise ->
          let trimmed = T.strip raw
              segments = T.split (\c -> c == '/' || c == '\\') trimmed
           in if T.null trimmed
                then
                  Left
                    ( mkErr
                        InvalidEnvValue
                        "MAIL_CAPTURE_DIR"
                        kind
                        "non-blank directory path"
                        "MAIL_CAPTURE_DIR must not be blank"
                        False
                    )
                else
                  if any (== "..") segments
                    then
                      Left
                        ( mkErr
                            InvalidEnvValue
                            "MAIL_CAPTURE_DIR"
                            kind
                            "directory path without '..' traversal segments"
                            "MAIL_CAPTURE_DIR must not contain '..' path traversal segments"
                            False
                        )
                    else Right (T.unpack trimmed)

decodeMailDriver :: AppEnvMode -> FilePath -> EnvReader MailDriverMode
decodeMailDriver mode captureDir = EnvReader $ \src ->
  case src.lookupConfigKey "MAIL_DRIVER" of
    Nothing ->
      case mode of
        Development -> Right (MailCaptureDir captureDir)
        Test -> Right MailLog
        Production -> Right MailLog
    Just (kind, raw) ->
      case T.toLower (T.strip raw) of
        "log" -> Right MailLog
        "capture"
          | mode == Production ->
              Left
                ( mkErr
                    UnsafeProductionDefault
                    "MAIL_DRIVER"
                    kind
                    "log or smtp in Production"
                    "MAIL_DRIVER=capture is forbidden in Production so user emails are not written to local disk"
                    False
                )
          | otherwise -> Right (MailCaptureDir captureDir)
        "smtp" -> Right (MailExternal "smtp")
        other ->
          Left
            ( mkErr
                InvalidEnvValue
                "MAIL_DRIVER"
                kind
                "log | capture | smtp"
                ("Unknown MAIL_DRIVER value: " <> T.pack (show other))
                False
            )

decodeMailFromAddress :: AppEnvMode -> EnvReader Text
decodeMailFromAddress mode = EnvReader $ \src ->
  case src.lookupConfigKey "MAIL_FROM_ADDRESS" of
    Nothing ->
      case mode of
        Production ->
          Left
            ( mkErr
                UnsafeProductionDefault
                "MAIL_FROM_ADDRESS"
                SourceDefault
                "valid non-placeholder sender email address"
                "MAIL_FROM_ADDRESS must be explicitly configured in Production (placeholder defaults are forbidden)"
                False
            )
        _ -> Right defaultMailFromAddress
    Just (kind, raw)
      | hasMailControlChar raw ->
          Left
            ( mkErr
                InvalidEnvValue
                "MAIL_FROM_ADDRESS"
                kind
                "valid email address without CRLF, NUL, or control characters"
                "MAIL_FROM_ADDRESS must not contain CRLF, NUL, or control characters"
                False
            )
      | otherwise ->
          let trimmed = T.strip raw
           in if not (isValidConfigEmail trimmed)
                then
                  Left
                    ( mkErr
                        InvalidEnvValue
                        "MAIL_FROM_ADDRESS"
                        kind
                        "valid email address (local@domain.tld)"
                        ("Invalid MAIL_FROM_ADDRESS: " <> T.pack (show trimmed))
                        False
                    )
                else
                  if mode == Production && T.toLower trimmed == defaultMailFromAddress
                    then
                      Left
                        ( mkErr
                            UnsafeProductionDefault
                            "MAIL_FROM_ADDRESS"
                            kind
                            "production sender email address (not noreply@example.test)"
                            "Refusing to boot Production with placeholder MAIL_FROM_ADDRESS"
                            False
                        )
                    else Right trimmed

isValidConfigEmail :: Text -> Bool
isValidConfigEmail addr =
  not (T.null addr)
    && T.length addr <= 254
    && not (T.any isSpace addr)
    && not (T.any (\c -> c == '<' || c == '>') addr)
    && case T.splitOn "@" addr of
      [localPart, domainPart] ->
        not (T.null localPart)
          && T.length localPart <= 64
          && not (T.null domainPart)
          && "." `T.isInfixOf` domainPart
          && all (not . T.null) (T.splitOn "." domainPart)
      _ -> False

decodeMailFromName :: EnvReader Text
decodeMailFromName = EnvReader $ \src ->
  case src.lookupConfigKey "MAIL_FROM_NAME" of
    Nothing -> Right ""
    Just (kind, raw)
      | hasMailControlChar raw ->
          Left
            ( mkErr
                InvalidEnvValue
                "MAIL_FROM_NAME"
                kind
                "non-blank display name without CRLF, NUL, or control characters"
                "MAIL_FROM_NAME must not contain CRLF, NUL, or control characters"
                False
            )
      | otherwise ->
          let trimmed = T.strip raw
           in if T.null trimmed
                then
                  Left
                    ( mkErr
                        InvalidEnvValue
                        "MAIL_FROM_NAME"
                        kind
                        "non-blank display name"
                        "MAIL_FROM_NAME must not be blank"
                        False
                    )
                else Right trimmed

decodeQueueConfig :: DbDialect -> EnvReader QueueConfig
decodeQueueConfig dialect = EnvReader $ \src ->
  let d = defaultQueueConfig
      rawRes =
        runEnvReader src $
          (,,,,,,,,,,)
            <$> defBool "QUEUE_WORKERS_ENABLED" d.queueWorkersEnabled
            <*> decodeQueueNames d.queueNames
            <*> decodeBoundedInt "QUEUE_WORKER_CONCURRENCY" 1 64 d.queueWorkerConcurrency
            <*> decodeBoundedInt "QUEUE_POLL_INTERVAL_MS" 50 60000 d.queuePollIntervalMs
            <*> decodeMinSeconds "QUEUE_LEASE_SECONDS" 5 d.queueLeaseSeconds
            <*> decodeMinSeconds "QUEUE_HEARTBEAT_SECONDS" 1 d.queueHeartbeatSeconds
            <*> decodeBoundedInt "QUEUE_DEFAULT_MAX_ATTEMPTS" 1 50 d.queueDefaultMaxAttempts
            <*> decodeMinSeconds "QUEUE_DEFAULT_TIMEOUT_SECONDS" 1 d.queueDefaultTimeoutSeconds
            <*> decodeMinSeconds "QUEUE_BACKOFF_BASE_SECONDS" 1 d.queueBackoffBaseSeconds
            <*> decodeMinSeconds "QUEUE_BACKOFF_MAX_SECONDS" 1 d.queueBackoffMaxSeconds
            <*> decodeMinSeconds "QUEUE_DRAIN_TIMEOUT_SECONDS" 1 d.queueDrainTimeoutSeconds
   in case rawRes of
        Left errs -> Left errs
        Right
          ( workersEnabled
            , names
            , concurrency
            , pollMs
            , leaseSecs
            , hbSecs
            , maxAttempts
            , timeoutSecs
            , backoffBase
            , backoffMax
            , drainSecs
            ) ->
            let sqliteGuardErr =
                  case dialect of
                    DbSqlite
                      | workersEnabled ->
                          let srcKind = maybe SourceProcessEnv fst (src.lookupConfigKey "QUEUE_WORKERS_ENABLED")
                           in mkErr
                                UnsafeProductionDefault
                                "QUEUE_WORKERS_ENABLED"
                                srcKind
                                "false on SQLite (or configure PostgreSQL 16)"
                                "SQLite does not support multi-worker SKIP LOCKED queues or distributed advisory locks; configure PostgreSQL 16"
                                False
                    _ -> []
                hbErr =
                  if hbSecs >= leaseSecs
                    then
                      let srcKind = maybe SourceDefault fst (src.lookupConfigKey "QUEUE_HEARTBEAT_SECONDS")
                       in mkErr
                            InvalidEnvValue
                            "QUEUE_HEARTBEAT_SECONDS"
                            srcKind
                            "strictly less than QUEUE_LEASE_SECONDS"
                            "QUEUE_HEARTBEAT_SECONDS must be strictly less than QUEUE_LEASE_SECONDS"
                            False
                    else []
                backoffErr =
                  if backoffMax < backoffBase
                    then
                      let srcKind = maybe SourceDefault fst (src.lookupConfigKey "QUEUE_BACKOFF_MAX_SECONDS")
                       in mkErr
                            InvalidEnvValue
                            "QUEUE_BACKOFF_MAX_SECONDS"
                            srcKind
                            "greater than or equal to QUEUE_BACKOFF_BASE_SECONDS"
                            "QUEUE_BACKOFF_MAX_SECONDS must be greater than or equal to QUEUE_BACKOFF_BASE_SECONDS"
                            False
                    else []
                crossErrs = sqliteGuardErr <> hbErr <> backoffErr
             in if null crossErrs
                  then
                    Right
                      QueueConfig
                        { queueWorkersEnabled = workersEnabled
                        , queueNames = names
                        , queueWorkerConcurrency = concurrency
                        , queuePollIntervalMs = pollMs
                        , queueLeaseSeconds = leaseSecs
                        , queueHeartbeatSeconds = hbSecs
                        , queueDefaultMaxAttempts = maxAttempts
                        , queueDefaultTimeoutSeconds = timeoutSecs
                        , queueBackoffBaseSeconds = backoffBase
                        , queueBackoffMaxSeconds = backoffMax
                        , queueDrainTimeoutSeconds = drainSecs
                        }
                  else Left crossErrs

decodeQueueNames :: [Text] -> EnvReader [Text]
decodeQueueNames fallback = EnvReader $ \src ->
  case src.lookupConfigKey "QUEUE_NAMES" of
    Nothing -> Right fallback
    Just (kind, raw) ->
      let trimmed = T.strip raw
       in if T.null trimmed
            then
              Left
                ( mkErr
                    InvalidEnvValue
                    "QUEUE_NAMES"
                    kind
                    "comma-separated queue names matching ^[a-z0-9_.:-]+$ (1..64 chars each)"
                    "QUEUE_NAMES must list at least one queue name"
                    False
                )
            else
              let entries = map T.strip (T.splitOn "," trimmed)
                  validateOne q
                    | isValidQueueName q = Right q
                    | otherwise =
                        Left
                          ( mkErr
                              InvalidEnvValue
                              "QUEUE_NAMES"
                              kind
                              "comma-separated queue names matching ^[a-z0-9_.:-]+$ (1..64 chars each)"
                              ("Invalid queue name in QUEUE_NAMES: " <> T.pack (show q))
                              False
                          )
                  results = map validateOne entries
                  errs = concat [e | Left e <- results]
                  ok = [q | Right q <- results]
               in if null errs
                    then Right ok
                    else Left errs

isValidQueueName :: Text -> Bool
isValidQueueName q =
  not (T.null q)
    && T.length q <= 64
    && T.all isAllowedQueueChar q
  where
    isAllowedQueueChar c =
      isAsciiLower c || isDigit c || c == '_' || c == '.' || c == ':' || c == '-'

decodeScheduleConfig :: AppEnvMode -> DbDialect -> EnvReader ScheduleConfig
decodeScheduleConfig mode dialect = EnvReader $ \src ->
  let d = defaultScheduleConfig mode dialect
      rawRes =
        runEnvReader src $
          (,,)
            <$> defBool "SCHEDULER_DISTRIBUTED_LOCKS" d.schedulerDistributedLocks
            <*> decodeBoundedSeconds "SCHEDULER_TICK_SECONDS" 1 3600 d.schedulerTickSeconds
            <*> decodeBoundedSeconds "SCHEDULER_LEASE_SECONDS" 5 86400 d.schedulerLeaseSeconds
   in case rawRes of
        Left errs -> Left errs
        Right (distLocks, tickSecs, leaseSecs) ->
          case dialect of
            DbSqlite
              | distLocks ->
                  let srcKind = maybe SourceProcessEnv fst (src.lookupConfigKey "SCHEDULER_DISTRIBUTED_LOCKS")
                   in Left
                        ( mkErr
                            UnsafeProductionDefault
                            "SCHEDULER_DISTRIBUTED_LOCKS"
                            srcKind
                            "false on SQLite (or configure PostgreSQL 16)"
                            "SQLite does not support multi-worker SKIP LOCKED queues or distributed advisory locks; configure PostgreSQL 16"
                            False
                        )
            _ ->
              Right
                ScheduleConfig
                  { schedulerDistributedLocks = distLocks
                  , schedulerTickSeconds = tickSecs
                  , schedulerLeaseSeconds = leaseSecs
                  }

decodeCacheConfig :: AppEnvMode -> Bool -> EnvReader CacheConfig
decodeCacheConfig mode allowLocalInProd =
  CacheConfig
    <$> decodeCacheDriver mode allowLocalInProd (defaultCacheConfig mode).cacheDriver
    <*> decodeMinSeconds "CACHE_DEFAULT_TTL_SECONDS" 1 (defaultCacheConfig mode).cacheDefaultTtlSeconds

decodeCacheDriver :: AppEnvMode -> Bool -> CacheDriverMode -> EnvReader CacheDriverMode
decodeCacheDriver mode allowLocalInProd fallback = EnvReader $ \src ->
  case src.lookupConfigKey "CACHE_DRIVER" of
    Nothing -> Right fallback
    Just (kind, raw) ->
      case T.toLower (T.strip raw) of
        "postgres" -> Right CacheDriverPostgres
        "redis" -> Right (CacheDriverExternal "redis")
        "memory"
          | mode == Production && not allowLocalInProd ->
              Left
                ( mkErr
                    UnsafeProductionDefault
                    "CACHE_DRIVER"
                    kind
                    "postgres or redis in Production (or set ALLOW_LOCAL_STATE_IN_PRODUCTION=true for single-instance deploys)"
                    "CACHE_DRIVER=memory is process-local and forbidden in Production unless ALLOW_LOCAL_STATE_IN_PRODUCTION=true"
                    False
                )
          | otherwise -> Right CacheDriverMemory
        other ->
          Left
            ( mkErr
                InvalidEnvValue
                "CACHE_DRIVER"
                kind
                "memory | postgres | redis"
                ("Unknown CACHE_DRIVER value: " <> T.pack (show other))
                False
            )

decodeRateLimitConfig :: AppEnvMode -> Bool -> EnvReader RateLimitConfig
decodeRateLimitConfig mode allowLocalInProd =
  let d = defaultRateLimitConfig mode
   in RateLimitConfig
        <$> decodeRateLimitDriver mode allowLocalInProd d.rateLimitDriver
        <*> decodeBoundedInt "RATE_LIMIT_API_MAX_REQUESTS" 1 100000 d.apiMaxRequests
        <*> decodeBoundedSeconds "RATE_LIMIT_API_WINDOW_SECONDS" 1 86400 d.apiWindowSeconds
        <*> decodeBoundedInt "RATE_LIMIT_WEB_MAX_REQUESTS" 1 100000 d.webMaxRequests
        <*> decodeBoundedSeconds "RATE_LIMIT_WEB_WINDOW_SECONDS" 1 86400 d.webWindowSeconds
        <*> defBool "RATE_LIMIT_FAIL_CLOSED" d.rateLimitFailClosed

decodeRateLimitDriver ::
  AppEnvMode -> Bool -> RateLimitDriverMode -> EnvReader RateLimitDriverMode
decodeRateLimitDriver mode allowLocalInProd fallback = EnvReader $ \src ->
  case src.lookupConfigKey "RATE_LIMIT_DRIVER" of
    Nothing -> Right fallback
    Just (kind, raw) ->
      case T.toLower (T.strip raw) of
        "postgres" -> Right RateLimitDriverPostgres
        "redis" -> Right (RateLimitDriverExternal "redis")
        "memory"
          | mode == Production && not allowLocalInProd ->
              Left
                ( mkErr
                    UnsafeProductionDefault
                    "RATE_LIMIT_DRIVER"
                    kind
                    "postgres or redis in Production (or set ALLOW_LOCAL_STATE_IN_PRODUCTION=true for single-instance deploys)"
                    "RATE_LIMIT_DRIVER=memory is process-local and forbidden in Production unless ALLOW_LOCAL_STATE_IN_PRODUCTION=true"
                    False
                )
          | otherwise -> Right RateLimitDriverMemory
        other ->
          Left
            ( mkErr
                InvalidEnvValue
                "RATE_LIMIT_DRIVER"
                kind
                "memory | postgres | redis"
                ("Unknown RATE_LIMIT_DRIVER value: " <> T.pack (show other))
                False
            )

decodeObservabilityConfig :: AppEnvMode -> Text -> EnvReader ObservabilityConfig
decodeObservabilityConfig mode appNameVal =
  let d = defaultObservabilityConfig mode appNameVal
   in ObservabilityConfig
        <$> decodeObsServiceName d.obsServiceName
        <*> defBool "OBS_REQUEST_LOGS" d.obsRequestLogs
        <*> defBool "OBS_TRACING_ENABLED" d.obsTracingEnabled
        <*> decodeBoundedInt "OBS_READINESS_TIMEOUT_MS" 100 30000 d.obsReadinessTimeoutMs
        <*> decodeObsExposeDebugErrors mode d.obsExposeDebugErrors

decodeObsServiceName :: Text -> EnvReader Text
decodeObsServiceName fallback = EnvReader $ \src ->
  case src.lookupConfigKey "OBS_SERVICE_NAME" of
    Nothing -> Right fallback
    Just (kind, raw)
      | hasMailControlChar raw ->
          Left
            ( mkErr
                InvalidEnvValue
                "OBS_SERVICE_NAME"
                kind
                "non-blank ASCII [a-z0-9._-] (max 64 chars)"
                "OBS_SERVICE_NAME must not contain control characters"
                False
            )
      | otherwise ->
          let trimmed = T.strip raw
           in if T.null trimmed
                || T.length trimmed > 64
                || not (T.all isAllowedObsServiceChar trimmed)
                then
                  Left
                    ( mkErr
                        InvalidEnvValue
                        "OBS_SERVICE_NAME"
                        kind
                        "non-blank ASCII [a-z0-9._-] (max 64 chars)"
                        ("Invalid OBS_SERVICE_NAME: " <> T.pack (show trimmed))
                        False
                    )
                else Right trimmed
  where
    isAllowedObsServiceChar c =
      isAsciiLower c || isDigit c || c == '.' || c == '_' || c == '-'

decodeObsExposeDebugErrors :: AppEnvMode -> Bool -> EnvReader Bool
decodeObsExposeDebugErrors mode fallback = EnvReader $ \src ->
  case src.lookupConfigKey "OBS_EXPOSE_DEBUG_ERRORS" of
    Nothing -> Right fallback
    Just (kind, raw) ->
      case parseBoolField "OBS_EXPOSE_DEBUG_ERRORS" kind raw of
        Left errs -> Left errs
        Right True
          | mode == Production ->
              Left
                ( mkErr
                    UnsafeProductionDefault
                    "OBS_EXPOSE_DEBUG_ERRORS"
                    kind
                    "false in Production"
                    "OBS_EXPOSE_DEBUG_ERRORS=true is forbidden in Production so internal exceptions are never exposed"
                    False
                )
        Right b -> Right b

loadCoreConfig :: Maybe FilePath -> IO (Either [ConfigError] CoreConfig)
loadCoreConfig mEnvPath = do
  srcResult <- loadConfigSource mEnvPath
  pure (srcResult >>= (`runEnvReader` decodeCoreConfig))

loadCoreConfigOrExit :: Maybe FilePath -> IO CoreConfig
loadCoreConfigOrExit mEnvPath = do
  res <- loadCoreConfig mEnvPath
  case res of
    Right cfg -> pure cfg
    Left errs -> do
      TIO.hPutStrLn stderr (renderConfigErrors errs)
      hFlush stderr
      exitWith (ExitFailure 2)

computeConfigFingerprint :: CoreConfig -> ConfigFingerprint
computeConfigFingerprint cfg =
  let raw =
        BS8.intercalate
          "|"
          [ BS8.pack (show cfg.appEnv)
          , TE.encodeUtf8 cfg.appBaseUrl
          , TE.encodeUtf8 cfg.server.host
          , BS8.pack (show cfg.server.port)
          , BS8.pack (show cfg.server.requestTimeout)
          , BS8.pack (show cfg.server.maxRequestBodyBytes)
          , BS8.pack (show cfg.server.gracefulShutdownTimeout)
          , BS8.pack (show cfg.server.trustProxyHeaders)
          , TE.encodeUtf8 (T.intercalate "," cfg.server.trustedProxyCidrs)
          , BS8.pack (show cfg.dbDialect)
          , exposeDatabaseUrl cfg.databaseUrl
          , BS8.pack (show cfg.dbBusyTimeoutMs)
          , exposeSecret cfg.sessionSecret
          , TE.encodeUtf8 cfg.assetVersion
          , BS8.pack (show cfg.pool.maxConnections)
          , BS8.pack (show cfg.pool.idleSeconds)
          , BS8.pack (show cfg.pool.stripeCount)
          , BS8.pack (show cfg.auth)
          , BS8.pack (show cfg.mail.mailDriver)
          , TE.encodeUtf8 cfg.mail.mailFromAddress
          , TE.encodeUtf8 cfg.mail.mailFromName
          , BS8.pack cfg.mail.mailCaptureDir
          , BS8.pack (show cfg.queue.queueWorkersEnabled)
          , TE.encodeUtf8 (T.intercalate "," cfg.queue.queueNames)
          , BS8.pack (show cfg.queue.queueWorkerConcurrency)
          , BS8.pack (show cfg.queue.queuePollIntervalMs)
          , BS8.pack (show cfg.queue.queueLeaseSeconds)
          , BS8.pack (show cfg.queue.queueHeartbeatSeconds)
          , BS8.pack (show cfg.queue.queueDefaultMaxAttempts)
          , BS8.pack (show cfg.queue.queueDefaultTimeoutSeconds)
          , BS8.pack (show cfg.queue.queueBackoffBaseSeconds)
          , BS8.pack (show cfg.queue.queueBackoffMaxSeconds)
          , BS8.pack (show cfg.queue.queueDrainTimeoutSeconds)
          , BS8.pack (show cfg.schedule.schedulerDistributedLocks)
          , BS8.pack (show cfg.schedule.schedulerTickSeconds)
          , BS8.pack (show cfg.schedule.schedulerLeaseSeconds)
          , BS8.pack (show cfg.cache.cacheDriver)
          , BS8.pack (show cfg.cache.cacheDefaultTtlSeconds)
          , BS8.pack (show cfg.rateLimit.rateLimitDriver)
          , BS8.pack (show cfg.rateLimit.apiMaxRequests)
          , BS8.pack (show cfg.rateLimit.apiWindowSeconds)
          , BS8.pack (show cfg.rateLimit.webMaxRequests)
          , BS8.pack (show cfg.rateLimit.webWindowSeconds)
          , BS8.pack (show cfg.rateLimit.rateLimitFailClosed)
          , BS8.pack (show cfg.allowLocalStateInProduction)
          , TE.encodeUtf8 cfg.observability.obsServiceName
          , BS8.pack (show cfg.observability.obsRequestLogs)
          , BS8.pack (show cfg.observability.obsTracingEnabled)
          , BS8.pack (show cfg.observability.obsReadinessTimeoutMs)
          , BS8.pack (show cfg.observability.obsExposeDebugErrors)
          ]
   in ConfigFingerprint (convertToBase Base16 (hashWith SHA256 raw))

renderConfigErrors :: [ConfigError] -> Text
renderConfigErrors errs =
  T.unlines $
    ("Configuration error(s) detected (" <> T.pack (show (length errs)) <> "):")
      : map renderOne errs
  where
    renderOne e =
      "  - ["
        <> renderKind e.errKind
        <> "] "
        <> e.errKey
        <> " ("
        <> renderSource e.errSource
        <> "): "
        <> e.errMessage
        <> " [expected: "
        <> e.errExpected
        <> "]"
        <> if e.errRedacted then " [redacted]" else ""

    renderKind kind =
      case kind of
        MissingEnvVar -> "MissingEnvVar"
        InvalidEnvValue -> "InvalidEnvValue"
        UnsafeProductionDefault -> "UnsafeProductionDefault"
        ExtensionConfigError -> "ExtensionConfigError"
        DotEnvParseError -> "DotEnvParseError"

    renderSource srcKind =
      case srcKind of
        SourceProcessEnv -> "process env"
        SourceDotEnv path -> ".env:" <> T.pack path
        SourceDefault -> "default"

renderRedactedSummary :: CoreConfig -> Text
renderRedactedSummary cfg =
  T.unlines
    [ "Haskavel startup configuration:"
    , "  appEnv:          " <> T.pack (show cfg.appEnv)
    , "  appName:         " <> cfg.appName
    , "  appBaseUrl:      " <> cfg.appBaseUrl
    , "  listen:          " <> cfg.server.host <> ":" <> T.pack (show cfg.server.port)
    , "  requestTimeout:  " <> T.pack (show cfg.server.requestTimeout)
    , "  maxBodyBytes:    " <> T.pack (show cfg.server.maxRequestBodyBytes)
    , "  shutdownTimeout: " <> T.pack (show cfg.server.gracefulShutdownTimeout)
    , "  trustProxy:      " <> T.pack (show cfg.server.trustProxyHeaders)
    , "  trustedCidrs:    " <> T.intercalate ", " cfg.server.trustedProxyCidrs
    , "  dbDialect:       " <> T.pack (show cfg.dbDialect)
    , "  databaseUrl:     " <> redactDatabaseUrl (exposeDatabaseUrl cfg.databaseUrl)
    , "  sessionSecret:   <REDACTED>"
    , "  dbPoolMax:       " <> T.pack (show cfg.pool.maxConnections)
    , "  sessionDriver:   " <> T.pack (show cfg.auth.sessionDriver)
    , "  mailDriver:      " <> T.pack (show cfg.mail.mailDriver)
    , "  mailFromAddress: " <> cfg.mail.mailFromAddress
    , "  mailFromName:    " <> cfg.mail.mailFromName
    , "  mailCaptureDir:  " <> T.pack cfg.mail.mailCaptureDir
    , "  queueWorkers:    " <> T.pack (show cfg.queue.queueWorkersEnabled)
    , "  queueNames:      " <> T.intercalate "," cfg.queue.queueNames
    , "  queueConcur:     " <> T.pack (show cfg.queue.queueWorkerConcurrency)
    , "  queuePollMs:     " <> T.pack (show cfg.queue.queuePollIntervalMs)
    , "  queueLease:      " <> T.pack (show cfg.queue.queueLeaseSeconds)
    , "  queueHeartbeat:  " <> T.pack (show cfg.queue.queueHeartbeatSeconds)
    , "  queueMaxAtt:     " <> T.pack (show cfg.queue.queueDefaultMaxAttempts)
    , "  queueTimeout:    " <> T.pack (show cfg.queue.queueDefaultTimeoutSeconds)
    , "  queueBackoff:    "
        <> T.pack (show cfg.queue.queueBackoffBaseSeconds)
        <> ".."
        <> T.pack (show cfg.queue.queueBackoffMaxSeconds)
    , "  queueDrain:      " <> T.pack (show cfg.queue.queueDrainTimeoutSeconds)
    , "  schedDistLocks:  " <> T.pack (show cfg.schedule.schedulerDistributedLocks)
    , "  schedTick:       " <> T.pack (show cfg.schedule.schedulerTickSeconds)
    , "  schedLease:      " <> T.pack (show cfg.schedule.schedulerLeaseSeconds)
    , "  cacheDriver:     " <> T.pack (show cfg.cache.cacheDriver)
    , "  cacheDefaultTtl: " <> T.pack (show cfg.cache.cacheDefaultTtlSeconds)
    , "  rateLimitDriver: " <> T.pack (show cfg.rateLimit.rateLimitDriver)
    , "  rateLimitApi:    "
        <> T.pack (show cfg.rateLimit.apiMaxRequests)
        <> "/"
        <> T.pack (show cfg.rateLimit.apiWindowSeconds)
    , "  rateLimitWeb:    "
        <> T.pack (show cfg.rateLimit.webMaxRequests)
        <> "/"
        <> T.pack (show cfg.rateLimit.webWindowSeconds)
    , "  rateLimitFailCl: " <> T.pack (show cfg.rateLimit.rateLimitFailClosed)
    , "  allowLocalProd:  " <> T.pack (show cfg.allowLocalStateInProduction)
    , "  obsServiceName:  " <> cfg.observability.obsServiceName
    , "  obsRequestLogs:  " <> T.pack (show cfg.observability.obsRequestLogs)
    , "  obsTracing:      " <> T.pack (show cfg.observability.obsTracingEnabled)
    , "  obsReadyTimeout: " <> T.pack (show cfg.observability.obsReadinessTimeoutMs) <> "ms"
    , "  obsDebugErrors:  " <> T.pack (show cfg.observability.obsExposeDebugErrors)
    , "  logLevel:        " <> T.pack (show cfg.logLevel)
    ]
