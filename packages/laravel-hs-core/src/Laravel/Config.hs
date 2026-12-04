module Laravel.Config (
  AppEnvMode (..),
  AppMode,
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
import Data.Char (isSpace)
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Data.Time (NominalDiffTime)
import Laravel.Config.Secret (
  DatabaseUrl,
  Secret,
  exposeDatabaseUrl,
  exposeSecret,
  mkDatabaseUrl,
  mkSecret,
  redactDatabaseUrl,
 )
import Laravel.Services (LogLevel (..))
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

parseIntField :: Text -> ConfigSourceKind -> Text -> Either [ConfigError] Int
parseIntField key kind raw =
  let trimmed = T.strip raw
   in case readMaybe (T.unpack trimmed) of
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
       in case readMaybe @Int64 (T.unpack trimmed) of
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
            case Map.lookup "LARAVEL_ENV_FILE" liveMap of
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
                  "LARAVEL_ENV_FILE"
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
                  "LARAVEL_ENV_FILE"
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
                      "LARAVEL_ENV_FILE"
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
  }
  deriving stock (Eq, Show)

data PoolConfig = PoolConfig
  { maxConnections :: !Int
  , idleSeconds :: !NominalDiffTime
  , stripeCount :: !(Maybe Int)
  }
  deriving stock (Eq, Show)

data CoreConfig = CoreConfig
  { appEnv :: !AppEnvMode
  , appName :: !Text
  , appBaseUrl :: !Text
  , server :: !ServerConfig
  , databaseUrl :: !DatabaseUrl
  , sessionSecret :: !(Secret ByteString)
  , assetVersion :: !Text
  , pool :: !PoolConfig
  , logLevel :: !LogLevel
  }
  deriving stock (Show)

newtype ConfigFingerprint = ConfigFingerprint {unConfigFingerprint :: ByteString}
  deriving stock (Eq, Ord, Show)

defaultDevDatabaseUrl :: ByteString
defaultDevDatabaseUrl = "postgresql://postgres:postgres@127.0.0.1:5432/laravel_hs_dev"

defaultDevSessionSecret :: ByteString
defaultDevSessionSecret = "laravel-hs-dev-only-session-secret-0123456789abcdef"

knownPlaceholderSecrets :: [ByteString]
knownPlaceholderSecrets =
  [ defaultDevSessionSecret
  , "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"
  , "development-placeholder-secret"
  , "changeme"
  , "secret"
  ]

defaultCoreConfig :: CoreConfig
defaultCoreConfig =
  CoreConfig
    { appEnv = Development
    , appName = "Laravel Haskell"
    , appBaseUrl = "http://127.0.0.1:3000"
    , server =
        ServerConfig
          { host = "127.0.0.1"
          , port = 3000
          , requestTimeout = 30
          , maxRequestBodyBytes = 1048576
          , gracefulShutdownTimeout = 15
          , trustProxyHeaders = False
          }
    , databaseUrl = mkDatabaseUrl defaultDevDatabaseUrl
    , sessionSecret = mkSecret defaultDevSessionSecret
    , assetVersion = "dev"
    , pool =
        PoolConfig
          { maxConnections = 4
          , idleSeconds = 30
          , stripeCount = Nothing
          }
    , logLevel = LogDebug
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
decodeCoreFields mode =
  CoreConfig mode
    <$> defText "APP_NAME" "Laravel Haskell"
    <*> decodeAppBaseUrl mode
    <*> decodeServerConfig mode
    <*> decodeDatabaseUrl mode
    <*> decodeSessionSecret mode
    <*> defText "ASSET_VERSION" (if mode == Production then "v1" else "dev")
    <*> decodePoolConfig mode
    <*> decodeLogLevel mode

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
decodeServerConfig mode =
  ServerConfig
    <$> defText "HTTP_HOST" (if mode == Production then "0.0.0.0" else "127.0.0.1")
    <*> decodePort
    <*> defSeconds "HTTP_REQUEST_TIMEOUT_SECONDS" 30
    <*> decodeMaxBodyBytes
    <*> defSeconds "SHUTDOWN_TIMEOUT_SECONDS" 15
    <*> defBool "TRUST_PROXY_HEADERS" False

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
       in case readMaybe @Int64 (T.unpack trimmed) of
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

decodeDatabaseUrl :: AppEnvMode -> EnvReader DatabaseUrl
decodeDatabaseUrl mode = EnvReader $ \src ->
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
      case validateDatabaseUrlValue "DATABASE_URL" kind raw of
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

decodePoolConfig :: AppEnvMode -> EnvReader PoolConfig
decodePoolConfig mode =
  PoolConfig
    <$> decodePoolMaxConnections mode
    <*> decodePoolIdleSeconds mode
    <*> decodePoolStripes

decodePoolMaxConnections :: AppEnvMode -> EnvReader Int
decodePoolMaxConnections mode = EnvReader $ \src ->
  let fallback =
        case mode of
          Development -> 4
          Test -> 2
          Production -> 10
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
          , exposeDatabaseUrl cfg.databaseUrl
          , exposeSecret cfg.sessionSecret
          , TE.encodeUtf8 cfg.assetVersion
          , BS8.pack (show cfg.pool.maxConnections)
          , BS8.pack (show cfg.pool.idleSeconds)
          , BS8.pack (show cfg.pool.stripeCount)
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
    [ "Laravel Haskell startup configuration:"
    , "  appEnv:          " <> T.pack (show cfg.appEnv)
    , "  appName:         " <> cfg.appName
    , "  appBaseUrl:      " <> cfg.appBaseUrl
    , "  listen:          " <> cfg.server.host <> ":" <> T.pack (show cfg.server.port)
    , "  requestTimeout:  " <> T.pack (show cfg.server.requestTimeout)
    , "  maxBodyBytes:    " <> T.pack (show cfg.server.maxRequestBodyBytes)
    , "  shutdownTimeout: " <> T.pack (show cfg.server.gracefulShutdownTimeout)
    , "  databaseUrl:     " <> redactDatabaseUrl (exposeDatabaseUrl cfg.databaseUrl)
    , "  sessionSecret:   <REDACTED>"
    , "  dbPoolMax:       " <> T.pack (show cfg.pool.maxConnections)
    , "  logLevel:        " <> T.pack (show cfg.logLevel)
    ]
