{- |
Module      : Haskavel.Driver.Redis.Config
Description : Redacted Redis/Valkey configuration, strict TLS client parameters, and pool lifecycle.
License     : MIT

Parses and validates Redis/Valkey environment settings, enforces TLS in Production,
rejects multi-slot Redis Cluster deployments cleanly in v1, and manages bounded
@Database.Redis.Connection@ pools inside 'ResourceScope'.
-}
module Haskavel.Driver.Redis.Config (
  redisDriverVersion,
  RedisUrl,
  mkRedisUrl,
  exposeRedisUrl,
  redactRedisUrl,
  RedisKeyPrefix,
  defaultRedisKeyPrefix,
  mkRedisKeyPrefix,
  unRedisKeyPrefix,
  RedisConfig (..),
  RedisErrorKind (..),
  RedisDriverError (..),
  RedisConn (..),
  parseRedisConfig,
  parseRedisConfigForMode,
  isRedisDriverRequested,
  buildRedisTlsParams,
  buildHedisConnectInfo,
  redactRedisSecrets,
  classifyRedisException,
  trySync,
  verifyRedisPingAuth,
  connectRedisConn,
  closeRedisConn,
  acquireRedisConn,
  runRedisWithTimeout,
  assertSingleShardTopology,
) where

import Control.Exception (
  Exception,
  SomeAsyncException,
  SomeException,
  fromException,
  onException,
  throwIO,
  try,
 )
import Control.Monad (when)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BS8
import Data.Char (isAsciiLower, isAsciiUpper, isDigit, isSpace, ord)
import Data.Default.Class (def)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (NominalDiffTime)
import Data.X509.CertificateStore (readCertificateStore)
import Database.Redis qualified as R
import Haskavel.Config (
  AppEnvMode (..),
  ConfigError (..),
  ConfigErrorKind (..),
  ConfigSource (..),
  ConfigSourceKind (..),
 )
import Haskavel.Config.Secret (Secret, eqSecretText, exposeSecret, mkSecret)
import Haskavel.Core.Lifecycle (ResourceScope, acquireInScope, raceWithDeadline)
import Network.HTTP.Types.URI (urlDecode)
import Network.Socket (PortNumber)
import Network.TLS qualified as TLS
import Network.TLS.Extra.Cipher (ciphersuite_default)
import System.X509 (getSystemCertificateStore)
import Text.Read (readMaybe)

redisDriverVersion :: Text
redisDriverVersion = "haskavel-driver-redis/0.3.0.0"

{- | Redacted Redis/Valkey connection URL wrapper.
Its 'Show' instance never exposes credentials or query parameters.
-}
newtype RedisUrl = RedisUrl (Secret Text)

instance Show RedisUrl where
  show _ = "RedisUrl <REDACTED>"

instance Eq RedisUrl where
  RedisUrl a == RedisUrl b = eqSecretText a b

mkRedisUrl :: Text -> RedisUrl
mkRedisUrl = RedisUrl . mkSecret

exposeRedisUrl :: RedisUrl -> Text
exposeRedisUrl (RedisUrl s) = exposeSecret s

-- | Redacts embedded credentials from a @redis://@ or @rediss://@ URI for logs and CLI status output.
redactRedisUrl :: Text -> Text
redactRedisUrl raw =
  let trimmed = T.strip raw
      (schemePart, rest) =
        case T.stripPrefix "rediss://" trimmed of
          Just r -> ("rediss://", r)
          Nothing ->
            case T.stripPrefix "redis://" trimmed of
              Just r -> ("redis://", r)
              Nothing -> ("", trimmed)
      (withoutFrag, _) = T.breakOn "#" rest
      (withoutQuery, _) = T.breakOn "?" withoutFrag
      (authority, pathPart) = T.breakOn "/" withoutQuery
   in if T.null schemePart
        then "<REDACTED>"
        else case T.breakOnEnd "@" authority of
          (beforeAt, hostPort)
            | not (T.null beforeAt) ->
                let userInfo = T.dropEnd 1 beforeAt
                    redactedUserInfo =
                      case T.breakOn ":" userInfo of
                        (u, passPart)
                          | not (T.null passPart) && not (T.null u) -> u <> ":<REDACTED>"
                          | not (T.null passPart) -> ":<REDACTED>"
                          | otherwise -> "<REDACTED>"
                 in schemePart <> redactedUserInfo <> "@" <> hostPort <> pathPart
          _ -> schemePart <> authority <> pathPart

{- | Validated Redis key namespace prefix (bounded ASCII @[A-Za-z0-9:_-]@,
max 64 chars, required trailing colon @:@ so adjacent prefixes never collide).
-}
newtype RedisKeyPrefix = RedisKeyPrefix
  { rawKeyPrefix :: Text
  }
  deriving stock (Eq, Ord, Show)

defaultRedisKeyPrefix :: RedisKeyPrefix
defaultRedisKeyPrefix = RedisKeyPrefix "haskavel:"

unRedisKeyPrefix :: RedisKeyPrefix -> Text
unRedisKeyPrefix p = p.rawKeyPrefix

mkRedisKeyPrefix :: Text -> Either Text RedisKeyPrefix
mkRedisKeyPrefix raw =
  let trimmed = T.strip raw
      isAllowed c =
        isAsciiLower c
          || isAsciiUpper c
          || isDigit c
          || c == ':'
          || c == '-'
          || c == '_'
   in if raw /= trimmed
        then Left "REDIS_KEY_PREFIX must not have leading or trailing whitespace"
        else
          if T.null raw
            then Left "REDIS_KEY_PREFIX must not be empty"
            else
              if T.length raw > 64
                then Left "REDIS_KEY_PREFIX must not exceed 64 characters"
                else
                  if not (T.all isAllowed raw)
                    then Left "REDIS_KEY_PREFIX must contain only ASCII [A-Za-z0-9:_-]"
                    else
                      if not (":" `T.isSuffixOf` raw)
                        then Left "REDIS_KEY_PREFIX must end with ':' so key namespaces never overlap"
                        else Right (RedisKeyPrefix raw)

data RedisConfig = RedisConfig
  { redisUrl :: !RedisUrl
  , redisSchemeTls :: !Bool
  , redisHost :: !Text
  , redisPort :: !Int
  , redisUsername :: !(Maybe Text)
  , redisPassword :: !(Maybe (Secret Text))
  , redisDatabase :: !Integer
  , redisCaFile :: !(Maybe FilePath)
  , redisKeyPrefix :: !RedisKeyPrefix
  , redisMaxConnections :: !Int
  , redisConnectTimeoutMs :: !Int
  , redisCommandTimeoutMs :: !Int
  , redisAllowInsecurePlaintext :: !Bool
  }
  deriving stock (Show)

instance Eq RedisConfig where
  a == b =
    a.redisUrl == b.redisUrl
      && a.redisSchemeTls == b.redisSchemeTls
      && a.redisHost == b.redisHost
      && a.redisPort == b.redisPort
      && a.redisUsername == b.redisUsername
      && eqMaybeSecret a.redisPassword b.redisPassword
      && a.redisDatabase == b.redisDatabase
      && a.redisCaFile == b.redisCaFile
      && a.redisKeyPrefix == b.redisKeyPrefix
      && a.redisMaxConnections == b.redisMaxConnections
      && a.redisConnectTimeoutMs == b.redisConnectTimeoutMs
      && a.redisCommandTimeoutMs == b.redisCommandTimeoutMs
      && a.redisAllowInsecurePlaintext == b.redisAllowInsecurePlaintext
    where
      eqMaybeSecret Nothing Nothing = True
      eqMaybeSecret (Just x) (Just y) = eqSecretText x y
      eqMaybeSecret _ _ = False

data RedisErrorKind
  = RedisConnectionError
  | RedisTlsError
  | RedisAuthError
  | RedisTimeoutError
  | RedisProtocolError
  | RedisClusterUnsupported
  deriving stock (Eq, Show)

data RedisDriverError = RedisDriverError
  { redisErrKind :: !RedisErrorKind
  , redisErrHost :: !Text
  , redisErrPort :: !Int
  , redisErrMessage :: !Text
  }
  deriving stock (Eq, Show)

instance Exception RedisDriverError

data RedisConn = RedisConn
  { redisRawConn :: !R.Connection
  , redisConfig :: !RedisConfig
  }

hasControlChar :: Text -> Bool
hasControlChar = T.any (\c -> let code = ord c in code < 0x20 || code == 0x7f)

mkRedisErr :: ConfigErrorKind -> Text -> ConfigSourceKind -> Text -> Text -> Bool -> ConfigError
mkRedisErr kind key srcKind expected msg redacted =
  ConfigError
    { errKind = kind
    , errKey = key
    , errSource = srcKind
    , errExpected = expected
    , errMessage = msg
    , errRedacted = redacted
    }

inferAppEnvMode :: ConfigSource -> AppEnvMode
inferAppEnvMode src =
  case src.lookupConfigKey "APP_ENV" of
    Just (_, raw) ->
      case T.toLower (T.strip raw) of
        "production" -> Production
        "test" -> Test
        _ -> Development
    Nothing -> Development

-- | Returns True when any of CACHE_DRIVER, SESSION_DRIVER, RATE_LIMIT_DRIVER, or BROADCAST_DRIVER selects @"redis"@.
isRedisDriverRequested :: ConfigSource -> Bool
isRedisDriverRequested src =
  any
    ( \key ->
        case src.lookupConfigKey key of
          Just (_, raw) -> T.toLower (T.strip raw) == "redis"
          Nothing -> False
    )
    ["CACHE_DRIVER", "SESSION_DRIVER", "RATE_LIMIT_DRIVER", "BROADCAST_DRIVER"]

data ParsedRedisUri = ParsedRedisUri
  { uriTls :: !Bool
  , uriHost :: !Text
  , uriPort :: !Int
  , uriUser :: !(Maybe Text)
  , uriPass :: !(Maybe (Secret Text))
  , uriDb :: !Integer
  }

percentDecodeText :: Text -> Text
percentDecodeText = TE.decodeUtf8Lenient . urlDecode False . TE.encodeUtf8

parseRedisUri :: Text -> Either Text ParsedRedisUri
parseRedisUri rawInput
  | hasControlChar rawInput || T.any isSpace (T.strip rawInput) =
      Left "REDIS_URL must not contain whitespace or control characters (value redacted)"
  | otherwise = do
      let trimmed = T.strip rawInput
      (isTls, afterScheme) <-
        case T.stripPrefix "rediss://" trimmed of
          Just r -> Right (True, r)
          Nothing ->
            case T.stripPrefix "redis://" trimmed of
              Just r -> Right (False, r)
              Nothing -> Left "REDIS_URL must begin with redis:// or rediss:// (value redacted)"
      let (authorityAndPath, _queryPart) = T.breakOn "?" afterScheme
          (authority, rawPath) = T.breakOn "/" authorityAndPath
      when (T.null authority) $
        Left "REDIS_URL is missing host authority (value redacted)"
      (mUser, mPass, hostPort) <-
        case T.breakOnEnd "@" authority of
          (beforeAt, hp)
            | not (T.null beforeAt) ->
                let userInfo = T.dropEnd 1 beforeAt
                 in case T.breakOn ":" userInfo of
                      (rawUser, colonAndPass)
                        | T.null colonAndPass ->
                            let decPass = percentDecodeText rawUser
                             in if T.null decPass
                                  then Right (Nothing, Nothing, hp)
                                  else Right (Nothing, Just (mkSecret decPass), hp)
                        | otherwise ->
                            let decUser = percentDecodeText rawUser
                                decPass = percentDecodeText (T.drop 1 colonAndPass)
                                uMaybe = if T.null decUser then Nothing else Just decUser
                                pMaybe = if T.null decPass then Nothing else Just (mkSecret decPass)
                             in Right (uMaybe, pMaybe, hp)
          _ -> Right (Nothing, Nothing, authority)
      (hostTxt, portNum) <- parseHostPort hostPort
      dbNum <- parseDbPath rawPath
      Right
        ParsedRedisUri
          { uriTls = isTls
          , uriHost = hostTxt
          , uriPort = portNum
          , uriUser = mUser
          , uriPass = mPass
          , uriDb = dbNum
          }

parseHostPort :: Text -> Either Text (Text, Int)
parseHostPort hp
  | T.null hp = Left "REDIS_URL is missing hostname (value redacted)"
  | "[" `T.isPrefixOf` hp =
      case T.breakOn "]" (T.drop 1 hp) of
        (ipv6Host, rest)
          | T.null rest || T.null ipv6Host ->
              Left "REDIS_URL contains malformed IPv6 host literal (value redacted)"
          | otherwise ->
              let afterBracket = T.drop 1 rest
               in if T.null afterBracket
                    then Right (ipv6Host, 6379)
                    else case T.stripPrefix ":" afterBracket of
                      Just portTxt -> (ipv6Host,) <$> parsePortTxt portTxt
                      Nothing -> Left "REDIS_URL contains invalid characters after IPv6 host (value redacted)"
  | otherwise =
      case T.breakOn ":" hp of
        (hostOnly, rest)
          | T.null hostOnly -> Left "REDIS_URL is missing hostname (value redacted)"
          | T.null rest -> Right (hostOnly, 6379)
          | otherwise -> (hostOnly,) <$> parsePortTxt (T.drop 1 rest)
  where
    parsePortTxt txt =
      case readMaybe @Integer (T.unpack txt) of
        Just p | p >= 1 && p <= 65535 -> Right (fromIntegral p)
        _ -> Left "REDIS_URL port must be an integer in 1..65535 (value redacted)"

parseDbPath :: Text -> Either Text Integer
parseDbPath rawPath =
  case T.stripPrefix "/" rawPath of
    Nothing -> Right 0
    Just rest
      | T.null rest -> Right 0
      | otherwise ->
          case readMaybe @Integer (T.unpack rest) of
            Just dbIdx | dbIdx >= 0 && dbIdx <= 255 -> Right dbIdx
            _ -> Left "REDIS_URL database index must be an integer in 0..255 (value redacted)"

parseBoolEnv :: Text -> Bool -> ConfigSource -> Either ConfigError Bool
parseBoolEnv key fallback src =
  case src.lookupConfigKey key of
    Nothing -> Right fallback
    Just (kind, raw) ->
      case T.toLower (T.strip raw) of
        "true" -> Right True
        "1" -> Right True
        "yes" -> Right True
        "false" -> Right False
        "0" -> Right False
        "no" -> Right False
        other ->
          Left
            ( mkRedisErr
                InvalidEnvValue
                key
                kind
                "true | false | 1 | 0 | yes | no"
                ("Invalid boolean value: " <> T.pack (show other))
                False
            )

parseBoundedIntEnv :: Text -> Int -> Int -> Int -> ConfigSource -> Either ConfigError Int
parseBoundedIntEnv key lo hi fallback src =
  case src.lookupConfigKey key of
    Nothing -> Right fallback
    Just (kind, raw) ->
      let trimmed = T.strip raw
       in case readMaybe @Integer (T.unpack trimmed) of
            Just n
              | n >= toInteger lo && n <= toInteger hi -> Right (fromIntegral n)
            _ ->
              Left
                ( mkRedisErr
                    InvalidEnvValue
                    key
                    kind
                    ("integer in " <> T.pack (show lo) <> ".." <> T.pack (show hi))
                    ("Invalid " <> key <> " value: " <> T.pack (show trimmed))
                    False
                )

parseCaFileEnv :: ConfigSource -> Either ConfigError (Maybe FilePath)
parseCaFileEnv src =
  case src.lookupConfigKey "REDIS_CA_FILE" of
    Nothing -> Right Nothing
    Just (kind, raw)
      | hasControlChar raw ->
          Left
            ( mkRedisErr
                InvalidEnvValue
                "REDIS_CA_FILE"
                kind
                "readable PEM file path without control characters"
                "REDIS_CA_FILE must not contain control characters"
                False
            )
      | otherwise ->
          let trimmed = T.strip raw
           in if T.null trimmed then Right Nothing else Right (Just (T.unpack trimmed))

parseKeyPrefixEnv :: ConfigSource -> Either ConfigError RedisKeyPrefix
parseKeyPrefixEnv src =
  case src.lookupConfigKey "REDIS_KEY_PREFIX" of
    Nothing -> Right defaultRedisKeyPrefix
    Just (kind, raw) ->
      case mkRedisKeyPrefix raw of
        Right p -> Right p
        Left errMsg ->
          Left
            ( mkRedisErr
                InvalidEnvValue
                "REDIS_KEY_PREFIX"
                kind
                "ASCII [A-Za-z0-9:_-] (<= 64 chars) ending with ':'"
                errMsg
                False
            )

parseRedisConfig :: ConfigSource -> Either [ConfigError] RedisConfig
parseRedisConfig src = parseRedisConfigForMode (inferAppEnvMode src) src

parseRedisConfigForMode :: AppEnvMode -> ConfigSource -> Either [ConfigError] RedisConfig
parseRedisConfigForMode envMode src =
  let eAllowPlain = parseBoolEnv "REDIS_ALLOW_INSECURE_PLAINTEXT" False src
      allowPlain = either (const False) id eAllowPlain
      eUrl =
        case src.lookupConfigKey "REDIS_URL" of
          Nothing ->
            Left
              ( mkRedisErr
                  MissingEnvVar
                  "REDIS_URL"
                  SourceProcessEnv
                  "redis:// or rediss:// connection URL"
                  "Missing required REDIS_URL environment variable"
                  True
              )
          Just (kind, raw) ->
            case parseRedisUri raw of
              Left errMsg ->
                Left
                  ( mkRedisErr
                      InvalidEnvValue
                      "REDIS_URL"
                      kind
                      "redis:// or rediss:// URI"
                      errMsg
                      True
                  )
              Right parsed
                | envMode == Production && not parsed.uriTls && not allowPlain ->
                    Left
                      ( mkRedisErr
                          UnsafeProductionDefault
                          "REDIS_URL"
                          kind
                          "rediss:// TLS URL in Production (or set REDIS_ALLOW_INSECURE_PLAINTEXT=true for private loopback/VPC)"
                          "Plaintext redis:// is forbidden in Production; use rediss:// or explicitly set REDIS_ALLOW_INSECURE_PLAINTEXT=true"
                          True
                      )
                | otherwise -> Right (mkRedisUrl (T.strip raw), parsed)
      eCaFile = parseCaFileEnv src
      ePrefix = parseKeyPrefixEnv src
      eMaxConn = parseBoundedIntEnv "REDIS_MAX_CONNECTIONS" 1 256 16 src
      eConnMs = parseBoundedIntEnv "REDIS_CONNECT_TIMEOUT_MS" 100 30000 2000 src
      eCmdMs = parseBoundedIntEnv "REDIS_COMMAND_TIMEOUT_MS" 50 15000 1500 src
      allErrs =
        toListErr eUrl
          <> toListErr eCaFile
          <> toListErr ePrefix
          <> toListErr eMaxConn
          <> toListErr eConnMs
          <> toListErr eCmdMs
          <> toListErr eAllowPlain
   in case (eUrl, eCaFile, ePrefix, eMaxConn, eConnMs, eCmdMs, eAllowPlain) of
        ( Right (rUrl, parsed)
          , Right caFile
          , Right prefix
          , Right maxConn
          , Right connMs
          , Right cmdMs
          , Right allowPlainVal
          )
            | null allErrs ->
                Right
                  RedisConfig
                    { redisUrl = rUrl
                    , redisSchemeTls = parsed.uriTls
                    , redisHost = parsed.uriHost
                    , redisPort = parsed.uriPort
                    , redisUsername = parsed.uriUser
                    , redisPassword = parsed.uriPass
                    , redisDatabase = parsed.uriDb
                    , redisCaFile = caFile
                    , redisKeyPrefix = prefix
                    , redisMaxConnections = maxConn
                    , redisConnectTimeoutMs = connMs
                    , redisCommandTimeoutMs = cmdMs
                    , redisAllowInsecurePlaintext = allowPlainVal
                    }
        _ -> Left allErrs
  where
    toListErr :: Either ConfigError a -> [ConfigError]
    toListErr = either (: []) (const [])

{- | Builds strict TLS @ClientParams@ with explicit SNI host verification
against either the system trust store or an optional @REDIS_CA_FILE@ PEM bundle.
Default certificate chain and hostname validation always remain enabled.
-}
buildRedisTlsParams :: Text -> Maybe FilePath -> IO TLS.ClientParams
buildRedisTlsParams hostTxt mCaFile = do
  caStore <-
    case mCaFile of
      Nothing -> getSystemCertificateStore
      Just caPath -> do
        mStore <- readCertificateStore caPath
        case mStore of
          Just store -> pure store
          Nothing ->
            throwIO
              RedisDriverError
                { redisErrKind = RedisTlsError
                , redisErrHost = hostTxt
                , redisErrPort = 6379
                , redisErrMessage = "Failed to load PEM certificate bundle from REDIS_CA_FILE: " <> T.pack caPath
                }
  let baseParams = TLS.defaultParamsClient (T.unpack hostTxt) BS8.empty
  pure
    baseParams
      { TLS.clientSupported = def {TLS.supportedCiphers = ciphersuite_default}
      , TLS.clientShared = def {TLS.sharedCAStore = caStore}
      }

buildHedisConnectInfo :: RedisConfig -> Int -> Maybe TLS.ClientParams -> R.ConnectInfo
buildHedisConnectInfo cfg maxConns mTlsParams =
  let connTimeoutSecs :: NominalDiffTime
      connTimeoutSecs = fromIntegral (max 100 cfg.redisConnectTimeoutMs) / 1000
      portNum :: PortNumber
      portNum = fromIntegral cfg.redisPort
   in R.defaultConnectInfo
        { R.connectAddr = R.ConnectAddrHostPort (T.unpack cfg.redisHost) portNum
        , R.connectUsername = TE.encodeUtf8 <$> cfg.redisUsername
        , R.connectAuth = TE.encodeUtf8 . exposeSecret <$> cfg.redisPassword
        , R.connectDatabase = cfg.redisDatabase
        , R.connectMaxConnections = max 1 maxConns
        , R.connectNumStripes = Just 1
        , R.connectMaxIdleTime = 30
        , R.connectTimeout = Just connTimeoutSecs
        , R.connectTLSParams = mTlsParams
        , R.connectPoolLabel = "haskavel-redis"
        }

redactRedisSecrets :: RedisConfig -> Text -> Text
redactRedisSecrets cfg rawTxt =
  let rawUrl = exposeRedisUrl cfg.redisUrl
      scrub needle s = if T.null needle then s else T.replace needle "<REDACTED>" s
      step1 = scrub rawUrl rawTxt
   in case cfg.redisPassword of
        Nothing -> step1
        Just sec -> scrub (exposeSecret sec) step1

classifyRedisException :: RedisConfig -> SomeException -> RedisDriverError
classifyRedisException cfg ex
  | Just (drvErr :: RedisDriverError) <- fromException ex = drvErr
  | otherwise =
      let cleaned = redactRedisSecrets cfg (T.pack (show ex))
          lowerTxt = T.toLower cleaned
          kind
            | "noauth" `T.isInfixOf` lowerTxt
                || "wrongpass" `T.isInfixOf` lowerTxt
                || "connectautherror" `T.isInfixOf` lowerTxt
                || "authentication" `T.isInfixOf` lowerTxt =
                RedisAuthError
            | "tls" `T.isInfixOf` lowerTxt
                || "certificate" `T.isInfixOf` lowerTxt
                || "handshake" `T.isInfixOf` lowerTxt
                || "x509" `T.isInfixOf` lowerTxt =
                RedisTlsError
            | "timeout" `T.isInfixOf` lowerTxt =
                RedisTimeoutError
            | "connect" `T.isInfixOf` lowerTxt
                || "refused" `T.isInfixOf` lowerTxt
                || "connectionlost" `T.isInfixOf` lowerTxt
                || "socket" `T.isInfixOf` lowerTxt
                || "network" `T.isInfixOf` lowerTxt =
                RedisConnectionError
            | otherwise = RedisProtocolError
       in RedisDriverError
            { redisErrKind = kind
            , redisErrHost = cfg.redisHost
            , redisErrPort = cfg.redisPort
            , redisErrMessage = cleaned
            }

-- | Runs an IO action, catching synchronous exceptions only and always rethrowing 'SomeAsyncException'.
trySync :: IO a -> IO (Either SomeException a)
trySync action = do
  res <- try @SomeException action
  case res of
    Left ex
      | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
    other -> pure other

{- | Explicitly executes @PING@ after connecting so servers requiring authentication
(which @hedis@ @checkedConnect@ otherwise ignores when @connectAuth == Nothing@)
fail fast with 'RedisAuthError' instead of silently succeeding at startup.
-}
verifyRedisPingAuth :: RedisConn -> IO ()
verifyRedisPingAuth conn = do
  let cfg = conn.redisConfig
  pingRes <- runRedisWithTimeout conn R.ping
  case pingRes of
    Right R.Pong -> pure ()
    Right other ->
      throwIO
        RedisDriverError
          { redisErrKind = RedisProtocolError
          , redisErrHost = cfg.redisHost
          , redisErrPort = cfg.redisPort
          , redisErrMessage = "Unexpected PING reply during startup: " <> T.pack (show other)
          }
    Left reply ->
      let cleaned = redactRedisSecrets cfg (T.pack (show reply))
          lowerTxt = T.toLower cleaned
          kind
            | "noauth" `T.isInfixOf` lowerTxt
                || "wrongpass" `T.isInfixOf` lowerTxt
                || "auth" `T.isInfixOf` lowerTxt =
                RedisAuthError
            | otherwise = RedisProtocolError
       in throwIO
            RedisDriverError
              { redisErrKind = kind
              , redisErrHost = cfg.redisHost
              , redisErrPort = cfg.redisPort
              , redisErrMessage = "Redis PING failed during startup: " <> cleaned
              }

{- | Verifies the target Valkey/Redis server is not running in multi-slot Redis Cluster mode.
Throws 'RedisDriverError' with 'RedisClusterUnsupported' when @cluster_enabled:1@ is reported.
-}
assertSingleShardTopology :: RedisConn -> IO ()
assertSingleShardTopology conn = do
  infoReply <-
    runRedisWithTimeout conn (R.sendRequest ["INFO", "cluster"] :: R.Redis (Either R.Reply ByteString))
  case infoReply of
    Right infoBytes -> do
      let infoTxt = TE.decodeUtf8Lenient infoBytes
          hasClusterEnabled =
            any (\ln -> T.strip ln == "cluster_enabled:1") (T.lines infoTxt)
      when hasClusterEnabled $
        throwIO
          RedisDriverError
            { redisErrKind = RedisClusterUnsupported
            , redisErrHost = conn.redisConfig.redisHost
            , redisErrPort = conn.redisConfig.redisPort
            , redisErrMessage =
                "Redis Cluster mode (cluster_enabled:1) is not supported in haskavel-driver-redis v1; configure a standalone, Sentinel, or single-shard managed Valkey/Redis primary."
            }
    Left _ -> pure ()

connectRedisConn :: RedisConfig -> IO RedisConn
connectRedisConn cfg = do
  mTlsParams <-
    if cfg.redisSchemeTls
      then do
        tlsRes <- try @RedisDriverError (buildRedisTlsParams cfg.redisHost cfg.redisCaFile)
        case tlsRes of
          Right params -> pure (Just params)
          Left err -> throwIO err {redisErrPort = cfg.redisPort}
      else pure Nothing
  let connInfo = buildHedisConnectInfo cfg cfg.redisMaxConnections mTlsParams
      connTimeout :: NominalDiffTime
      connTimeout = fromIntegral (max 100 cfg.redisConnectTimeoutMs) / 1000
  outcome <- try @SomeException (raceWithDeadline connTimeout (R.checkedConnect connInfo))
  rawConn <-
    case outcome of
      Left ex
        | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
        | otherwise -> throwIO (classifyRedisException cfg ex)
      Right Nothing ->
        throwIO
          RedisDriverError
            { redisErrKind = RedisTimeoutError
            , redisErrHost = cfg.redisHost
            , redisErrPort = cfg.redisPort
            , redisErrMessage =
                "Timed out connecting to Redis/Valkey after "
                  <> T.pack (show cfg.redisConnectTimeoutMs)
                  <> "ms"
            }
      Right (Just c) -> pure c
  let wrapped = RedisConn {redisRawConn = rawConn, redisConfig = cfg}
  (verifyRedisPingAuth wrapped >> assertSingleShardTopology wrapped)
    `onException` closeRedisConn wrapped
  pure wrapped

closeRedisConn :: RedisConn -> IO ()
closeRedisConn conn = do
  _ <- try @SomeException (R.disconnect conn.redisRawConn)
  pure ()

{- | Acquires a bounded Redis/Valkey connection pool inside 'ResourceScope' so
LIFO teardown disconnects sockets deterministically on shutdown.
-}
acquireRedisConn :: ResourceScope -> RedisConfig -> IO RedisConn
acquireRedisConn scope cfg =
  acquireInScope scope "driver-redis.pool" (connectRedisConn cfg) closeRedisConn

-- | Runs a 'Database.Redis.Redis' action under @REDIS_COMMAND_TIMEOUT_MS@ with credential redaction.
runRedisWithTimeout :: RedisConn -> R.Redis a -> IO a
runRedisWithTimeout conn action = do
  let cfg = conn.redisConfig
      cmdTimeout :: NominalDiffTime
      cmdTimeout = fromIntegral (max 50 cfg.redisCommandTimeoutMs) / 1000
  outcome <- try @SomeException (raceWithDeadline cmdTimeout (R.runRedis conn.redisRawConn action))
  case outcome of
    Left ex
      | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
      | otherwise -> throwIO (classifyRedisException cfg ex)
    Right Nothing ->
      throwIO
        RedisDriverError
          { redisErrKind = RedisTimeoutError
          , redisErrHost = cfg.redisHost
          , redisErrPort = cfg.redisPort
          , redisErrMessage =
              "Redis command exceeded timeout of "
                <> T.pack (show cfg.redisCommandTimeoutMs)
                <> "ms"
          }
    Right (Just val) -> pure val
