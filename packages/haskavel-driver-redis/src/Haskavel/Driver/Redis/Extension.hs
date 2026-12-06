{- |
Module      : Haskavel.Driver.Redis.Extension
Description : Redis/Valkey extension registration, readiness probe, and redis:status / redis:check CLI commands.
License     : MIT
-}
module Haskavel.Driver.Redis.Extension (
  RedisCheckReport (..),
  checkRedisReadiness,
  checkRedisConnectivity,
  redisExtension,
  redisExtensionWithConfig,
) where

import Control.Exception (SomeAsyncException, SomeException, bracket, fromException, throwIO, try)
import Data.Aeson (Encoding, ToJSON (..), Value (..), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Encoding qualified as Encoding
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Lazy qualified as LBS
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Data.Time (NominalDiffTime)
import Data.Word (Word64)
import Database.Redis qualified as R
import Haskavel.Auth.Tokens (exposeOpaqueToken, generateOpaqueToken)
import Haskavel.Config (
  ConfigError,
  ConfigSource,
  loadConfigSource,
  renderConfigErrors,
 )
import Haskavel.Core.Lifecycle (raceWithDeadline)
import Haskavel.Driver.Redis.Config (
  RedisConfig (..),
  RedisConn (..),
  RedisDriverError (..),
  RedisErrorKind (..),
  closeRedisConn,
  connectRedisConn,
  exposeRedisUrl,
  isRedisDriverRequested,
  parseRedisConfig,
  redactRedisSecrets,
  redactRedisUrl,
  redisDriverVersion,
  runRedisWithTimeout,
  unRedisKeyPrefix,
 )
import Haskavel.Extension (CliCommand (..), Extension (..), emptyExtension)
import Haskavel.Services (Clock (..), systemClock)
import System.Exit (ExitCode (..))
import System.IO (hFlush, stderr, stdout)

data RedisCheckReport = RedisCheckReport
  { checkHost :: !Text
  , checkPort :: !Int
  , checkTls :: !Bool
  , checkKeyPrefix :: !Text
  , checkDatabase :: !Integer
  , checkPingOk :: !Bool
  , checkRoundTripOk :: !Bool
  , checkLatencyMs :: !Double
  }
  deriving stock (Eq, Show)

monotonicDiffMs :: Word64 -> Word64 -> Double
monotonicDiffMs t0 t1
  | t1 >= t0 = fromIntegral (t1 - t0) / 1_000_000.0
  | otherwise = 0.0

errorKindLabel :: RedisErrorKind -> Text
errorKindLabel kind =
  case kind of
    RedisConnectionError -> "connection_error"
    RedisTlsError -> "tls_error"
    RedisAuthError -> "auth_error"
    RedisTimeoutError -> "timeout_error"
    RedisProtocolError -> "protocol_error"
    RedisClusterUnsupported -> "cluster_unsupported"

{- | Bounded Redis/Valkey @PING@ readiness probe suitable for
'Haskavel.Observability.readyzWaiAppWithProbes'. Returns @Right latencyMs@ on
@PONG@ or @Left "unreachable"@ on any synchronous failure/timeout without
leaking credentials.
-}
checkRedisReadiness ::
  Clock ->
  NominalDiffTime ->
  RedisConn ->
  IO (Either Text Double)
checkRedisReadiness clock timeout conn = do
  t0 <- clock.monotonicNsec
  let boundedTimeout = max 0.05 timeout
  outcome <-
    try @SomeException (raceWithDeadline boundedTimeout (R.runRedis conn.redisRawConn R.ping))
  case outcome of
    Left ex
      | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
      | otherwise -> pure (Left "unreachable")
    Right Nothing -> pure (Left "unreachable")
    Right (Just (Right R.Pong)) -> do
      t1 <- clock.monotonicNsec
      pure (Right (monotonicDiffMs t0 t1))
    Right (Just _) -> pure (Left "unreachable")

{- | Verifies live Redis/Valkey connectivity (including TLS and single-shard
topology), executes @PING@, and verifies a round-trip @PSETEX@/@GET@/@DEL@
probe under @\<prefix\>health:probe:\<nonce\>@.
-}
checkRedisConnectivity :: RedisConfig -> IO (Either RedisDriverError RedisCheckReport)
checkRedisConnectivity cfg = do
  t0 <- systemClock.monotonicNsec
  outcome <- try @SomeException $
    bracket (connectRedisConn cfg) closeRedisConn $ \conn -> do
      pingRes <- runRedisWithTimeout conn R.ping
      case pingRes of
        Right R.Pong -> pure ()
        Right other ->
          throwIO
            RedisDriverError
              { redisErrKind = RedisProtocolError
              , redisErrHost = cfg.redisHost
              , redisErrPort = cfg.redisPort
              , redisErrMessage = "Unexpected PING reply: " <> T.pack (show other)
              }
        Left reply ->
          throwIO
            RedisDriverError
              { redisErrKind = RedisProtocolError
              , redisErrHost = cfg.redisHost
              , redisErrPort = cfg.redisPort
              , redisErrMessage = "PING failed: " <> redactRedisSecrets cfg (T.pack (show reply))
              }
      nonce <- exposeOpaqueToken <$> generateOpaqueToken
      let probeKey = TE.encodeUtf8 (unRedisKeyPrefix cfg.redisKeyPrefix <> "health:probe:" <> nonce)
          probeVal = TE.encodeUtf8 ("ok:" <> nonce)
      setRes <- runRedisWithTimeout conn (R.psetex probeKey 10_000 probeVal)
      case setRes of
        Right _ -> pure ()
        Left reply ->
          throwIO
            RedisDriverError
              { redisErrKind = RedisProtocolError
              , redisErrHost = cfg.redisHost
              , redisErrPort = cfg.redisPort
              , redisErrMessage = "Probe PSETEX failed: " <> redactRedisSecrets cfg (T.pack (show reply))
              }
      getRes <- runRedisWithTimeout conn (R.get probeKey)
      _ <- try @SomeException (runRedisWithTimeout conn (R.del (probeKey :| [])))
      case getRes of
        Right (Just fetched) | fetched == probeVal -> do
          t1 <- systemClock.monotonicNsec
          pure
            RedisCheckReport
              { checkHost = cfg.redisHost
              , checkPort = cfg.redisPort
              , checkTls = cfg.redisSchemeTls
              , checkKeyPrefix = unRedisKeyPrefix cfg.redisKeyPrefix
              , checkDatabase = cfg.redisDatabase
              , checkPingOk = True
              , checkRoundTripOk = True
              , checkLatencyMs = monotonicDiffMs t0 t1
              }
        Right _ ->
          throwIO
            RedisDriverError
              { redisErrKind = RedisProtocolError
              , redisErrHost = cfg.redisHost
              , redisErrPort = cfg.redisPort
              , redisErrMessage = "Probe GET round-trip value mismatch"
              }
        Left reply ->
          throwIO
            RedisDriverError
              { redisErrKind = RedisProtocolError
              , redisErrHost = cfg.redisHost
              , redisErrPort = cfg.redisPort
              , redisErrMessage = "Probe GET failed: " <> redactRedisSecrets cfg (T.pack (show reply))
              }
  case outcome of
    Left ex
      | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
      | Just (drvErr :: RedisDriverError) <- fromException ex -> pure (Left drvErr)
      | otherwise ->
          pure $
            Left
              RedisDriverError
                { redisErrKind = RedisConnectionError
                , redisErrHost = cfg.redisHost
                , redisErrPort = cfg.redisPort
                , redisErrMessage = redactRedisSecrets cfg (T.pack (show ex))
                }
    Right report -> pure (Right report)

encodeCanonicalValue :: Value -> Encoding
encodeCanonicalValue val =
  case val of
    Object obj ->
      Encoding.pairs (foldMap (\(k, v) -> Encoding.pair k (encodeCanonicalValue v)) (KM.toAscList obj))
    Array arr ->
      Encoding.list encodeCanonicalValue (toList arr)
    other ->
      toEncoding other

writeCanonicalJson :: ToJSON a => a -> IO ()
writeCanonicalJson val = do
  LBS.hPutStr stdout (Encoding.encodingToLazyByteString (encodeCanonicalValue (toJSON val)) <> "\n")
  hFlush stdout

writeCliJsonError :: Text -> Value -> IO ()
writeCliJsonError errCode details =
  writeCanonicalJson
    ( Aeson.object
        [ "details" .= details
        , "error" .= errCode
        , "schemaVersion" .= (1 :: Int)
        ]
    )

parseFlagJsonOnly :: [Text] -> Either Text Bool
parseFlagJsonOnly args =
  case args of
    [] -> Right False
    ["--json"] -> Right True
    _ -> Left ("Unsupported arguments: " <> T.unwords args <> " (expected optional --json)")

resolveLiveRedisConfig :: IO (Either [ConfigError] RedisConfig)
resolveLiveRedisConfig = do
  srcRes <- loadConfigSource Nothing
  pure (srcRes >>= parseRedisConfig)

runRedisStatusCommand :: IO (Either [ConfigError] RedisConfig) -> [Text] -> IO ExitCode
runRedisStatusCommand loadCfg args =
  case parseFlagJsonOnly args of
    Left usageErr -> do
      let asJson = "--json" `elem` args
      if asJson
        then writeCliJsonError "InvalidUsage" (Aeson.object ["message" .= usageErr])
        else TIO.hPutStrLn stderr usageErr
      pure (ExitFailure 2)
    Right asJson -> do
      cfgRes <- loadCfg
      case cfgRes of
        Left errs -> do
          if asJson
            then
              writeCliJsonError
                "InvalidRedisConfig"
                (Aeson.object ["message" .= renderConfigErrors errs])
            else TIO.hPutStrLn stderr (renderConfigErrors errs)
          pure (ExitFailure 2)
        Right cfg -> do
          let redactedUrl = redactRedisUrl (exposeRedisUrl cfg.redisUrl)
              hasAuth = isJust cfg.redisPassword
              hasCaFile = isJust cfg.redisCaFile
          if asJson
            then
              writeCanonicalJson
                ( Aeson.object
                    [ "commandTimeoutMs" .= cfg.redisCommandTimeoutMs
                    , "compiledWithRedis" .= True
                    , "connectTimeoutMs" .= cfg.redisConnectTimeoutMs
                    , "database" .= cfg.redisDatabase
                    , "driverVersion" .= redisDriverVersion
                    , "hasAuth" .= hasAuth
                    , "hasCaFile" .= hasCaFile
                    , "host" .= cfg.redisHost
                    , "keyPrefix" .= unRedisKeyPrefix cfg.redisKeyPrefix
                    , "maxConnections" .= cfg.redisMaxConnections
                    , "port" .= cfg.redisPort
                    , "schemaVersion" .= (1 :: Int)
                    , "tls" .= cfg.redisSchemeTls
                    , "url" .= redactedUrl
                    ]
                )
            else
              TIO.putStrLn
                ( redisDriverVersion
                    <> " url="
                    <> redactedUrl
                    <> " host="
                    <> cfg.redisHost
                    <> " port="
                    <> T.pack (show cfg.redisPort)
                    <> " tls="
                    <> T.pack (show cfg.redisSchemeTls)
                    <> " hasAuth="
                    <> T.pack (show hasAuth)
                    <> " keyPrefix="
                    <> unRedisKeyPrefix cfg.redisKeyPrefix
                    <> " maxConnections="
                    <> T.pack (show cfg.redisMaxConnections)
                )
          pure ExitSuccess

runRedisCheckCommand :: IO (Either [ConfigError] RedisConfig) -> [Text] -> IO ExitCode
runRedisCheckCommand loadCfg args =
  case parseFlagJsonOnly args of
    Left usageErr -> do
      let asJson = "--json" `elem` args
      if asJson
        then writeCliJsonError "InvalidUsage" (Aeson.object ["message" .= usageErr])
        else TIO.hPutStrLn stderr usageErr
      pure (ExitFailure 2)
    Right asJson -> do
      cfgRes <- loadCfg
      case cfgRes of
        Left errs -> do
          if asJson
            then
              writeCliJsonError
                "InvalidRedisConfig"
                (Aeson.object ["message" .= renderConfigErrors errs])
            else TIO.hPutStrLn stderr (renderConfigErrors errs)
          pure (ExitFailure 2)
        Right cfg -> do
          probeRes <- checkRedisConnectivity cfg
          case probeRes of
            Right rep -> do
              if asJson
                then
                  writeCanonicalJson
                    ( Aeson.object
                        [ "database" .= rep.checkDatabase
                        , "driverVersion" .= redisDriverVersion
                        , "host" .= rep.checkHost
                        , "keyPrefix" .= rep.checkKeyPrefix
                        , "latencyMs" .= rep.checkLatencyMs
                        , "ok" .= True
                        , "pingOk" .= rep.checkPingOk
                        , "port" .= rep.checkPort
                        , "roundTripOk" .= rep.checkRoundTripOk
                        , "schemaVersion" .= (1 :: Int)
                        , "tls" .= rep.checkTls
                        ]
                    )
                else
                  TIO.putStrLn
                    ( "Redis check OK: host="
                        <> rep.checkHost
                        <> " port="
                        <> T.pack (show rep.checkPort)
                        <> " tls="
                        <> T.pack (show rep.checkTls)
                        <> " keyPrefix="
                        <> rep.checkKeyPrefix
                        <> " latencyMs="
                        <> T.pack (show rep.checkLatencyMs)
                    )
              pure ExitSuccess
            Left drvErr -> do
              if asJson
                then
                  writeCanonicalJson
                    ( Aeson.object
                        [ "driverVersion" .= redisDriverVersion
                        , "error" .= drvErr.redisErrMessage
                        , "errorKind" .= errorKindLabel drvErr.redisErrKind
                        , "host" .= drvErr.redisErrHost
                        , "ok" .= False
                        , "pingOk" .= False
                        , "port" .= drvErr.redisErrPort
                        , "roundTripOk" .= False
                        , "schemaVersion" .= (1 :: Int)
                        , "tls" .= cfg.redisSchemeTls
                        ]
                    )
                else TIO.hPutStrLn stderr ("Redis check FAILED: " <> drvErr.redisErrMessage)
              pure (ExitFailure 1)

conditionalRedisExtConfig :: ConfigSource -> Either [ConfigError] ()
conditionalRedisExtConfig src
  | isRedisDriverRequested src = () <$ parseRedisConfig src
  | otherwise = Right ()

mkRedisExtension :: IO (Either [ConfigError] RedisConfig) -> Extension
mkRedisExtension loadCfg =
  (emptyExtension "driver-redis")
    { extConfig = conditionalRedisExtConfig
    , extCommands =
        [ CliCommand
            { cmdName = "redis:status"
            , cmdSummary =
                "Print redacted Redis/Valkey configuration, TLS mode, and pool bounds without exposing credentials"
            , cmdRun = runRedisStatusCommand loadCfg
            }
        , CliCommand
            { cmdName = "redis:check"
            , cmdSummary =
                "Verify live Redis/Valkey connectivity, single-shard topology, PING, and SET/GET/DEL round-trip"
            , cmdRun = runRedisCheckCommand loadCfg
            }
        ]
    }

redisExtension :: Extension
redisExtension = mkRedisExtension resolveLiveRedisConfig

redisExtensionWithConfig :: RedisConfig -> Extension
redisExtensionWithConfig cfg = mkRedisExtension (pure (Right cfg))
