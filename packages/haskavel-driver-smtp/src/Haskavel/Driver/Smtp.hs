{- |
Module      : Haskavel.Driver.Smtp
Description : Optional MIT STARTTLS and implicit TLS SMTP Mailer driver for Haskavel.
License     : MIT

Implements 'Haskavel.Services.Mailer' with RFC 2046 multipart MIME rendering,
fail-closed header validation, strict TLS modes, bounded send deadlines, and
@mail:smtp-status@ / @mail:smtp-check@ CLI probes.
-}
module Haskavel.Driver.Smtp (
  SmtpTlsMode (..),
  SmtpConfig (..),
  SmtpErrorKind (..),
  SmtpDeliveryError (..),
  parseSmtpConfig,
  parseSmtpConfigForMode,
  buildMimeMail,
  newSmtpMailer,
  checkSmtpConnectivity,
  smtpExtension,
  smtpExtensionWithConfig,
  smtpDriverVersion,
) where

import Control.Exception (
  Exception,
  SomeAsyncException,
  SomeException,
  bracket,
  fromException,
  throwIO,
  try,
 )
import Control.Monad (when)
import Data.Aeson (Encoding, ToJSON (..), Value (..), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Encoding qualified as Encoding
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Base64 qualified as B64
import Data.ByteString.Lazy qualified as LBS
import Data.Char (isAscii, isSpace, ord)
import Data.Foldable (toList)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Encoding.Error (lenientDecode)
import Data.Text.IO qualified as TIO
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Encoding qualified as TLE
import Data.Time (NominalDiffTime)
import Haskavel.Config (
  AppEnvMode (..),
  ConfigError (..),
  ConfigErrorKind (..),
  ConfigSource (..),
  ConfigSourceKind (..),
  loadConfigSource,
  renderConfigErrors,
 )
import Haskavel.Config.Secret (Secret, eqSecretText, exposeSecret, mkSecret)
import Haskavel.Core.Lifecycle (ResourceScope, raceWithDeadline, registerCleanup)
import Haskavel.Extension (CliCommand (..), Extension (..), emptyExtension)
import Haskavel.Mail (MailError, mkMailAddress, validateMailHeader, validateMailMessage)
import Haskavel.Services (
  LogLevel (..),
  Logger,
  MailMessage (..),
  Mailer (..),
  logWithLevel,
  redactSensitiveQueryParams,
 )
import Network.Connection (TLSSettings (..))
import Network.Mail.Mime qualified as Mime
import Network.Mail.SMTP (
  SMTPConnection,
  closeSMTPConnectionOnly,
  connectSMTPWithHostName,
  connectSMTPWithHostNameAndTlsSettings,
  connectSMTPWithHostNameAndTlsSettingsSTARTTLS,
  login,
  renderAndSend,
  sendCommand,
 )
import Network.Mail.SMTP.Types (Command (NOOP, QUIT))
import Network.Socket (PortNumber)
import System.Exit (ExitCode (..))
import System.IO (hFlush, stderr, stdout)
import Text.Read (readMaybe)

data SmtpTlsMode
  = SmtpStartTls
  | SmtpImplicitTls
  | SmtpPlainDevOnly
  deriving stock (Eq, Show)

data SmtpConfig = SmtpConfig
  { smtpHost :: !Text
  , smtpPort :: !Int
  , smtpUsername :: !(Maybe Text)
  , smtpPassword :: !(Maybe (Secret Text))
  , smtpTlsMode :: !SmtpTlsMode
  , smtpTimeoutSeconds :: !NominalDiffTime
  , smtpHeloDomain :: !Text
  , smtpDefaultFrom :: !Text
  }
  deriving stock (Show)

instance Eq SmtpConfig where
  a == b =
    a.smtpHost == b.smtpHost
      && a.smtpPort == b.smtpPort
      && a.smtpUsername == b.smtpUsername
      && eqMaybeSecret a.smtpPassword b.smtpPassword
      && a.smtpTlsMode == b.smtpTlsMode
      && a.smtpTimeoutSeconds == b.smtpTimeoutSeconds
      && a.smtpHeloDomain == b.smtpHeloDomain
      && a.smtpDefaultFrom == b.smtpDefaultFrom
    where
      eqMaybeSecret Nothing Nothing = True
      eqMaybeSecret (Just x) (Just y) = eqSecretText x y
      eqMaybeSecret _ _ = False

data SmtpErrorKind
  = SmtpConnectionError
  | SmtpTlsError
  | SmtpAuthError
  | SmtpProtocolError
  | SmtpTimeoutError
  | SmtpUnsafeProductionTls
  deriving stock (Eq, Show)

{- | Typed delivery exception propagated to queue workers so failed sends
transition to retry with exponential backoff. It does not embed credentials or bodies.
-}
data SmtpDeliveryError = SmtpDeliveryError
  { smtpErrKind :: !SmtpErrorKind
  , smtpErrHost :: !Text
  , smtpErrPort :: !Int
  , smtpErrMessage :: !Text
  }
  deriving stock (Eq, Show)

instance Exception SmtpDeliveryError

smtpDriverVersion :: Text
smtpDriverVersion = "haskavel-driver-smtp/0.3.0.0"

defaultPlaceholderFrom :: Text
defaultPlaceholderFrom = "noreply@example.test"

tlsModeLabel :: SmtpTlsMode -> Text
tlsModeLabel mode =
  case mode of
    SmtpStartTls -> "starttls"
    SmtpImplicitTls -> "tls"
    SmtpPlainDevOnly -> "plain"

errorKindLabel :: SmtpErrorKind -> Text
errorKindLabel kind =
  case kind of
    SmtpConnectionError -> "connection_error"
    SmtpTlsError -> "tls_error"
    SmtpAuthError -> "auth_error"
    SmtpProtocolError -> "protocol_error"
    SmtpTimeoutError -> "timeout_error"
    SmtpUnsafeProductionTls -> "unsafe_production_tls"

hasControlChar :: Text -> Bool
hasControlChar = T.any (\c -> let code = ord c in code < 0x20 || code == 0x7f)

mkSmtpErr :: ConfigErrorKind -> Text -> ConfigSourceKind -> Text -> Text -> Bool -> ConfigError
mkSmtpErr kind key srcKind expected msg redacted =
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

defaultPortForMode :: SmtpTlsMode -> Int
defaultPortForMode mode =
  case mode of
    SmtpStartTls -> 587
    SmtpImplicitTls -> 465
    SmtpPlainDevOnly -> 1025

parseHost :: ConfigSource -> Either ConfigError Text
parseHost src =
  case src.lookupConfigKey "SMTP_HOST" of
    Nothing ->
      Left
        ( mkSmtpErr
            MissingEnvVar
            "SMTP_HOST"
            SourceProcessEnv
            "non-blank hostname or IP address"
            "Missing required SMTP_HOST environment variable"
            False
        )
    Just (kind, raw)
      | hasControlChar raw ->
          Left
            ( mkSmtpErr
                InvalidEnvValue
                "SMTP_HOST"
                kind
                "non-blank hostname or IP address without control characters"
                "SMTP_HOST must not contain control characters"
                False
            )
      | otherwise ->
          let trimmed = T.strip raw
           in if T.null trimmed || T.any isSpace trimmed
                then
                  Left
                    ( mkSmtpErr
                        InvalidEnvValue
                        "SMTP_HOST"
                        kind
                        "non-blank hostname or IP address"
                        "SMTP_HOST must not be blank or contain whitespace"
                        False
                    )
                else Right trimmed

parseTlsMode :: AppEnvMode -> ConfigSource -> Either ConfigError SmtpTlsMode
parseTlsMode envMode src =
  case src.lookupConfigKey "SMTP_TLS_MODE" of
    Nothing -> Right SmtpStartTls
    Just (kind, raw) ->
      case T.toLower (T.strip raw) of
        "starttls" -> Right SmtpStartTls
        "tls" -> Right SmtpImplicitTls
        "plain"
          | envMode == Production ->
              Left
                ( mkSmtpErr
                    UnsafeProductionDefault
                    "SMTP_TLS_MODE"
                    kind
                    "starttls | tls in Production"
                    "SMTP_TLS_MODE=plain is forbidden in Production; use starttls or tls"
                    False
                )
          | otherwise -> Right SmtpPlainDevOnly
        other ->
          Left
            ( mkSmtpErr
                InvalidEnvValue
                "SMTP_TLS_MODE"
                kind
                "starttls | tls | plain"
                ("Unknown SMTP_TLS_MODE value: " <> T.pack (show other))
                False
            )

parsePort :: SmtpTlsMode -> ConfigSource -> Either ConfigError Int
parsePort tlsMode src =
  case src.lookupConfigKey "SMTP_PORT" of
    Nothing -> Right (defaultPortForMode tlsMode)
    Just (kind, raw) ->
      let trimmed = T.strip raw
       in case readMaybe @Integer (T.unpack trimmed) of
            Just p | p >= 1 && p <= 65535 -> Right (fromIntegral p)
            _ ->
              Left
                ( mkSmtpErr
                    InvalidEnvValue
                    "SMTP_PORT"
                    kind
                    "integer in 1..65535"
                    ("Invalid SMTP_PORT value: " <> T.pack (show trimmed))
                    False
                )

parseCredentials ::
  ConfigSource -> Either [ConfigError] (Maybe Text, Maybe (Secret Text))
parseCredentials src =
  let eUser =
        case src.lookupConfigKey "SMTP_USERNAME" of
          Nothing -> Right Nothing
          Just (kind, raw)
            | hasControlChar raw ->
                Left
                  ( mkSmtpErr
                      InvalidEnvValue
                      "SMTP_USERNAME"
                      kind
                      "non-blank username without control characters"
                      "SMTP_USERNAME must not contain control characters"
                      False
                  )
            | otherwise ->
                let trimmed = T.strip raw
                 in if T.null trimmed then Right Nothing else Right (Just trimmed)
      ePass =
        case src.lookupConfigKey "SMTP_PASSWORD" of
          Nothing -> Right Nothing
          Just (kind, raw)
            | hasControlChar raw ->
                Left
                  ( mkSmtpErr
                      InvalidEnvValue
                      "SMTP_PASSWORD"
                      kind
                      "non-blank password without control characters"
                      "SMTP_PASSWORD must not contain control characters (value redacted)"
                      True
                  )
            | otherwise ->
                let trimmed = T.strip raw
                 in if T.null trimmed then Right Nothing else Right (Just (mkSecret trimmed))
      baseErrs = either (: []) (const []) eUser <> either (: []) (const []) ePass
   in case (eUser, ePass) of
        (Right (Just _), Right Nothing) ->
          let srcKind = maybe SourceProcessEnv fst (src.lookupConfigKey "SMTP_USERNAME")
           in Left
                ( baseErrs
                    <> [ mkSmtpErr
                           InvalidEnvValue
                           "SMTP_PASSWORD"
                           srcKind
                           "non-blank password paired with SMTP_USERNAME"
                           "SMTP_PASSWORD is required when SMTP_USERNAME is set (value redacted)"
                           True
                       ]
                )
        (Right Nothing, Right (Just _)) ->
          let srcKind = maybe SourceProcessEnv fst (src.lookupConfigKey "SMTP_PASSWORD")
           in Left
                ( baseErrs
                    <> [ mkSmtpErr
                           InvalidEnvValue
                           "SMTP_USERNAME"
                           srcKind
                           "non-blank username paired with SMTP_PASSWORD"
                           "SMTP_USERNAME is required when SMTP_PASSWORD is set"
                           False
                       ]
                )
        (Right u, Right p) | null baseErrs -> Right (u, p)
        _ -> Left baseErrs

parseTimeoutSeconds :: ConfigSource -> Either ConfigError NominalDiffTime
parseTimeoutSeconds src =
  case src.lookupConfigKey "SMTP_TIMEOUT_SECONDS" of
    Nothing -> Right 15
    Just (kind, raw) ->
      let trimmed = T.strip raw
       in case readMaybe @Double (T.unpack trimmed) of
            Just secs
              | not (isNaN secs) && not (isInfinite secs) && secs >= 1 && secs <= 300 ->
                  Right (realToFrac secs)
            _ ->
              Left
                ( mkSmtpErr
                    InvalidEnvValue
                    "SMTP_TIMEOUT_SECONDS"
                    kind
                    "number of seconds in 1..300"
                    ("Invalid SMTP_TIMEOUT_SECONDS value: " <> T.pack (show trimmed))
                    False
                )

deriveHeloFromBaseUrl :: ConfigSource -> Text
deriveHeloFromBaseUrl src =
  case src.lookupConfigKey "APP_BASE_URL" of
    Nothing -> "localhost"
    Just (_, raw) ->
      let trimmed = T.strip raw
          withoutScheme =
            fromMaybe trimmed (T.stripPrefix "https://" trimmed)
          withoutHttp =
            fromMaybe withoutScheme (T.stripPrefix "http://" withoutScheme)
          hostOnly = T.takeWhile (\c -> c /= '/' && c /= ':') withoutHttp
       in if T.null hostOnly || not (T.all (\c -> isAscii c && not (isSpace c)) hostOnly)
            then "localhost"
            else hostOnly

parseHeloDomain :: ConfigSource -> Either ConfigError Text
parseHeloDomain src =
  case src.lookupConfigKey "SMTP_HELO_DOMAIN" of
    Nothing -> Right (deriveHeloFromBaseUrl src)
    Just (kind, raw)
      | hasControlChar raw ->
          Left
            ( mkSmtpErr
                InvalidEnvValue
                "SMTP_HELO_DOMAIN"
                kind
                "non-blank ASCII domain"
                "SMTP_HELO_DOMAIN must not contain control characters"
                False
            )
      | otherwise ->
          let trimmed = T.strip raw
           in if T.null trimmed || not (T.all (\c -> isAscii c && not (isSpace c)) trimmed)
                then
                  Left
                    ( mkSmtpErr
                        InvalidEnvValue
                        "SMTP_HELO_DOMAIN"
                        kind
                        "non-blank ASCII domain"
                        ("Invalid SMTP_HELO_DOMAIN value: " <> T.pack (show trimmed))
                        False
                    )
                else Right trimmed

extractEmailPart :: Text -> Either Text Text
extractEmailPart raw =
  case validateMailHeader "From" raw of
    Left err -> Left (T.pack (show err))
    Right _ ->
      let trimmed = T.strip raw
       in if T.null trimmed
            then Left "Sender address must not be blank"
            else
              if T.isSuffixOf ">" trimmed && "<" `T.isInfixOf` trimmed
                then
                  let (beforeWithLt, afterLt) = T.breakOnEnd "<" trimmed
                      displayPart = T.strip (T.dropEnd 1 beforeWithLt)
                      addrPart = T.dropEnd 1 afterLt
                   in if T.any (\c -> c == '<' || c == '>') displayPart
                        then Left ("Malformed named sender address: " <> trimmed)
                        else either (Left . T.pack . show) (const (Right addrPart)) (mkMailAddress addrPart)
                else either (Left . T.pack . show) (const (Right trimmed)) (mkMailAddress trimmed)

parseDefaultFrom :: AppEnvMode -> ConfigSource -> Either ConfigError Text
parseDefaultFrom envMode src =
  let chosen =
        case src.lookupConfigKey "SMTP_DEFAULT_FROM" of
          Just (kind, raw) -> Just ("SMTP_DEFAULT_FROM", kind, raw)
          Nothing ->
            case src.lookupConfigKey "MAIL_FROM_ADDRESS" of
              Just (kind, raw) -> Just ("MAIL_FROM_ADDRESS", kind, raw)
              Nothing -> Nothing
   in case chosen of
        Nothing ->
          if envMode == Production
            then
              Left
                ( mkSmtpErr
                    UnsafeProductionDefault
                    "SMTP_DEFAULT_FROM"
                    SourceDefault
                    "explicit production sender address (not noreply@example.test)"
                    "SMTP_DEFAULT_FROM (or MAIL_FROM_ADDRESS) must be explicitly configured in Production"
                    False
                )
            else Right defaultPlaceholderFrom
        Just (keyName, kind, raw) ->
          case extractEmailPart raw of
            Left errMsg ->
              Left
                ( mkSmtpErr
                    InvalidEnvValue
                    keyName
                    kind
                    "valid email address or named address without CRLF/NUL"
                    errMsg
                    False
                )
            Right bareEmail ->
              if envMode == Production && T.toLower bareEmail == defaultPlaceholderFrom
                then
                  Left
                    ( mkSmtpErr
                        UnsafeProductionDefault
                        keyName
                        kind
                        "production sender address (not noreply@example.test)"
                        ("Refusing to boot Production with placeholder " <> keyName)
                        False
                    )
                else Right (T.strip raw)

parseSmtpConfig :: ConfigSource -> Either [ConfigError] SmtpConfig
parseSmtpConfig src = parseSmtpConfigForMode (inferAppEnvMode src) src

parseSmtpConfigForMode :: AppEnvMode -> ConfigSource -> Either [ConfigError] SmtpConfig
parseSmtpConfigForMode envMode src =
  let eHost = parseHost src
      eTls = parseTlsMode envMode src
      effectiveTls = either (const SmtpStartTls) id eTls
      ePort = parsePort effectiveTls src
      eCreds = parseCredentials src
      eTimeout = parseTimeoutSeconds src
      eHelo = parseHeloDomain src
      eFrom = parseDefaultFrom envMode src
      allErrs =
        toListErr eHost
          <> toListErr eTls
          <> toListErr ePort
          <> either id (const []) eCreds
          <> toListErr eTimeout
          <> toListErr eHelo
          <> toListErr eFrom
   in case (eHost, eTls, ePort, eCreds, eTimeout, eHelo, eFrom) of
        ( Right host
          , Right tlsMode
          , Right port
          , Right (mUser, mPass)
          , Right timeoutSecs
          , Right helo
          , Right defFrom
          )
            | null allErrs ->
                Right
                  SmtpConfig
                    { smtpHost = host
                    , smtpPort = port
                    , smtpUsername = mUser
                    , smtpPassword = mPass
                    , smtpTlsMode = tlsMode
                    , smtpTimeoutSeconds = timeoutSecs
                    , smtpHeloDomain = helo
                    , smtpDefaultFrom = defFrom
                    }
        _ -> Left allErrs
  where
    toListErr :: Either ConfigError a -> [ConfigError]
    toListErr = either (: []) (const [])

-- | Parses either a bare address or a formatted `"Display Name" <user@domain>` header into Mime.Address.
parseMimeAddress :: Text -> Mime.Address
parseMimeAddress raw =
  let trimmed = T.strip raw
   in if T.isSuffixOf ">" trimmed && "<" `T.isInfixOf` trimmed
        then
          let (beforeWithLt, afterLt) = T.breakOnEnd "<" trimmed
              rawName = T.strip (T.dropEnd 1 beforeWithLt)
              emailPart = T.strip (T.dropEnd 1 afterLt)
              cleanName = unquoteDisplayName rawName
              mName = if T.null cleanName then Nothing else Just cleanName
           in Mime.Address mName emailPart
        else Mime.Address Nothing trimmed

unquoteDisplayName :: Text -> Text
unquoteDisplayName txt =
  case (T.stripPrefix "\"" txt >>= T.stripSuffix "\"") of
    Just inner -> T.replace "\\\\" "\\" (T.replace "\\\"" "\"" inner)
    Nothing -> txt

{- | Validates MailMessage via Haskavel.Mail.validateMailMessage BEFORE touching
the network, then builds an RFC 2046 multipart/alternative Mime.Mail.
-}
buildMimeMail :: SmtpConfig -> MailMessage -> Either MailError Mime.Mail
buildMimeMail cfg rawMsg = do
  validMsg <- validateMailMessage rawMsg
  let fromRaw = fromMaybe cfg.smtpDefaultFrom validMsg.mailFrom
      fromAddr = parseMimeAddress fromRaw
      toAddrs = map (Mime.Address Nothing) validMsg.mailTo
      baseHeaders = [("Subject", validMsg.mailSubject)]
      idemHeaders =
        case validMsg.mailIdempotencyKey of
          Nothing -> []
          Just key -> [("X-Idempotency-Key", key)]
      textPart = Mime.plainPart (TL.fromStrict validMsg.mailTextBody)
      htmlPart = Mime.htmlPart (TLE.decodeUtf8With lenientDecode validMsg.mailHtmlBody)
  Right
    (Mime.emptyMail fromAddr)
      { Mime.mailTo = toAddrs
      , Mime.mailHeaders = baseHeaders <> idemHeaders
      , -- RFC 2046 section 5.1.4: place the richest preferred alternative (HTML) last.
        Mime.mailParts = [[textPart, htmlPart]]
      }

-- | Strict TLS settings verifying server certificates against system CA store.
verifiedTlsSettings :: TLSSettings
verifiedTlsSettings = TLSSettingsSimple False False False

openSmtpConnection :: SmtpConfig -> IO SMTPConnection
openSmtpConnection cfg =
  let hostStr = T.unpack cfg.smtpHost
      portNum = fromIntegral cfg.smtpPort :: PortNumber
      heloAction = pure (T.unpack cfg.smtpHeloDomain)
   in case cfg.smtpTlsMode of
        SmtpStartTls ->
          connectSMTPWithHostNameAndTlsSettingsSTARTTLS hostStr portNum heloAction verifiedTlsSettings
        SmtpImplicitTls ->
          connectSMTPWithHostNameAndTlsSettings hostStr portNum heloAction (Just verifiedTlsSettings)
        SmtpPlainDevOnly ->
          connectSMTPWithHostName hostStr portNum heloAction

closeSmtpQuietly :: SMTPConnection -> IO ()
closeSmtpQuietly conn = do
  _ <- try @SomeException (closeSMTPConnectionOnly conn)
  pure ()

sendPoliteQuitQuietly :: SMTPConnection -> IO ()
sendPoliteQuitQuietly conn = do
  res <- try @SomeException (sendCommand conn QUIT)
  case res of
    Left ex | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
    _ -> pure ()

redactPasswordFromText :: SmtpConfig -> Text -> Text
redactPasswordFromText cfg txt =
  case cfg.smtpPassword of
    Nothing -> txt
    Just sec ->
      let raw = exposeSecret sec
          b64 = TE.decodeUtf8Lenient (B64.encode (TE.encodeUtf8 raw))
          scrub needle s = if T.null needle then s else T.replace needle "<REDACTED>" s
       in scrub b64 (scrub raw txt)

mkDeliveryErr :: SmtpErrorKind -> SmtpConfig -> Text -> SmtpDeliveryError
mkDeliveryErr kind cfg msg =
  let cleaned = T.take 512 (redactSensitiveQueryParams (redactPasswordFromText cfg msg))
   in SmtpDeliveryError
        { smtpErrKind = kind
        , smtpErrHost = cfg.smtpHost
        , smtpErrPort = cfg.smtpPort
        , smtpErrMessage = cleaned
        }

classifySmtpException :: SmtpConfig -> SomeException -> SmtpDeliveryError
classifySmtpException cfg ex =
  let rawTxt = redactPasswordFromText cfg (T.pack (show ex))
      lowerTxt = T.toLower rawTxt
      kind
        | "authentication failed" `T.isInfixOf` lowerTxt
            || "auth" `T.isInfixOf` lowerTxt && "535" `T.isInfixOf` lowerTxt =
            SmtpAuthError
        | "tls" `T.isInfixOf` lowerTxt
            || "certificate" `T.isInfixOf` lowerTxt
            || "handshake" `T.isInfixOf` lowerTxt
            || "x509" `T.isInfixOf` lowerTxt =
            SmtpTlsError
        | "cannot connect" `T.isInfixOf` lowerTxt
            || "connection refused" `T.isInfixOf` lowerTxt
            || "does not exist" `T.isInfixOf` lowerTxt
            || "network" `T.isInfixOf` lowerTxt
            || "connect:" `T.isInfixOf` lowerTxt =
            SmtpConnectionError
        | otherwise = SmtpProtocolError
   in mkDeliveryErr kind cfg rawTxt

authenticateIfConfigured :: SmtpConfig -> SMTPConnection -> IO Bool
authenticateIfConfigured cfg conn =
  case (cfg.smtpUsername, cfg.smtpPassword) of
    (Just user, Just passSecret) -> do
      (code, _) <- login conn (T.unpack user) (T.unpack (exposeSecret passSecret))
      when (code /= 235) $
        throwIO (mkDeliveryErr SmtpAuthError cfg "SMTP authentication rejected")
      pure True
    _ -> pure False

logSmtpFailure :: Logger -> SmtpConfig -> MailMessage -> SmtpDeliveryError -> IO ()
logSmtpFailure logger cfg msg err =
  logWithLevel
    logger
    LogWarn
    Nothing
    "mail.smtp.failed"
    ( Map.fromList
        [ ("errorKind", Aeson.toJSON (errorKindLabel err.smtpErrKind))
        , ("errorMessage", Aeson.toJSON err.smtpErrMessage)
        , ("host", Aeson.toJSON cfg.smtpHost)
        , ("idempotencyKey", Aeson.toJSON msg.mailIdempotencyKey)
        , ("port", Aeson.toJSON cfg.smtpPort)
        , ("recipientCount", Aeson.toJSON (length msg.mailTo))
        , ("tlsMode", Aeson.toJSON (tlsModeLabel cfg.smtpTlsMode))
        ]
    )

newSmtpMailer :: ResourceScope -> AppEnvMode -> Logger -> SmtpConfig -> IO Mailer
newSmtpMailer scope mode logger cfg = do
  when (mode == Production && cfg.smtpTlsMode == SmtpPlainDevOnly) $
    throwIO
      SmtpDeliveryError
        { smtpErrKind = SmtpUnsafeProductionTls
        , smtpErrHost = cfg.smtpHost
        , smtpErrPort = cfg.smtpPort
        , smtpErrMessage = "Refusing to initialize plain SMTP transport in Production"
        }
  registerCleanup scope "driver-smtp.mailer" (pure ())
  pure
    Mailer
      { sendMail = \msg -> do
          mimeMail <- either throwIO pure (buildMimeMail cfg msg)
          let deliver =
                bracket (openSmtpConnection cfg) closeSmtpQuietly $ \conn -> do
                  _ <- authenticateIfConfigured cfg conn
                  renderAndSend conn mimeMail
                  sendPoliteQuitQuietly conn
          outcome <-
            try @SomeException (raceWithDeadline cfg.smtpTimeoutSeconds deliver)
          case outcome of
            Left ex
              | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
              | Just (deliveryErr :: SmtpDeliveryError) <- fromException ex -> do
                  logSmtpFailure logger cfg msg deliveryErr
                  throwIO deliveryErr
              | otherwise -> do
                  let deliveryErr = classifySmtpException cfg ex
                  logSmtpFailure logger cfg msg deliveryErr
                  throwIO deliveryErr
            Right Nothing -> do
              let deliveryErr =
                    mkDeliveryErr
                      SmtpTimeoutError
                      cfg
                      ("SMTP delivery exceeded timeout of " <> T.pack (show cfg.smtpTimeoutSeconds))
              logSmtpFailure logger cfg msg deliveryErr
              throwIO deliveryErr
            Right (Just ()) ->
              logWithLevel
                logger
                LogInfo
                Nothing
                "mail.smtp.sent"
                ( Map.fromList
                    [ ("host", Aeson.toJSON cfg.smtpHost)
                    , ("idempotencyKey", Aeson.toJSON msg.mailIdempotencyKey)
                    , ("port", Aeson.toJSON cfg.smtpPort)
                    , ("recipientCount", Aeson.toJSON (length msg.mailTo))
                    , ("tlsMode", Aeson.toJSON (tlsModeLabel cfg.smtpTlsMode))
                    ]
                )
      }

checkSmtpConnectivity :: SmtpConfig -> IO (Either SmtpDeliveryError Bool)
checkSmtpConnectivity cfg = do
  let probe =
        bracket (openSmtpConnection cfg) closeSmtpQuietly $ \conn -> do
          authed <- authenticateIfConfigured cfg conn
          (code, _) <- sendCommand conn NOOP
          when (code /= 250) $
            throwIO
              ( mkDeliveryErr
                  SmtpProtocolError
                  cfg
                  ("SMTP NOOP returned unexpected code " <> T.pack (show code))
              )
          sendPoliteQuitQuietly conn
          pure authed
  outcome <- try @SomeException (raceWithDeadline cfg.smtpTimeoutSeconds probe)
  case outcome of
    Left ex
      | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
      | Just (deliveryErr :: SmtpDeliveryError) <- fromException ex -> pure (Left deliveryErr)
      | otherwise -> pure (Left (classifySmtpException cfg ex))
    Right Nothing ->
      pure
        ( Left
            ( mkDeliveryErr
                SmtpTimeoutError
                cfg
                ("SMTP connectivity probe exceeded timeout of " <> T.pack (show cfg.smtpTimeoutSeconds))
            )
        )
    Right (Just authed) -> pure (Right authed)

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

resolveLiveSmtpConfig :: IO (Either [ConfigError] SmtpConfig)
resolveLiveSmtpConfig = do
  srcRes <- loadConfigSource Nothing
  pure (srcRes >>= parseSmtpConfig)

runSmtpStatusCommand :: IO (Either [ConfigError] SmtpConfig) -> [Text] -> IO ExitCode
runSmtpStatusCommand loadCfg args =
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
                "InvalidSmtpConfig"
                (Aeson.object ["message" .= renderConfigErrors errs])
            else TIO.hPutStrLn stderr (renderConfigErrors errs)
          pure (ExitFailure 2)
        Right cfg -> do
          let hasAuth = isJust cfg.smtpUsername && isJust cfg.smtpPassword
              timeoutSecsNum :: Double
              timeoutSecsNum = realToFrac cfg.smtpTimeoutSeconds
          if asJson
            then
              writeCanonicalJson
                ( Aeson.object
                    [ "defaultFrom" .= cfg.smtpDefaultFrom
                    , "driverVersion" .= smtpDriverVersion
                    , "hasAuth" .= hasAuth
                    , "heloDomain" .= cfg.smtpHeloDomain
                    , "host" .= cfg.smtpHost
                    , "port" .= cfg.smtpPort
                    , "schemaVersion" .= (1 :: Int)
                    , "timeoutSeconds" .= timeoutSecsNum
                    , "tlsMode" .= tlsModeLabel cfg.smtpTlsMode
                    ]
                )
            else
              TIO.putStrLn
                ( smtpDriverVersion
                    <> " host="
                    <> cfg.smtpHost
                    <> " port="
                    <> T.pack (show cfg.smtpPort)
                    <> " tlsMode="
                    <> tlsModeLabel cfg.smtpTlsMode
                    <> " hasAuth="
                    <> T.pack (show hasAuth)
                    <> " heloDomain="
                    <> cfg.smtpHeloDomain
                    <> " defaultFrom="
                    <> cfg.smtpDefaultFrom
                )
          pure ExitSuccess

runSmtpCheckCommand :: IO (Either [ConfigError] SmtpConfig) -> [Text] -> IO ExitCode
runSmtpCheckCommand loadCfg args =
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
                "InvalidSmtpConfig"
                (Aeson.object ["message" .= renderConfigErrors errs])
            else TIO.hPutStrLn stderr (renderConfigErrors errs)
          pure (ExitFailure 2)
        Right cfg -> do
          probeRes <- checkSmtpConnectivity cfg
          case probeRes of
            Right authed -> do
              if asJson
                then
                  writeCanonicalJson
                    ( Aeson.object
                        [ "authenticated" .= authed
                        , "heloDomain" .= cfg.smtpHeloDomain
                        , "host" .= cfg.smtpHost
                        , "ok" .= True
                        , "port" .= cfg.smtpPort
                        , "schemaVersion" .= (1 :: Int)
                        , "tlsMode" .= tlsModeLabel cfg.smtpTlsMode
                        ]
                    )
                else
                  TIO.putStrLn
                    ( "SMTP check OK: host="
                        <> cfg.smtpHost
                        <> " port="
                        <> T.pack (show cfg.smtpPort)
                        <> " tlsMode="
                        <> tlsModeLabel cfg.smtpTlsMode
                        <> " authenticated="
                        <> T.pack (show authed)
                    )
              pure ExitSuccess
            Left deliveryErr -> do
              if asJson
                then
                  writeCanonicalJson
                    ( Aeson.object
                        [ "authenticated" .= False
                        , "error" .= deliveryErr.smtpErrMessage
                        , "errorKind" .= errorKindLabel deliveryErr.smtpErrKind
                        , "heloDomain" .= cfg.smtpHeloDomain
                        , "host" .= cfg.smtpHost
                        , "ok" .= False
                        , "port" .= cfg.smtpPort
                        , "schemaVersion" .= (1 :: Int)
                        , "tlsMode" .= tlsModeLabel cfg.smtpTlsMode
                        ]
                    )
                else TIO.hPutStrLn stderr ("SMTP check FAILED: " <> deliveryErr.smtpErrMessage)
              pure (ExitFailure 1)

conditionalSmtpExtConfig :: ConfigSource -> Either [ConfigError] ()
conditionalSmtpExtConfig src =
  case src.lookupConfigKey "MAIL_DRIVER" of
    Just (_, raw)
      | T.toLower (T.strip raw) == "smtp" -> () <$ parseSmtpConfig src
    _ -> Right ()

mkSmtpExtension :: IO (Either [ConfigError] SmtpConfig) -> Extension
mkSmtpExtension loadCfg =
  (emptyExtension "driver-smtp")
    { extConfig = conditionalSmtpExtConfig
    , extCommands =
        [ CliCommand
            { cmdName = "mail:smtp-status"
            , cmdSummary =
                "Print configured SMTP host, port, TLS mode, and auth presence without exposing credentials"
            , cmdRun = runSmtpStatusCommand loadCfg
            }
        , CliCommand
            { cmdName = "mail:smtp-check"
            , cmdSummary = "Verify SMTP connectivity, EHLO/TLS handshake, optional AUTH LOGIN, and NOOP probe"
            , cmdRun = runSmtpCheckCommand loadCfg
            }
        ]
    }

smtpExtension :: Extension
smtpExtension = mkSmtpExtension resolveLiveSmtpConfig

smtpExtensionWithConfig :: SmtpConfig -> Extension
smtpExtensionWithConfig cfg = mkSmtpExtension (pure (Right cfg))
