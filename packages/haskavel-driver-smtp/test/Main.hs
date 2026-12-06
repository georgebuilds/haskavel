{-# LANGUAGE LambdaCase #-}

module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Exception (bracket, try)
import Data.Aeson (Value (..), eitherDecode)
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base64 qualified as B64
import Data.ByteString.Lazy qualified as LBS
import Data.Foldable (toList)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import GHC.Clock (getMonotonicTimeNSec)
import Haskavel.Config (
  AppEnvMode (..),
  ConfigError (..),
  ConfigErrorKind (..),
  configSourceFromList,
 )
import Haskavel.Config.Secret (mkSecret)
import Haskavel.Core.Lifecycle (withResourceScope)
import Haskavel.Driver.Smtp (
  SmtpConfig (..),
  SmtpDeliveryError (..),
  SmtpErrorKind (..),
  SmtpTlsMode (..),
  buildMimeMail,
  checkSmtpConnectivity,
  newSmtpMailer,
  parseSmtpConfig,
  parseSmtpConfigForMode,
  smtpExtension,
  smtpExtensionWithConfig,
 )
import Haskavel.Extension (
  CliCommand (..),
  composeExtensions,
  registryCommands,
  validateExtensionConfigs,
 )
import Haskavel.Mail (MailError (..), MailMessage (..), Mailer (..))
import Haskavel.Services (LogEntry (..), noopLogger)
import Haskavel.Test (capturingLoggerCapability, newCapturingLogger, readCapturedLogs)
import Network.HTTP.Client (
  defaultManagerSettings,
  httpLbs,
  newManager,
  parseRequest,
  responseBody,
  responseStatus,
 )
import Network.HTTP.Types (status200)
import Network.Mail.Mime qualified as Mime
import Network.Socket (
  AddrInfo (..),
  AddrInfoFlag (AI_PASSIVE),
  Socket,
  SocketOption (ReuseAddr),
  SocketType (Stream),
  accept,
  bind,
  close,
  defaultHints,
  getAddrInfo,
  listen,
  openSocket,
  setSocketOption,
  socketPort,
 )
import Network.Socket.ByteString (recv, sendAll)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.IO.Silently (capture)
import Test.Hspec (Spec, describe, expectationFailure, hspec, it, shouldBe, shouldSatisfy)
import Text.Read (readMaybe)

sampleConfig :: SmtpConfig
sampleConfig =
  SmtpConfig
    { smtpHost = "smtp.example.test"
    , smtpPort = 587
    , smtpUsername = Just "relay-user"
    , smtpPassword = Just (mkSecret "SUPER-SECRET-SMTP-PASS-42")
    , smtpTlsMode = SmtpStartTls
    , smtpTimeoutSeconds = 15
    , smtpHeloDomain = "app.example.test"
    , smtpDefaultFrom = "noreply@example.test"
    }

sampleMessage :: MailMessage
sampleMessage =
  MailMessage
    { mailTo = ["alice@example.test"]
    , mailFrom = Just "\"Haskavel Desk\" <hello@example.test>"
    , mailSubject = "Welcome to Haskavel"
    , mailHtmlBody = "<html><body><h1>Hello Alice</h1><p>UTF-8 caf\xc3\xa9</p></body></html>"
    , mailTextBody = "Hello Alice\nUTF-8 café"
    , mailIdempotencyKey = Just "smtp-spec-idem-001"
    }

findClosedLocalPort :: IO Int
findClosedLocalPort = do
  let hints = defaultHints {addrFlags = [AI_PASSIVE], addrSocketType = Stream}
  addrs <- getAddrInfo (Just hints) (Just "127.0.0.1") (Just "0")
  case addrs of
    [] -> fail "Unable to resolve 127.0.0.1"
    (addr : _) ->
      bracket (openSocket addr) close $ \sock -> do
        setSocketOption sock ReuseAddr 1
        bind sock (addrAddress addr)
        fromIntegral <$> socketPort sock

withMockSmtpServer :: (Socket -> IO ()) -> (Int -> IO a) -> IO a
withMockSmtpServer serveClient action = do
  let hints = defaultHints {addrFlags = [AI_PASSIVE], addrSocketType = Stream}
  addrs <- getAddrInfo (Just hints) (Just "127.0.0.1") (Just "0")
  case addrs of
    [] -> fail "Unable to resolve 127.0.0.1"
    (addr : _) ->
      bracket (openSocket addr) close $ \listenSock -> do
        setSocketOption listenSock ReuseAddr 1
        bind listenSock (addrAddress addr)
        listen listenSock 4
        port <- fromIntegral <$> socketPort listenSock
        let acceptOne =
              bracket (fst <$> accept listenSock) close serveClient
        withAsync acceptOne (\_ -> action port)

withHangingTcpListener :: (Int -> IO a) -> IO a
withHangingTcpListener action = do
  let hints = defaultHints {addrFlags = [AI_PASSIVE], addrSocketType = Stream}
  addrs <- getAddrInfo (Just hints) (Just "127.0.0.1") (Just "0")
  case addrs of
    [] -> fail "Unable to resolve 127.0.0.1"
    (addr : _) ->
      bracket (openSocket addr) close $ \listenSock -> do
        setSocketOption listenSock ReuseAddr 1
        bind listenSock (addrAddress addr)
        listen listenSock 4
        port <- fromIntegral <$> socketPort listenSock
        -- Accept a connection and never send a 220 SMTP banner so client hangs until deadline
        let acceptAndHang =
              bracket (fst <$> accept listenSock) close $ \_ -> threadDelay 10_000_000
        withAsync acceptAndHang (\_ -> action port)

loadLiveMailpitEnv :: IO (Maybe (Text, Int, String))
loadLiveMailpitEnv = do
  mHost <- lookupEnv "SMTP_TEST_HOST"
  mApi <- lookupEnv "MAILPIT_API_URL"
  case (mHost, mApi) of
    (Just host, Just apiUrl) -> do
      mPortStr <- lookupEnv "SMTP_TEST_PORT"
      let port = maybe 1025 id (mPortStr >>= readMaybe)
      pure (Just (T.pack host, port, apiUrl))
    _ -> pure Nothing

liveMailpitSpec :: Text -> Int -> String -> Spec
liveMailpitSpec smtpHost port mailpitApiUrl =
  describe "Haskavel.Driver.Smtp live Mailpit integration (SMTP-I01, SMTP-I05)" $ do
    let liveCfg =
          SmtpConfig
            { smtpHost = smtpHost
            , smtpPort = port
            , smtpUsername = Nothing
            , smtpPassword = Nothing
            , smtpTlsMode = SmtpPlainDevOnly
            , smtpTimeoutSeconds = 10
            , smtpHeloDomain = "localhost"
            , smtpDefaultFrom = "noreply@example.test"
            }

    it
      "SMTP-I01: delivers multipart MailMessage to Mailpit and verifies From, To, Subject, HTML, Text, and X-Idempotency-Key via Mailpit API"
      $ do
        capLog <- newCapturingLogger
        withResourceScope $ \scope -> do
          mailer <- newSmtpMailer scope Development (capturingLoggerCapability capLog) liveCfg
          let uniqueIdem = "smtp-live-i01-unique-key"
              msg =
                sampleMessage
                  { mailSubject = "Haskavel Live SMTP Probe"
                  , mailIdempotencyKey = Just uniqueIdem
                  }
          mailer.sendMail msg

        entries <- readCapturedLogs capLog
        any (\e -> e.logMessage == "mail.smtp.sent") entries `shouldBe` True

        mgr <- newManager defaultManagerSettings
        reqList <- parseRequest (mailpitApiUrl <> "/api/v1/messages")
        respList <- httpLbs reqList mgr
        responseStatus respList `shouldBe` status200
        msgId <-
          case eitherDecode @Value (responseBody respList) of
            Left err -> fail ("Failed to decode Mailpit messages JSON: " <> err)
            Right (Object root)
              | Just (Array arr) <- KM.lookup "messages" root -> do
                  let matches =
                        [ mid
                        | Object item <- toList arr
                        , KM.lookup "Subject" item == Just (String "Haskavel Live SMTP Probe")
                        , Just (String mid) <- [KM.lookup "ID" item]
                        ]
                  case matches of
                    (firstId : _) -> pure firstId
                    [] -> fail "Expected message with subject 'Haskavel Live SMTP Probe' in Mailpit"
            Right other -> fail ("Unexpected Mailpit list payload: " <> show other)

        reqDetail <- parseRequest (mailpitApiUrl <> "/api/v1/message/" <> T.unpack msgId)
        respDetail <- httpLbs reqDetail mgr
        responseStatus respDetail `shouldBe` status200
        case eitherDecode @Value (responseBody respDetail) of
          Left err -> fail ("Failed to decode Mailpit detail JSON: " <> err)
          Right (Object detail) -> do
            KM.lookup "Subject" detail `shouldBe` Just (String "Haskavel Live SMTP Probe")
            case KM.lookup "From" detail of
              Just (Object fromObj) ->
                KM.lookup "Address" fromObj `shouldBe` Just (String "hello@example.test")
              other -> expectationFailure ("Expected From object, got: " <> show other)
            case KM.lookup "To" detail of
              Just (Array toArr) ->
                any
                  (\case Object o -> KM.lookup "Address" o == Just (String "alice@example.test"); _ -> False)
                  (toList toArr)
                  `shouldBe` True
              other -> expectationFailure ("Expected To array, got: " <> show other)
            case KM.lookup "HTML" detail of
              Just (String htmlTxt) -> htmlTxt `shouldSatisfy` T.isInfixOf "Hello Alice"
              other -> expectationFailure ("Expected HTML body, got: " <> show other)
            case KM.lookup "Text" detail of
              Just (String txtBody) -> txtBody `shouldSatisfy` T.isInfixOf "Hello Alice"
              other -> expectationFailure ("Expected Text body, got: " <> show other)
          Right other -> fail ("Unexpected Mailpit detail payload: " <> show other)

        reqHdrs <- parseRequest (mailpitApiUrl <> "/api/v1/message/" <> T.unpack msgId <> "/headers")
        respHdrs <- httpLbs reqHdrs mgr
        responseStatus respHdrs `shouldBe` status200
        case eitherDecode @Value (responseBody respHdrs) of
          Left err -> fail ("Failed to decode Mailpit headers JSON: " <> err)
          Right (Object hdrObj) -> do
            let idemVals = KM.lookup "X-Idempotency-Key" hdrObj
            idemVals `shouldBe` Just (Array (pure (String "smtp-live-i01-unique-key")))
          Right other -> fail ("Unexpected Mailpit headers payload: " <> show other)

    it
      "SMTP-I05: mail:smtp-check --json exits 0 against Mailpit EHLO+NOOP and exits 1 against a closed port"
      $ do
        checkOk <- checkSmtpConnectivity liveCfg
        checkOk `shouldBe` Right False

        case composeExtensions [smtpExtensionWithConfig liveCfg] of
          Left errs -> expectationFailure (show errs)
          Right reg ->
            case Map.lookup "mail:smtp-check" (registryCommands reg) of
              Nothing -> expectationFailure "Expected mail:smtp-check command"
              Just cmd -> do
                (outStr, rc) <- capture (cmd.cmdRun ["--json"])
                rc `shouldBe` ExitSuccess
                case eitherDecode @Value (LBS.fromStrict (TE.encodeUtf8 (T.pack outStr))) of
                  Left err -> expectationFailure ("Invalid JSON from mail:smtp-check: " <> err)
                  Right (Object obj) -> do
                    KM.lookup "schemaVersion" obj `shouldBe` Just (Number 1)
                    KM.lookup "ok" obj `shouldBe` Just (Bool True)
                    KM.lookup "authenticated" obj `shouldBe` Just (Bool False)
                    KM.lookup "tlsMode" obj `shouldBe` Just (String "plain")
                  Right other -> expectationFailure ("Expected JSON object, got: " <> show other)

        closedPort <- findClosedLocalPort
        let closedCfg = liveCfg {smtpPort = closedPort, smtpTimeoutSeconds = 3}
        case composeExtensions [smtpExtensionWithConfig closedCfg] of
          Left errs -> expectationFailure (show errs)
          Right reg ->
            case Map.lookup "mail:smtp-check" (registryCommands reg) of
              Nothing -> expectationFailure "Expected mail:smtp-check command"
              Just cmd -> do
                (outStr, rc) <- capture (cmd.cmdRun ["--json"])
                rc `shouldBe` ExitFailure 1
                case eitherDecode @Value (LBS.fromStrict (TE.encodeUtf8 (T.pack outStr))) of
                  Left err -> expectationFailure ("Invalid JSON: " <> err)
                  Right (Object obj) -> do
                    KM.lookup "ok" obj `shouldBe` Just (Bool False)
                    KM.lookup "schemaVersion" obj `shouldBe` Just (Number 1)
                  Right other -> expectationFailure ("Expected JSON object, got: " <> show other)

main :: IO ()
main = do
  mMailpit <- loadLiveMailpitEnv
  hspec $ do
    describe "Haskavel.Driver.Smtp unit tests (SMTP-U01..SMTP-U10, SMTP-I04, DRV-U06)" $ do
      it
        "SMTP-U01: accumulates missing SMTP_HOST and invalid SMTP_PORT/SMTP_TLS_MODE/SMTP_TIMEOUT_SECONDS applicatively"
        $ do
          let badSrc =
                configSourceFromList
                  [ ("SMTP_PORT", "99999")
                  , ("SMTP_TLS_MODE", "sslv3")
                  , ("SMTP_TIMEOUT_SECONDS", "0")
                  ]
          case parseSmtpConfig badSrc of
            Right _ -> expectationFailure "Expected applicative config errors"
            Left errs -> do
              let pairs = [(e.errKey, e.errKind) | e <- errs]
              pairs `shouldSatisfy` (("SMTP_HOST", MissingEnvVar) `elem`)
              pairs `shouldSatisfy` (("SMTP_TLS_MODE", InvalidEnvValue) `elem`)
              pairs `shouldSatisfy` (("SMTP_PORT", InvalidEnvValue) `elem`)
              pairs `shouldSatisfy` (("SMTP_TIMEOUT_SECONDS", InvalidEnvValue) `elem`)

      it "SMTP-U02: resolves mode-aware default ports (587 starttls, 465 tls, 1025 plain)" $ do
        let mk modeTxt =
              parseSmtpConfigForMode
                Development
                (configSourceFromList [("SMTP_HOST", "mail.example.test"), ("SMTP_TLS_MODE", modeTxt)])
        fmap (.smtpPort) (mk "starttls") `shouldBe` Right 587
        fmap (.smtpPort) (mk "tls") `shouldBe` Right 465
        fmap (.smtpPort) (mk "plain") `shouldBe` Right 1025

      it
        "SMTP-U03: rejects SMTP_TLS_MODE=plain and placeholder SMTP_DEFAULT_FROM in Production with UnsafeProductionDefault"
        $ do
          let prodUnsafe =
                configSourceFromList
                  [ ("SMTP_HOST", "smtp.example.com")
                  , ("SMTP_TLS_MODE", "plain")
                  , ("SMTP_DEFAULT_FROM", "noreply@example.test")
                  ]
          case parseSmtpConfigForMode Production prodUnsafe of
            Right _ -> expectationFailure "Expected UnsafeProductionDefault in Production"
            Left errs -> do
              let pairs = [(e.errKey, e.errKind) | e <- errs]
              pairs `shouldSatisfy` (("SMTP_TLS_MODE", UnsafeProductionDefault) `elem`)
              pairs `shouldSatisfy` (("SMTP_DEFAULT_FROM", UnsafeProductionDefault) `elem`)

          let prodValid =
                configSourceFromList
                  [ ("SMTP_HOST", "smtp.example.com")
                  , ("SMTP_TLS_MODE", "starttls")
                  , ("SMTP_DEFAULT_FROM", "hello@editorial.example.com")
                  ]
          case parseSmtpConfigForMode Production prodValid of
            Left errs -> expectationFailure ("Expected valid prod SMTP config, got: " <> show errs)
            Right cfg -> do
              cfg.smtpTlsMode `shouldBe` SmtpStartTls
              cfg.smtpPort `shouldBe` 587

      it "SMTP-U04: rejects half-configured credentials (username without password or vice versa)" $ do
        let userOnly =
              configSourceFromList
                [ ("SMTP_HOST", "smtp.example.test")
                , ("SMTP_USERNAME", "relay-user")
                ]
        case parseSmtpConfig userOnly of
          Right _ -> expectationFailure "Expected error for username without password"
          Left errs -> do
            [(e.errKey, e.errKind, e.errRedacted) | e <- errs]
              `shouldSatisfy` (("SMTP_PASSWORD", InvalidEnvValue, True) `elem`)

        let passOnly =
              configSourceFromList
                [ ("SMTP_HOST", "smtp.example.test")
                , ("SMTP_PASSWORD", "secret-pass")
                ]
        case parseSmtpConfig passOnly of
          Right _ -> expectationFailure "Expected error for password without username"
          Left errs ->
            [(e.errKey, e.errKind) | e <- errs]
              `shouldSatisfy` (("SMTP_USERNAME", InvalidEnvValue) `elem`)

      it "SMTP-U05: redacts smtpPassword in Show SmtpConfig and compares in constant time" $ do
        let src =
              configSourceFromList
                [ ("SMTP_HOST", "smtp.example.test")
                , ("SMTP_USERNAME", "relay-user")
                , ("SMTP_PASSWORD", "SUPER-SECRET-SMTP-PASS-42")
                , ("SMTP_HELO_DOMAIN", "app.example.test")
                ]
        case parseSmtpConfig src of
          Left errs -> expectationFailure (show errs)
          Right cfg -> do
            cfg `shouldBe` sampleConfig
            (cfg == cfg {smtpPassword = Just (mkSecret "DIFFERENT-PASS")}) `shouldBe` False
            let rendered = show cfg
            rendered `shouldSatisfy` ("<REDACTED>" `isInfixOf`)
            rendered `shouldSatisfy` (not . ("SUPER-SECRET-SMTP-PASS-42" `isInfixOf`))

      it
        "SMTP-U06: buildMimeMail produces RFC 2046 multipart/alternative with plain text, UTF-8 HTML, From, Subject, and X-Idempotency-Key"
        $ do
          case buildMimeMail sampleConfig sampleMessage of
            Left err -> expectationFailure ("Expected valid MIME mail, got: " <> show err)
            Right mimeMail -> do
              Mime.mailFrom mimeMail `shouldBe` Mime.Address (Just "Haskavel Desk") "hello@example.test"
              Mime.mailTo mimeMail `shouldBe` [Mime.Address Nothing "alice@example.test"]
              lookup "Subject" (Mime.mailHeaders mimeMail) `shouldBe` Just "Welcome to Haskavel"
              lookup "X-Idempotency-Key" (Mime.mailHeaders mimeMail) `shouldBe` Just "smtp-spec-idem-001"
              case Mime.mailParts mimeMail of
                [[textPart, htmlPart]] -> do
                  Mime.partType textPart `shouldBe` "text/plain; charset=utf-8"
                  Mime.partType htmlPart `shouldBe` "text/html; charset=utf-8"
                other ->
                  expectationFailure ("Expected 1 alternative group with [text, html], got: " <> show (length other))

      it
        "SMTP-U07: refuses CRLF and NUL header injection in buildMimeMail and newSmtpMailer before opening any socket"
        $ do
          let injectedList =
                [ sampleMessage {mailTo = ["victim@example.test\r\nBcc: evil@example.test"]}
                , sampleMessage {mailFrom = Just "from@example.test\nX-Injected: yes"}
                , sampleMessage {mailSubject = "Hi\r\nBcc: evil@example.test"}
                , sampleMessage {mailIdempotencyKey = Just "key\0nul"}
                ]
          mapM_
            ( \badMsg ->
                buildMimeMail sampleConfig badMsg
                  `shouldSatisfy` \case Left (HeaderInjectionDetected _ _) -> True; _ -> False
            )
            injectedList

          -- Also verify newSmtpMailer throws MailError BEFORE attempting any network connection
          withResourceScope $ \scope -> do
            let unreachableCfg = sampleConfig {smtpHost = "127.0.0.1", smtpPort = 1, smtpTlsMode = SmtpPlainDevOnly}
            mailer <- newSmtpMailer scope Development noopLogger unreachableCfg
            res <-
              try @MailError (mailer.sendMail (sampleMessage {mailSubject = "Inject\r\nBcc: evil@example.test"}))
            res `shouldSatisfy` \case Left (HeaderInjectionDetected "Subject" _) -> True; _ -> False

      it "SMTP-U08: newSmtpMailer rejects Production + SmtpPlainDevOnly with SmtpUnsafeProductionTls" $ do
        withResourceScope $ \scope -> do
          let plainCfg = sampleConfig {smtpTlsMode = SmtpPlainDevOnly}
          res <- try @SmtpDeliveryError (newSmtpMailer scope Production noopLogger plainCfg)
          fmap (const ()) res `shouldSatisfy` \case
            Left err -> err.smtpErrKind == SmtpUnsafeProductionTls
            Right () -> False

      it
        "SMTP-U09: smtpExtension.extConfig skips validation when MAIL_DRIVER=capture|log and validates when MAIL_DRIVER=smtp"
        $ do
          case composeExtensions [smtpExtension] of
            Left errs -> expectationFailure (show errs)
            Right reg -> do
              validateExtensionConfigs reg (configSourceFromList []) `shouldBe` Right ()
              validateExtensionConfigs reg (configSourceFromList [("MAIL_DRIVER", "capture")])
                `shouldBe` Right ()
              validateExtensionConfigs reg (configSourceFromList [("MAIL_DRIVER", "log")])
                `shouldBe` Right ()
              validateExtensionConfigs reg (configSourceFromList [("MAIL_DRIVER", "smtp")])
                `shouldSatisfy` either (not . null) (const False)
              validateExtensionConfigs
                reg
                (configSourceFromList [("MAIL_DRIVER", "smtp"), ("SMTP_HOST", "smtp.example.test")])
                `shouldBe` Right ()

      it
        "SMTP-U10: mail:smtp-status --json emits canonical schemaVersion 1 JSON with hasAuth and zero credentials"
        $ do
          case composeExtensions [smtpExtensionWithConfig sampleConfig] of
            Left errs -> expectationFailure (show errs)
            Right reg ->
              case Map.lookup "mail:smtp-status" (registryCommands reg) of
                Nothing -> expectationFailure "Expected mail:smtp-status command"
                Just cmd -> do
                  (outStr, rc) <- capture (cmd.cmdRun ["--json"])
                  rc `shouldBe` ExitSuccess
                  outStr `shouldSatisfy` (not . ("SUPER-SECRET-SMTP-PASS-42" `isInfixOf`))
                  outStr `shouldSatisfy` (not . ("relay-user" `isInfixOf`))
                  case eitherDecode @Value (LBS.fromStrict (TE.encodeUtf8 (T.pack outStr))) of
                    Left err -> expectationFailure ("Invalid JSON: " <> err)
                    Right (Object obj) -> do
                      KM.lookup "schemaVersion" obj `shouldBe` Just (Number 1)
                      KM.lookup "host" obj `shouldBe` Just (String "smtp.example.test")
                      KM.lookup "port" obj `shouldBe` Just (Number 587)
                      KM.lookup "tlsMode" obj `shouldBe` Just (String "starttls")
                      KM.lookup "hasAuth" obj `shouldBe` Just (Bool True)
                      KM.lookup "heloDomain" obj `shouldBe` Just (String "app.example.test")
                      KM.lookup "defaultFrom" obj `shouldBe` Just (String "noreply@example.test")
                    Right other -> expectationFailure ("Expected JSON object, got: " <> show other)

      it
        "DRV-U06: newSmtpMailer against closed port throws redacted SmtpDeliveryError and logs metadata-only mail.smtp.failed"
        $ do
          closedPort <- findClosedLocalPort
          capLog <- newCapturingLogger
          let secretPass = "NEVER-LEAK-THIS-SMTP-SECRET-99" :: Text
              closedCfg =
                sampleConfig
                  { smtpHost = "127.0.0.1"
                  , smtpPort = closedPort
                  , smtpTlsMode = SmtpPlainDevOnly
                  , smtpPassword = Just (mkSecret secretPass)
                  , smtpTimeoutSeconds = 3
                  }
          withResourceScope $ \scope -> do
            mailer <- newSmtpMailer scope Development (capturingLoggerCapability capLog) closedCfg
            res <- try @SmtpDeliveryError (mailer.sendMail sampleMessage)
            case res of
              Right () -> expectationFailure "Expected SmtpDeliveryError against closed local port"
              Left err -> do
                err.smtpErrHost `shouldBe` "127.0.0.1"
                err.smtpErrPort `shouldBe` closedPort
                T.unpack err.smtpErrMessage `shouldSatisfy` (not . (T.unpack secretPass `isInfixOf`))
          entries <- readCapturedLogs capLog
          let failEntries = filter (\e -> e.logMessage == "mail.smtp.failed") entries
          length failEntries `shouldBe` 1
          let renderedLog = show failEntries
          renderedLog `shouldSatisfy` (not . (T.unpack secretPass `isInfixOf`))
          renderedLog `shouldSatisfy` (not . ("Hello Alice" `isInfixOf`))

      it "SMTP-I04: hanging TCP listener triggers SmtpTimeoutError within smtpTimeoutSeconds" $ do
        withHangingTcpListener $ \port -> do
          let hangCfg =
                SmtpConfig
                  { smtpHost = "127.0.0.1"
                  , smtpPort = port
                  , smtpUsername = Nothing
                  , smtpPassword = Nothing
                  , smtpTlsMode = SmtpPlainDevOnly
                  , smtpTimeoutSeconds = 0.5
                  , smtpHeloDomain = "localhost"
                  , smtpDefaultFrom = "noreply@example.test"
                  }
          withResourceScope $ \scope -> do
            mailer <- newSmtpMailer scope Development noopLogger hangCfg
            res <- try @SmtpDeliveryError (mailer.sendMail sampleMessage)
            res `shouldSatisfy` \case
              Left err -> err.smtpErrKind == SmtpTimeoutError
              Right () -> False

      it "H-03: returns SmtpTimeoutError promptly when server sends 220/250 and then stalls mid-session" $ do
        let stallAfterEhlo sock = do
              sendAll sock "220 mock.local ESMTP\r\n"
              _ <- recv sock 4096 -- EHLO
              sendAll sock "250-mock.local\r\n250 AUTH LOGIN\r\n"
              _ <- recv sock 4096 -- MAIL FROM or NOOP
              -- Stall indefinitely without replying (and never reply to QUIT either)
              threadDelay 15_000_000
        withMockSmtpServer stallAfterEhlo $ \port -> do
          let stallCfg =
                SmtpConfig
                  { smtpHost = "127.0.0.1"
                  , smtpPort = port
                  , smtpUsername = Nothing
                  , smtpPassword = Nothing
                  , smtpTlsMode = SmtpPlainDevOnly
                  , smtpTimeoutSeconds = 0.4
                  , smtpHeloDomain = "localhost"
                  , smtpDefaultFrom = "noreply@example.test"
                  }
          t0 <- getMonotonicTimeNSec
          res <- checkSmtpConnectivity stallCfg
          t1 <- getMonotonicTimeNSec
          let elapsedSecs :: Double
              elapsedSecs = fromIntegral (t1 - t0) / 1_000_000_000.0
          res `shouldSatisfy` \case
            Left err -> err.smtpErrKind == SmtpTimeoutError
            Right _ -> False
          elapsedSecs `shouldSatisfy` (< 2.5)

      it
        "M-03: encodes non-ASCII UTF-8 AUTH LOGIN passwords cleanly, verifies 334 challenges, and scrubs Base64 secrets"
        $ do
          let utf8Pass = "café€secret-pw" :: Text
              expectedPassB64 = B64.encode (TE.encodeUtf8 utf8Pass)
          receivedLinesRef <- newIORef ([] :: [ByteString])
          let readLine sock = recv sock 4096
              acceptUtf8Login sock = do
                sendAll sock "220 mock.local ESMTP\r\n"
                _ <- readLine sock -- EHLO
                sendAll sock "250-mock.local\r\n250 AUTH LOGIN\r\n"
                lAuth <- readLine sock
                modifyIORef' receivedLinesRef (<> [lAuth])
                sendAll sock "334 VXNlcm5hbWU6\r\n"
                lUser <- readLine sock
                modifyIORef' receivedLinesRef (<> [lUser])
                sendAll sock "334 UGFzc3dvcmQ6\r\n"
                lPass <- readLine sock
                modifyIORef' receivedLinesRef (<> [lPass])
                sendAll sock "235 2.7.0 Authentication successful\r\n"
                _ <- readLine sock -- NOOP
                sendAll sock "250 OK\r\n"
                _ <- readLine sock -- QUIT
                sendAll sock "221 Bye\r\n"
          withMockSmtpServer acceptUtf8Login $ \port -> do
            let utf8Cfg =
                  SmtpConfig
                    { smtpHost = "127.0.0.1"
                    , smtpPort = port
                    , smtpUsername = Just "alice"
                    , smtpPassword = Just (mkSecret utf8Pass)
                    , smtpTlsMode = SmtpPlainDevOnly
                    , smtpTimeoutSeconds = 3
                    , smtpHeloDomain = "localhost"
                    , smtpDefaultFrom = "noreply@example.test"
                    }
            checkSmtpConnectivity utf8Cfg >>= (`shouldBe` Right True)
          seen <- BS.concat <$> readIORef receivedLinesRef
          seen `shouldSatisfy` (expectedPassB64 `BS.isInfixOf`)

          -- Reject AUTH LOGIN with 504 -> must abort before sending username/password and never leak Base64
          after504Ref <- newIORef ("" :: ByteString)
          let rejectAuth504 sock = do
                sendAll sock "220 mock.local ESMTP\r\n"
                _ <- readLine sock -- EHLO
                sendAll sock "250-mock.local\r\n250 OK\r\n"
                _ <- readLine sock -- AUTH LOGIN
                sendAll sock ("504 Unrecognized auth " <> expectedPassB64 <> "\r\n")
                extra <- readLine sock
                modifyIORef' after504Ref (<> extra)
          withMockSmtpServer rejectAuth504 $ \port -> do
            let cfg504 =
                  SmtpConfig
                    { smtpHost = "127.0.0.1"
                    , smtpPort = port
                    , smtpUsername = Just "alice"
                    , smtpPassword = Just (mkSecret utf8Pass)
                    , smtpTlsMode = SmtpPlainDevOnly
                    , smtpTimeoutSeconds = 3
                    , smtpHeloDomain = "localhost"
                    , smtpDefaultFrom = "noreply@example.test"
                    }
            res504 <- checkSmtpConnectivity cfg504
            case res504 of
              Right _ -> expectationFailure "Expected SmtpAuthError on 504 AUTH LOGIN rejection"
              Left err -> do
                err.smtpErrKind `shouldBe` SmtpAuthError
                T.unpack err.smtpErrMessage `shouldSatisfy` (not . (T.unpack utf8Pass `isInfixOf`))
                T.unpack err.smtpErrMessage
                  `shouldSatisfy` (not . (T.unpack (TE.decodeUtf8Lenient expectedPassB64) `isInfixOf`))
          sentAfter504 <- readIORef after504Ref
          sentAfter504 `shouldSatisfy` (not . (expectedPassB64 `BS.isInfixOf`))

          -- Malformed short SMTP reply fails cleanly without partial read/tail crash
          let sendMalformed sock = sendAll sock "X\r\n"
          withMockSmtpServer sendMalformed $ \port -> do
            let badCfg =
                  SmtpConfig
                    { smtpHost = "127.0.0.1"
                    , smtpPort = port
                    , smtpUsername = Nothing
                    , smtpPassword = Nothing
                    , smtpTlsMode = SmtpPlainDevOnly
                    , smtpTimeoutSeconds = 3
                    , smtpHeloDomain = "localhost"
                    , smtpDefaultFrom = "noreply@example.test"
                    }
            resBad <- checkSmtpConnectivity badCfg
            resBad `shouldSatisfy` \case
              Left err -> err.smtpErrKind == SmtpProtocolError
              Right _ -> False

    case mMailpit of
      Nothing -> pure ()
      Just (host, port, apiUrl) -> liveMailpitSpec host port apiUrl
