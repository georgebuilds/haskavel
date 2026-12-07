{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE QuasiQuotes #-}

module Haskavel.MailSpec (spec) where

import Control.Concurrent.STM (atomically, modifyTVar', newTVarIO, readTVarIO)
import Control.Exception (try)
import Data.Aeson (Value (..), eitherDecodeStrict', encode, object, (.=))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.List (isSuffixOf)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime)
import Haskavel.Config (
  AppEnvMode (..),
  ConfigError (..),
  ConfigErrorKind (..),
  CoreConfig (..),
  MailConfig (..),
  MailDriverMode (..),
  PoolConfig (..),
  computeConfigFingerprint,
  configSourceFromList,
  decodeCoreConfig,
  defaultCoreConfig,
  mkSqliteDatabaseUrl,
  renderRedactedSummary,
  runEnvReader,
 )
import Haskavel.Data.Sqlite (createConfiguredSqlitePool)
import Haskavel.Data.Tx (runTxPool)
import Haskavel.Mail (
  CapturedMailMeta (..),
  MailError (..),
  MailMessage (..),
  Mailer (..),
  decodeMailSendJob,
  devMailPreviewApp,
  devMailPreviewMount,
  enqueueMailTx,
  fileCaptureMailer,
  formatNamedAddress,
  listCapturedMail,
  mailUrlRenderer,
  mailerFromConfig,
  mkMailAddress,
  mkMailRenderContext,
  redactSensitiveQueryParams,
  renderHtmlMail,
  renderTextMail,
  renderTextUrlMail,
  unMailAddress,
  validateMailMessage,
 )
import Haskavel.Routing (mountSubApp)
import Haskavel.Services (Clock (..), LogEntry (..), LogLevel (..), Logger (..), noopLogger)
import Network.HTTP.Types (methodGet, status200, status404)
import Network.Wai qualified as Wai
import Network.Wai.Test (
  SRequest (..),
  SResponse (..),
  defaultRequest,
  runSession,
  setPath,
  srequest,
 )
import System.Directory (listDirectory)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldNotBe, shouldSatisfy)
import Text.Hamlet (hamlet)
import Text.Shakespeare.Text (text)

fixedTime :: UTCTime
fixedTime = UTCTime (fromGregorian 2026 12 4) (secondsToDiffTime (16 * 3600 + 30 * 60))

mkFixedClock :: UTCTime -> Clock
mkFixedClock t = Clock {nowUtc = pure t, monotonicNsec = pure 0}

sampleMessage :: MailMessage
sampleMessage =
  MailMessage
    { mailTo = ["alice@example.test"]
    , mailFrom = Just "\"Haskavel\" <noreply@example.test>"
    , mailSubject = "Verify your email address"
    , mailHtmlBody =
        "<p>Verify at <a href=\"https://editorial.example.com/verify-email/secret-tok-1?token=secret123&amp;sig=xyz\">Verify</a></p>"
    , mailTextBody =
        "Verify at https://editorial.example.com/verify-email/secret-tok-1?token=secret123&sig=xyz"
    , mailIdempotencyKey = Just "auth.verify-email:42"
    }

sendRawGet :: Wai.Application -> ByteString -> IO SResponse
sendRawGet app rawPath =
  runSession
    ( srequest
        SRequest
          { simpleRequest = (setPath defaultRequest rawPath) {Wai.requestMethod = methodGet}
          , simpleRequestBody = ""
          }
    )
    app

data TestMailRoute = TestVerifyRoute

spec :: Spec
spec = describe "Haskavel.Mail (MD-01..MD-04, MH-01..MH-04, MXSS-01..MXSS-04, MC-01..MC-04)" $ do
  it
    "MD-04: decodes MailConfig applicatively, enforces Production safety, and updates fingerprint & summary"
    $ do
      -- Development defaults
      case runEnvReader (configSourceFromList []) decodeCoreConfig of
        Left errs -> expectationFailure ("Expected valid dev config, got: " <> show errs)
        Right cfg -> do
          cfg.mail.mailDriver `shouldBe` MailCaptureDir "storage/mail-capture"
          cfg.mail.mailFromAddress `shouldBe` "noreply@example.test"
          cfg.mail.mailFromName `shouldBe` "Haskavel"
          cfg.mail.mailCaptureDir `shouldBe` "storage/mail-capture"

      -- Test defaults
      case runEnvReader
        (configSourceFromList [("APP_ENV", "test"), ("APP_NAME", "Editorial App")])
        decodeCoreConfig of
        Left errs -> expectationFailure ("Expected valid test config, got: " <> show errs)
        Right cfg -> do
          cfg.mail.mailDriver `shouldBe` MailLog
          cfg.mail.mailFromName `shouldBe` "Editorial App"

      -- Production rejects MAIL_DRIVER=capture and missing/placeholder MAIL_FROM_ADDRESS
      let unsafeProdSrc =
            configSourceFromList
              [ ("APP_ENV", "production")
              , ("APP_BASE_URL", "https://editorial.example.com")
              , ("DATABASE_URL", "postgresql://u:p@db.example.com:5432/prod")
              , ("SESSION_SECRET", "prod-unique-session-secret-key-with-plenty-of-entropy-1234567890")
              , ("MAIL_DRIVER", "capture")
              , ("MAIL_FROM_ADDRESS", "noreply@example.test")
              ]
      case runEnvReader unsafeProdSrc decodeCoreConfig of
        Right _ -> expectationFailure "Expected UnsafeProductionDefault for capture + placeholder from"
        Left errs -> do
          let pairs = [(e.errKey, e.errKind) | e <- errs]
          pairs `shouldSatisfy` (("MAIL_DRIVER", UnsafeProductionDefault) `elem`)
          pairs `shouldSatisfy` (("MAIL_FROM_ADDRESS", UnsafeProductionDefault) `elem`)

      -- Production rejects missing MAIL_FROM_ADDRESS
      let missingFromProdSrc =
            configSourceFromList
              [ ("APP_ENV", "production")
              , ("APP_BASE_URL", "https://editorial.example.com")
              , ("DATABASE_URL", "postgresql://u:p@db.example.com:5432/prod")
              , ("SESSION_SECRET", "prod-unique-session-secret-key-with-plenty-of-entropy-1234567890")
              ]
      case runEnvReader missingFromProdSrc decodeCoreConfig of
        Right _ -> expectationFailure "Expected UnsafeProductionDefault for missing MAIL_FROM_ADDRESS"
        Left errs ->
          [(e.errKey, e.errKind) | e <- errs]
            `shouldSatisfy` (("MAIL_FROM_ADDRESS", UnsafeProductionDefault) `elem`)

      -- Invalid env values (unknown driver, CRLF in from, traversal in capture dir) accumulate applicatively
      let invalidMailSrc =
            configSourceFromList
              [ ("MAIL_DRIVER", "unknown-driver")
              , ("MAIL_FROM_ADDRESS", "bad@example.test\r\nBcc: evil@example.test")
              , ("MAIL_FROM_NAME", "Bad\nName")
              , ("MAIL_CAPTURE_DIR", "../escape")
              ]
      case runEnvReader invalidMailSrc decodeCoreConfig of
        Right _ -> expectationFailure "Expected InvalidEnvValue errors"
        Left errs -> do
          let pairs = [(e.errKey, e.errKind) | e <- errs]
          pairs `shouldSatisfy` (("MAIL_DRIVER", InvalidEnvValue) `elem`)
          pairs `shouldSatisfy` (("MAIL_FROM_ADDRESS", InvalidEnvValue) `elem`)
          pairs `shouldSatisfy` (("MAIL_FROM_NAME", InvalidEnvValue) `elem`)
          pairs `shouldSatisfy` (("MAIL_CAPTURE_DIR", InvalidEnvValue) `elem`)

      -- Fingerprint changes when mail config changes and summary prints non-secret mail settings
      let validProdSrc =
            configSourceFromList
              [ ("APP_ENV", "production")
              , ("APP_BASE_URL", "https://editorial.example.com")
              , ("DATABASE_URL", "postgresql://u:p@db.example.com:5432/prod")
              , ("SESSION_SECRET", "prod-unique-session-secret-key-with-plenty-of-entropy-1234567890")
              , ("MAIL_FROM_ADDRESS", "hello@editorial.example.com")
              , ("MAIL_FROM_NAME", "Editorial Team")
              ]
      case runEnvReader validProdSrc decodeCoreConfig of
        Left errs -> expectationFailure ("Expected valid production mail config, got: " <> show errs)
        Right cfg -> do
          cfg.mail.mailDriver `shouldBe` MailLog
          let fp1 = computeConfigFingerprint cfg
              fpFrom =
                computeConfigFingerprint
                  cfg {mail = cfg.mail {mailFromAddress = "alerts@editorial.example.com"}}
              fpName =
                computeConfigFingerprint cfg {mail = cfg.mail {mailFromName = "Other Team"}}
              fpDir =
                computeConfigFingerprint cfg {mail = cfg.mail {mailCaptureDir = "storage/other-mail"}}
          fpFrom `shouldNotBe` fp1
          fpName `shouldNotBe` fp1
          fpDir `shouldNotBe` fp1
          let summary = renderRedactedSummary cfg
          summary `shouldSatisfy` T.isInfixOf "mailDriver:"
          summary `shouldSatisfy` T.isInfixOf "hello@editorial.example.com"
          summary `shouldSatisfy` T.isInfixOf "Editorial Team"

  it
    "MH-01 & MH-02: rejects CRLF, NUL, and malformed headers in mkMailAddress and validateMailMessage"
    $ do
      -- MH-01
      fmap unMailAddress (mkMailAddress "  alice@example.test ") `shouldBe` Right "alice@example.test"
      mkMailAddress "victim@example.test\r\nBcc: evil@example.test"
        `shouldSatisfy` \case Left (HeaderInjectionDetected _ _) -> True; _ -> False
      mkMailAddress "victim@example.test\nBcc: evil@example.test"
        `shouldSatisfy` \case Left (HeaderInjectionDetected _ _) -> True; _ -> False
      mkMailAddress "victim@example.test\0"
        `shouldSatisfy` \case Left (HeaderInjectionDetected _ _) -> True; _ -> False
      mkMailAddress "not-an-email" `shouldSatisfy` \case Left (InvalidMailAddress _) -> True; _ -> False
      mkMailAddress "   " `shouldSatisfy` \case Left (InvalidMailAddress _) -> True; _ -> False

      -- formatNamedAddress
      case mkMailAddress "noreply@example.test" of
        Left err -> expectationFailure (show err)
        Right addr -> do
          formatNamedAddress "Editorial \"Team\"" addr
            `shouldBe` Right "\"Editorial \\\"Team\\\"\" <noreply@example.test>"
          formatNamedAddress "Bad\r\nName" addr
            `shouldSatisfy` \case Left (HeaderInjectionDetected _ _) -> True; _ -> False

      -- MH-02
      validateMailMessage sampleMessage `shouldBe` Right sampleMessage
      validateMailMessage sampleMessage {mailTo = ["a@example.test\r\nBcc: b@example.test"]}
        `shouldSatisfy` \case Left (HeaderInjectionDetected "To" _) -> True; _ -> False
      validateMailMessage sampleMessage {mailFrom = Just "from@example.test\nX-Evil: 1"}
        `shouldSatisfy` \case Left (HeaderInjectionDetected "From" _) -> True; _ -> False
      validateMailMessage sampleMessage {mailSubject = "Hello\r\nBcc: evil@example.test"}
        `shouldSatisfy` \case Left (HeaderInjectionDetected "Subject" _) -> True; _ -> False
      validateMailMessage sampleMessage {mailIdempotencyKey = Just "key\0null"}
        `shouldSatisfy` \case Left (HeaderInjectionDetected "Idempotency-Key" _) -> True; _ -> False
      validateMailMessage sampleMessage {mailTo = []} `shouldBe` Left EmptyRecipientList
      validateMailMessage sampleMessage {mailSubject = "   "} `shouldBe` Left BlankMailSubject
      validateMailMessage sampleMessage {mailHtmlBody = LBS.empty} `shouldBe` Left (EmptyMailBody "html")
      validateMailMessage sampleMessage {mailTextBody = "  "} `shouldBe` Left (EmptyMailBody "text")

  it "MH-03 & MH-04: rejects header injection before file capture or SQL execution" $ do
    -- MH-03: fileCaptureMailer throws MailError without writing files or .tmp artifacts
    withSystemTempDirectory "lh-mail-mh03" $ \tmpDir -> do
      let captureDir = tmpDir </> "capture"
      logsVar <- newTVarIO ([] :: [LogEntry])
      let logger =
            Logger
              { minLogLevel = LogDebug
              , writeLog = \e -> atomically (modifyTVar' logsVar (<> [e]))
              }
      mailer <- fileCaptureMailer (mkFixedClock fixedTime) logger captureDir
      let poisoned = sampleMessage {mailSubject = "Hi\r\nBcc: evil@example.test"}
      res <- try @MailError (mailer.sendMail poisoned)
      res `shouldSatisfy` \case Left (HeaderInjectionDetected "Subject" _) -> True; _ -> False
      listCapturedMail captureDir >>= (`shouldBe` [])
      readTVarIO logsVar >>= (`shouldBe` [])

    -- MH-04: enqueueMailTx returns Left HeaderInjectionDetected without issuing SQL (even with no job_queue table)
    pool <-
      createConfiguredSqlitePool
        (mkSqliteDatabaseUrl ":memory:")
        PoolConfig {maxConnections = 1, idleSeconds = 30, stripeCount = Nothing}
        5000
    let poisoned = sampleMessage {mailTo = ["a@example.test\r\nBcc: evil@example.test"]}
    enqRes <- runTxPool pool (Right @() <$> enqueueMailTx poisoned)
    enqRes `shouldSatisfy` \case
      Right (Left (HeaderInjectionDetected "To" _)) -> True
      _ -> False

  it "MXSS-01..MXSS-04: escapes hostile XSS payloads in HTML and percent-encodes query tokens" $ do
    let cfg =
          defaultCoreConfig
            { appName = "Editorial Desk"
            , appBaseUrl = "https://editorial.example.com/"
            }
    ctx <- either (fail . show) pure (mkMailRenderContext cfg)
    let urlRender = mailUrlRenderer ctx (\TestVerifyRoute -> "/verify-email")
        xssName = "<script>alert(1)</script>" :: Text
        xssAttr = "\" onclick=\"alert(2)" :: Text
        xssStyle = "</style><img src=x onerror=alert(3)>" :: Text
        xssToken = "a&b=\"1\"<tag>" :: Text
        htmlBytes =
          renderHtmlMail
            [hamlet|
              <h1 title=#{xssAttr}>#{xssName}
              <p>#{xssStyle}
              <a href=@?{(TestVerifyRoute, [("token", xssToken), ("mode", "v1")])}>Confirm
            |]
            urlRender
        htmlTxt = TE.decodeUtf8Lenient (LBS.toStrict htmlBytes)
        textTxt =
          renderTextUrlMail
            [text|
              Hello #{xssName}

              Subtitle: #{xssStyle}
              Link: @?{(TestVerifyRoute, [("token", xssToken), ("mode", "v1")])}
            |]
            urlRender
    -- MXSS-01
    htmlTxt `shouldSatisfy` T.isInfixOf "&lt;script&gt;alert(1)&lt;/script&gt;"
    htmlTxt `shouldSatisfy` (not . T.isInfixOf "<script>alert(1)</script>")
    textTxt `shouldSatisfy` T.isInfixOf xssName
    -- MXSS-02
    htmlTxt `shouldSatisfy` T.isInfixOf "&quot; onclick=&quot;alert(2)"
    -- MXSS-03
    htmlTxt `shouldSatisfy` T.isInfixOf "&lt;/style&gt;&lt;img src=x onerror=alert(3)&gt;"
    htmlTxt `shouldSatisfy` (not . T.isInfixOf "<img src=x onerror=alert(3)>")
    -- MXSS-04
    htmlTxt
      `shouldSatisfy` T.isInfixOf
        "href=\"https://editorial.example.com/verify-email?token=a%26b%3D%221%22%3Ctag%3E&amp;mode=v1\""
    renderTextMail "\r\n  Line 1   \r\n\r\nLine 2\t \r\n" `shouldBe` "  Line 1\n\nLine 2"

  it
    "MC-01..MC-04: writes atomic capture artifacts deterministically and redacts sensitive log query params"
    $ do
      withSystemTempDirectory "lh-mail-mc" $ \tmpDir -> do
        let captureDir = tmpDir </> "mail-capture"
        logsVar <- newTVarIO ([] :: [LogEntry])
        let logger =
              Logger
                { minLogLevel = LogDebug
                , writeLog = \e -> atomically (modifyTVar' logsVar (<> [e]))
                }
        mailer <- fileCaptureMailer (mkFixedClock fixedTime) logger captureDir

        -- Send two messages back-to-back under fixed clock
        mailer.sendMail sampleMessage
        mailer.sendMail sampleMessage {mailSubject = "Reset password ?token=secret123&sig=xyz&keep=ok"}

        -- MC-01: matching .json, .html, .txt with zero .tmp files
        files <- listDirectory captureDir
        length files `shouldBe` 6
        filter (".tmp" `isSuffixOf`) files `shouldBe` []

        -- MC-02: deterministic sequence IDs sorted newest-first by listCapturedMail
        metas <- listCapturedMail captureDir
        length metas `shouldBe` 2
        map (.captureId) metas `shouldSatisfy` \case
          [secondId, firstId] ->
            "20261204T163000Z-000002-" `T.isPrefixOf` secondId
              && "20261204T163000Z-000001-" `T.isPrefixOf` firstId
          _ -> False

        -- MC-03: structured logs omit raw bodies and redact sensitive query params
        redactSensitiveQueryParams
          "https://app.example.com/verify?token=secret123&sig=xyz&keep=ok&RESET=abc#top"
          `shouldBe` "https://app.example.com/verify?token=<REDACTED>&sig=<REDACTED>&keep=ok&RESET=<REDACTED>#top"
        entries <- readTVarIO logsVar
        case entries of
          [firstEntry, secondEntry] -> do
            let firstFields = firstEntry.logFields
                secondFields = secondEntry.logFields
            Map.member "mailHtmlBody" firstFields `shouldBe` False
            Map.member "mailTextBody" firstFields `shouldBe` False
            Map.lookup "htmlBytes" firstFields `shouldSatisfy` (/= Nothing)
            Map.lookup "textBytes" firstFields `shouldSatisfy` (/= Nothing)
            Map.lookup "subject" secondFields
              `shouldBe` Just (String "Reset password ?token=<REDACTED>&sig=<REDACTED>&keep=ok")
          other -> expectationFailure ("Expected 2 log entries, got: " <> show (length other))

        -- MC-04: local capture .html and .txt preserve complete clickable links
        case reverse metas of
          (firstMeta : _) -> do
            htmlContent <- TE.decodeUtf8Lenient <$> BS.readFile (captureDir </> firstMeta.captureHtmlFile)
            txtContent <- TE.decodeUtf8Lenient <$> BS.readFile (captureDir </> firstMeta.captureTextFile)
            htmlContent `shouldSatisfy` T.isInfixOf "https://editorial.example.com/verify-email/secret-tok-1"
            txtContent
              `shouldSatisfy` T.isInfixOf
                "https://editorial.example.com/verify-email/secret-tok-1?token=secret123&sig=xyz"
          [] -> expectationFailure "Expected captured mail metadata"

  it
    "MD-01..MD-03: serves sandboxed /_dev/mail in Development, blocks traversal, and returns 404 in Production"
    $ do
      withSystemTempDirectory "lh-mail-dev-preview" $ \tmpDir -> do
        let captureDir = tmpDir </> "mail-capture"
        logsVar <- newTVarIO ([] :: [LogEntry])
        let logger =
              Logger
                { minLogLevel = LogInfo
                , writeLog = \e -> atomically (modifyTVar' logsVar (<> [e]))
                }
        mailer <- fileCaptureMailer (mkFixedClock fixedTime) logger captureDir
        mailer.sendMail sampleMessage {mailSubject = "Alert <script>xss()</script>"}

        [meta] <- listCapturedMail captureDir
        let cid = meta.captureId

        -- MD-03: mount helper returns Nothing for Test and Production; direct app returns 404
        isNothing (devMailPreviewMount Production captureDir) `shouldBe` True
        isNothing (devMailPreviewMount Test captureDir) `shouldBe` True
        rProdDirect <- sendRawGet (devMailPreviewApp Production captureDir) "/_dev/mail"
        simpleStatus rProdDirect `shouldBe` status404

        -- Mount in Development
        devMount <-
          case devMailPreviewMount Development captureDir of
            Just m -> pure m
            Nothing -> fail "Expected devMailPreviewMount Just in Development"
        let fallback404 _ respond = respond (Wai.responseLBS status404 [] "Not Found")
            app = mountSubApp [devMount] fallback404

        -- MD-01: index escapes subject, detail renders sandboxed iframe + pre text, /html sets sandbox CSP
        rIndex <- sendRawGet app "/_dev/mail"
        simpleStatus rIndex `shouldBe` status200
        let indexHtml = TE.decodeUtf8Lenient (LBS.toStrict (simpleBody rIndex))
        indexHtml `shouldSatisfy` T.isInfixOf "&lt;script&gt;xss()&lt;/script&gt;"
        indexHtml `shouldSatisfy` (not . T.isInfixOf "<script>xss()</script>")

        rDetail <- sendRawGet app ("/_dev/mail/" <> TE.encodeUtf8 cid)
        simpleStatus rDetail `shouldBe` status200
        let detailHtml = TE.decodeUtf8Lenient (LBS.toStrict (simpleBody rDetail))
        detailHtml `shouldSatisfy` T.isInfixOf "sandbox=\"\""
        detailHtml `shouldSatisfy` T.isInfixOf ("/_dev/mail/" <> cid <> "/html")
        detailHtml `shouldSatisfy` T.isInfixOf "<pre>"

        rHtml <- sendRawGet app ("/_dev/mail/" <> TE.encodeUtf8 cid <> "/html")
        simpleStatus rHtml `shouldBe` status200
        lookup "Content-Security-Policy" (simpleHeaders rHtml)
          `shouldSatisfy` maybe False ("sandbox" `BS.isInfixOf`)
        lookup "X-Content-Type-Options" (simpleHeaders rHtml) `shouldBe` Just "nosniff"

        rText <- sendRawGet app ("/_dev/mail/" <> TE.encodeUtf8 cid <> "/text")
        simpleStatus rText `shouldBe` status200
        TE.decodeUtf8Lenient (LBS.toStrict (simpleBody rText))
          `shouldSatisfy` T.isInfixOf "secret-tok-1"

        rJson <- sendRawGet app ("/_dev/mail/" <> TE.encodeUtf8 cid <> "/json")
        simpleStatus rJson `shouldBe` status200
        case eitherDecodeStrict' @CapturedMailMeta (LBS.toStrict (simpleBody rJson)) of
          Right decodedMeta -> decodedMeta.captureId `shouldBe` cid
          Left err -> expectationFailure ("Invalid /json capture payload: " <> err)

        -- MD-02: path traversal probes return 404
        rTrav1 <- sendRawGet app "/_dev/mail/../.env"
        simpleStatus rTrav1 `shouldBe` status404
        rTrav2 <- sendRawGet app "/_dev/mail/foo%2Fbar/html"
        simpleStatus rTrav2 `shouldBe` status404
        rTrav3 <- sendRawGet app "/_dev/mail/..%2Fsecret/text"
        simpleStatus rTrav3 `shouldBe` status404

  it "decodes versioned MailSendJobV1 envelopes and rejects bad versions or header injection" $ do
    let validVal =
          object
            [ "jobType" .= ("mail.send" :: Text)
            , "payloadVersion" .= (1 :: Int)
            , "idempotencyKey" .= Just ("mail:1" :: Text)
            , "mailTo" .= (["alice@example.test"] :: [Text])
            , "mailFrom" .= Just ("noreply@example.test" :: Text)
            , "mailSubject" .= ("Hello" :: Text)
            , "mailHtmlBodyUtf8" .= ("<p>Hello</p>" :: Text)
            , "mailTextBody" .= ("Hello" :: Text)
            ]
    decodeMailSendJob validVal `shouldSatisfy` \case Right _ -> True; Left _ -> False

    let badVersion =
          object
            [ "jobType" .= ("mail.send" :: Text)
            , "payloadVersion" .= (2 :: Int)
            , "mailTo" .= (["alice@example.test"] :: [Text])
            , "mailSubject" .= ("Hello" :: Text)
            , "mailHtmlBodyUtf8" .= ("<p>Hello</p>" :: Text)
            , "mailTextBody" .= ("Hello" :: Text)
            ]
    decodeMailSendJob badVersion `shouldSatisfy` \case Left (MailEnvelopeDecodeError _) -> True; _ -> False

    let injected =
          object
            [ "jobType" .= ("mail.send" :: Text)
            , "payloadVersion" .= (1 :: Int)
            , "mailTo" .= (["alice@example.test"] :: [Text])
            , "mailSubject" .= ("Hello\r\nBcc: evil@example.test" :: Text)
            , "mailHtmlBodyUtf8" .= ("<p>Hello</p>" :: Text)
            , "mailTextBody" .= ("Hello" :: Text)
            ]
    decodeMailSendJob injected `shouldSatisfy` \case Left (HeaderInjectionDetected "Subject" _) -> True; _ -> False
    let _ = encode validVal
    pure ()

  it
    "DRV-U01 & DRV-U02: decodes MAIL_DRIVER=smtp across all modes, updates fingerprint, and throws MailExternalDriverNotWired"
    $ do
      -- DRV-U01: Development, Test, and Production all accept MAIL_DRIVER=smtp -> MailExternal "smtp"
      case runEnvReader
        (configSourceFromList [("APP_ENV", "development"), ("MAIL_DRIVER", "smtp")])
        decodeCoreConfig of
        Left errs -> expectationFailure ("Expected valid dev smtp config, got: " <> show errs)
        Right cfg -> cfg.mail.mailDriver `shouldBe` MailExternal "smtp"

      case runEnvReader (configSourceFromList [("APP_ENV", "test"), ("MAIL_DRIVER", "smtp")]) decodeCoreConfig of
        Left errs -> expectationFailure ("Expected valid test smtp config, got: " <> show errs)
        Right cfg -> cfg.mail.mailDriver `shouldBe` MailExternal "smtp"

      let prodBase =
            [ ("APP_ENV", "production")
            , ("APP_BASE_URL", "https://editorial.example.com")
            , ("DATABASE_URL", "postgresql://u:p@db.example.com:5432/prod")
            , ("SESSION_SECRET", "prod-unique-session-secret-key-with-plenty-of-entropy-1234567890")
            , ("MAIL_FROM_ADDRESS", "hello@editorial.example.com")
            ]
      cfgLog <-
        either (fail . show) pure $
          runEnvReader (configSourceFromList (prodBase <> [("MAIL_DRIVER", "log")])) decodeCoreConfig
      cfgSmtp <-
        either (fail . show) pure $
          runEnvReader (configSourceFromList (prodBase <> [("MAIL_DRIVER", "smtp")])) decodeCoreConfig
      cfgSmtp.mail.mailDriver `shouldBe` MailExternal "smtp"
      computeConfigFingerprint cfgSmtp `shouldNotBe` computeConfigFingerprint cfgLog

      -- DRV-U02: mailerFromConfig throws MailExternalDriverNotWired "smtp"
      res <- try @MailError (mailerFromConfig cfgSmtp.mail (mkFixedClock fixedTime) noopLogger)
      fmap (const ()) res `shouldBe` Left (MailExternalDriverNotWired "smtp")

      -- F-007: validateMailMessage returns trimmed recipient and From addresses
      let paddedMsg =
            sampleMessage
              { mailTo = ["  alice@example.test  "]
              , mailFrom = Just "  Editorial <hello@example.test>  "
              }
      validated <- either (fail . show) pure (validateMailMessage paddedMsg)
      validated.mailTo `shouldBe` ["alice@example.test"]
      validated.mailFrom `shouldBe` Just "Editorial <hello@example.test>"
