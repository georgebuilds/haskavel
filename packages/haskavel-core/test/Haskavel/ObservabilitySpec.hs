module Haskavel.ObservabilitySpec (spec) where

import Control.Concurrent (newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Concurrent.Async (AsyncCancelled (..), async, cancel, waitCatch)
import Control.Concurrent.STM (atomically, modifyTVar', newTVarIO, readTVarIO)
import Control.Exception (ErrorCall (..), fromException, throwIO, try)
import Data.Aeson (Value (..), eitherDecode)
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as LBS
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime)
import Data.Word (Word64)
import Haskavel.Config (
  AppEnvMode (..),
  ConfigError (..),
  ConfigErrorKind (..),
  CoreConfig (..),
  ObservabilityConfig (..),
  computeConfigFingerprint,
  configSourceFromList,
  decodeCoreConfig,
  defaultCoreConfig,
  defaultObservabilityConfig,
  renderRedactedSummary,
  runEnvReader,
  slugifyServiceName,
 )
import Haskavel.Core.Lifecycle (
  currentInFlightCount,
  isHealthProbeRequest,
  isShuttingDown,
  markDraining,
  newShutdownHandle,
  trackInFlightMiddleware,
  trackInFlightMiddlewareWithBypass,
 )
import Haskavel.Observability (
  ActiveSpan (..),
  ErrorReferenceId (..),
  MetricSample (..),
  MetricValue (..),
  MetricsSink (..),
  RequestObservabilityRuntime (..),
  SpanContext (..),
  SpanKind (..),
  SpanStatus (..),
  Tracer (..),
  defaultErrorPageRenderer,
  formatTraceparent,
  inMemoryMetrics,
  mkErrorReferenceId,
  mkMetricName,
  newChildSpanContext,
  newRootSpanContext,
  noopMetrics,
  noopSpanContext,
  noopTracer,
  parseTraceparent,
  runWithSpan,
  sanitizeOrMintRequestId,
  sanitizeRequestId,
  scrubSecretsText,
  structuredLogTracer,
  structuredLogTracerWithAudit,
  unMetricName,
  withRequestObservabilityMiddleware,
 )
import Haskavel.Services (
  Clock (..),
  LogCorrelation (..),
  LogEntry (..),
  LogLevel (..),
  Logger (..),
  emptyLogCorrelation,
  encodeLogEntryJson,
  logError,
  logInfo,
  logWarn,
  logWithClock,
  logWithCorrelation,
 )
import Haskavel.Web.Security (defaultSecretAuditConfig)
import Network.HTTP.Types (methodGet, methodHead, methodPost, status200, status503)
import Network.Wai qualified as Wai
import Network.Wai.Test (
  SResponse (..),
  defaultRequest,
  request,
  runSession,
  setPath,
 )
import Test.Hspec (
  Spec,
  describe,
  expectationFailure,
  it,
  shouldBe,
  shouldNotBe,
  shouldSatisfy,
 )

fixedTime :: UTCTime
fixedTime = UTCTime (fromGregorian 2026 12 5) (secondsToDiffTime 600)

validProdBase :: [(Text, Text)]
validProdBase =
  [ ("APP_ENV", "production")
  , ("APP_BASE_URL", "https://prod.example.com")
  , ("DATABASE_URL", "postgresql://prod_u:ProdSecretPass99@db.example.com:5432/app_prod")
  , ("SESSION_SECRET", "prod-unique-session-secret-key-with-plenty-of-entropy-1234567890")
  , ("MAIL_FROM_ADDRESS", "noreply@prod.example.com")
  ]

isLowerHexText :: Text -> Bool
isLowerHexText = T.all (\c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f'))

spec :: Spec
spec = describe "Haskavel.Observability (OB-01..OB-04, OB-06, OB-10, OB-13)" $ do
  it
    "OB-01: decodes ObservabilityConfig applicatively, updates fingerprint & summary, and guards Prod"
    $ do
      slugifyServiceName "Haskavel" `shouldBe` "haskavel"
      slugifyServiceName "Haskavel Web App" `shouldBe` "haskavel-web-app"
      slugifyServiceName "  My App 2.0!  " `shouldBe` "my-app-2.0"

      -- Development defaults
      case runEnvReader (configSourceFromList [("APP_NAME", "Haskavel Studio")]) decodeCoreConfig of
        Left errs -> expectationFailure ("Expected dev config to decode: " <> show errs)
        Right devCfg -> do
          devCfg.observability.obsServiceName `shouldBe` "haskavel-studio"
          devCfg.observability.obsRequestLogs `shouldBe` True
          devCfg.observability.obsTracingEnabled `shouldBe` True
          devCfg.observability.obsReadinessTimeoutMs `shouldBe` 1500
          devCfg.observability.obsExposeDebugErrors `shouldBe` True

      -- Production defaults disable debug errors
      case runEnvReader (configSourceFromList validProdBase) decodeCoreConfig of
        Left errs -> expectationFailure ("Expected prod config to decode: " <> show errs)
        Right prodCfg -> do
          prodCfg.observability.obsExposeDebugErrors `shouldBe` False
          prodCfg.observability.obsReadinessTimeoutMs `shouldBe` 1500
          let summary = renderRedactedSummary prodCfg
          summary `shouldSatisfy` T.isInfixOf "obsServiceName:"
          summary `shouldSatisfy` T.isInfixOf "obsReadyTimeout: 1500ms"
          summary `shouldSatisfy` T.isInfixOf "obsDebugErrors:  False"

          -- Every ObservabilityConfig field affects computeConfigFingerprint
          let fpBase = computeConfigFingerprint prodCfg
              fpSvc =
                computeConfigFingerprint
                  prodCfg {observability = prodCfg.observability {obsServiceName = "other-svc"}}
              fpLogs = computeConfigFingerprint prodCfg {observability = prodCfg.observability {obsRequestLogs = False}}
              fpTrace =
                computeConfigFingerprint prodCfg {observability = prodCfg.observability {obsTracingEnabled = False}}
              fpTimeout =
                computeConfigFingerprint
                  prodCfg {observability = prodCfg.observability {obsReadinessTimeoutMs = 2500}}
              fpDebug =
                computeConfigFingerprint
                  prodCfg {observability = prodCfg.observability {obsExposeDebugErrors = True}}
          fpSvc `shouldNotBe` fpBase
          fpLogs `shouldNotBe` fpBase
          fpTrace `shouldNotBe` fpBase
          fpTimeout `shouldNotBe` fpBase
          fpDebug `shouldNotBe` fpBase

      -- Production rejects OBS_EXPOSE_DEBUG_ERRORS=true with UnsafeProductionDefault
      let badProd =
            ("OBS_EXPOSE_DEBUG_ERRORS", "true")
              : ("OBS_READINESS_TIMEOUT_MS", "50")
              : ("OBS_SERVICE_NAME", "Bad Uppercase\r\n")
              : validProdBase
      case runEnvReader (configSourceFromList badProd) decodeCoreConfig of
        Right _ -> expectationFailure "Expected applicative ObservabilityConfig errors in Production"
        Left errs -> do
          let pairs = [(e.errKey, e.errKind) | e <- errs]
          pairs `shouldSatisfy` (("OBS_EXPOSE_DEBUG_ERRORS", UnsafeProductionDefault) `elem`)
          pairs `shouldSatisfy` (("OBS_READINESS_TIMEOUT_MS", InvalidEnvValue) `elem`)
          pairs `shouldSatisfy` (("OBS_SERVICE_NAME", InvalidEnvValue) `elem`)

      -- Upper bound check for OBS_READINESS_TIMEOUT_MS (> 30000)
      case runEnvReader (configSourceFromList [("OBS_READINESS_TIMEOUT_MS", "30001")]) decodeCoreConfig of
        Right _ -> expectationFailure "Expected InvalidEnvValue for OBS_READINESS_TIMEOUT_MS > 30000"
        Left errs ->
          [(e.errKey, e.errKind) | e <- errs]
            `shouldSatisfy` (("OBS_READINESS_TIMEOUT_MS", InvalidEnvValue) `elem`)

  it
    "OB-02: logWithCorrelation and encodeLogEntryJson emit all 7 canonical keys while keeping Stage 1 helpers compatible"
    $ do
      capturedVar <- newTVarIO ([] :: [LogEntry])
      let clk = Clock {nowUtc = pure fixedTime, monotonicNsec = pure 42}
          logger =
            Logger
              { minLogLevel = LogDebug
              , writeLog = \entry -> atomically (modifyTVar' capturedVar (<> [entry]))
              }
          corr =
            LogCorrelation
              { corrRequestId = Just "req_corr_02"
              , corrJobId = Just "42"
              , corrTraceId = Just "4bf92f3577b34da6a3ce929d0e0e4736"
              , corrSpanId = Just "00f067aa0ba902b7"
              }
      logWithCorrelation clk logger LogInfo corr "job.completed" (Map.singleton "queue" (String "mail"))
      logWithClock clk logger LogWarn (Just "req_legacy") "legacy.clock" Map.empty
      logInfo logger Nothing "legacy.info"
      logWarn logger Nothing "legacy.warn"
      logError logger Nothing "legacy.error"

      entries <- readTVarIO capturedVar
      length entries `shouldBe` 5
      case entries of
        (e0 : e1 : _) -> do
          e0.logRequestId `shouldBe` Just "req_corr_02"
          e0.logJobId `shouldBe` Just "42"
          e0.logTraceId `shouldBe` Just "4bf92f3577b34da6a3ce929d0e0e4736"
          Map.lookup "spanId" e0.logFields `shouldBe` Just (String "00f067aa0ba902b7")
          -- Verify canonical 7-key JSON schema emitted by stderrJsonLogger
          case eitherDecode @Value (encodeLogEntryJson e0) of
            Right (Object obj) -> do
              KM.size obj `shouldBe` 7
              KM.lookup "level" obj `shouldBe` Just (String "info")
              KM.lookup "message" obj `shouldBe` Just (String "job.completed")
              KM.lookup "requestId" obj `shouldBe` Just (String "req_corr_02")
              KM.lookup "jobId" obj `shouldBe` Just (String "42")
              KM.lookup "traceId" obj `shouldBe` Just (String "4bf92f3577b34da6a3ce929d0e0e4736")
              KM.member "timestamp" obj `shouldBe` True
              KM.member "fields" obj `shouldBe` True
            other -> expectationFailure ("Unexpected encoded log JSON: " <> show other)

          -- Legacy logWithClock defaults jobId and traceId to Nothing (serialized as null)
          e1.logRequestId `shouldBe` Just "req_legacy"
          e1.logJobId `shouldBe` Nothing
          e1.logTraceId `shouldBe` Nothing
          case eitherDecode @Value (encodeLogEntryJson e1) of
            Right (Object obj) -> do
              KM.size obj `shouldBe` 7
              KM.lookup "jobId" obj `shouldBe` Just Null
              KM.lookup "traceId" obj `shouldBe` Just Null
            other -> expectationFailure ("Unexpected legacy encoded log JSON: " <> show other)
        _ -> expectationFailure "Expected at least two captured log entries"
      emptyLogCorrelation `shouldBe` LogCorrelation Nothing Nothing Nothing Nothing

  it "OB-03: parses and formats W3C traceparent strictly and derives child spans" $ do
    let validSampled = "00-4bf92f3577b34da6a3ce929d0e0e4736-00f067aa0ba902b7-01"
        validUnsampled = "00-4bf92f3577b34da6a3ce929d0e0e4736-00f067aa0ba902b7-00"
    case parseTraceparent validSampled of
      Nothing -> expectationFailure "Expected valid sampled traceparent to parse"
      Just ctx -> do
        ctx
          `shouldBe` SpanContext
            { traceId = "4bf92f3577b34da6a3ce929d0e0e4736"
            , spanId = "00f067aa0ba902b7"
            , parentSpanId = Nothing
            , sampled = True
            }
        formatTraceparent ctx `shouldBe` validSampled
        child <- newChildSpanContext ctx
        child.traceId `shouldBe` ctx.traceId
        child.parentSpanId `shouldBe` Just ctx.spanId
        child.spanId `shouldNotBe` ctx.spanId
        child.sampled `shouldBe` True
        T.length child.spanId `shouldBe` 16
        child.spanId `shouldSatisfy` isLowerHexText

    fmap (.sampled) (parseTraceparent validUnsampled) `shouldBe` Just False

    root <- newRootSpanContext True
    T.length root.traceId `shouldBe` 32
    T.length root.spanId `shouldBe` 16
    root.traceId `shouldSatisfy` isLowerHexText
    root.spanId `shouldSatisfy` isLowerHexText
    root.parentSpanId `shouldBe` Nothing
    parseTraceparent (formatTraceparent root) `shouldBe` Just root

    -- Negative cases: all-zero IDs, version ff/01, uppercase, wrong lengths, CRLF injection
    parseTraceparent "00-00000000000000000000000000000000-00f067aa0ba902b7-01" `shouldBe` Nothing
    parseTraceparent "00-4bf92f3577b34da6a3ce929d0e0e4736-0000000000000000-01" `shouldBe` Nothing
    parseTraceparent "ff-4bf92f3577b34da6a3ce929d0e0e4736-00f067aa0ba902b7-01" `shouldBe` Nothing
    parseTraceparent "01-4bf92f3577b34da6a3ce929d0e0e4736-00f067aa0ba902b7-01" `shouldBe` Nothing
    parseTraceparent "00-4BF92F3577B34DA6A3CE929D0E0E4736-00f067aa0ba902b7-01" `shouldBe` Nothing
    parseTraceparent "00-4bf92f3577b34da6a3ce929d0e0e4736-00f067aa0ba902b7-01\r\nX-Evil: 1"
      `shouldBe` Nothing
    parseTraceparent "00-4bf92f3577b34da6a3ce929d0e0e4736-00f067aa0ba902b7-01-extra" `shouldBe` Nothing
    parseTraceparent " 00-4bf92f3577b34da6a3ce929d0e0e4736-00f067aa0ba902b7-01 " `shouldBe` Nothing

  it "OB-04: sanitizes X-Request-Id and replaces injected or oversized values with CSPRNG 32-hex IDs" $ do
    sanitizeRequestId "req_abc-123.4:z" `shouldBe` Just "req_abc-123.4:z"
    sanitizeRequestId "  req_trimmed-1  " `shouldBe` Just "req_trimmed-1"
    sanitizeRequestId "" `shouldBe` Nothing
    sanitizeRequestId "   " `shouldBe` Nothing
    sanitizeRequestId "bad\r\nX-Injected: 1" `shouldBe` Nothing
    sanitizeRequestId "bad\0nul" `shouldBe` Nothing
    sanitizeRequestId "has space" `shouldBe` Nothing
    sanitizeRequestId "has\"quote" `shouldBe` Nothing
    sanitizeRequestId (BS8.replicate 129 'a') `shouldBe` Nothing
    sanitizeRequestId (BS8.replicate 128 'a') `shouldBe` Just (T.replicate 128 "a")

    let injectedReq =
          defaultRequest
            { Wai.requestHeaders = [("X-Request-Id", "bad\r\nX-Injected: 1")]
            }
    minted <- sanitizeOrMintRequestId injectedReq
    T.length minted `shouldBe` 32
    minted `shouldSatisfy` isLowerHexText
    minted `shouldSatisfy` (not . T.isInfixOf "X-Injected")

    -- ErrorReferenceId format check: err_<16 lower hex>
    errRef <- mkErrorReferenceId
    T.isPrefixOf "err_" errRef.unErrorReferenceId `shouldBe` True
    let hexPart = T.drop 4 errRef.unErrorReferenceId
    T.length hexPart `shouldBe` 16
    hexPart `shouldSatisfy` isLowerHexText

  it "OB-06: supports noopTracer, structuredLogTracer, noopMetrics, and bounded inMemoryMetrics" $ do
    logsVar <- newTVarIO ([] :: [LogEntry])
    monoRef <- newIORef (1_000_000 :: Word64)
    let clk =
          Clock
            { nowUtc = pure fixedTime
            , monotonicNsec = do
                cur <- readIORef monoRef
                writeIORef monoRef (cur + 5_000_000)
                pure cur
            }
        logger =
          Logger
            { minLogLevel = LogDebug
            , writeLog = \entry -> atomically (modifyTVar' logsVar (<> [entry]))
            }

    -- noopTracer returns deterministic noopSpanContext without emitting logs
    nCtx <- runWithSpan noopTracer SpanInternal "noop.op" Nothing Map.empty pure
    nCtx `shouldBe` noopSpanContext
    T.length nCtx.traceId `shouldBe` 32
    readTVarIO logsVar >>= (`shouldBe` [])

    -- structuredLogTracer disabled emits 0 logs
    let disabledTracer = structuredLogTracer clk logger False
    _ <- runWithSpan disabledTracer SpanInternal "disabled.op" Nothing Map.empty pure
    readTVarIO logsVar >>= (`shouldBe` [])

    -- structuredLogTracer enabled emits obs.span.completed with traceId, spanId, durationMs
    let enabledTracer = structuredLogTracer clk logger True
    rootCtx <- newRootSpanContext True
    res <-
      runWithSpan
        enabledTracer
        SpanWorker
        "job.demo"
        (Just rootCtx)
        (Map.singleton "requestId" (String "req_span"))
        $ \sc ->
          pure sc
    res.traceId `shouldBe` rootCtx.traceId
    res.parentSpanId `shouldBe` Just rootCtx.spanId
    entries1 <- readTVarIO logsVar
    length entries1 `shouldBe` 1
    case entries1 of
      [e] -> do
        e.logMessage `shouldBe` "obs.span.completed"
        e.logRequestId `shouldBe` Just "req_span"
        e.logTraceId `shouldBe` Just rootCtx.traceId
        Map.lookup "spanKind" e.logFields `shouldBe` Just (String "worker")
        Map.lookup "status" e.logFields `shouldBe` Just (String "ok")
      other -> expectationFailure ("Expected 1 span log, got: " <> show other)

    -- Synchronous exception inside structuredLogTracer records SpanError and rethrows
    syncFail <-
      try @ErrorCall $
        runWithSpan enabledTracer SpanInternal "failing.op" Nothing Map.empty $ \_ ->
          (throwIO (ErrorCall "boom-sync") :: IO ())
    syncFail `shouldSatisfy` either (const True) (const False)
    entries2 <- readTVarIO logsVar
    length entries2 `shouldBe` 2
    case reverse entries2 of
      (errEntry : _) -> do
        errEntry.logLevel `shouldBe` LogWarn
        Map.lookup "status" errEntry.logFields `shouldBe` Just (String "error")
      [] -> expectationFailure "Expected SpanError log entry"

    -- Explicit startSpan/endSpan is idempotent on double endSpan
    active <- enabledTracer.startSpan SpanScheduler "sched.tick" Nothing Map.empty
    active.endSpan SpanOk
    active.endSpan SpanOk
    entries3 <- readTVarIO logsVar
    length entries3 `shouldBe` 3

    -- MetricsSink: mkMetricName, noopMetrics, bounded inMemoryMetrics ring buffer
    mkMetricName "http.requests.total" `shouldSatisfy` either (const False) (const True)
    mkMetricName "Bad Upper" `shouldSatisfy` either (const True) (const False)
    mkMetricName "" `shouldSatisfy` either (const True) (const False)
    metricKey <- either (fail . T.unpack) pure (mkMetricName "demo.counter")
    noopMetrics.recordMetric metricKey Map.empty (MetricCounter 1)

    (memSink, readSamples, clearSamples) <- inMemoryMetrics clk 3
    mapM_ (\n -> memSink.recordMetric metricKey Map.empty (MetricCounter n)) [1 .. 5]
    samples <- readSamples
    length samples `shouldBe` 3
    map (.metricValue) samples `shouldBe` [MetricCounter 3, MetricCounter 4, MetricCounter 5]
    map (unMetricName . (.metricName)) samples
      `shouldBe` ["demo.counter", "demo.counter", "demo.counter"]
    clearSamples
    readSamples >>= (`shouldBe` [])

    -- scrubSecretsText scrubs configured canaries
    let auditCfg = defaultSecretAuditConfig defaultCoreConfig
        scrubbed =
          scrubSecretsText auditCfg "Error using haskavel-dev-only-session-secret-0123456789abcdef in query"
    scrubbed `shouldSatisfy` T.isInfixOf "<REDACTED>"
    scrubbed `shouldSatisfy` (not . T.isInfixOf "haskavel-dev-only-session-secret-0123456789abcdef")

  it
    "OB-10: propagates AsyncCancelled untouched through Tracer.withSpan and withRequestObservabilityMiddleware"
    $ do
      logsVar <- newTVarIO ([] :: [LogEntry])
      let clk = Clock {nowUtc = pure fixedTime, monotonicNsec = pure 100}
          logger =
            Logger
              { minLogLevel = LogDebug
              , writeLog = \entry -> atomically (modifyTVar' logsVar (<> [entry]))
              }
          tracer = structuredLogTracer clk logger True
          rt =
            RequestObservabilityRuntime
              { obsAppEnv = Production
              , obsConfig = defaultObservabilityConfig Production "Haskavel"
              , obsClock = clk
              , obsLogger = logger
              , obsTracer = tracer
              , obsMetrics = noopMetrics
              , obsSecretAudit = defaultSecretAuditConfig defaultCoreConfig
              , obsErrorRenderer = defaultErrorPageRenderer "Haskavel"
              }

      -- Direct AsyncCancelled inside Tracer.withSpan propagates untouched
      spanCancelRes <-
        try @AsyncCancelled $
          runWithSpan
            tracer
            SpanInternal
            "cancel.span"
            Nothing
            Map.empty
            (\_ -> throwIO AsyncCancelled :: IO ())
      spanCancelRes `shouldSatisfy` either (const True) (const False)

      -- External async cancel of a running request inside withRequestObservabilityMiddleware
      entered <- newEmptyMVar
      let blockingApp :: Wai.Application
          blockingApp _req _respond = do
            putMVar entered ()
            threadDelay 10_000_000
            error "unreachable"
          wrapped = withRequestObservabilityMiddleware rt blockingApp
      worker <- async (runSession (request (setPath defaultRequest "/slow-cancel")) wrapped)
      takeMVar entered
      cancel worker
      outcome <- waitCatch worker
      case outcome of
        Right resp -> expectationFailure ("Expected AsyncCancelled, got HTTP response: " <> show (simpleStatus resp))
        Left ex ->
          case fromException @AsyncCancelled ex of
            Just _ -> pure ()
            Nothing -> expectationFailure ("Expected AsyncCancelled, got: " <> show ex)
      logs <- readTVarIO logsVar
      any (\e -> e.logMessage == "http.request.unhandled_exception") logs `shouldBe` False

  it
    "OB-13 (unit): trackInFlightMiddlewareWithBypass allows GET/HEAD /healthz and /readyz during drain"
    $ do
      isHealthProbeRequest ((setPath defaultRequest "/healthz") {Wai.requestMethod = methodGet})
        `shouldBe` True
      isHealthProbeRequest ((setPath defaultRequest "/healthz") {Wai.requestMethod = methodHead})
        `shouldBe` True
      isHealthProbeRequest ((setPath defaultRequest "/readyz") {Wai.requestMethod = methodGet})
        `shouldBe` True
      isHealthProbeRequest ((setPath defaultRequest "/readyz") {Wai.requestMethod = methodHead})
        `shouldBe` True
      isHealthProbeRequest ((setPath defaultRequest "/readyz") {Wai.requestMethod = methodPost})
        `shouldBe` False
      isHealthProbeRequest ((setPath defaultRequest "/posts") {Wai.requestMethod = methodGet})
        `shouldBe` False

      handle <- newShutdownHandle
      let innerApp :: Wai.Application
          innerApp req respond =
            case Wai.pathInfo req of
              ["healthz"] -> respond (Wai.responseLBS status200 [] "alive")
              ["readyz"] -> do
                draining <- isShuttingDown handle
                if draining
                  then respond (Wai.responseLBS status503 [] "{\"status\":\"draining\"}")
                  else respond (Wai.responseLBS status200 [] "{\"status\":\"ready\"}")
              _ -> respond (Wai.responseLBS status200 [] "app")
          bypassApp = trackInFlightMiddlewareWithBypass isHealthProbeRequest handle innerApp
          legacyApp = trackInFlightMiddleware handle innerApp

      markDraining handle
      isShuttingDown handle >>= (`shouldBe` True)

      -- Probes pass through bypassApp without incrementing inFlightVar
      hzResp <- runSession (request (setPath defaultRequest "/healthz")) bypassApp
      simpleStatus hzResp `shouldBe` status200
      rzResp <- runSession (request (setPath defaultRequest "/readyz")) bypassApp
      simpleStatus rzResp `shouldBe` status503
      simpleBody rzResp `shouldSatisfy` (\b -> BS.isInfixOf "draining" (LBS.toStrict b))

      -- Ordinary traffic receives generic shutdown 503
      appResp <- runSession (request (setPath defaultRequest "/posts")) bypassApp
      simpleStatus appResp `shouldBe` status503
      simpleBody appResp `shouldSatisfy` (\b -> BS.isInfixOf "Server is shutting down" (LBS.toStrict b))
      currentInFlightCount handle >>= (`shouldBe` 0)

      -- Legacy trackInFlightMiddleware still blocks /healthz after shutdown (Stage 1 backward compat)
      legacyHz <- runSession (request (setPath defaultRequest "/healthz")) legacyApp
      simpleStatus legacyHz `shouldBe` status503

  it "scrubs configured secrets from SpanError messages in structuredLogTracerWithAudit" $ do
    capturedVar <- newTVarIO ([] :: [LogEntry])
    let clk = Clock {nowUtc = pure fixedTime, monotonicNsec = pure 42}
        logger =
          Logger
            { minLogLevel = LogDebug
            , writeLog = \entry -> atomically (modifyTVar' capturedVar (<> [entry]))
            }
        secret :: Text
        secret = "ProdSecretPass99"
    cfg <-
      either (fail . show) pure (runEnvReader (configSourceFromList validProdBase) decodeCoreConfig)
    let tracer = structuredLogTracerWithAudit clk logger True (defaultSecretAuditConfig cfg)
    res <-
      try @ErrorCall $
        runWithSpan tracer SpanInternal "db.connect" Nothing Map.empty $
          \_ ->
            throwIO
              (ErrorCall ("connect failed for postgresql://app:" <> T.unpack secret <> "@db.internal:5432/app"))
    case res of
      Left _ -> pure ()
      Right () -> expectationFailure "Expected ErrorCall to propagate from runWithSpan"
    entries <- readTVarIO capturedVar
    length entries `shouldBe` 1
    case entries of
      [entry] -> do
        let rendered = T.pack (show entry.logFields)
        rendered `shouldSatisfy` (not . T.isInfixOf secret)
        rendered `shouldSatisfy` T.isInfixOf "<REDACTED>"
      other -> expectationFailure ("Expected one span log entry, got: " <> show other)
