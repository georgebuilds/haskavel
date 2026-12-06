module Feature.ObservabilitySpec (spec) where

import Application (
  buildWaiApplication,
  healthRoutesMeta,
  mkStarterWaiApp,
  starterErrorPageRenderer,
  starterJobRegistry,
 )
import Control.Concurrent (threadDelay)
import Control.Exception (ErrorCall (..), throwIO)
import Control.Monad (replicateM_)
import Data.Aeson (Value (..), eitherDecode)
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Pool (Pool, defaultPoolConfig, newPool)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Database.Persist.Sql (SqlBackend)
import Domain.Posts (PostId (..))
import Haskavel.Auth.Policy (assertAllRoutesDeclareAccess)
import Haskavel.Config (
  AppEnvMode (..),
  CoreConfig (..),
  ObservabilityConfig (..),
  RateLimitConfig (..),
  defaultObservabilityConfig,
 )
import Haskavel.Core.App (AppEnv (..), RequestContext (..), mkLazyRequestContext)
import Haskavel.Core.Lifecycle (
  currentInFlightCount,
  isHealthProbeRequest,
  markDraining,
  raceWithDeadline,
  trackInFlightMiddlewareWithBypass,
 )
import Haskavel.Data.Tx (runTxPool)
import Haskavel.Jobs (
  EnqueueOptions (..),
  JobId (..),
  WorkerRunSummary (..),
  defaultEnqueueOptions,
  enqueueJobTx,
 )
import Haskavel.Observability (
  MetricSample (..),
  RequestObservabilityRuntime (..),
  SpanContext (..),
  SpanKind (..),
  checkDatabaseReadiness,
  parseTraceparent,
  readyzWaiAppWithProbe,
  withRequestObservabilityMiddleware,
 )
import Haskavel.Routing (mountWai)
import Haskavel.Services (LogEntry (..), LogLevel (..))
import Haskavel.Test (
  SqliteTestConfig (..),
  SqliteTestTarget (..),
  TestDbEnv (..),
  TestHandles (..),
  advanceFakeClock,
  assertJobCorrelationId,
  assertLogCorrelated,
  assertMetricRecorded,
  assertNoErrorSpans,
  assertNoSecretsInLogs,
  assertQueryCount,
  assertSpanRecorded,
  capturingMetricsCapability,
  capturingTracerCapability,
  clearCapturedLogs,
  defaultSqliteTestConfig,
  defaultTestDbConfig,
  mkTestAppEnv,
  newCapturingMetrics,
  newCapturingTracer,
  readCapturedLogs,
  runWorkerOnceForTest,
  withIsolatedDbTest,
  withSqliteTestDb,
 )
import Haskavel.Web.Security (SecretAuditConfig (..), defaultSecretAuditConfig)
import Http.Controllers.Posts (defaultStarterViewRuntime)
import Jobs.NotifyPostPublished (NotifyPostPublishedPayload (..), notifyPostPublishedJob)
import Network.HTTP.Types (
  Header,
  hAuthorization,
  hContentType,
  hCookie,
  methodGet,
  methodHead,
  status200,
  status500,
  status503,
 )
import Network.Wai qualified as Wai
import Network.Wai.Test (
  SRequest (..),
  SResponse (..),
  defaultRequest,
  runSession,
  setPath,
  srequest,
 )
import Routes.Api (apiRouteInventory)
import Routes.Web (webRouteInventory)
import Support.MigrationHarness (
  CliResult (..),
  jsonArray,
  jsonText,
  runProcessCapture,
  stdoutJson,
 )
import System.Directory (findExecutable, getCurrentDirectory)
import System.Exit (ExitCode (..))
import Test.Hspec (
  Spec,
  describe,
  expectationFailure,
  it,
  shouldBe,
  shouldNotBe,
  shouldSatisfy,
 )

sendReq :: Wai.Application -> ByteString -> [Header] -> ByteString -> IO SResponse
sendReq app path hdrs body =
  runSession
    ( srequest
        SRequest
          { simpleRequest =
              (setPath defaultRequest path)
                { Wai.requestMethod = methodGet
                , Wai.requestHeaders = hdrs
                }
          , simpleRequestBody = LBS.fromStrict body
          }
    )
    app

sendHead :: Wai.Application -> ByteString -> [Header] -> IO SResponse
sendHead app path hdrs =
  runSession
    ( srequest
        SRequest
          { simpleRequest =
              (setPath defaultRequest path)
                { Wai.requestMethod = methodHead
                , Wai.requestHeaders = hdrs
                }
          , simpleRequestBody = LBS.empty
          }
    )
    app

decodeJsonObj :: SResponse -> IO (KM.KeyMap Value)
decodeJsonObj resp =
  case eitherDecode @Value (simpleBody resp) of
    Right (Object obj) -> pure obj
    other -> fail ("Expected JSON object body, got: " <> show other)

isLowerHex :: Text -> Bool
isLowerHex = T.all (\c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f'))

withAppEnvDbPool :: Maybe (Pool SqlBackend) -> AppEnv -> AppEnv
withAppEnvDbPool mPool env =
  env
    { dbPool = mPool
    , clock = env.clock
    }

findStarterCli :: IO FilePath
findStarterCli = do
  mBin <- findExecutable "starter-cli"
  case mBin of
    Just p -> pure p
    Nothing -> fail "starter-cli executable not found on PATH"

spec :: Spec
spec = do
  describe "Feature.ObservabilitySpec (OB-05, OB-07..OB-09, OB-11..OB-14 zero-Docker)" $ do
    it
      "OB-07: echoes X-Request-Id & conditional traceparent, records spans/metrics, and logs path-only without secrets"
      $ do
        (baseEnv, handles) <- mkTestAppEnv
        capTracer <- newCapturingTracer baseEnv.clock
        capMetrics <- newCapturingMetrics baseEnv.clock
        let env =
              baseEnv
                { tracer = capturingTracerCapability capTracer
                , metrics = capturingMetricsCapability capMetrics
                }
            ctxProbeApp :: Wai.Application
            ctxProbeApp req respond = do
              reqCtx <- mkLazyRequestContext env req
              respond $
                Wai.responseLBS
                  status200
                  [(hContentType, "application/json; charset=utf-8")]
                  ( LBS.fromStrict $
                      TE.encodeUtf8 $
                        "{\"requestId\":\""
                          <> reqCtx.requestId
                          <> "\",\"traceId\":\""
                          <> reqCtx.traceId
                          <> "\",\"spanId\":\""
                          <> reqCtx.spanId
                          <> "\"}"
                  )
        app <- buildWaiApplication env [] [mountWai ["probe", "ctx"] "probe-ctx" ctxProbeApp]
        let incomingTrace = "00-4bf92f3577b34da6a3ce929d0e0e4736-00f067aa0ba902b7-01"
            secretQuery = "super-secret-reset-token-99999"
            secretAuth = "Bearer secret-jwt-token-88888"
            secretCookie = "haskavel_session=secret-cookie-value-77777"
        resp <-
          sendReq
            app
            ("/probe/ctx?token=" <> TE.encodeUtf8 secretQuery)
            [ ("X-Request-Id", "req_ob07-trace.1")
            , ("traceparent", TE.encodeUtf8 incomingTrace)
            , (hAuthorization, TE.encodeUtf8 secretAuth)
            , (hCookie, TE.encodeUtf8 secretCookie)
            ]
            ""
        simpleStatus resp `shouldBe` status200
        lookup "X-Request-Id" (simpleHeaders resp) `shouldBe` Just "req_ob07-trace.1"
        case lookup "traceparent" (simpleHeaders resp) of
          Nothing -> expectationFailure "Expected traceparent header when obsTracingEnabled=True"
          Just rawTp ->
            case parseTraceparent (TE.decodeUtf8Lenient rawTp) of
              Nothing -> expectationFailure ("Invalid response traceparent: " <> show rawTp)
              Just respSpan -> do
                respSpan.traceId `shouldBe` "4bf92f3577b34da6a3ce929d0e0e4736"
                respSpan.spanId `shouldNotBe` "00f067aa0ba902b7"

        bodyObj <- decodeJsonObj resp
        KM.lookup "requestId" bodyObj `shouldBe` Just (String "req_ob07-trace.1")
        KM.lookup "traceId" bodyObj `shouldBe` Just (String "4bf92f3577b34da6a3ce929d0e0e4736")

        assertSpanRecorded capTracer SpanServer "GET /probe/ctx"
        assertNoErrorSpans capTracer
        assertMetricRecorded
          capMetrics
          "http.requests.total"
          (\s -> Map.lookup "status" s.metricTags == Just "200")
        assertMetricRecorded
          capMetrics
          "http.request.duration_ms"
          (\s -> Map.lookup "method" s.metricTags == Just "GET")
        assertLogCorrelated
          handles.capturingLogger
          "http.request.completed"
          (Just "req_ob07-trace.1")
          Nothing
          (Just "4bf92f3577b34da6a3ce929d0e0e4736")

        -- Verify path-only logging and zero leakage of query token, Authorization, Cookie, or session secrets
        let baseAudit = defaultSecretAuditConfig env.config
            strictAudit =
              baseAudit
                { canarySecretValues =
                    baseAudit.canarySecretValues <> [secretQuery, secretAuth, secretCookie]
                }
        assertNoSecretsInLogs strictAudit handles.capturingLogger
        logs <- readCapturedLogs handles.capturingLogger
        case filter (\e -> e.logMessage == "http.request.completed") logs of
          (entry : _) -> Map.lookup "path" entry.logFields `shouldBe` Just (String "/probe/ctx")
          [] -> expectationFailure "Expected http.request.completed log entry"

        -- When OBS_TRACING_ENABLED=false, response echoes X-Request-Id but omits traceparent
        let noTraceEnv =
              env
                { config =
                    env.config
                      { observability = env.config.observability {obsTracingEnabled = False}
                      }
                }
        appNoTrace <- buildWaiApplication noTraceEnv [] []
        respNoTrace <- sendReq appNoTrace "/api/health" [("X-Request-Id", "req_no_trace")] ""
        simpleStatus respNoTrace `shouldBe` status200
        lookup "X-Request-Id" (simpleHeaders respNoTrace) `shouldBe` Just "req_no_trace"
        lookup "traceparent" (simpleHeaders respNoTrace) `shouldBe` Nothing

    it
      "OB-08: redacts Production 500 across Browser HTML, Inertia, and API JSON with matching ErrorReferenceId"
      $ do
        (baseEnv, handles) <- mkTestAppEnv
        capMetrics <- newCapturingMetrics baseEnv.clock
        let prodCfg =
              baseEnv.config
                { appEnv = Production
                , observability = defaultObservabilityConfig Production "Haskavel"
                }
            env = baseEnv {config = prodCfg, metrics = capturingMetricsCapability capMetrics}
            auditCfg = defaultSecretAuditConfig prodCfg
            rawSecretCanary = "test-session-secret-with-more-than-32-bytes-entropy-012345"
            boomMsg =
              "SQL error: SELECT password_hash FROM account at /srv/app/Models/Accounts.hs:91 using "
                <> rawSecretCanary
            explodingApp :: Wai.Application
            explodingApp _req _respond = throwIO (ErrorCall (T.unpack boomMsg))
            rt =
              RequestObservabilityRuntime
                { obsAppEnv = Production
                , obsConfig = prodCfg.observability
                , obsClock = env.clock
                , obsLogger = env.logger
                , obsTracer = env.tracer
                , obsMetrics = env.metrics
                , obsSecretAudit = auditCfg
                , obsErrorRenderer = starterErrorPageRenderer defaultStarterViewRuntime
                }
            wrapped = withRequestObservabilityMiddleware rt explodingApp

        -- 1. API JSON surface
        apiResp <- sendReq wrapped "/api/boom" [("X-Request-Id", "req_prod_api")] ""
        simpleStatus apiResp `shouldBe` status500
        lookup "X-Request-Id" (simpleHeaders apiResp) `shouldBe` Just "req_prod_api"
        lookup "Cache-Control" (simpleHeaders apiResp) `shouldBe` Just "no-store"
        apiRef <-
          case lookup "X-Error-Reference" (simpleHeaders apiResp) of
            Just rawRef -> pure (TE.decodeUtf8Lenient rawRef)
            Nothing -> fail "Expected X-Error-Reference header on API 500"
        T.isPrefixOf "err_" apiRef `shouldBe` True
        T.length (T.drop 4 apiRef) `shouldBe` 16
        T.drop 4 apiRef `shouldSatisfy` isLowerHex
        apiObj <- decodeJsonObj apiResp
        KM.lookup "error" apiObj `shouldBe` Just (String "Internal server error.")
        KM.lookup "errorReference" apiObj `shouldBe` Just (String apiRef)
        KM.lookup "requestId" apiObj `shouldBe` Just (String "req_prod_api")
        KM.member "debug" apiObj `shouldBe` False
        let apiText = TE.decodeUtf8Lenient (LBS.toStrict (simpleBody apiResp))
        apiText `shouldSatisfy` (not . T.isInfixOf "SELECT password_hash")
        apiText `shouldSatisfy` (not . T.isInfixOf "/srv/app/Models/Accounts.hs")
        apiText `shouldSatisfy` (not . T.isInfixOf rawSecretCanary)

        -- 2. Inertia XHR surface
        inertiaResp <-
          sendReq wrapped "/posts/boom" [("X-Request-Id", "req_prod_inertia"), ("X-Inertia", "true")] ""
        simpleStatus inertiaResp `shouldBe` status500
        lookup "Vary" (simpleHeaders inertiaResp) `shouldBe` Just "X-Inertia, Accept"
        lookup "Cache-Control" (simpleHeaders inertiaResp) `shouldBe` Just "no-store"
        inertiaRef <-
          case lookup "X-Error-Reference" (simpleHeaders inertiaResp) of
            Just rawRef -> pure (TE.decodeUtf8Lenient rawRef)
            Nothing -> fail "Expected X-Error-Reference header on Inertia 500"
        inertiaObj <- decodeJsonObj inertiaResp
        KM.lookup "errorReference" inertiaObj `shouldBe` Just (String inertiaRef)
        KM.lookup "requestId" inertiaObj `shouldBe` Just (String "req_prod_inertia")
        KM.member "debug" inertiaObj `shouldBe` False

        -- 3. Browser HTML surface (StatusErrorViewModel)
        htmlResp <- sendReq wrapped "/html/boom" [("X-Request-Id", "req_prod_html")] ""
        simpleStatus htmlResp `shouldBe` status500
        lookup "Cache-Control" (simpleHeaders htmlResp) `shouldBe` Just "no-store"
        htmlRef <-
          case lookup "X-Error-Reference" (simpleHeaders htmlResp) of
            Just rawRef -> pure (TE.decodeUtf8Lenient rawRef)
            Nothing -> fail "Expected X-Error-Reference header on HTML 500"
        let htmlTxt = TE.decodeUtf8Lenient (LBS.toStrict (simpleBody htmlResp))
        htmlTxt `shouldSatisfy` T.isInfixOf "500 Internal Server Error"
        htmlTxt `shouldSatisfy` T.isInfixOf "lh-error-ref"
        htmlTxt `shouldSatisfy` T.isInfixOf htmlRef
        htmlTxt `shouldSatisfy` (not . T.isInfixOf "lh-error-debug")
        htmlTxt `shouldSatisfy` (not . T.isInfixOf "SELECT password_hash")
        htmlTxt `shouldSatisfy` (not . T.isInfixOf rawSecretCanary)

        -- Server-side LogError matches X-Error-Reference and scrubs canaries
        logs <- readCapturedLogs handles.capturingLogger
        let errLogs = filter (\e -> e.logMessage == "http.request.unhandled_exception") logs
        length errLogs `shouldBe` 3
        any
          ( \e ->
              e.logLevel == LogError
                && e.logRequestId == Just "req_prod_api"
                && Map.lookup "errorReference" e.logFields == Just (String apiRef)
          )
          errLogs
          `shouldBe` True
        assertNoSecretsInLogs auditCfg handles.capturingLogger
        assertMetricRecorded capMetrics "http.errors.unhandled" (const True)

    it
      "OB-09: includes scrubbed & HTML-escaped debug summary in Development when OBS_EXPOSE_DEBUG_ERRORS=true"
      $ do
        (baseEnv, handles) <- mkTestAppEnv
        let devCfg =
              baseEnv.config
                { appEnv = Development
                , observability = defaultObservabilityConfig Development "Haskavel"
                }
            auditCfg = defaultSecretAuditConfig devCfg
            rawSecretCanary = "test-session-secret-with-more-than-32-bytes-entropy-012345"
            rawDbPass = "postgres"
            boomMsg =
              "Dev crash <script>alert(1)</script> secret="
                <> rawSecretCanary
                <> " url=postgresql://postgres:"
                <> rawDbPass
                <> "@127.0.0.1:5432/haskavel_test"
            explodingApp :: Wai.Application
            explodingApp _req _respond = throwIO (ErrorCall (T.unpack boomMsg))
            rt =
              RequestObservabilityRuntime
                { obsAppEnv = Development
                , obsConfig = devCfg.observability
                , obsClock = baseEnv.clock
                , obsLogger = baseEnv.logger
                , obsTracer = baseEnv.tracer
                , obsMetrics = baseEnv.metrics
                , obsSecretAudit = auditCfg
                , obsErrorRenderer = starterErrorPageRenderer defaultStarterViewRuntime
                }
            wrapped = withRequestObservabilityMiddleware rt explodingApp

        -- JSON API includes scrubbed "debug" field
        apiResp <- sendReq wrapped "/api/dev-boom" [("X-Request-Id", "req_dev_api")] ""
        simpleStatus apiResp `shouldBe` status500
        apiObj <- decodeJsonObj apiResp
        case KM.lookup "debug" apiObj of
          Just (String dbg) -> do
            dbg `shouldSatisfy` T.isInfixOf "Dev crash"
            dbg `shouldSatisfy` T.isInfixOf "<REDACTED>"
            dbg `shouldSatisfy` (not . T.isInfixOf rawSecretCanary)
            dbg
              `shouldSatisfy` (not . T.isInfixOf "postgresql://postgres:postgres@127.0.0.1:5432/haskavel_test")
          other ->
            expectationFailure ("Expected scrubbed debug string in Development JSON 500, got: " <> show other)

        -- Browser HTML renders lh-error-debug with HTML-escaped tags and scrubbed secrets
        htmlResp <- sendReq wrapped "/html/dev-boom" [("X-Request-Id", "req_dev_html")] ""
        simpleStatus htmlResp `shouldBe` status500
        let htmlTxt = TE.decodeUtf8Lenient (LBS.toStrict (simpleBody htmlResp))
        htmlTxt `shouldSatisfy` T.isInfixOf "lh-error-debug"
        htmlTxt `shouldSatisfy` T.isInfixOf "&lt;script&gt;alert(1)&lt;/script&gt;"
        htmlTxt `shouldSatisfy` (not . T.isInfixOf "<script>alert(1)</script>")
        htmlTxt `shouldSatisfy` (not . T.isInfixOf rawSecretCanary)
        assertNoSecretsInLogs auditCfg handles.capturingLogger

    it
      "OB-11: GET/HEAD /healthz returns 200 with no-store and deterministic FakeClock uptime even without DB or while draining"
      $ do
        (env, handles) <- mkTestAppEnv
        app <- mkStarterWaiApp env

        r0 <- sendReq app "/healthz" [] ""
        simpleStatus r0 `shouldBe` status200
        lookup "Cache-Control" (simpleHeaders r0) `shouldBe` Just "no-store"
        obj0 <- decodeJsonObj r0
        KM.lookup "status" obj0 `shouldBe` Just (String "ok")
        KM.lookup "service" obj0 `shouldBe` Just (String "haskavel-test")
        KM.lookup "uptimeSeconds" obj0 `shouldBe` Just (Number 0)

        advanceFakeClock handles.fakeClock 12.5
        markDraining env.shutdown
        r1 <- sendReq app "/healthz" [] ""
        simpleStatus r1 `shouldBe` status200
        obj1 <- decodeJsonObj r1
        KM.lookup "uptimeSeconds" obj1 `shouldBe` Just (Number 12.5)

        headResp <- sendHead app "/healthz" []
        simpleStatus headResp `shouldBe` status200
        lookup "Cache-Control" (simpleHeaders headResp) `shouldBe` Just "no-store"
        simpleBody headResp `shouldBe` LBS.empty

    it
      "OB-12 & OB-13 (SQLite): /readyz checks SQLite SELECT 1, fails 503 on destroyed pool or timeout, and flips immediately to 503 draining"
      $ do
        baseCfg <- defaultSqliteTestConfig
        let fileCfg = baseCfg {sqliteTarget = SqliteTempFile}
        withSqliteTestDb fileCfg $ \tenv -> do
          let tightRlEnv =
                tenv.appEnv
                  { config =
                      tenv.appEnv.config
                        { rateLimit =
                            tenv.appEnv.config.rateLimit
                              { apiMaxRequests = 2
                              , webMaxRequests = 2
                              }
                        }
                  }
          innerApp <- mkStarterWaiApp tightRlEnv
          let app = trackInFlightMiddlewareWithBypass isHealthProbeRequest tightRlEnv.shutdown innerApp

          -- High-frequency probes succeed and bypass rate limits (never hit 429)
          replicateM_ 5 $ do
            rzOk <- sendReq app "/readyz" [] ""
            simpleStatus rzOk `shouldBe` status200
            lookup "Cache-Control" (simpleHeaders rzOk) `shouldBe` Just "no-store"
            obj <- decodeJsonObj rzOk
            KM.lookup "status" obj `shouldBe` Just (String "ready")
            KM.member "latencyMs" obj `shouldBe` True
            case KM.lookup "checks" obj of
              Just (Object chk) -> do
                KM.lookup "shutdown" chk `shouldBe` Just (String "accepting")
                KM.lookup "database" chk `shouldBe` Just (String "ok")
              other -> expectationFailure ("Unexpected /readyz checks: " <> show other)

          -- Timeout enforcement via raceWithDeadline returns 503 not_ready promptly
          let slowProbe = do
                mRes <- raceWithDeadline 0.05 (threadDelay 500_000 >> pure (Right 500.0))
                pure (maybe (Left "unreachable") id mRes)
              timeoutApp = readyzWaiAppWithProbe tightRlEnv.config.observability tightRlEnv.shutdown slowProbe
          rzTimeout <- sendReq timeoutApp "/readyz" [] ""
          simpleStatus rzTimeout `shouldBe` status503
          toObj <- decodeJsonObj rzTimeout
          KM.lookup "status" toObj `shouldBe` Just (String "not_ready")

          -- Draining flips /readyz immediately to 503 draining with ZERO DB queries while /healthz stays 200
          markDraining tightRlEnv.shutdown
          rzDrain <- assertQueryCount tenv.queryCounter 0 (sendReq app "/readyz" [] "")
          simpleStatus rzDrain `shouldBe` status503
          lookup "Cache-Control" (simpleHeaders rzDrain) `shouldBe` Just "no-store"
          drainObj <- decodeJsonObj rzDrain
          KM.lookup "status" drainObj `shouldBe` Just (String "draining")
          case KM.lookup "checks" drainObj of
            Just (Object chk) -> do
              KM.lookup "shutdown" chk `shouldBe` Just (String "draining")
              KM.lookup "database" chk `shouldBe` Just (String "skipped")
            other -> expectationFailure ("Unexpected draining checks: " <> show other)

          hzDrain <- sendReq app "/healthz" [] ""
          simpleStatus hzDrain `shouldBe` status200
          ordinaryDrain <- sendReq app "/api/health" [] ""
          simpleStatus ordinaryDrain `shouldBe` status503
          currentInFlightCount tightRlEnv.shutdown >>= (`shouldBe` 0)

        -- Missing dbPool (Nothing) returns 503 not_ready while /healthz remains 200
        (noDbEnv, _) <- mkTestAppEnv
        noDbApp <- mkStarterWaiApp noDbEnv
        rzNoDb <- sendReq noDbApp "/readyz" [] ""
        simpleStatus rzNoDb `shouldBe` status503
        noDbObj <- decodeJsonObj rzNoDb
        KM.lookup "status" noDbObj `shouldBe` Just (String "not_ready")
        case KM.lookup "checks" noDbObj of
          Just (Object chk) -> KM.lookup "database" chk `shouldBe` Just (String "unreachable")
          other -> expectationFailure ("Unexpected no-db checks: " <> show other)

        -- Broken DB pool (failing createResource) returns 503 not_ready while /healthz remains 200
        brokenPool <-
          newPool
            ( defaultPoolConfig
                (throwIO (ErrorCall "simulated SQLite connection failure") :: IO SqlBackend)
                (const (pure ()))
                10
                1
            ) ::
            IO (Pool SqlBackend)
        deadApp <- mkStarterWaiApp (withAppEnvDbPool (Just brokenPool) noDbEnv)
        rzDead <- sendReq deadApp "/readyz" [] ""
        simpleStatus rzDead `shouldBe` status503
        deadObj <- decodeJsonObj rzDead
        KM.lookup "status" deadObj `shouldBe` Just (String "not_ready")
        hzDead <- sendReq deadApp "/healthz" [] ""
        simpleStatus hzDead `shouldBe` status200

        -- Slow DB pool exceeding OBS_READINESS_TIMEOUT_MS returns 503 not_ready promptly
        slowPool <-
          newPool
            ( defaultPoolConfig
                (threadDelay 500_000 >> (throwIO (ErrorCall "late") :: IO SqlBackend))
                (const (pure ()))
                10
                1
            ) ::
            IO (Pool SqlBackend)
        let fastTimeoutEnv =
              (withAppEnvDbPool (Just slowPool) noDbEnv)
                { config =
                    noDbEnv.config
                      { observability = noDbEnv.config.observability {obsReadinessTimeoutMs = 100}
                      }
                }
        slowApp <- mkStarterWaiApp fastTimeoutEnv
        rzSlow <- sendReq slowApp "/readyz" [] ""
        simpleStatus rzSlow `shouldBe` status503
        slowObj <- decodeJsonObj rzSlow
        KM.lookup "status" slowObj `shouldBe` Just (String "not_ready")

    it
      "OB-05 (SQLite enqueue): propagates HTTP X-Request-Id through RequestContext into job_queue.correlation_id"
      $ do
        baseCfg <- defaultSqliteTestConfig
        let fileCfg = baseCfg {sqliteTarget = SqliteTempFile}
        withSqliteTestDb fileCfg $ \tenv -> do
          let enqueueMount :: Wai.Application
              enqueueMount req respond = do
                reqCtx <- mkLazyRequestContext tenv.appEnv req
                enqRes <-
                  runTxPool tenv.dbPool $
                    enqueueJobTx
                      notifyPostPublishedJob
                      (defaultEnqueueOptions {enqCorrelationId = Just reqCtx.requestId})
                      (NotifyPostPublishedPayload (PostId 1) 1 "email")
                case enqRes of
                  Left err -> throwIO err
                  Right jid ->
                    respond $
                      Wai.responseLBS
                        status200
                        [(hContentType, "application/json; charset=utf-8")]
                        (LBS.fromStrict (TE.encodeUtf8 ("{\"jobId\":\"" <> jid.unJobId <> "\"}")))
          app <-
            buildWaiApplication tenv.appEnv [] [mountWai ["probe", "enqueue"] "probe-enqueue" enqueueMount]
          resp <- sendReq app "/probe/enqueue" [("X-Request-Id", "req_sqlite_ob05")] ""
          simpleStatus resp `shouldBe` status200
          obj <- decodeJsonObj resp
          jidTxt <-
            case KM.lookup "jobId" obj of
              Just (String t) -> pure t
              other -> fail ("Expected jobId string, got: " <> show other)
          assertJobCorrelationId tenv.dbPool (JobId jidTxt) "req_sqlite_ob05"

    it
      "OB-14: preserves GET /api/health and exposes /healthz, /readyz, /api/health with public access in route:list --json"
      $ do
        (env, _) <- mkTestAppEnv
        app <- mkStarterWaiApp env
        resp <- sendReq app "/api/health" [] ""
        simpleStatus resp `shouldBe` status200
        simpleBody resp `shouldBe` "{\"status\":\"ok\"}"

        let allServantRoutes = healthRoutesMeta <> webRouteInventory <> apiRouteInventory
        assertAllRoutesDeclareAccess allServantRoutes `shouldBe` Right ()

        bin <- findStarterCli
        here <- getCurrentDirectory
        cliRes <- runProcessCapture bin ["route:list", "--json"] [("APP_ENV", "test")] (Just here)
        cliRes.exitCode `shouldBe` ExitSuccess
        val <- stdoutJson cliRes
        let entries = jsonArray ["routes"] val
            byUri = [(u, a) | r <- entries, Just u <- [jsonText ["uri"] r], Just a <- [jsonText ["access"] r]]
        byUri `shouldSatisfy` (("/healthz", "public") `elem`)
        byUri `shouldSatisfy` (("/readyz", "public") `elem`)
        byUri `shouldSatisfy` (("/api/health", "public") `elem`)
        any (\(_, acc) -> acc == "undeclared" || T.null acc) byUri `shouldBe` False

  describe "Postgres Feature.ObservabilitySpec (OB-05, OB-12)" $ do
    it
      "OB-05 (Postgres): correlates HTTP X-Request-Id and W3C traceparent through job_queue into worker logs and spans"
      $ do
        cfg <- defaultTestDbConfig
        withIsolatedDbTest cfg $ \tenv -> do
          capTracer <- newCapturingTracer tenv.appEnv.clock
          let env = tenv.appEnv {tracer = capturingTracerCapability capTracer}
              enqueueMount :: Wai.Application
              enqueueMount req respond = do
                reqCtx <- mkLazyRequestContext env req
                enqRes <-
                  runTxPool tenv.dbPool $
                    enqueueJobTx
                      notifyPostPublishedJob
                      (defaultEnqueueOptions {enqCorrelationId = Just reqCtx.requestId})
                      (NotifyPostPublishedPayload (PostId 9999) 1 "email")
                case enqRes of
                  Left err -> throwIO err
                  Right jid ->
                    respond $
                      Wai.responseLBS
                        status200
                        [(hContentType, "application/json; charset=utf-8")]
                        (LBS.fromStrict (TE.encodeUtf8 ("{\"jobId\":\"" <> jid.unJobId <> "\"}")))
          app <- buildWaiApplication env [] [mountWai ["probe", "enqueue"] "probe-enqueue" enqueueMount]
          clearCapturedLogs tenv.testHandles.capturingLogger
          let traceHdr = "00-4bf92f3577b34da6a3ce929d0e0e4736-00f067aa0ba902b7-01"
          resp <-
            sendReq
              app
              "/probe/enqueue"
              [ ("X-Request-Id", "req_pg_ob05_corr")
              , ("traceparent", TE.encodeUtf8 traceHdr)
              ]
              ""
          simpleStatus resp `shouldBe` status200
          obj <- decodeJsonObj resp
          jidTxt <-
            case KM.lookup "jobId" obj of
              Just (String t) -> pure t
              other -> fail ("Expected jobId string, got: " <> show other)

          assertJobCorrelationId tenv.dbPool (JobId jidTxt) "req_pg_ob05_corr"
          summary <- runWorkerOnceForTest env starterJobRegistry ["default"]
          summary.wrsSucceeded `shouldBe` 1

          -- Both HTTP access log and background worker completion log carry identical requestId
          assertLogCorrelated
            tenv.testHandles.capturingLogger
            "http.request.completed"
            (Just "req_pg_ob05_corr")
            Nothing
            (Just "4bf92f3577b34da6a3ce929d0e0e4736")
          assertLogCorrelated
            tenv.testHandles.capturingLogger
            "job.completed"
            (Just "req_pg_ob05_corr")
            (Just jidTxt)
            Nothing
          assertSpanRecorded capTracer SpanServer "GET /probe/enqueue"
          assertSpanRecorded capTracer SpanWorker "job.starter.notify_post_published"
          assertNoErrorSpans capTracer

    it
      "OB-12 (Postgres): GET /readyz verifies live PostgreSQL 16 SELECT 1 and fails 503 after pool destruction"
      $ do
        cfg <- defaultTestDbConfig
        withIsolatedDbTest cfg $ \tenv -> do
          app <- mkStarterWaiApp tenv.appEnv
          rOk <- sendReq app "/readyz" [] ""
          simpleStatus rOk `shouldBe` status200
          obj <- decodeJsonObj rOk
          KM.lookup "status" obj `shouldBe` Just (String "ready")
          case KM.lookup "checks" obj of
            Just (Object chk) -> do
              KM.lookup "shutdown" chk `shouldBe` Just (String "accepting")
              KM.lookup "database" chk `shouldBe` Just (String "ok")
            other -> expectationFailure ("Unexpected PG /readyz checks: " <> show other)

          probeOk <- checkDatabaseReadiness tenv.appEnv.clock 1.5 (Just tenv.dbPool)
          probeOk `shouldSatisfy` either (const False) (>= 0.0)

          -- Unreachable Postgres pool returns 503 not_ready while /healthz stays 200
          unreachablePgPool <-
            newPool
              ( defaultPoolConfig
                  (throwIO (ErrorCall "PG connection refused") :: IO SqlBackend)
                  (const (pure ()))
                  10
                  1
              ) ::
              IO (Pool SqlBackend)
          deadApp <- mkStarterWaiApp (withAppEnvDbPool (Just unreachablePgPool) tenv.appEnv)
          rDead <- sendReq deadApp "/readyz" [] ""
          simpleStatus rDead `shouldBe` status503
          deadObj <- decodeJsonObj rDead
          KM.lookup "status" deadObj `shouldBe` Just (String "not_ready")
          rHealth <- sendReq deadApp "/healthz" [] ""
          simpleStatus rHealth `shouldBe` status200
