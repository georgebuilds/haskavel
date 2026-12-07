{-# LANGUAGE RankNTypes #-}

module Haskavel.Observability (
  -- * W3C Trace Context Level 1
  SpanContext (..),
  noopSpanContext,
  parseTraceparent,
  formatTraceparent,
  newRootSpanContext,
  newChildSpanContext,

  -- * Vendor-neutral tracing hooks
  SpanKind (..),
  spanKindText,
  SpanStatus (..),
  SpanRecord (..),
  ActiveSpan (..),
  Tracer (..),
  runWithSpan,
  noopTracer,
  structuredLogTracer,
  structuredLogTracerWithAudit,

  -- * Vendor-neutral metrics hooks
  MetricName,
  unMetricName,
  mkMetricName,
  MetricValue (..),
  MetricSample (..),
  MetricsSink (..),
  defaultInMemoryMetricsCapacity,
  noopMetrics,
  inMemoryMetrics,

  -- * Request ID sanitization and secret scrubbing
  sanitizeRequestId,
  sanitizeOrMintRequestId,
  scrubSecretsText,

  -- * Error reference IDs and safe 500 rendering
  ErrorReferenceId (..),
  mkErrorReferenceId,
  ErrorPageRenderer (..),
  defaultErrorPageRenderer,
  RequestObservabilityRuntime (..),
  renderProductionErrorResponse,
  withRequestObservabilityMiddleware,

  -- * Liveness and readiness probes
  HealthStatus (..),
  ReadinessCheck (..),
  ReadinessReport (..),
  healthzResponse,
  checkDatabaseReadiness,
  readyzWaiApp,
  readyzWaiAppWithProbe,
  readyzWaiAppWithProbes,
) where

import Control.Concurrent.STM (atomically, newTVarIO, readTVarIO, stateTVar, writeTVar)
import Control.Exception (SomeAsyncException, SomeException, fromException, throwIO, try)
import Control.Monad.Reader (ReaderT, runReaderT)
import Crypto.Random (getRandomBytes)
import Data.Aeson (ToJSON (..), Value (..), encode, object, (.=))
import Data.Bits ((.&.))
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Char (digitToInt, isAsciiLower, isDigit, toLower)
import Data.Foldable (toList)
import Data.IORef (atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Int (Int64)
import Data.List (sortBy)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Ord (Down (..), comparing)
import Data.Pool (Pool, withResource)
import Data.Sequence (Seq)
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (NominalDiffTime, UTCTime)
import Data.Word (Word64, Word8)
import Database.Persist.Sql (Single (..), SqlBackend, rawSql)
import Haskavel.Config (AppEnvMode (..), ObservabilityConfig (..))
import Haskavel.Core.Lifecycle (ShutdownHandle, isShuttingDown, raceWithDeadline)
import Haskavel.Services (
  Clock (..),
  LogCorrelation (..),
  LogLevel (..),
  Logger,
  logWithCorrelation,
 )
import Haskavel.Web.Security (SecretAuditConfig (..))
import Haskavel.Web.Session (SessionStoreUnavailable (..))
import Network.HTTP.Types (
  Header,
  HeaderName,
  hAccept,
  hContentType,
  methodHead,
  status200,
  status500,
  status503,
  statusCode,
 )
import Network.Wai qualified as Wai
import Text.Blaze.Html (toHtml)
import Text.Blaze.Html.Renderer.Utf8 (renderHtml)
import Text.Blaze.Html5 qualified as H
import Text.Blaze.Html5.Attributes qualified as A

-- * W3C Trace Context Level 1

-- | W3C Trace Context Level 1 span identity.
data SpanContext = SpanContext
  { traceId :: !Text
  -- ^ 32 lowercase hex chars, never all zeros
  , spanId :: !Text
  -- ^ 16 lowercase hex chars, never all zeros
  , parentSpanId :: !(Maybe Text)
  , sampled :: !Bool
  -- ^ Bit 0 of trace-flags ("01" vs "00")
  }
  deriving stock (Eq, Show)

isLowerHexChar :: Char -> Bool
isLowerHexChar c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')

{- | Strict W3C traceparent parser:
Accepts strictly @"00-\<32 lower hex\>-\<16 lower hex\>-\<2 lower hex\>"@ with
non-zero trace-id and non-zero parent-id. Rejects uppercase, version @"ff"@,
extra segments, whitespace/CRLF injection, or wrong lengths by returning @Nothing@.
-}
parseTraceparent :: Text -> Maybe SpanContext
parseTraceparent raw =
  case T.splitOn "-" raw of
    [ver, tid, pid, flags]
      | ver == "00"
      , T.length tid == 32
      , T.all isLowerHexChar tid
      , not (T.all (== '0') tid)
      , T.length pid == 16
      , T.all isLowerHexChar pid
      , not (T.all (== '0') pid)
      , T.length flags == 2
      , T.all isLowerHexChar flags ->
          case T.unpack flags of
            [hi, lo] ->
              let byteVal = digitToInt hi * 16 + digitToInt lo
                  isSampled = (byteVal .&. 1) == 1
               in Just
                    SpanContext
                      { traceId = tid
                      , spanId = pid
                      , parentSpanId = Nothing
                      , sampled = isSampled
                      }
            _ -> Nothing
    _ -> Nothing

{- | Formats 'SpanContext' as canonical W3C @traceparent@:
@"00-" <> traceId <> "-" <> spanId <> "-" <> (if sampled then "01" else "00")@.
-}
formatTraceparent :: SpanContext -> Text
formatTraceparent ctx =
  "00-" <> ctx.traceId <> "-" <> ctx.spanId <> "-" <> if ctx.sampled then "01" else "00"

mintLowerHex :: Int -> IO Text
mintLowerHex byteCount = do
  bytes <- getRandomBytes byteCount :: IO ByteString
  pure (T.map toLower (TE.decodeUtf8Lenient (convertToBase Base16 bytes)))

mintNonZeroHex :: Int -> IO Text
mintNonZeroHex byteCount = do
  hexTxt <- mintLowerHex byteCount
  if T.all (== '0') hexTxt
    then mintNonZeroHex byteCount
    else pure hexTxt

-- | Mint a fresh root 'SpanContext' using CSPRNG ('Crypto.Random.getRandomBytes').
newRootSpanContext :: Bool -> IO SpanContext
newRootSpanContext isSampled = do
  tid <- mintNonZeroHex 16
  sid <- mintNonZeroHex 8
  pure
    SpanContext
      { traceId = tid
      , spanId = sid
      , parentSpanId = Nothing
      , sampled = isSampled
      }

-- | Derive a child 'SpanContext' preserving @traceId@ and @sampled@ flag with a fresh 16-hex @spanId@.
newChildSpanContext :: SpanContext -> IO SpanContext
newChildSpanContext parent = do
  sid <- mintNonZeroHex 8
  pure
    SpanContext
      { traceId = parent.traceId
      , spanId = sid
      , parentSpanId = Just parent.spanId
      , sampled = parent.sampled
      }

resolveSpanContext :: Maybe SpanContext -> IO SpanContext
resolveSpanContext mParent =
  case mParent of
    Nothing -> newRootSpanContext True
    Just parent -> newChildSpanContext parent

-- * Vendor-neutral tracing hooks

data SpanKind
  = SpanServer
  | SpanWorker
  | SpanScheduler
  | SpanInternal
  deriving stock (Eq, Show)

spanKindText :: SpanKind -> Text
spanKindText kind =
  case kind of
    SpanServer -> "server"
    SpanWorker -> "worker"
    SpanScheduler -> "scheduler"
    SpanInternal -> "internal"

data SpanStatus
  = SpanOk
  | SpanError !Text
  deriving stock (Eq, Show)

data SpanRecord = SpanRecord
  { spanContext :: !SpanContext
  , spanName :: !Text
  , spanKind :: !SpanKind
  , spanStartedAt :: !UTCTime
  , spanEndedAt :: !UTCTime
  , spanDurationMs :: !Double
  , spanStatus :: !SpanStatus
  , spanAttributes :: !(Map Text Value)
  }
  deriving stock (Eq, Show)

-- | Handle returned by 'startSpan' for callers that manage span lifecycle explicitly.
data ActiveSpan = ActiveSpan
  { activeSpanContext :: !SpanContext
  , endSpan :: SpanStatus -> IO ()
  }

-- | Vendor-neutral tracing capability wired onto @AppEnv.tracer@.
data Tracer = Tracer
  { startSpan :: SpanKind -> Text -> Maybe SpanContext -> Map Text Value -> IO ActiveSpan
  , withSpan ::
      forall a.
      SpanKind ->
      Text ->
      Maybe SpanContext ->
      Map Text Value ->
      (SpanContext -> IO a) ->
      IO a
  }

-- | Ergonomic helper for invoking rank-2 'withSpan' cleanly under @NoFieldSelectors@.
runWithSpan ::
  Tracer ->
  SpanKind ->
  Text ->
  Maybe SpanContext ->
  Map Text Value ->
  (SpanContext -> IO a) ->
  IO a
runWithSpan Tracer {withSpan = fn} = fn

isAsyncException :: SomeException -> Bool
isAsyncException ex =
  case fromException @SomeAsyncException ex of
    Just _ -> True
    Nothing -> False

monotonicDiffMs :: Word64 -> Word64 -> Double
monotonicDiffMs t0 t1
  | t1 >= t0 = fromIntegral (t1 - t0) / 1_000_000.0
  | otherwise = 0.0

-- | Constant zero 'SpanContext' used when tracing is disabled so 'noopTracer' avoids CSPRNG syscalls.
noopSpanContext :: SpanContext
noopSpanContext =
  SpanContext
    { traceId = "00000000000000000000000000000000"
    , spanId = "0000000000000000"
    , parentSpanId = Nothing
    , sampled = False
    }

-- | Zero-overhead tracer: propagates parent 'SpanContext' or returns 'noopSpanContext' without CSPRNG syscalls or logging.
noopTracer :: Tracer
noopTracer =
  Tracer
    { startSpan = \_kind _name mParent _attrs ->
        pure ActiveSpan {activeSpanContext = maybe noopSpanContext id mParent, endSpan = const (pure ())}
    , withSpan = \_kind _name mParent _attrs action ->
        action (maybe noopSpanContext id mParent)
    }

{- | Built-in tracer emitting @"obs.span.completed"@ JSON log lines via 'logWithCorrelation'
when @enabled == True@; falls back to silent 'SpanContext' propagation when @False@.
Records 'SpanError' on synchronous exceptions and rethrows; never swallows 'SomeAsyncException'.
-}
structuredLogTracer :: Clock -> Logger -> Bool -> Tracer
structuredLogTracer clock logger enabled =
  structuredLogTracerWithAudit
    clock
    logger
    enabled
    SecretAuditConfig
      { forbiddenKeySubstrings = Set.empty
      , allowedExactKeys = Set.empty
      , canarySecretValues = []
      }

{- | Built-in tracer emitting @"obs.span.completed"@ JSON log lines via 'logWithCorrelation'
while scrubbing secret canaries from recorded error messages using 'scrubSecretsText'.
-}
structuredLogTracerWithAudit :: Clock -> Logger -> Bool -> SecretAuditConfig -> Tracer
structuredLogTracerWithAudit clock logger enabled auditCfg
  | not enabled = noopTracer
  | otherwise =
      let startImpl kind name mParent attrs = do
            ctx <- resolveSpanContext mParent
            t0 <- clock.monotonicNsec
            endedRef <- newIORef False
            let endFn status = do
                  alreadyEnded <- atomicModifyIORef' endedRef (\b -> (True, b))
                  if alreadyEnded
                    then pure ()
                    else do
                      t1 <- clock.monotonicNsec
                      let durMs = monotonicDiffMs t0 t1
                          (lvl, statusTxt, errFields) =
                            case status of
                              SpanOk -> (LogInfo, "ok" :: Text, [])
                              SpanError errMsg ->
                                (LogWarn, "error", [("error", toJSON (scrubSecretsText auditCfg errMsg))])
                          parentFields =
                            case ctx.parentSpanId of
                              Nothing -> []
                              Just psid -> [("parentSpanId", toJSON psid)]
                          reqIdAttr =
                            case Map.lookup "requestId" attrs of
                              Just (String s) -> Just s
                              _ -> Nothing
                          jobIdAttr =
                            case Map.lookup "jobId" attrs of
                              Just (String s) -> Just s
                              _ -> Nothing
                          corr =
                            LogCorrelation
                              { corrRequestId = reqIdAttr
                              , corrJobId = jobIdAttr
                              , corrTraceId = Just ctx.traceId
                              , corrSpanId = Just ctx.spanId
                              }
                          baseFields =
                            Map.fromList $
                              [ ("durationMs", toJSON durMs)
                              , ("spanKind", toJSON (spanKindText kind))
                              , ("spanName", toJSON name)
                              , ("status", toJSON statusTxt)
                              ]
                                <> parentFields
                                <> errFields
                          mergedFields = Map.union baseFields attrs
                      logWithCorrelation clock logger lvl corr "obs.span.completed" mergedFields
            pure ActiveSpan {activeSpanContext = ctx, endSpan = endFn}
          withImpl ::
            forall a.
            SpanKind ->
            Text ->
            Maybe SpanContext ->
            Map Text Value ->
            (SpanContext -> IO a) ->
            IO a
          withImpl kind name mParent attrs action = do
            active <- startImpl kind name mParent attrs
            res <- try @SomeException (action active.activeSpanContext)
            case res of
              Right val -> do
                active.endSpan SpanOk
                pure val
              Left ex
                | isAsyncException ex -> throwIO ex
                | otherwise -> do
                    active.endSpan (SpanError (T.pack (show ex)))
                    throwIO ex
       in Tracer {startSpan = startImpl, withSpan = withImpl}

-- * Vendor-neutral metrics hooks

-- | Validated metric name (non-empty ASCII @[a-z0-9._-]@, max 128 chars).
newtype MetricName = MetricName {unMetricName :: Text}
  deriving stock (Eq, Ord, Show)

unMetricName :: MetricName -> Text
unMetricName (MetricName txt) = txt

mkMetricName :: Text -> Either Text MetricName
mkMetricName raw =
  let trimmed = T.strip raw
      isAllowed c = isAsciiLower c || isDigit c || c == '.' || c == '_' || c == '-'
   in if T.null trimmed
        then Left "Metric name must not be empty"
        else
          if T.length trimmed > 128
            then Left "Metric name must not exceed 128 characters"
            else
              if raw /= trimmed || not (T.all isAllowed trimmed)
                then Left ("Invalid metric name (expected ASCII [a-z0-9._-]): " <> raw)
                else Right (MetricName trimmed)

metricNameUnsafe :: Text -> MetricName
metricNameUnsafe txt =
  case mkMetricName txt of
    Right mn -> mn
    Left err -> error ("Internal invalid MetricName: " <> T.unpack err)

httpRequestsTotalMetric :: MetricName
httpRequestsTotalMetric = metricNameUnsafe "http.requests.total"

httpRequestDurationMsMetric :: MetricName
httpRequestDurationMsMetric = metricNameUnsafe "http.request.duration_ms"

httpErrorsUnhandledMetric :: MetricName
httpErrorsUnhandledMetric = metricNameUnsafe "http.errors.unhandled"

data MetricValue
  = MetricCounter !Int64
  | MetricGauge !Double
  | MetricDurationMs !Double
  deriving stock (Eq, Show)

data MetricSample = MetricSample
  { metricName :: !MetricName
  , metricTags :: !(Map Text Text)
  , metricValue :: !MetricValue
  , metricTimestamp :: !UTCTime
  }
  deriving stock (Eq, Show)

-- | Vendor-neutral metrics capability wired onto @AppEnv.metrics@.
newtype MetricsSink = MetricsSink
  { recordMetric :: MetricName -> Map Text Text -> MetricValue -> IO ()
  }

defaultInMemoryMetricsCapacity :: Int
defaultInMemoryMetricsCapacity = 4096

noopMetrics :: MetricsSink
noopMetrics = MetricsSink (\_ _ _ -> pure ())

{- | Thread-safe STM ring-buffer sink (bounded to @max 1 capacity@ samples so memory stays bounded)
returning @(sink, readSamples, clearSamples)@ for tests and local extension inspection.
-}
inMemoryMetrics :: Clock -> Int -> IO (MetricsSink, IO [MetricSample], IO ())
inMemoryMetrics clock rawCap = do
  let cap = max 1 rawCap
  bufVar <- newTVarIO (Seq.empty :: Seq MetricSample)
  let sink =
        MetricsSink
          { recordMetric = \mName tags mVal -> do
              now <- clock.nowUtc
              let sample =
                    MetricSample
                      { metricName = mName
                      , metricTags = tags
                      , metricValue = mVal
                      , metricTimestamp = now
                      }
              atomically $
                stateTVar bufVar $ \sq ->
                  let appended = sq Seq.|> sample
                      bounded =
                        if Seq.length appended > cap
                          then Seq.drop (Seq.length appended - cap) appended
                          else appended
                   in ((), bounded)
          }
      readSamples = toList <$> readTVarIO bufVar
      clearSamples = atomically (writeTVar bufVar Seq.empty)
  pure (sink, readSamples, clearSamples)

-- * Request ID sanitization and secret scrubbing

isAllowedRequestIdByte :: Word8 -> Bool
isAllowedRequestIdByte w =
  (w >= 0x30 && w <= 0x39) -- 0-9
    || (w >= 0x41 && w <= 0x5a) -- A-Z
    || (w >= 0x61 && w <= 0x7a) -- a-z
    || w == 0x2e -- .
    || w == 0x5f -- _
    || w == 0x3a -- :
    || w == 0x2d -- -

-- | Validates incoming @X-Request-Id@ against @[A-Za-z0-9._:-]@ and max length 128 after trimming outer ASCII spaces.
sanitizeRequestId :: ByteString -> Maybe Text
sanitizeRequestId raw =
  let trimmed = BS.dropWhileEnd (== 0x20) (BS.dropWhile (== 0x20) raw)
      len = BS.length trimmed
   in if len >= 1 && len <= 128 && BS.all isAllowedRequestIdByte trimmed
        then Just (TE.decodeUtf8Lenient trimmed)
        else Nothing

-- | Sanitizes incoming @X-Request-Id@ header or mints a fresh 32-char lowercase hex ID.
sanitizeOrMintRequestId :: Wai.Request -> IO Text
sanitizeOrMintRequestId req =
  case lookup hXRequestId (Wai.requestHeaders req) >>= sanitizeRequestId of
    Just validId -> pure validId
    Nothing -> mintLowerHex 16

-- | Scrubs every 'SecretAuditConfig' canary value from a diagnostic text string.
scrubSecretsText :: SecretAuditConfig -> Text -> Text
scrubSecretsText auditCfg raw =
  let sortedCanaries =
        sortBy (comparing (Down . T.length)) $
          filter (not . T.null) auditCfg.canarySecretValues
   in foldl' (\acc needle -> T.replace needle "<REDACTED>" acc) raw sortedCanaries

-- * Error reference IDs and safe 500 rendering

-- | CSPRNG error reference token formatted as @"err_" <> 16 lowercase hex characters@.
newtype ErrorReferenceId = ErrorReferenceId {unErrorReferenceId :: Text}
  deriving stock (Eq, Ord, Show)

mkErrorReferenceId :: IO ErrorReferenceId
mkErrorReferenceId = do
  hex16 <- mintLowerHex 8
  pure (ErrorReferenceId ("err_" <> hex16))

{- | Pluggable browser HTML 500 renderer so @starter/app/Application.hs@ can render
@Views.Posts.StatusErrorViewModel@ while @haskavel-core@ keeps a Blaze-escaped fallback.
-}
newtype ErrorPageRenderer = ErrorPageRenderer
  { renderHtml500 :: ErrorReferenceId -> Text -> Maybe Text -> LBS.ByteString
  }

defaultErrorPageRenderer :: Text -> ErrorPageRenderer
defaultErrorPageRenderer appName =
  ErrorPageRenderer
    { renderHtml500 = \errRef reqId mDebug ->
        renderHtml $
          H.docTypeHtml $ do
            H.head $ do
              H.meta H.! A.charset "utf-8"
              H.title (toHtml ("500 Internal Server Error - " <> appName))
            H.body $
              H.main H.! H.customAttribute "role" "alert" $ do
                H.h1 "500 Internal Server Error"
                H.p "An unexpected error occurred while processing your request."
                H.p H.! A.class_ "lh-error-ref" $ do
                  "Error reference: "
                  H.code (toHtml errRef.unErrorReferenceId)
                H.p H.! A.class_ "lh-request-id" $ do
                  "Request ID: "
                  H.code (toHtml reqId)
                case mDebug of
                  Nothing -> pure ()
                  Just dbg -> H.pre H.! A.class_ "lh-error-debug" $ toHtml dbg
    }

data RequestObservabilityRuntime = RequestObservabilityRuntime
  { obsAppEnv :: !AppEnvMode
  , obsConfig :: !ObservabilityConfig
  , obsClock :: !Clock
  , obsLogger :: !Logger
  , obsTracer :: !Tracer
  , obsMetrics :: !MetricsSink
  , obsSecretAudit :: !SecretAuditConfig
  , obsErrorRenderer :: !ErrorPageRenderer
  }

hXRequestId, hXErrorReference, hTraceparent, hCacheControl, hVary :: HeaderName
hXRequestId = "X-Request-Id"
hXErrorReference = "X-Error-Reference"
hTraceparent = "traceparent"
hCacheControl = "Cache-Control"
hVary = "Vary"

setHeader :: HeaderName -> ByteString -> [Header] -> [Header]
setHeader name val hdrs = (name, val) : filter (\(k, _) -> k /= name) hdrs

{- | Builds a safe HTTP 500 response negotiated for API JSON, Inertia JSON, or Browser HTML.
Always attaches @X-Request-Id@, @X-Error-Reference@, and @Cache-Control: no-store@.
In 'Production': omits stack traces, SQL queries, file paths, and exception messages completely.
In 'Development'/'Test' when @obsExposeDebugErrors == True@: includes scrubbed diagnostic summary.
-}
renderProductionErrorResponse ::
  RequestObservabilityRuntime ->
  Wai.Request ->
  Text ->
  ErrorReferenceId ->
  SomeException ->
  Wai.Response
renderProductionErrorResponse rt req reqId errRef ex =
  let reqHdrs = Wai.requestHeaders req
      isInertia = lookup "X-Inertia" reqHdrs == Just "true"
      isApiPath =
        case Wai.pathInfo req of
          ("api" : _) -> True
          _ -> False
      acceptsJson = maybe False ("application/json" `BS.isInfixOf`) (lookup hAccept reqHdrs)
      showDebug = rt.obsAppEnv /= Production && rt.obsConfig.obsExposeDebugErrors
      mDebugText =
        if showDebug
          then Just (scrubSecretsText rt.obsSecretAudit (T.pack (show ex)))
          else Nothing
      commonHeaders =
        [ (hXRequestId, TE.encodeUtf8 reqId)
        , (hXErrorReference, TE.encodeUtf8 errRef.unErrorReferenceId)
        , (hCacheControl, "no-store")
        ]
      jsonBody =
        encode $
          object $
            [ "error" .= ("Internal server error." :: Text)
            , "errorReference" .= errRef.unErrorReferenceId
            , "requestId" .= reqId
            ]
              <> ["debug" .= dbg | Just dbg <- [mDebugText]]
   in if isInertia
        then
          Wai.responseLBS
            status500
            ( (hContentType, "application/json; charset=utf-8")
                : (hVary, "X-Inertia, Accept")
                : commonHeaders
            )
            jsonBody
        else
          if isApiPath || acceptsJson
            then
              Wai.responseLBS
                status500
                ((hContentType, "application/json; charset=utf-8") : commonHeaders)
                jsonBody
            else
              Wai.responseLBS
                status500
                ((hContentType, "text/html; charset=utf-8") : commonHeaders)
                (rt.obsErrorRenderer.renderHtml500 errRef reqId mDebugText)

rewriteObservabilityRequestHeaders ::
  Bool -> Text -> Maybe SpanContext -> Wai.Request -> Wai.Request
rewriteObservabilityRequestHeaders propagateTrace reqId mSpanCtx req =
  let hdrs1 = setHeader hXRequestId (TE.encodeUtf8 reqId) (Wai.requestHeaders req)
      hdrs2 =
        case (propagateTrace, mSpanCtx) of
          (True, Just spanCtx) -> setHeader hTraceparent (TE.encodeUtf8 (formatTraceparent spanCtx)) hdrs1
          _ -> hdrs1
   in req {Wai.requestHeaders = hdrs2}

attachObservabilityResponseHeaders ::
  Bool -> Text -> Maybe SpanContext -> Wai.Response -> Wai.Response
attachObservabilityResponseHeaders tracingEnabled reqId mSpanCtx =
  Wai.mapResponseHeaders $ \hdrs ->
    let withReqId = setHeader hXRequestId (TE.encodeUtf8 reqId) hdrs
     in case (tracingEnabled, mSpanCtx) of
          (True, Just spanCtx) ->
            setHeader hTraceparent (TE.encodeUtf8 (formatTraceparent spanCtx)) withReqId
          _ -> withReqId

{- | Outermost application observability middleware:
1. Resolves sanitized @X-Request-Id@ and W3C @traceparent@.
2. Starts 'SpanServer' via @obsTracer.withSpan@.
3. Rewrites downstream request headers with canonical @X-Request-Id@ and active @traceparent@.
4. Echoes @X-Request-Id@ (always) and @traceparent@ (when @obsTracingEnabled@) on every response.
5. Measures monotonic @durationMs@, records @http.requests.total@ + @http.request.duration_ms@,
   and emits @http.request.completed@ (path only, never query strings or auth headers).
6. Catches synchronous 'SomeException' ONLY (rethrows 'SomeAsyncException' immediately),
   logs @http.request.unhandled_exception@ with 'ErrorReferenceId' + scrubbed exception details,
   increments @http.errors.unhandled@, and sends 'renderProductionErrorResponse' (guarding against
   double-respond if the downstream handler already committed headers).
-}
withRequestObservabilityMiddleware :: RequestObservabilityRuntime -> Wai.Middleware
withRequestObservabilityMiddleware rt app req respond = do
  reqId <- sanitizeOrMintRequestId req
  let mIncomingParent =
        lookup hTraceparent (Wai.requestHeaders req)
          >>= parseTraceparent . TE.decodeUtf8Lenient
      methodTxt = TE.decodeUtf8Lenient (Wai.requestMethod req)
      pathTxt = TE.decodeUtf8Lenient (Wai.rawPathInfo req)
      spanName = methodTxt <> " " <> pathTxt
      spanAttrs =
        Map.fromList
          [ ("http.method", toJSON methodTxt)
          , ("http.path", toJSON pathTxt)
          , ("requestId", toJSON reqId)
          ]
  t0 <- rt.obsClock.monotonicNsec
  statusRef <- newIORef (Nothing :: Maybe Int)
  isEventStreamRef <- newIORef False
  spanCtxRef <- newIORef (Nothing :: Maybe SpanContext)
  respondedRef <- newIORef False
  outcome <-
    try @SomeException $
      runWithSpan rt.obsTracer SpanServer spanName mIncomingParent spanAttrs $ \spanCtx -> do
        writeIORef spanCtxRef (Just spanCtx)
        let shouldPropagateTrace =
              rt.obsConfig.obsTracingEnabled || maybe False (const True) mIncomingParent
            req' = rewriteObservabilityRequestHeaders shouldPropagateTrace reqId (Just spanCtx) req
            instrumentedRespond resp = do
              writeIORef statusRef (Just (statusCode (Wai.responseStatus resp)))
              let ctVal = maybe "" id (lookup hContentType (Wai.responseHeaders resp))
              writeIORef
                isEventStreamRef
                ("text/event-stream" `T.isInfixOf` T.toLower (TE.decodeUtf8Lenient ctVal))
              let resp' =
                    attachObservabilityResponseHeaders
                      rt.obsConfig.obsTracingEnabled
                      reqId
                      (Just spanCtx)
                      resp
              _ <- atomicModifyIORef' respondedRef (\_ -> (True, ()))
              respond resp'
        app req' instrumentedRespond
  t1 <- rt.obsClock.monotonicNsec
  let durMs = monotonicDiffMs t0 t1
  mSpanCtx <- readIORef spanCtxRef
  let corr =
        LogCorrelation
          { corrRequestId = Just reqId
          , corrJobId = Nothing
          , corrTraceId = fmap (.traceId) mSpanCtx
          , corrSpanId = fmap (.spanId) mSpanCtx
          }
  case outcome of
    Right rr -> do
      mCode <- readIORef statusRef
      isSse <- readIORef isEventStreamRef
      let code = maybe 200 id mCode
          tags =
            Map.fromList
              [ ("method", methodTxt)
              , ("status", T.pack (show code))
              ]
      rt.obsMetrics.recordMetric httpRequestsTotalMetric tags (MetricCounter 1)
      if isSse
        then pure ()
        else rt.obsMetrics.recordMetric httpRequestDurationMsMetric tags (MetricDurationMs durMs)
      if rt.obsConfig.obsRequestLogs
        then
          logWithCorrelation
            rt.obsClock
            rt.obsLogger
            LogInfo
            corr
            (if isSse then "http.sse.completed" else "http.request.completed")
            ( Map.fromList
                [ ("durationMs", toJSON durMs)
                , ("method", toJSON methodTxt)
                , ("path", toJSON pathTxt)
                , ("status", toJSON code)
                ]
            )
        else pure ()
      pure rr
    Left ex
      | isAsyncException ex -> throwIO ex
      | Just (SessionStoreUnavailable reason) <- fromException ex -> do
          let tags =
                Map.fromList
                  [ ("method", methodTxt)
                  , ("status", "503")
                  ]
          rt.obsMetrics.recordMetric httpRequestsTotalMetric tags (MetricCounter 1)
          rt.obsMetrics.recordMetric httpRequestDurationMsMetric tags (MetricDurationMs durMs)
          logWithCorrelation
            rt.obsClock
            rt.obsLogger
            LogWarn
            corr
            "http.session_store.unavailable"
            ( Map.fromList
                [ ("durationMs", toJSON durMs)
                , ("method", toJSON methodTxt)
                , ("path", toJSON pathTxt)
                , ("reason", toJSON (scrubSecretsText rt.obsSecretAudit reason))
                , ("status", toJSON (503 :: Int))
                ]
            )
          alreadyResponded <- atomicModifyIORef' respondedRef (\b -> (True, b))
          if alreadyResponded
            then throwIO ex
            else do
              let rawResp = renderSessionUnavailableResponse req reqId
                  resp503 =
                    attachObservabilityResponseHeaders
                      rt.obsConfig.obsTracingEnabled
                      reqId
                      mSpanCtx
                      rawResp
              respond resp503
      | otherwise -> do
          isSse <- readIORef isEventStreamRef
          alreadyResponded <- atomicModifyIORef' respondedRef (\b -> (True, b))
          if isSse && alreadyResponded
            then do
              mCode <- readIORef statusRef
              let code = maybe 200 id mCode
                  tags =
                    Map.fromList
                      [ ("method", methodTxt)
                      , ("status", T.pack (show code))
                      ]
              rt.obsMetrics.recordMetric httpRequestsTotalMetric tags (MetricCounter 1)
              if rt.obsConfig.obsRequestLogs
                then
                  logWithCorrelation
                    rt.obsClock
                    rt.obsLogger
                    LogInfo
                    corr
                    "http.sse.completed"
                    ( Map.fromList
                        [ ("durationMs", toJSON durMs)
                        , ("method", toJSON methodTxt)
                        , ("path", toJSON pathTxt)
                        , ("status", toJSON code)
                        ]
                    )
                else pure ()
              throwIO ex
            else do
              errRef <- mkErrorReferenceId
              let scrubbedEx = scrubSecretsText rt.obsSecretAudit (T.pack (show ex))
                  tags =
                    Map.fromList
                      [ ("method", methodTxt)
                      , ("status", "500")
                      ]
              rt.obsMetrics.recordMetric
                httpErrorsUnhandledMetric
                (Map.singleton "method" methodTxt)
                (MetricCounter 1)
              rt.obsMetrics.recordMetric httpRequestsTotalMetric tags (MetricCounter 1)
              if isSse
                then pure ()
                else rt.obsMetrics.recordMetric httpRequestDurationMsMetric tags (MetricDurationMs durMs)
              logWithCorrelation
                rt.obsClock
                rt.obsLogger
                LogError
                corr
                "http.request.unhandled_exception"
                ( Map.fromList
                    [ ("durationMs", toJSON durMs)
                    , ("errorReference", toJSON errRef.unErrorReferenceId)
                    , ("exception", toJSON scrubbedEx)
                    , ("method", toJSON methodTxt)
                    , ("path", toJSON pathTxt)
                    , ("status", toJSON (500 :: Int))
                    ]
                )
              if alreadyResponded
                then throwIO ex
                else do
                  let rawErrResp = renderProductionErrorResponse rt req reqId errRef ex
                      errResp =
                        attachObservabilityResponseHeaders
                          rt.obsConfig.obsTracingEnabled
                          reqId
                          mSpanCtx
                          rawErrResp
                  respond errResp

renderSessionUnavailableResponse :: Wai.Request -> Text -> Wai.Response
renderSessionUnavailableResponse req reqId =
  let reqHdrs = Wai.requestHeaders req
      isInertia = lookup "X-Inertia" reqHdrs == Just "true"
      isApiPath =
        case Wai.pathInfo req of
          ("api" : _) -> True
          _ -> False
      acceptsJson = maybe False ("application/json" `BS.isInfixOf`) (lookup hAccept reqHdrs)
      commonHeaders =
        [ (hXRequestId, TE.encodeUtf8 reqId)
        , (hCacheControl, "no-store")
        , ("Retry-After", "5")
        ]
      jsonBody =
        encode $
          object
            [ "error" .= ("Session store temporarily unavailable. Please retry shortly." :: Text)
            , "requestId" .= reqId
            ]
   in if isInertia
        then
          Wai.responseLBS
            status503
            ( (hContentType, "application/json; charset=utf-8")
                : (hVary, "X-Inertia, Accept")
                : commonHeaders
            )
            jsonBody
        else
          if isApiPath || acceptsJson
            then
              Wai.responseLBS
                status503
                ((hContentType, "application/json; charset=utf-8") : commonHeaders)
                jsonBody
            else
              Wai.responseLBS
                status503
                ((hContentType, "text/html; charset=utf-8") : commonHeaders)
                ( renderHtml $
                    H.docTypeHtml $ do
                      H.head $ do
                        H.meta H.! A.charset "utf-8"
                        H.title "503 Service Unavailable"
                      H.body $
                        H.main H.! H.customAttribute "role" "alert" $ do
                          H.h1 "503 Service Unavailable"
                          H.p "Session storage is temporarily unavailable. Please retry shortly."
                )

-- * Liveness and readiness probes

data HealthStatus
  = HealthOk
  | HealthReady
  | HealthDraining
  | HealthNotReady
  deriving stock (Eq, Show)

healthStatusText :: HealthStatus -> Text
healthStatusText st =
  case st of
    HealthOk -> "ok"
    HealthReady -> "ready"
    HealthDraining -> "draining"
    HealthNotReady -> "not_ready"

data ReadinessCheck = ReadinessCheck
  { checkShutdown :: !Text
  -- ^ "accepting" | "draining"
  , checkDatabase :: !Text
  -- ^ "ok" | "unreachable" | "skipped"
  }
  deriving stock (Eq, Show)

instance ToJSON ReadinessCheck where
  toJSON chk =
    object
      [ "database" .= chk.checkDatabase
      , "shutdown" .= chk.checkShutdown
      ]

data ReadinessReport = ReadinessReport
  { readinessStatus :: !HealthStatus
  , readinessService :: !Text
  , readinessChecks :: !ReadinessCheck
  , readinessLatencyMs :: !(Maybe Double)
  }
  deriving stock (Eq, Show)

instance ToJSON ReadinessReport where
  toJSON rep =
    object $
      [ "checks" .= rep.readinessChecks
      , "service" .= rep.readinessService
      , "status" .= healthStatusText rep.readinessStatus
      ]
        <> ["latencyMs" .= lat | Just lat <- [rep.readinessLatencyMs]]

-- | Pure liveness response (never touches @dbPool@; @uptimeSeconds@ derived from monotonic clock).
healthzResponse :: Text -> Double -> Wai.Response
healthzResponse serviceName uptimeSecs =
  Wai.responseLBS
    status200
    [ (hContentType, "application/json; charset=utf-8")
    , (hCacheControl, "no-store")
    ]
    ( encode
        ( object
            [ "service" .= serviceName
            , "status" .= ("ok" :: Text)
            , "uptimeSeconds" .= max 0.0 uptimeSecs
            ]
        )
    )

{- | Runs dialect-compatible @"SELECT 1"@ through 'Data.Pool.withResource' + Persistent 'rawSql'
bounded by 'Haskavel.Core.Lifecycle.raceWithDeadline'.
Works identically on PostgreSQL 16 and SQLite 3.
Catches synchronous exceptions ONLY (rethrows 'SomeAsyncException') and returns a safe
fixed reason (@"unreachable"@) without exposing SQL errors or @DATABASE_URL@ credentials.
-}
checkDatabaseReadiness ::
  Clock ->
  NominalDiffTime ->
  Maybe (Pool SqlBackend) ->
  IO (Either Text Double)
checkDatabaseReadiness _clock _timeout Nothing = pure (Left "unreachable")
checkDatabaseReadiness clock timeout (Just pool) = do
  t0 <- clock.monotonicNsec
  let boundedTimeout = max 0.001 timeout
      runSelectOne =
        withResource pool $ \backend ->
          runReaderT (rawSql "SELECT 1" [] :: ReaderT SqlBackend IO [Single Int]) backend
  probeRes <- try @SomeException (raceWithDeadline boundedTimeout runSelectOne)
  case probeRes of
    Left ex
      | isAsyncException ex -> throwIO ex
      | otherwise -> pure (Left "unreachable")
    Right Nothing -> pure (Left "unreachable")
    Right (Just [Single 1]) -> do
      t1 <- clock.monotonicNsec
      pure (Right (monotonicDiffMs t0 t1))
    Right (Just _) -> pure (Left "unreachable")

{- | Readiness WAI application: checks 'isShuttingDown' FIRST (returning 503 draining without
touching @dbPool@), then invokes 'checkDatabaseReadiness' within @obsReadinessTimeoutMs@.
-}
readyzWaiApp ::
  ObservabilityConfig ->
  Clock ->
  ShutdownHandle ->
  Maybe (Pool SqlBackend) ->
  Wai.Application
readyzWaiApp cfg clock shutdownHandle mPool =
  let timeoutDiff :: NominalDiffTime
      timeoutDiff = fromIntegral (max 1 cfg.obsReadinessTimeoutMs) / 1000
   in readyzWaiAppWithProbe cfg shutdownHandle (checkDatabaseReadiness clock timeoutDiff mPool)

{- | Readiness WAI application accepting a custom probe action (used by 'readyzWaiApp' and
deterministic timeout tests). Always checks 'isShuttingDown' before invoking the probe.
-}
readyzWaiAppWithProbe ::
  ObservabilityConfig ->
  ShutdownHandle ->
  IO (Either Text Double) ->
  Wai.Application
readyzWaiAppWithProbe cfg shutdownHandle runProbe req respond = do
  let isHead = Wai.requestMethod req == methodHead
      mkResp st report =
        Wai.responseLBS
          st
          [ (hContentType, "application/json; charset=utf-8")
          , (hCacheControl, "no-store")
          ]
          (if isHead then LBS.empty else encode report)
  shutting <- isShuttingDown shutdownHandle
  if shutting
    then
      respond $
        mkResp
          status503
          ReadinessReport
            { readinessStatus = HealthDraining
            , readinessService = cfg.obsServiceName
            , readinessChecks = ReadinessCheck {checkShutdown = "draining", checkDatabase = "skipped"}
            , readinessLatencyMs = Nothing
            }
    else do
      probeRes <- runProbe
      case probeRes of
        Right latencyMs ->
          respond $
            mkResp
              status200
              ReadinessReport
                { readinessStatus = HealthReady
                , readinessService = cfg.obsServiceName
                , readinessChecks = ReadinessCheck {checkShutdown = "accepting", checkDatabase = "ok"}
                , readinessLatencyMs = Just latencyMs
                }
        Left reason ->
          respond $
            mkResp
              status503
              ReadinessReport
                { readinessStatus = HealthNotReady
                , readinessService = cfg.obsServiceName
                , readinessChecks = ReadinessCheck {checkShutdown = "accepting", checkDatabase = reason}
                , readinessLatencyMs = Nothing
                }

{- | Multi-probe readiness WAI application extending 'readyzWaiAppWithProbe'
without altering 'ReadinessCheck'. Always checks 'isShuttingDown' before running
any probe, runs every named probe catching synchronous exceptions as
@"unreachable"@, returns @200 ready@ only when all probes succeed, and emits
@503 not_ready@ when any probe fails.
-}
readyzWaiAppWithProbes ::
  ObservabilityConfig ->
  ShutdownHandle ->
  [(Text, IO (Either Text Double))] ->
  Wai.Application
readyzWaiAppWithProbes cfg shutdownHandle probes req respond = do
  let isHead = Wai.requestMethod req == methodHead
      mkResp st payload =
        Wai.responseLBS
          st
          [ (hContentType, "application/json; charset=utf-8")
          , (hCacheControl, "no-store")
          ]
          (if isHead then LBS.empty else encode payload)
  shutting <- isShuttingDown shutdownHandle
  if shutting
    then do
      let checksMap :: Map Text Text
          checksMap =
            Map.fromList $
              ("shutdown", "draining") : [(name, "skipped") | (name, _) <- probes]
      respond $
        mkResp
          status503
          ( object
              [ "checks" .= checksMap
              , "service" .= cfg.obsServiceName
              , "status" .= healthStatusText HealthDraining
              ]
          )
    else do
      results <-
        mapM
          ( \(name, probeAction) -> do
              outcome <- try @SomeException probeAction
              case outcome of
                Left ex
                  | isAsyncException ex -> throwIO ex
                  | otherwise -> pure (name, Left ("unreachable" :: Text))
                Right res -> pure (name, res)
          )
          probes
      let checksMap :: Map Text Text
          checksMap =
            Map.fromList $
              ("shutdown", "accepting")
                : [ (name, either id (const "ok") res)
                  | (name, res) <- results
                  ]
          allOk = all (\(_, res) -> either (const False) (const True) res) results
          totalLatencyMs = sum [lat | (_, Right lat) <- results]
      if allOk
        then
          respond $
            mkResp
              status200
              ( object
                  [ "checks" .= checksMap
                  , "latencyMs" .= totalLatencyMs
                  , "service" .= cfg.obsServiceName
                  , "status" .= healthStatusText HealthReady
                  ]
              )
        else
          respond $
            mkResp
              status503
              ( object
                  [ "checks" .= checksMap
                  , "service" .= cfg.obsServiceName
                  , "status" .= healthStatusText HealthNotReady
                  ]
              )
