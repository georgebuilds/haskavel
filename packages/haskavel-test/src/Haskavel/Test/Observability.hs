{-# LANGUAGE RankNTypes #-}

module Haskavel.Test.Observability (
  CapturingTracer,
  newCapturingTracer,
  capturingTracerCapability,
  readCapturedSpans,
  clearCapturedSpans,
  CapturingMetrics,
  newCapturingMetrics,
  capturingMetricsCapability,
  readCapturedMetrics,
  clearCapturedMetrics,
  assertSpanRecorded,
  assertNoErrorSpans,
  assertMetricRecorded,
  assertLogCorrelated,
  assertNoSecretsInLogs,
) where

import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVarIO, writeTVar)
import Control.Exception (SomeAsyncException, SomeException, fromException, throwIO, try)
import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy qualified as LBS
import Data.IORef (atomicModifyIORef', newIORef)
import Data.Map.Strict (Map)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Haskavel.Observability (
  ActiveSpan (..),
  MetricSample (..),
  MetricsSink (..),
  SpanContext (..),
  SpanKind (..),
  SpanRecord (..),
  SpanStatus (..),
  Tracer (..),
  defaultInMemoryMetricsCapacity,
  inMemoryMetrics,
  newChildSpanContext,
  newRootSpanContext,
  unMetricName,
 )
import Haskavel.Services (Clock (..), LogEntry (..))
import Haskavel.Test.Fakes (CapturingLogger, readCapturedLogs)
import Haskavel.Web.Security (SecretAuditConfig (..), assertNoSecretLeak)
import Test.Hspec (Expectation, expectationFailure)

data CapturingTracer = CapturingTracer
  { ctClock :: !Clock
  , ctSpansVar :: !(TVar [SpanRecord])
  }

newCapturingTracer :: Clock -> IO CapturingTracer
newCapturingTracer clock = do
  spansVar <- newTVarIO []
  pure CapturingTracer {ctClock = clock, ctSpansVar = spansVar}

readCapturedSpans :: CapturingTracer -> IO [SpanRecord]
readCapturedSpans ct = readTVarIO ct.ctSpansVar

clearCapturedSpans :: CapturingTracer -> IO ()
clearCapturedSpans ct = atomically (writeTVar ct.ctSpansVar [])

isAsyncEx :: SomeException -> Bool
isAsyncEx ex =
  case fromException @SomeAsyncException ex of
    Just _ -> True
    Nothing -> False

capturingTracerCapability :: CapturingTracer -> Tracer
capturingTracerCapability ct =
  let startImpl kind name mParent attrs = do
        ctx <-
          case mParent of
            Nothing -> newRootSpanContext True
            Just parent -> newChildSpanContext parent
        startedAt <- ct.ctClock.nowUtc
        t0 <- ct.ctClock.monotonicNsec
        endedRef <- newIORef False
        let endFn status = do
              alreadyEnded <- atomicModifyIORef' endedRef (\b -> (True, b))
              if alreadyEnded
                then pure ()
                else do
                  endedAt <- ct.ctClock.nowUtc
                  t1 <- ct.ctClock.monotonicNsec
                  let durMs =
                        if t1 >= t0
                          then fromIntegral (t1 - t0) / 1_000_000.0
                          else 0.0
                      rec =
                        SpanRecord
                          { spanContext = ctx
                          , spanName = name
                          , spanKind = kind
                          , spanStartedAt = startedAt
                          , spanEndedAt = endedAt
                          , spanDurationMs = durMs
                          , spanStatus = status
                          , spanAttributes = attrs
                          }
                  atomically (modifyTVar' ct.ctSpansVar (<> [rec]))
        pure ActiveSpan {activeSpanContext = ctx, endSpan = endFn}
      withImpl ::
        forall a.
        SpanKind ->
        Text ->
        Maybe SpanContext ->
        Map Text Aeson.Value ->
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
            | isAsyncEx ex -> throwIO ex
            | otherwise -> do
                active.endSpan (SpanError (T.pack (show ex)))
                throwIO ex
   in Tracer {startSpan = startImpl, withSpan = withImpl}

data CapturingMetrics = CapturingMetrics
  { cmSink :: !MetricsSink
  , cmRead :: !(IO [MetricSample])
  , cmClear :: !(IO ())
  }

newCapturingMetrics :: Clock -> IO CapturingMetrics
newCapturingMetrics clock = do
  (sink, readFn, clearFn) <- inMemoryMetrics clock defaultInMemoryMetricsCapacity
  pure CapturingMetrics {cmSink = sink, cmRead = readFn, cmClear = clearFn}

capturingMetricsCapability :: CapturingMetrics -> MetricsSink
capturingMetricsCapability cm = cm.cmSink

readCapturedMetrics :: CapturingMetrics -> IO [MetricSample]
readCapturedMetrics cm = cm.cmRead

clearCapturedMetrics :: CapturingMetrics -> IO ()
clearCapturedMetrics cm = cm.cmClear

-- | Assert at least one captured 'SpanRecord' matches name and 'SpanKind'.
assertSpanRecorded :: CapturingTracer -> SpanKind -> Text -> Expectation
assertSpanRecorded ct expectedKind expectedName = do
  spans <- readCapturedSpans ct
  let matched = any (\s -> s.spanKind == expectedKind && s.spanName == expectedName) spans
  if matched
    then pure ()
    else
      expectationFailure $
        "Expected span ("
          <> show expectedKind
          <> ", "
          <> show expectedName
          <> ") to be recorded; captured: "
          <> show [(s.spanKind, s.spanName, s.spanStatus) | s <- spans]

-- | Assert zero captured spans completed with 'SpanError'.
assertNoErrorSpans :: CapturingTracer -> Expectation
assertNoErrorSpans ct = do
  spans <- readCapturedSpans ct
  let errs = [s | s <- spans, isErr s.spanStatus]
  if null errs
    then pure ()
    else expectationFailure ("Expected zero error spans, but found: " <> show errs)
  where
    isErr (SpanError _) = True
    isErr SpanOk = False

-- | Assert at least one 'MetricSample' matches 'MetricName' and predicate.
assertMetricRecorded :: CapturingMetrics -> Text -> (MetricSample -> Bool) -> Expectation
assertMetricRecorded cm expectedName predicate = do
  samples <- readCapturedMetrics cm
  let matched =
        any (\s -> unMetricName s.metricName == expectedName && predicate s) samples
  if matched
    then pure ()
    else
      expectationFailure $
        "Expected metric "
          <> show expectedName
          <> " matching predicate; captured: "
          <> show [(unMetricName s.metricName, s.metricTags, s.metricValue) | s <- samples]

{- | Assert 'CapturingLogger' contains a 'LogEntry' matching message plus optional
expected @requestId@, optional @jobId@, and optional @traceId@.
-}
assertLogCorrelated ::
  CapturingLogger ->
  Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Expectation
assertLogCorrelated cl expectedMsg mReqId mJobId mTraceId = do
  logs <- readCapturedLogs cl
  let matches e =
        e.logMessage == expectedMsg
          && maybe True (\rid -> e.logRequestId == Just rid) mReqId
          && maybe True (\jid -> e.logJobId == Just jid) mJobId
          && maybe True (\tid -> e.logTraceId == Just tid) mTraceId
  if any matches logs
    then pure ()
    else
      expectationFailure $
        "Expected correlated log entry (message="
          <> show expectedMsg
          <> ", requestId="
          <> show mReqId
          <> ", jobId="
          <> show mJobId
          <> ", traceId="
          <> show mTraceId
          <> "); captured: "
          <> show [(e.logMessage, e.logRequestId, e.logJobId, e.logTraceId) | e <- logs]

{- | Assert zero captured 'LogEntry' messages or serialized JSON fields contain any
'SecretAuditConfig' canary secret value (@SESSION_SECRET@, @DATABASE_URL@ password, etc.).
-}
assertNoSecretsInLogs :: SecretAuditConfig -> CapturingLogger -> Expectation
assertNoSecretsInLogs auditCfg cl = do
  logs <- readCapturedLogs cl
  let canaries =
        [ (T.pack ("canary#" <> show idx), needle)
        | (idx, needle) <- zip [1 :: Int ..] auditCfg.canarySecretValues
        , not (T.null needle)
        ]
      checkEntry entry =
        let fieldsJson = Aeson.toJSON entry.logFields
            serializedFields = TE.decodeUtf8Lenient (LBS.toStrict (Aeson.encode fieldsJson))
            textSurfaces =
              [ ("message", entry.logMessage)
              , ("fields", serializedFields)
              ]
                <> catMaybes
                  [ ("requestId",) <$> entry.logRequestId
                  , ("jobId",) <$> entry.logJobId
                  , ("traceId",) <$> entry.logTraceId
                  ]
            canaryHits =
              [ entry.logMessage <> " [" <> surf <> "] matched " <> label
              | (surf, haystack) <- textSurfaces
              , (label, needle) <- canaries
              , needle `T.isInfixOf` haystack
              ]
            auditHits =
              case assertNoSecretLeak auditCfg fieldsJson of
                Right () -> []
                Left findings -> [entry.logMessage <> " secret audit: " <> T.pack (show findings)]
         in canaryHits <> auditHits
      allFindings = concatMap checkEntry logs
  if null allFindings
    then pure ()
    else
      expectationFailure
        ("Secret leakage detected in captured logs: " <> T.unpack (T.intercalate "; " allFindings))
