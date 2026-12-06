---
description: Correlated structured JSON logging, W3C traceparent parsing, vendor-neutral Tracer and MetricsSink hooks, safe production HTTP 500 ErrorReferenceId responses, /healthz and /readyz probes with graceful-shutdown bypass, and Haskavel.Test.Observability assertions.
---

# Observability and health probes

Haskavel provides structured JSON logging with cross-boundary correlation, vendor-neutral tracing and metrics hooks, redacted HTTP `500` error references, and Kubernetes-ready liveness and readiness probes without pulling OpenTelemetry vendor SDKs, gRPC libraries, or Prometheus server dependencies into `haskavel-core`.

## Correlated structured JSON logging

`Haskavel.Services` defines `LogCorrelation`, `emptyLogCorrelation`, and `logWithCorrelation` at Layer 0 (without importing `Haskavel.Jobs`), alongside additive `logJobId` and `logTraceId` fields on `LogEntry`:

```haskell
data LogCorrelation = LogCorrelation
  { corrRequestId :: !(Maybe Text)
  , corrJobId :: !(Maybe Text)
  , corrTraceId :: !(Maybe Text)
  , corrSpanId :: !(Maybe Text)
  }
```

`stderrJsonLogger` writes one compact UTF-8 JSON object per line to `stderr` with seven fixed top-level keys (`timestamp`, `level`, `message`, `requestId`, `jobId`, `traceId`, and `fields`):

```json
{
  "timestamp": "2026-12-05T16:12:04.182311Z",
  "level": "info",
  "message": "http.request.completed",
  "requestId": "req_7b4f9c2e8a104d55",
  "jobId": null,
  "traceId": "4bf92f3577b34da6a3ce929d0e0e4736",
  "fields": {
    "durationMs": 14.82,
    "method": "POST",
    "path": "/posts/42/publish",
    "spanId": "00f067aa0ba902b7",
    "status": 303
  }
}
```

Existing helpers (`logWithClock`, `logWithLevel`, `logDebug`, `logInfo`, `logWarn`, `logError`) continue to work unchanged, defaulting `jobId` and `traceId` to `null`.

### HTTP to background worker correlation

1. `withRequestObservabilityMiddleware` sanitizes or mints `X-Request-Id` and parses or mints W3C `traceparent`, forwarding the canonical headers downstream so `mkRequestContext` and `mkLazyRequestContext` populate `RequestContext.{requestId, traceId, spanId}` without global state or `unsafePerformIO`.
2. Handlers pass `enqCorrelationId = Just reqCtx.requestId` when calling `enqueueJobTx`, storing it in `job_queue.correlation_id`.
3. `Haskavel.Jobs.Worker` wraps each job run in a `SpanWorker` span and emits `job.claimed`, `job.completed`, `job.retried`, and `job.failed` via `logWithCorrelation` carrying `corrRequestId`, `corrJobId`, `corrTraceId`, and `corrSpanId`.
4. `Haskavel.Schedule` wraps each scheduled task execution in a `SpanScheduler` span and emits correlated `scheduler.task.*` logs.

### Log-safety rules

- **Request ID sanitization (`sanitizeRequestId`)**: Trims outer ASCII spaces, requires length `1..128`, and permits only `[A-Za-z0-9._:-]`. Values containing `\r`, `\n`, `\0`, spaces, quotes, control characters, or exceeding 128 characters are discarded and replaced with a freshly minted 32-character lowercase hex CSPRNG ID.
- **Path-only access logging**: `http.request.completed` and `http.request.unhandled_exception` log `Wai.rawPathInfo` only. Query strings (`Wai.rawQueryString`), `Authorization`, `Cookie`, `Set-Cookie`, CSRF headers, and request bodies are never logged automatically.
- **Secret scrubbing (`scrubSecretsText`)**: Before writing exception diagnostics to logs or development error responses, every configured `SecretAuditConfig` canary (`SESSION_SECRET`, raw `DATABASE_URL`, extracted DB password, and any custom canaries) is replaced with `<REDACTED>`.

## Vendor-neutral tracing and metrics hooks

`Haskavel.Observability` exposes zero-dependency MIT capability records wired directly onto `AppResources` and `AppEnv` (`env.tracer :: Tracer` and `env.metrics :: MetricsSink`):

- **W3C `traceparent`**: `parseTraceparent` accepts strictly `"00-<32 lower hex>-<16 lower hex>-<2 lower hex>"` with non-zero trace and parent IDs, returning `Nothing` on uppercase hex, version `ff`, wrong segment counts, or CRLF injection. `formatTraceparent`, `newRootSpanContext`, and `newChildSpanContext` round-trip and derive child spans cleanly.
- **`Tracer`**: Exposes `startSpan` and rank-2 `withSpan` (with helper `runWithSpan`) across `SpanServer`, `SpanWorker`, `SpanScheduler`, and `SpanInternal`. Built-in implementations include `noopTracer` and `structuredLogTracer` (emitting `obs.span.completed` JSON log lines when `OBS_TRACING_ENABLED=true`).
- **`MetricsSink`**: Exposes `recordMetric` over validated `MetricName` (`mkMetricName`, ASCII `[a-z0-9._-]`, max 128 chars) and `MetricValue` (`MetricCounter`, `MetricGauge`, `MetricDurationMs`). Built-in implementations include `noopMetrics` and `inMemoryMetrics` (a bounded STM ring buffer defaulting to `4096` samples).

To integrate an external OTLP, Datadog, or StatsD exporter later, swap `tracer` and `metrics` on `AppEnv` at startup without editing controllers, actions, jobs, or scheduled tasks:

```haskell
wireCustomObservability :: Tracer -> MetricsSink -> AppEnv -> AppEnv
wireCustomObservability customTracer customMetrics env =
  env
    { tracer = customTracer
    , metrics = customMetrics
    }
```

## Request observability middleware and safe 500 error references

`withRequestObservabilityMiddleware` sits at the outermost layer of the starter application stack (immediately inside `trackInFlightMiddlewareWithBypass` when running under `runServerWithGracefulShutdown`):

1. Resolves canonical `X-Request-Id` and W3C `traceparent` and starts a `SpanServer` span.
2. Echoes `X-Request-Id` on every response and echoes `traceparent` when `OBS_TRACING_ENABLED=true`.
3. Records `http.requests.total` and `http.request.duration_ms` metrics and emits `http.request.completed` when `OBS_REQUEST_LOGS=true`.
4. Catches **synchronous** `SomeException` values only (rethrows `SomeAsyncException` such as `AsyncCancelled` and `ThreadKilled` untouched), mints a CSPRNG `ErrorReferenceId` (`err_<16 lower hex>`), logs `http.request.unhandled_exception` at `LogError` with scrubbed exception details, increments `http.errors.unhandled`, and renders a safe HTTP `500` response with `X-Request-Id`, `X-Error-Reference`, and `Cache-Control: no-store`.

| Request surface | `Production` 500 body | `Development` 500 body (`OBS_EXPOSE_DEBUG_ERRORS=true`) |
| --- | --- | --- |
| JSON API (`/api/*` or `Accept: application/json`) | `{"error":"Internal server error.","errorReference":"err_...","requestId":"..."}` | Same object plus scrubbed `"debug"` string |
| Inertia XHR (`X-Inertia: true`, `Vary: X-Inertia, Accept`) | `{"error":"Internal server error.","errorReference":"err_...","requestId":"..."}` (does not touch `SessionStore`) | Same object plus scrubbed `"debug"` string |
| Browser HTML / HTMX | `StatusErrorViewModel` (`500 Internal Server Error` with `.lh-error-ref` `err_...`, no stack trace or SQL) | Same page with HTML-escaped, secret-scrubbed `.lh-error-debug` summary |

Setting `OBS_EXPOSE_DEBUG_ERRORS=true` with `APP_ENV=production` fails startup with `UnsafeProductionDefault`.

## Liveness (`/healthz`), readiness (`/readyz`), and shutdown bypass

Haskavel separates liveness from readiness so brief database blips or rolling deploys stop traffic cleanly without causing container restart loops:

| Endpoint | Condition | Status & headers | JSON body |
| --- | --- | --- | --- |
| `GET`/`HEAD /healthz` | Process alive (never queries `dbPool`, even during DB outage or shutdown) | `200 OK`, `Cache-Control: no-store` | `{"status":"ok","service":"haskavel","uptimeSeconds":124.5}` |
| `GET`/`HEAD /readyz` | Shutdown draining (`isShuttingDown == True`, checked first with zero DB query) | `503 Service Unavailable`, `Cache-Control: no-store` | `{"status":"draining","service":"haskavel","checks":{"shutdown":"draining","database":"skipped"}}` |
| `GET`/`HEAD /readyz` | Accepting traffic and `SELECT 1` succeeds within `OBS_READINESS_TIMEOUT_MS` (PostgreSQL 16 or SQLite 3) | `200 OK`, `Cache-Control: no-store` | `{"status":"ready","service":"haskavel","checks":{"shutdown":"accepting","database":"ok"},"latencyMs":1.42}` |
| `GET`/`HEAD /readyz` | Accepting traffic, but `dbPool` is missing, unreachable, or exceeds `OBS_READINESS_TIMEOUT_MS` | `503 Service Unavailable`, `Cache-Control: no-store` | `{"status":"not_ready","service":"haskavel","checks":{"shutdown":"accepting","database":"unreachable"}}` |
| `GET`/`HEAD /api/health` | Legacy compatibility endpoint | `200 OK` | `{"status":"ok"}` |

### Graceful shutdown probe bypass

In `Haskavel.Core.Lifecycle`, `runServerWithGracefulShutdown` wraps Warp with `trackInFlightMiddlewareWithBypass isHealthProbeRequest`:

- `GET` and `HEAD` requests to `/healthz` and `/readyz` bypass the generic shutdown `503` guard and do not increment `inFlightVar`, so continuous orchestrator probes never stall `drainInFlight`.
- Calling `markDraining` or receiving `SIGTERM`/`SIGINT` (`requestShutdown`) immediately flips `/readyz` to `503` (`"status":"draining"`, `"database":"skipped"`) while `/healthz` stays `200` and ordinary new requests receive `503` (`"Server is shutting down"`).
- `Haskavel.RateLimit` and `Haskavel.Web.Security` exempt `GET`/`HEAD` `/healthz` and `/readyz` from rate limiting and CSRF checks, and all three health endpoints declare `Access 'PublicAccess` in `route:list --json`.

## Testing observability with `Haskavel.Test.Observability`

`Haskavel.Test` re-exports `Haskavel.Test.Observability` with deterministic STM fakes that require no external telemetry daemon:

- `newCapturingTracer` / `capturingTracerCapability` / `readCapturedSpans` / `clearCapturedSpans`
- `newCapturingMetrics` / `capturingMetricsCapability` / `readCapturedMetrics` / `clearCapturedMetrics`
- `assertSpanRecorded`, `assertNoErrorSpans`, `assertMetricRecorded`
- `assertLogCorrelated` (verifies `logMessage`, `logRequestId`, `logJobId`, and `logTraceId`)
- `assertNoSecretsInLogs` (verifies zero `SecretAuditConfig` canaries or forbidden keys appear in any captured log message, correlation ID, or JSON field)

`mkTestAppEnv` initializes `tracer = noopTracer` and `metrics = noopMetrics` by default so existing test suites stay fast and unchanged; observability tests can swap in capturing fakes directly on `AppEnv`.

## Related pages

- [Environment variables](/reference/configuration) lists every `OBS_*` key, bound, default, and `Production` safety rule.
- [Errors and status codes](/reference/error-handling) covers `ErrorReferenceId` `500` responses alongside `AppHttpError` and shutdown `503`.
- [Configuration and lifecycle](/guide/configuration-and-lifecycle) details `ResourceScope`, `ShutdownHandle`, and graceful draining.
- [Queues and background jobs](/guide/queues-and-jobs) explains `job_queue.correlation_id` handoff into worker processes.
