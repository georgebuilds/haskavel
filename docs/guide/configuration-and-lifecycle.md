---
description: Configure Haskavel applications with applicative environment validation, redacted Secret types, AppM and WebM capabilities, signed cookie sessions, ResourceScope LIFO cleanups, request timeouts, bounded concurrency, and graceful SIGTERM draining.
---

# Configuration and lifecycle

`haskavel-core` provides fail-fast applicative configuration validation, secret redaction, concrete `AppM` and `WebM` monads over replaceable capability records, signed cookie sessions with CSRF protection, and exception-safe startup and shutdown lifecycle primitives.

## Environment precedence and `.env` loading

`Haskavel.Config.loadConfigSource` merges configuration sources in three strict precedence tiers:

1. **Live process environment (`System.Environment.getEnvironment`)**: Highest precedence. An explicit empty value (`KEY=""`) in the live process environment is preserved as present-but-empty and rejected by required validators rather than silently falling back to `.env`.
2. **Optional local `.env` file**: Defaults to `.env` in the working directory, or an explicit path via `HASKAVEL_ENV_FILE`. A missing default `.env` file is ignored cleanly so production containers can pass live environment variables directly. An explicit `HASKAVEL_ENV_FILE` that is missing, unreadable, invalid UTF-8, or syntactically malformed fails startup with `DotEnvParseError`.
3. **Mode-aware typed defaults**: Permitted only for non-secret operational settings and local `development` or `test` convenience values.

The `.env` parser (`parseDotEnv`) supports blank lines, `#` full-line comments, optional `export ` prefixes, single-quoted literals, double-quoted strings with `\n`, `\r`, `\t`, `\"`, and `\\` escapes, and inline `#` comments outside quotes.

## Applicative validation and production safety

`EnvReader` validates fields applicatively rather than short-circuiting on the first missing or malformed key. When `starter` boots (`starter/app/Config.hs`), `decodeCoreConfig`, application settings (`SUPPORT_EMAIL`, `POSTS_PER_PAGE`, `STORAGE_LOCAL_ROOT`, `UPLOAD_MAX_FILE_BYTES`, `UPLOAD_MAX_REQUEST_BYTES`), and every registered extension's `extConfig` run in a single pass. If any error occurs, `loadStarterConfigOrExit` prints redacted field diagnostics to `stderr` and exits with code `2` before opening sockets or database pools.

| Environment key | `CoreConfig` field | Dev / Test default | Production rule |
| --- | --- | --- | --- |
| `APP_ENV` | `appEnv` | `development` | `development \| test \| production`; unknown values fail with `InvalidEnvValue`. |
| `APP_NAME` | `appName` | `"Haskavel"` | Non-blank UTF-8 text. |
| `APP_BASE_URL` (alias `APP_URL`) | `appBaseUrl` | `"http://127.0.0.1:3000"` | Required; must use `https://` without trailing slash unless `APP_ALLOW_INSECURE_BASE_URL=true`. |
| `HTTP_HOST` | `server.host` | `"127.0.0.1"` | Defaults to `"0.0.0.0"` in `production`. |
| `PORT` | `server.port` | `3000` | Integer in `1..65535`. |
| `HTTP_REQUEST_TIMEOUT_SECONDS` | `server.requestTimeout` | `30` | Positive seconds (`> 0`). |
| `HTTP_MAX_BODY_BYTES` | `server.maxRequestBodyBytes` | `1048576` | Integer `>= 1024` bytes. |
| `SHUTDOWN_TIMEOUT_SECONDS` | `server.gracefulShutdownTimeout` | `15` | Positive seconds (`> 0`). |
| `TRUST_PROXY_HEADERS` | `server.trustProxyHeaders` | `False` | `true \| false \| 1 \| 0 \| yes \| no`. When `true` in `production`, `TRUSTED_PROXY_CIDRS` must be non-empty. |
| `TRUSTED_PROXY_CIDRS` | `server.trustedProxyCidrs` | `""` (empty) | Comma-separated IPv4 (`a.b.c.d/0..32`) or IPv6 (`addr/0..128`) CIDRs; invalid entries fail with `InvalidEnvValue`; empty list with `TRUST_PROXY_HEADERS=true` in `production` fails with `UnsafeProductionDefault`. |
| `DATABASE_URL` | `databaseUrl` | Local dev URI | Required; omitting or reusing the dev placeholder fails with `UnsafeProductionDefault`. |
| `SESSION_SECRET` | `sessionSecret` | Local dev key | Required, minimum 32 UTF-8 bytes; omitting or reusing a dev placeholder fails with `UnsafeProductionDefault`. |
| `ASSET_VERSION` | `assetVersion` | `"dev"` | Defaults to `"v1"` in `production`. |
| `DB_POOL_MAX_CONNECTIONS` (alias `DB_POOL_MAX`) | `pool.maxConnections` | `4` (dev) / `2` (test) | Defaults to `10`; integer in `1..200`. |
| `DB_POOL_IDLE_SECONDS` | `pool.idleSeconds` | `30` | Defaults to `60`; seconds `>= 1`. |
| `DB_POOL_STRIPES` | `pool.stripeCount` | `Nothing` | Optional integer in `1..64`. |
| `LOG_LEVEL` | `logLevel` | `debug` (dev) / `warn` (test) | Defaults to `info`; `debug \| info \| warn \| error`. |
| `SESSION_DRIVER` | `auth.sessionDriver` | `postgres` (dev) / `memory` (test) | Must be `postgres`; setting `memory` fails with `UnsafeProductionDefault`. |
| `SESSION_IDLE_MINUTES` | `auth.sessionIdleTimeout` | `120` | Positive integer minutes (`>= 1`). |
| `SESSION_ABSOLUTE_HOURS` | `auth.sessionAbsoluteLifetime` | `168` | Positive integer hours (`>= 1`); must be `>= SESSION_IDLE_MINUTES`. |
| `AUTH_ARGON2_MEMORY_KIB` | `auth.argon2MemoryKiB` | `19456` (dev) / `1024` (test) | Must be `>= 19456` KiB in `production`; lower values fail with `UnsafeProductionDefault`. |
| `AUTH_ARGON2_ITERATIONS` | `auth.argon2Iterations` | `2` (dev) / `1` (test) | Must be `>= 2` in `production`; lower values fail with `UnsafeProductionDefault`. |
| `AUTH_ARGON2_PARALLELISM` | `auth.argon2Parallelism` | `1` | Integer in `1..4`. |
| `AUTH_HASH_CONCURRENCY` | `auth.hashConcurrency` | `2` | Integer in `1..16`; caps concurrent Argon2id calls via `BoundedRunner`. |
| `AUTH_LOGIN_MAX_ATTEMPTS` | `auth.loginMaxAttempts` | `5` | Integer in `1..100`; failed attempts per email+IP window. |
| `AUTH_LOGIN_WINDOW_SECONDS` | `auth.loginWindowSeconds` | `900` | Seconds `>= 10`. |
| `AUTH_VERIFY_TOKEN_TTL_MINUTES` | `auth.verifyTokenTtl` | `60` | Integer in `5..1440`. |
| `AUTH_RESET_TOKEN_TTL_MINUTES` | `auth.resetTokenTtl` | `60` | Integer in `5..1440`. |
| `MAIL_DRIVER` | `mail.mailDriver` | `capture` (dev) / `log` (test) | Defaults to `log`; setting `capture` fails startup with `UnsafeProductionDefault`. |
| `MAIL_FROM_ADDRESS` | `mail.mailFromAddress` | `"noreply@example.test"` | Required non-placeholder address; omitting or reusing `"noreply@example.test"` fails with `UnsafeProductionDefault`. Rejects CRLF/NUL in all modes. |
| `MAIL_FROM_NAME` | `mail.mailFromName` | Falls back to `APP_NAME` | Falls back to `APP_NAME`; rejects blank text and CRLF/NUL characters. |
| `MAIL_CAPTURE_DIR` | `mail.mailCaptureDir` | `"storage/mail-capture"` | Validated against NUL bytes and `..` traversal segments; unused unless `MAIL_DRIVER=capture`. |
| `SCHEDULER_DISTRIBUTED_LOCKS` | `schedule.schedulerDistributedLocks` | `False` | Defaults to `True` on PostgreSQL 16 in `production` and `False` on SQLite; setting `true` on SQLite fails with `UnsafeProductionDefault`. |
| `SCHEDULER_TICK_SECONDS` | `schedule.schedulerTickSeconds` | `15` | Bounded positive seconds in `1..3600`. |
| `SCHEDULER_LEASE_SECONDS` | `schedule.schedulerLeaseSeconds` | `120` | Bounded positive seconds in `5..86400`. |
| `CACHE_DRIVER` | `cache.cacheDriver` | `memory` | Defaults to `postgres` in `production`; setting `memory` in `production` fails with `UnsafeProductionDefault` unless `ALLOW_LOCAL_STATE_IN_PRODUCTION=true`. |
| `CACHE_DEFAULT_TTL_SECONDS` | `cache.cacheDefaultTtlSeconds` | `300` | Positive seconds (`>= 1`). |
| `RATE_LIMIT_DRIVER` | `rateLimit.rateLimitDriver` | `memory` | Defaults to `postgres` in `production`; setting `memory` in `production` fails with `UnsafeProductionDefault` unless `ALLOW_LOCAL_STATE_IN_PRODUCTION=true`. |
| `RATE_LIMIT_API_MAX_REQUESTS` / `RATE_LIMIT_API_WINDOW_SECONDS` | `rateLimit.apiMaxRequests` / `apiWindowSeconds` | `60` / `60` | Bounded `1..100000` requests per `1..86400` seconds. |
| `RATE_LIMIT_WEB_MAX_REQUESTS` / `RATE_LIMIT_WEB_WINDOW_SECONDS` | `rateLimit.webMaxRequests` / `webWindowSeconds` | `120` / `60` | Bounded `1..100000` requests per `1..86400` seconds. |
| `ALLOW_LOCAL_STATE_IN_PRODUCTION` | `allowLocalStateInProduction` | `False` | Explicit single-instance opt-in permitting `CACHE_DRIVER=memory` or `RATE_LIMIT_DRIVER=memory` in `production`; logs a `LogWarn` alert during `acquireCoreResources`. |
| `OBS_SERVICE_NAME` | `observability.obsServiceName` | Slug of `APP_NAME` | Non-blank ASCII `[a-z0-9._-]` (max 64 chars); control characters fail with `InvalidEnvValue`. |
| `OBS_REQUEST_LOGS` | `observability.obsRequestLogs` | `True` | Boolean; controls `http.request.completed` structured access logs. |
| `OBS_TRACING_ENABLED` | `observability.obsTracingEnabled` | `True` | Boolean; gates `structuredLogTracer` span emission and `traceparent` response headers. |
| `OBS_READINESS_TIMEOUT_MS` | `observability.obsReadinessTimeoutMs` | `1500` | Bounded integer in `100..30000` ms capping `SELECT 1` inside `GET /readyz`. |
| `OBS_EXPOSE_DEBUG_ERRORS` | `observability.obsExposeDebugErrors` | `True` (dev/test) / `False` (prod) | Setting `true` in `production` fails startup with `UnsafeProductionDefault`. |

`computeConfigFingerprint` hashes all resource-affecting fields (including pool settings, trusted proxy CIDRs, database URL, session secret, and mail settings) with SHA-256 Base16 via `crypton`, while `renderRedactedSummary` prints a safe startup banner with credentials masked.

## `Secret` and `DatabaseUrl` protection

`Haskavel.Config.Secret` hides the `Secret` and `DatabaseUrl` data constructors from its export list:

- `Show (Secret a)` always renders `"<REDACTED>"`.
- `ToJSON (Secret a)`, `ToJSON DatabaseUrl`, `ToJSON ObjectKey`, `HasContract (Secret a)`, `HasContract DatabaseUrl`, and `HasContract ObjectKey` fail compilation via `GHC.TypeLits.TypeError`, preventing accidental serialization in API responses, shared contracts, Inertia props, or JSON logs. See [Policies and browser security defaults](/guide/policies-and-security) and [File uploads and local storage](/guide/uploads-and-storage) for route policies, trusted-proxy CIDR handling, and prop redaction.
- `eqSecretBytes` and `eqSecretText` compare secret material in constant time using `Data.ByteArray.constEq` from `ram`.
- `redactDatabaseUrl` masks passwords in both `postgresql://user:pass@host/db` URIs and `password=...` libpq strings.

## `AppM`, `WebM`, capabilities, and test fakes

Business actions run in `AppM` (`ReaderT AppEnv IO`) and HTTP handlers run in `WebM` (`ReaderT RequestContext AppM`) without a string-keyed service container or ambient task-local state:

- `AppEnv` holds immutable capability records (`Clock`, `Logger`, `Mailer`, `Storage`, `CacheStore`, `RateLimiter`, `Tracer`, `MetricsSink`) alongside `CoreConfig`, `Maybe (Pool SqlBackend)`, `SessionStore`, and `ShutdownHandle`.
- `Haskavel.Services` provides default runtime constructors: `systemClock`, `stderrJsonLogger`, `noopLogger`, `logCaptureMailer`, and `localDiskStorage`, plus `mkObjectKey` which rejects empty keys, absolute paths, `..` traversal segments, backslashes, and NUL bytes. `Haskavel.Mail` adds `fileCaptureMailer`, `mailerFromConfig`, and the development-only `/_dev/mail` preview mount (see [Typed mail and local capture](/guide/mail-and-capture)).
- `hoistAppMToHandler` and `hoistWebMToHandler` map synchronous `AppHttpError` values (`NotFoundError`, `ValidationError`, `UnauthorizedError`, `ForbiddenError`, `ConflictError`, `RequestTimeoutError`, `PayloadTooLargeError`) to JSON Servant `ServerError` responses while letting `SomeAsyncException` propagate unmodified.
- `Haskavel.Test` supplies deterministic STM-backed fakes (`FakeClock`, `CapturingLogger`, `CapturingMailer`, `InMemoryStorage`), `mkTestAppEnv`, and `mkTestRequestContext` so tests run in process without PostgreSQL or network access.

## Signed cookie sessions, CSRF, and one-hop flash

`Haskavel.Web.Session` backs sessions with a replaceable `SessionStore` capability (`postgresSessionStore` over `auth_session` in development and production, or `newInMemorySessionStore` in unit tests). It signs `haskavel_session` cookies with HMAC-SHA256 using `Secret ByteString` and emits a matching `XSRF-TOKEN` cookie (`SameSite=Lax`, `Path=/`, `HttpOnly` on `haskavel_session`, and `Secure` in `Production`):

- `resolveOrInitSession` verifies cookie signatures in constant time, enforces idle and absolute expiry via `Clock`, and mints a fresh guest session on missing, expired, revoked, or tampered cookies.
- `rotateHandleSession` and `revokeHandleSession` update the active `IORef ActiveSessionState` so outgoing `Set-Cookie` headers emit freshly rotated cookies or `Max-Age=0` cleared cookies automatically.
- `checkRequestCsrf` validates `X-XSRF-TOKEN`, `X-CSRF-Token`, or form `_token` values via `verifyCsrfConstantTime`.
- `FlashBag` carries `flashSuccess`, `flashNotice`, `flashError`, `pendingErrors`, sanitized `intendedUrl`, and secret-stripped `oldInput` (filtering keys matching `password`, `secret`, `token`, `csrf`, `cvv`, `api_key`, and related patterns). `popFlashBag` consumes one-shot flashes while preserving `intendedUrl` until login completes. See [Authentication and sessions](/guide/authentication-and-sessions) for the full auth lifecycle.

## Scoped lifecycle, timeouts, bounded concurrency, and graceful shutdown

`Haskavel.Core.Lifecycle` coordinates process startup, request deadlines, concurrency ceilings, and rolling deploys:

- **`ResourceScope`**: `acquireInScope` acquires resources under `mask` and registers cleanups atomically. `releaseResourceScope` executes registered cleanups in strict LIFO order inside `uninterruptibleMask_`, is idempotent if called twice, continues running remaining cleanups if one finalizer throws a synchronous exception, and preserves `SomeAsyncException`.
- **`withRequestTimeout`**: Races each request against `server.requestTimeout`. On timeout, cancels the handler thread cleanly (running any `bracket` cleanups), logs a `LogWarn` entry, and sends HTTP `504 Gateway Timeout` once without double-responding.
- **`withMaxRequestBody` and `withMaxRequestBodyPolicy`**: Rejects both `Content-Length` and chunked bodies exceeding the configured limit with HTTP `413 Payload Too Large`. `withMaxRequestBodyPolicy` computes per-route limits without buffering chunked uploads in memory so attachment upload endpoints can allow `UPLOAD_MAX_REQUEST_BYTES` (`10 MiB`) while standard endpoints remain capped at `HTTP_MAX_BODY_BYTES` (`1 MiB`).
- **`BoundedRunner`**: Enforces an explicit concurrency ceiling via STM permits (`withBoundedPermit`, `mapConcurrentlyBounded`), cancels sibling tasks when one item fails, and restores all permits via `bracket_`. Callers executing database work should size limits below the connection pool ceiling (`<= max 1 (pool.maxConnections - 2)`).
- **Graceful `SIGINT` and `SIGTERM` shutdown**: `installShutdownHandlers` hooks POSIX `SIGINT` and `SIGTERM` into `ShutdownHandle` (and `markDraining` flips readiness before closing the listener). `runServerWithGracefulShutdown` wraps Warp with `trackInFlightMiddlewareWithBypass isHealthProbeRequest` so ordinary traffic receives HTTP `503` with `Connection: close` once shutdown begins while `GET`/`HEAD` `/healthz` (`200`) and `/readyz` (`503` with `"status":"draining"`) remain reachable without incrementing `inFlightVar`. Warp stops accepting new sockets, drains active requests via `drainInFlight` up to `server.gracefulShutdownTimeout`, cancels scoped background tasks (`spawnScopedTask`), and unwinds `ResourceScope` cleanups in LIFO order before exiting `0`. See [Observability and health probes](/guide/observability-and-health) for full probe semantics.

The in-flight middleware releases each admitted request when it finishes, throws, or is canceled. It masks admission through cleanup registration. The application and response callbacks retain the caller’s masking state.

## Running the starter server

Start the root starter server using `starter/.env.example` as a template:

```sh
cp starter/.env.example .env
cabal run exe:application
```

Verify the health endpoint in another terminal, then press `Ctrl+C` or send `SIGTERM` to observe graceful shutdown:

```sh
curl -fsS http://127.0.0.1:3000/healthz
```

Verify compile-time `Secret` JSON rejection:

```sh
cabal exec -- ghc -fno-code -package haskavel-core packages/haskavel-core/test/CompileFail/SecretToJsonFail.hs
```
