---
description: How Haskavel turns failures into HTTP responses, including AppHttpError status codes and JSON bodies, validation error bags, CSRF 419, Inertia 409 version conflicts, timeout 504, body limit 413, shutdown 503, dev compile-error 503, and transaction errors.
---

# Errors and status codes

Haskavel separates **expected** failures, which are values your code returns or throws on purpose, from **unexpected** failures, which are bugs or infrastructure problems. Expected failures always become a specific HTTP status with a predictable body. This page lists every one.

## Quick reference

| Status | Produced by | Body |
| --- | --- | --- |
| `303 See Other` | A `BrowserForm` or `BrowserDelete` handler returning `redirectSeeOther` | Empty, with `Location` |
| `400 Bad Request` | Servant, when a JSON API request body does not decode | Servant's plain-text decoder message |
| `401 Unauthorized` | `UnauthorizedError msg` | `{"error": msg}` |
| `403 Forbidden` | `ForbiddenError msg` | `{"error": msg}` |
| `404 Not Found` | `NotFoundError msg`, or no matching route | `{"error": msg}` for `NotFoundError` |
| `409 Conflict` | `ConflictError msg` | `{"error": msg}` |
| `409 Conflict` | Inertia request with a stale `X-Inertia-Version` | Empty, with `X-Inertia-Location` |
| `413 Payload Too Large` | `withMaxRequestBody`, or `PayloadTooLargeError` | `{"error": "Request body exceeds limit", "maxBytes": N}` |
| `419 Page Expired` | `PageExpiredError`, or a browser/API mutation with a missing or wrong CSRF token | `Errors/Status` (`X-Inertia: true` + `Vary: X-Inertia, Accept`) on Inertia requests, `{"error": "CSRF token mismatch."}` JSON on `/api/*`, or a `419 Page Expired` HTML document on `/html/*` |
| `422 Unprocessable Entity` | `ValidationError fields` or `FieldValidationError fe` | `{"errors": {"field": "message"}}` (plus `"fieldErrors"` for `FieldValidationError`) |
| `422 Unprocessable Entity` | A `BrowserForm` body that does not match its contract | `Errors/Status` with `X-Inertia: true` on Inertia requests, or `{"error": "<decoder message>"}` for non-Inertia clients |
| `429 Too Many Requests` | `TooManyRequestsError retryAfter msg` or `withRateLimitMiddleware` | `{"error": msg, "retryAfterSeconds": N}` with `Retry-After` header |
| `500 Internal Server Error` | Unhandled synchronous exception caught by `withRequestObservabilityMiddleware` | Redacted HTML (`StatusErrorViewModel`), Inertia JSON (`Vary: X-Inertia, Accept`), or API JSON with `errorReference` (`err_<16-hex>`), `requestId`, `X-Error-Reference`, `X-Request-Id`, and `Cache-Control: no-store` |
| `503 Service Unavailable` | `GET /readyz` during shutdown drain or database unreachability/timeout | `{"status":"draining",...}` or `{"status":"not_ready",...}` with `Cache-Control: no-store` |
| `503 Service Unavailable` | An ordinary request that arrives after shutdown begins | `{"error": "Server is shutting down"}`, with `Connection: close` |
| `503 Service Unavailable` | `haskavel dev` while the last reload failed under `pause` | HTML or JSON compile diagnostic |
| `504 Gateway Timeout` | `withRequestTimeout`, or `RequestTimeoutError` | `{"error": "Request timed out"}` or plain text |

All JSON error bodies use `Content-Type: application/json; charset=utf-8`.

## `AppHttpError`

Handlers in `AppM` and `WebM` signal expected HTTP outcomes by throwing an `AppHttpError`, defined in `Haskavel.Core.App`:

```haskell
data AppHttpError
  = NotFoundError !Text
  | ValidationError !(Map Text Text)
  | FieldValidationError !FieldErrors
  | UnauthorizedError !Text
  | ForbiddenError !Text
  | ConflictError !Text
  | StaleVersionConflict !Text !Int64
  | PageExpiredError !Text
  | TooManyRequestsError !NominalDiffTime !Text
  | RedirectSeeOtherError !Text
  | RequestTimeoutError !NominalDiffTime
  | PayloadTooLargeError !Int64
```

| Constructor | Status | JSON body / headers |
| --- | --- | --- |
| `NotFoundError msg` | `404` | `{"error": msg}` |
| `ValidationError fields` | `422` | `{"errors": fields}` |
| `FieldValidationError fe` | `422` | `{"error": "Validation failed.", "errors": firstFieldErrors fe, "fieldErrors": allFieldErrors fe}` |
| `UnauthorizedError msg` | `401` | `{"error": msg}` |
| `ForbiddenError msg` | `403` | `{"error": msg}` |
| `ConflictError msg` | `409` | `{"error": msg}` |
| `StaleVersionConflict msg currentVer` | `409` | `{"error": msg, "code": "stale_version", "currentVersion": "<currentVer>"}` |
| `PageExpiredError msg` | `419` | `{"error": msg}` |
| `TooManyRequestsError retryAfter msg` | `429` | `{"error": msg, "retryAfterSeconds": N}` with `Retry-After: N` |
| `RedirectSeeOtherError loc` | `303` | Empty body with `Location: loc` |
| `RequestTimeoutError _` | `504` | `{"error": "Request timed out"}` |
| `PayloadTooLargeError limit` | `413` | `{"error": "Request body exceeds limit", "maxBytes": limit}` |

`hoistAppMToHandler` and `hoistWebMToHandler` catch **only synchronous** `AppHttpError` exceptions. Every other exception propagates. In particular, asynchronous exceptions, such as the cancellation `withRequestTimeout` uses, are never converted into a response by the hoisting layer. That keeps cancellation reliable and guarantees each request is answered once.

Throw from a handler with `liftIO (throwIO (NotFoundError "Post not found"))`, as the starter's controllers do. From `AppM` code that looks up a `Maybe`, `requireFoundOrThrow "Post not found" mValue` does the same thing in one call.

## Validation errors

Validation is a pure applicative function that returns every field error at once, for example `validateUpdatePost :: UpdatePostInput -> Validation FieldErrors ValidatedPostPatch`. What happens to `VFailure` depends on the surface.

### JSON API routes

Throw `FieldValidationError` (or `ValidationError`). The client receives `422`:

```json
{"error": "Validation failed.", "errors": {"title": "Title cannot be blank.", "wordBudget": "Word budget must be positive."}, "fieldErrors": {"title": ["Title cannot be blank."], "wordBudget": ["Word budget must be positive."]}}
```

The starter's `apiPatch` handler shows the pattern. API routes run in `WebM` so they enforce session authentication and CSRF checks while still returning JSON errors instead of redirects.

### Browser and Inertia routes

Write the errors to the session and redirect back. The next page render includes them:

```haskell
VFailure fieldErrors -> do
  flashFieldErrors fieldErrors
  redirectSeeOther (webLinks.posts.edit pid)
```

1. The `PUT` returns `303 See Other` to the edit page.
2. The browser follows the redirect with a `GET`.
3. The page props include `errors.title` and the rest of the map. Flash data, including errors and secret-stripped old input, is consumed on that single read and cleared.

If the request carries `X-Inertia-Error-Bag: postEdit`, the errors are nested under that bag name, for example `errors.postEdit.title`, so two forms on one page do not collide. Partial reloads always keep `errors`, `flash`, and `csrfToken` in the response.

## CSRF and `419`

All mutating requests (`POST`, `PUT`, `PATCH`, and `DELETE`) across both browser routes (`Routes.Web`) and session-authenticated JSON API routes (`Routes.Api`) pass through `verifyBrowserCsrfMiddleware` under `withBrowserSecurityDefaults` (where the starter default is `csrfExemptMatcher = const False`). Browser clients send the value of the `XSRF-TOKEN` cookie back in `X-XSRF-TOKEN` or `X-CSRF-Token` (which Inertia and Axios do automatically), or in a `_token` form/multipart field. The comparison runs in constant time. A missing, cross-origin, or mismatched token returns `419 Page Expired` (`Errors/Status` with `X-Inertia: true` and `Vary: X-Inertia, Accept` for Inertia requests, JSON on `/api/*`, or HTML on `/html/*`) and the handler never executes, so no state changes. Applications with cookie-less token-authenticated API routes can opt specific paths out through `csrfExemptMatcher`.

## Inertia version conflicts

When an Inertia request (`X-Inertia: true`) arrives with an `X-Inertia-Version` that does not match `ASSET_VERSION`, the server replies `409 Conflict` with an `X-Inertia-Location` header and an empty body. The Inertia client then performs a full page load to pick up new assets.

## Request limits

### Body size: `413`

`withMaxRequestBody` rejects a body larger than `HTTP_MAX_BODY_BYTES`, whether the client sends a `Content-Length` header or streams a chunked body. The downstream handler does not run:

```json
{"error": "Request body exceeds limit", "maxBytes": 1048576}
```

### Deadline: `504`

`withRequestTimeout` races every request against `HTTP_REQUEST_TIMEOUT_SECONDS`. On timeout it cancels the handler thread, which runs any `bracket` cleanups and rolls back an open transaction, logs an `http.request.timeout` warning with the method, path, and limit, and responds exactly once. Requests that send `X-Inertia: true` or accept `application/json` get `{"error": "Request timed out"}`. Other requests get a plain-text `Request timed out`.

## Unhandled exceptions: `500` and `ErrorReferenceId`

`withRequestObservabilityMiddleware` catches **only synchronous** `SomeException` values that escape downstream handlers (`SomeAsyncException` such as `AsyncCancelled` and `ThreadKilled` always propagates untouched). For each unhandled synchronous exception, it:

1. Mints a CSPRNG `ErrorReferenceId` (`err_<16 lowercase hex>`) via `mkErrorReferenceId`.
2. Scrubs `SecretAuditConfig` canaries from the exception text using `scrubSecretsText` and logs `http.request.unhandled_exception` at `LogError` with matching `requestId`, `traceId`, `spanId`, and `errorReference`.
3. Responds with HTTP `500`, `X-Request-Id`, `X-Error-Reference`, and `Cache-Control: no-store`:
   - **Production (`APP_ENV=production`)**: Never exposes stack traces, SQL statements, file paths, or exception messages. API and Inertia requests receive `{"error":"Internal server error.","errorReference":"err_...","requestId":"..."}`; browser requests receive `StatusErrorViewModel` showing the reference token only.
   - **Development / Test (`OBS_EXPOSE_DEBUG_ERRORS=true`)**: Includes a secret-scrubbed diagnostic summary (`"debug"` in JSON responses and HTML-escaped `.lh-error-debug` in browser responses). Setting `OBS_EXPOSE_DEBUG_ERRORS=true` in `Production` is rejected at startup with `UnsafeProductionDefault`.

## Shutdown and readiness: `503`

After `SIGINT`, `SIGTERM`, or `markDraining`, `trackInFlightMiddlewareWithBypass isHealthProbeRequest` answers ordinary new requests with `503`, a `Connection: close` header, and `{"error": "Server is shutting down"}`, while in-flight requests finish within `SHUTDOWN_TIMEOUT_SECONDS`. `GET`/`HEAD` requests to `/healthz` (`200`) and `/readyz` (`503` with `{"status":"draining","checks":{"shutdown":"draining","database":"skipped"}}` and `Cache-Control: no-store`) bypass the shutdown gate and `inFlightVar` so load balancers and Kubernetes probes observe the readiness transition cleanly. See [Observability and health probes](/guide/observability-and-health).

## Development compile errors

`haskavel dev` adds one more status. When the most recent reload failed to compile and the policy is `pause` (the default), every request receives `503` with the diagnostic: the file, line, column, and GHC message. Requests with `Accept: application/json` or `X-Inertia: true` get JSON, others get an HTML page. The header reads `X-Haskavel-Reload: failed-paused; last-good-gen=N`.

With `--on-error serve-stale`, the gate keeps serving the last good generation with its normal status, adds `X-Haskavel-Reload: failed-serving-stale; stale-gen=N`, and injects a red warning banner into HTML responses. This mode never applies outside `haskavel dev`.

## Database and transaction errors

These come from `Haskavel.Data` and `Haskavel.Data.Tx`. They are not HTTP responses by themselves. Translate them at the handler boundary.

| Error | Raised when | Suggested handling |
| --- | --- | --- |
| `UniqueConstraintViolation` (SQLSTATE `23505`) | Returned as a value by `tryConstraint` | `constraintToConflict "Email already taken"` gives a `409` |
| `ForeignKeyViolation` (`23503`) | Returned by `tryConstraint` | Usually `409` or `422`, depending on the input |
| `CheckConstraintViolation` (`23514`) | Returned by `tryConstraint` | Usually `422` |
| `NotNullViolation` (`23502`) | Returned by `tryConstraint` | A bug in validation; fix the validator |
| `MissingDatabasePool` | `transaction` is called with `AppEnv.dbPool = Nothing` | A wiring or test setup bug |
| `InvalidSavepointIdentifier label` | A `withSavepoint` label does not match `[A-Za-z_][A-Za-z0-9_]{0,39}` | A programming error |
| `TxCommitOutcomeUnknown` | A synchronous error interrupted `COMMIT` | Do not retry blindly; check durable state or use an idempotency key |
| `CursorError` (`InvalidCursorEncoding`, `InvalidCursorSignature`, `InvalidCursorPayload`) | `paginateCursor` received a bad token | A `422` or `400` for the client |

`tryConstraint` wraps the write in a savepoint, so a constraint failure does not abort the surrounding transaction. Without it, PostgreSQL marks the whole transaction failed (SQLSTATE `25P02`) and every later statement errors.

## Startup errors

Configuration problems never become HTTP responses, because the server does not start. `loadStarterConfigOrExit` prints every `ConfigError` with its kind (`MissingEnvVar`, `InvalidEnvValue`, `UnsafeProductionDefault`, `ExtensionConfigError`, or `DotEnvParseError`), key, source, and expected format, then exits `2`:

```text
Configuration error(s) detected (2):
  - [UnsafeProductionDefault] SESSION_SECRET (default): SESSION_SECRET must be explicitly configured in Production (defaults are forbidden) [expected: secret with at least 32 UTF-8 bytes] [redacted]
  - [InvalidEnvValue] PORT (process env): ... [expected: integer in 1..65535]
```

## Related pages

- [Observability and health probes](/guide/observability-and-health) covers `ErrorReferenceId`, `withRequestObservabilityMiddleware`, `/healthz`, and `/readyz`.
- [AppM, WebM, and TxM](/concepts/appm-webm-txm) explains where each error type belongs.
- [Environment variables](/reference/configuration) lists the limits that drive `413` and `504`.
- [Troubleshooting](/reference/troubleshooting) helps when one of these responses is unexpected.
