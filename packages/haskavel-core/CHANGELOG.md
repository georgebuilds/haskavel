# Revision history for haskavel-core

## 0.4.0.0 -- YYYY-MM-DD

- Add `TotpEnrolment`, which keeps a secret with its algorithm, digits, and period, and its stored form `v1:SHA1:6:30:<Base32 secret>` (`totpEnrolmentToText`, `totpEnrolmentFromText`). A Base32 secret alone is read with the new `legacyTotpConfig`, which is right only if the application used those settings. Errors do not contain stored content.
- Add `verifyTotpEnrolmentAt`, which checks the recorded algorithm only, and `confirmTotpEnrolmentAt`, which records SHA-1 when an app ignores an offered SHA-256 or SHA-512. The second refuses a code that fits both algorithms.
- Return the latest matching step from `verifyTotpAt` when a code repeats in the window, instead of the earliest. For the same arguments, it accepts and refuses the same codes as before. After you store the later step, the codes of all steps before it are refused.
- Raise the `crypton` lower bound to `2.3.6` for its upstream security fixes. `EncryptedField` values and Argon2id password hashes stored with 2.3.3 stay readable.

## 0.3.0.2 -- 2026-12-27

- Harden cache headers for authenticated responses, static stream error handling, and revoked session filtering.

## 0.3.0.1 -- 2026-12-12

- Skip locale ranges with bare quality parameters and require Warp 3.4.17 or newer.

* Bundled the notification migration fixtures and compile-fail examples in the source archive.

## 0.3.0.0 -- 2026-12-11

* Hardened `Haskavel.Web.Webhook` to reject empty signing secrets, limited the `Haskavel.RateLimit` `/build/*` exemption to GET and HEAD, and scrubbed configured secret canaries from worker and scheduler error logs.
* Added `Haskavel.Crypto.FieldAead` (HKDF-SHA256 purpose-scoped AES-256-GCM, `kid` keyring rotation, `needsReencrypt`, and a `PersistField` `EncryptedField` wrapper with compile-time `ToJSON` / `HasContract` guards).
* Added `Haskavel.Auth.Totp` (pure-Haskell RFC 6238 TOTP over HMAC-SHA1/256/512, RFC 4648 Base32, `otpauth://` URIs, replay-safe window verification, and single-use hashed recovery codes).
* Added `LegacyPasswordVerifier`, `newPasswordHasherWithLegacy`, and `mkLegacyPasswordHash` to `Haskavel.Auth.Password` for transparent legacy hash migration inside the existing `BoundedRunner`.
* Added `Haskavel.Web.Static` (confined static files with ETag, `304`, cache rules, and RFC 9110 byte ranges), `Haskavel.Web.SignedUrl` (temporary HMAC-SHA256 capability URLs), `Haskavel.Web.Webhook` (timestamped HMAC-SHA256 verification and replay window), `Haskavel.Web.AcceptLanguage` (deterministic locale negotiation), and `Haskavel.Storage.Image` (decoder-free PNG, JPEG, and WebP dimension sniffing).
* Added `RunStarted` and `scheduleRunStatusCountsAsCompleted` to `Haskavel.Schedule` so admitted background allow-overlap tasks are no longer reported as completed successes before their async work finishes.

* `Haskavel.Web.AcceptLanguage` now chooses each candidate's matching range by quality before specificity (while preserving the most-specific `q=0` exclusion), so a higher-quality primary-language range is no longer masked by a lower-quality exact regional range. Duplicate ranges preserve explicit zero-quality exclusions, and valid decimal forms of `q=1` retain full weight.
* Made graceful shutdown request accounting cancellation-safe while preserving the caller’s masking state in application and response callbacks.

## 0.2.1.0 -- 2026-12-07

* Added nest-safe `withReadOnlySessionLoad` and `isReadOnlySessionLoad` in `Haskavel.Web.Session`, attempt-fenced `*AttemptPg` job lease/completion/retry/failure operations in `Haskavel.Jobs.Store`, `structuredLogTracerWithAudit` in `Haskavel.Observability`, and nest-safe `withDevResourceScope` / `currentDevResourceScope` in `Haskavel.Core.Dev`.
* Hardened `sanitizeSafeRelativeUrl`, `resolveProxyContext`, `withSecurityHeaders`, `verifyBrowserCsrfMiddleware` body-limit overrides, `extractDatabasePassword`, `isMemorySqliteTarget`, SSE 503 redaction, PG-NOTIFY publisher pooling, mail-relay lease fencing, `devMailPreviewMount`, `Workflow` unleased resume retries, `Schedule` drain cancellation, `Jobs.Worker` slot lifecycle, `Lifecycle.spawnScopedTask` cleanup, `Core.App` error cookie propagation, `Core.Dev` per-generation scope teardown, `Data.Migrations` full-run SQLite sidecar locking and version ordering, `Data.SchemaCheck` draft warnings, `Data.Tx.Internal` rollback error propagation, `Views.Vite` `responseFile` streaming, and generated `scalars.ts` calendar/BigInt validators.

## 0.2.0.0 -- 2026-12-06

* Aligned with the `0.2.0.0` lockstep release train alongside constructor- and field-aware PVP verification.
* Added external driver seams (`SharedExternal` in `CacheBackendScope`, `*External` constructors on `CacheDriverMode`, `RateLimitDriverMode`, and `SessionDriver`), `rateLimitFailClosed`, `SessionStoreUnavailable` HTTP `503` handling, `readyzWaiAppWithProbes`, and `withRateLimitMiddlewareWithPolicy`.
* Added `Haskavel.Broadcast` (multiplexed SSE channels, fail-closed async `AppM` authorization, session revocation, dedicated PostgreSQL 16 `LISTEN/NOTIFY` reconnect broker, pluggable `BroadcastTransport`), `Haskavel.Notifications` (transactional `TxM` fan-out over migration `0010`, idempotent `notif:<id>:mail`, `404` IDOR protection, pruning), `withRequestTimeoutExcept`, and `defaultBroadcastRateLimitRule` / `isBroadcastStreamRequest`.
* Extracted `Haskavel.Contract` and pure validation combinators into `haskavel-contract` (re-exported via Cabal `reexported-modules: Haskavel.Contract`), moving `HasContract` guards for `Secret`, `DatabaseUrl`, and `ObjectKey` to their home modules (`Haskavel.Config.Secret` and `Haskavel.Services`).
* Added `Haskavel.Workflow` (`Haskavel.Workflow.Types`, `Haskavel.Workflow.Store`, `Haskavel.Workflow.Engine`) providing the non-`MonadIO` `WorkflowM` monad, transactional `stepTx` vs. at-least-once `activity`, row-level `FOR UPDATE SKIP LOCKED` lease fencing with advisory-lock `1819436655` reaper, non-sequence `patched`/`deprecatePatch`, bounded `workflow.resume` continuation passes, durable `sleepUntil` timers, idempotent FIFO signals, and persisted LIFO compensations over migration `0012_create_workflows.sql` (PostgreSQL 16 multi-worker and SQLite 3 `--local`).
* Added Inertia v3 contract wrappers (`Deferred`, `Once`, `Merge`, `deferredField`, `onceField`, `mergeField`) in `Haskavel.Contract` and cross-redirect history seams (`pendingClearHistory`, `putFlashClearHistory`, `markEncryptHistoryHandle`, `readEncryptHistoryHandle`, `encryptHistoryWeb`, `clearHistoryWeb`) in `Haskavel.Web.Session` and `Haskavel.Core.App`.

## 0.1.0.0 -- 2026-12-06

* Initial public-beta release of `haskavel-core` (38 exposed modules).
* Provides concrete `AppM`, `WebM`, and single-connection `TxM` monads, applicative `EnvReader` configuration with redacted `Secret` and `DatabaseUrl` newtypes, `ResourceScope` LIFO lifecycle cleanup, and graceful shutdown handling.
* Ships Servant `NamedRoutes` helpers, `Haskavel.Extension` composition, single-source `HasContract`/`ViaContract` JSON and TypeScript codecs, `Haskavel.Validation` with 3-state `Patch`, dual PostgreSQL 16 and SQLite 3 data/migration/drift layers, authentication, sessions, policies, CSRF/security middleware, streaming uploads, typed mail capture, durable background jobs, advisory-lock scheduling, typed caching, shared rate limiting, correlated JSON observability, `/healthz` + `/readyz` probes, and Vite 6 view helpers.
* See the repository root changelog for the full cross-package release summary: https://github.com/georgebuilds/haskavel/blob/main/CHANGELOG.md
