# Changelog

All notable changes to Haskavel are documented in this file.

The format follows [Keep a Changelog](https://keepachangelog.com/en/1.1.0/), and all MIT-licensed framework packages adhere to the [Haskell Package Versioning Policy (PVP)](https://pvp.haskell.org/) using four-component versions `A.B.C.D`.

## [0.4.0.0] - YYYY-MM-DD

This release is about sign-in: OAuth and OpenID Connect in `haskavel-oauth`, and authenticator codes in `haskavel-core`. It does not have a database migration. If your application does not use `haskavel-oauth`, you only need to change the version. Start with the [short check](docs/guide/upgrading.md#short-check).

### Before you upgrade

These points apply only to applications that use `haskavel-oauth`. The first two stop the application at startup, and the error gives the reason.

- **Two providers with one name:** this happens when `OAUTH_OIDC_PROVIDER_NAME` is `google` or `github` and that provider is configured too. Earlier versions used only the OIDC provider, without an error. Stored accounts use the name, and a row does not show which provider it came from. The accounts can need a correction even if only one provider has the name today, because another provider or issuer had it earlier. [Read the steps](docs/guide/upgrading.md#two-providers-with-the-same-name) before you change the name or remove the other provider.
- **GitHub sign-in with OIDC settings:** remove `OAUTH_GITHUB_ISSUER`, `OAUTH_GITHUB_JWKS_URL`, `OAUTH_GITHUB_ID_TOKEN_ALGORITHMS`, and `OAUTH_GITHUB_TRUSTED_AUDIENCES`. Earlier versions ignored them.
- **GitHub providers that your code builds:** remove `jwksUri`, `expectedIssuer`, the `openid` scope, any `idTokenPolicy` other than `defaultIdTokenPolicy`, and any `trustedAudiences`. Otherwise each GitHub sign-in is refused. Earlier versions ignored the ID token.
- **Other audiences:** an ID token that names an audience other than your client ID is now refused, as OpenID Connect Core 1.0 requires. Earlier versions accepted it if `azp` was the client ID. If your provider adds audiences that you trust, set `OAUTH_GOOGLE_TRUSTED_AUDIENCES` or `OAUTH_OIDC_TRUSTED_AUDIENCES` first, or those users cannot sign in. See [trusted audiences](docs/guide/oauth-social-login.md#trusted-audiences).
- **Subject IDs with whitespace:** the `sub` of an ID token is now used unchanged, as OpenID Connect requires. Earlier versions removed whitespace at its start and end, so two users could share one account. Most providers do not use such IDs. If yours does, [correct the stored accounts](docs/guide/upgrading.md#subject-ids-that-were-trimmed) while sign-in with it is off, or those users cannot sign in to them. Haskavel logs a warning for each such sign-in, without the ID.

### Breaking changes

Only code that builds these `haskavel-oauth` records itself, or matches their constructors by position, is affected. `parseOAuthConfig` sets the first two fields for you.

- `OAuthProviderConfig` has the new field `idTokenPolicy`, usually `defaultIdTokenPolicy`.
- `OAuthProviderConfig` has the new field `trustedAudiences`, usually `[]`.
- `Jwk` has the new field `jwkPublicKey`, for the `pub` value of an `AKP` key, usually `Nothing`.

### Added

- **ES384 ID tokens (`haskavel-oauth`):** sign-in verifies `ES384` signatures with P-384 keys by default. `RS256` and `ES256` behave as before.
- **Algorithm allowlists (`haskavel-oauth`):** each OIDC provider has a list of the signature algorithms it may use. The default is `RS256`, `ES256`, and `ES384`. Set `OAUTH_GOOGLE_ID_TOKEN_ALGORITHMS` or `OAUTH_OIDC_ID_TOKEN_ALGORITHMS` to change it. For a configured provider, a blank value, an unknown name, an empty entry, or a repeated name stops the application at startup.
- **PS256 ID tokens (`haskavel-oauth`):** off by default. Add `PS256` to the allowlist of a provider that uses it. If a list has both `RS256` and `PS256`, each RSA key must declare its `alg`, and each usable RSA key serves only one of the two. An entry that the provider marks as unusable for verification is not considered. The check covers one key set under one allowlist. A provider that moves needs a separate key for `PS256`. See the [steps](docs/guide/oauth-social-login.md#move-a-provider-from-rs256-to-ps256).
- **ML-DSA ID tokens (`haskavel-oauth`):** sign-in can verify `ML-DSA-44`, `ML-DSA-65`, and `ML-DSA-87` signatures (RFC 9964). They are off by default, and an allowlist must name each one. Read the [limits](docs/guide/oauth-social-login.md#accept-ml-dsa) first: the upstream proofs do not cover the complete verifier as shipped in crypton, we did not find an independent formal audit, and we did not test a real provider.
- **Checks for providers that your code builds (`haskavel-oauth`):** `oauthProvidersFromList` and `checkOAuthProviders` refuse two providers with one name.
- **TOTP enrolments (`haskavel-core`):** `TotpEnrolment` stores the algorithm, digits, and period of an authenticator app together with its secret, in the same encrypted column. It also reads a Base32 secret that is stored alone, as SHA-1 with 6 digits and 30 seconds. Existing calls continue to work. If you start to use it and your application used other settings, [keep them for the existing rows](docs/guide/authentication-and-sessions.md#secrets-with-other-settings). If you stored raw bytes, [record the format of each row](docs/guide/authentication-and-sessions.md#secrets-stored-as-raw-bytes). SHA-1 stays the default. `confirmTotpEnrolmentAt` lets an application offer SHA-256, and records SHA-1 when the user's app ignores it.

### Changed

- **Provider keys (`haskavel-oauth`):** one unusable key does not disable the other keys of the provider. Haskavel skips a key with a wrongly typed field, duplicate members, a `null` restriction, a `key_ops` that does not allow verification, or values that could not verify an ID token. A token that names a skipped key is still refused. A key set without any usable key gives an `Invalid JWKS` error with the reasons. So does a key set that contains `keys` or another top-level member twice.
- **Keys with the same ID (`haskavel-oauth`):** if several keys have the same `kid`, each usable key that fits the type and algorithm of the token is tried, and at most four. Earlier versions tried only the first, so a token signed by another one was refused.
- **Stricter tokens (`haskavel-oauth`):** an ID token with any `crit` header is refused. Earlier versions accepted an empty list and `null`, which RFC 7515 does not allow. A token that contains the same JSON member twice is refused too. The provider's allowlist is checked before its keys are fetched.
- **Key requests (`haskavel-oauth`):** each HTTP request to a provider has a limit of 10 seconds, including the response body. Only a slow DNS lookup can take longer. Concurrent callbacks share one key request. An unknown key ID causes at most one refresh every 10 seconds for each key set URL. Keys that one provider fetched over local HTTP are not given to a provider that requires HTTPS.
- **Key age (`haskavel-oauth`):** cached keys expire when either the elapsed time or the system clock shows that they are too old. This covers a suspended computer and a system clock that was set back, but not a suspend together with a clock that was set back by a similar time.
- **TOTP replay (`haskavel-core`):** if a code is the same in several steps of the window, `verifyTotpAt` returns the latest step. Before, it returned the earliest, so the stored step could leave the code valid once more. For the same arguments, it accepts and refuses the same codes as before. After you store the later step, the codes of all steps before it are refused.
- **crypton 2.3.6:** the native freezes move from crypton 2.3.3 to 2.3.6, which contains upstream security fixes. `haskavel-core`, `haskavel-oauth`, `haskavel-test`, and `haskavel-driver-s3` require `crypton >= 2.3.6`, which excludes the releases that Hackage marks as deprecated. Encrypted fields, PKCE verifiers, and password hashes stored with 2.3.3 stay readable, so a data migration is not needed. The Hackage index state moves to `2026-12-22T11:11:33Z`.

## [0.3.0.2] - 2026-12-27

- Pin source builds to GHC 9.12.5 and cabal-install 3.18.2.0 with reproducible native and driver freezes. Keep the separate pinned Miso/WASM toolchain.
- Build and run the standard and optional-driver images on Debian 13. Rehearse backup, restore, and rollback between PostgreSQL 16 and 19, and exercise opt-in Valkey 8 and 9. Production Compose uses PostgreSQL 16 and optional Valkey 8.
- Retry transient GHCup download failures during cold container builds.
- Generate Vue and React starters with Vite 8. Use TypeScript 6 for Vue and initialize React Fast Refresh before loading page modules. Fix SQLite Posts search and cover the generated form and filter flows in Chromium.
- Harden authenticated response caching, static stream error handling, and revoked session filtering.

## [0.3.0.1] - 2026-12-12

- Move native certificate parsing and optional transport to maintained packages. The S3 source overlay pins upstream MinIO while standalone S3 registry publication is gated.

- Require a private per-project credential for single-user demo writes and editor form routes (including trailing-slash form URLs) and disable the demo editor in production.
- Require OIDC ID tokens to include a numeric issued-at claim, validate RSA public-key invariants and P-256 JWK coordinate widths before signature verification, and declare the `crypton >= 2.1.9` floor in `haskavel-oauth`. Bundle PostgreSQL and SQLite test fixtures in the core and OAuth archives.
- Corrected the generated and reference Posts page subtitle for SQLite and PostgreSQL. The quickstart walks through creating a draft, reloading it and checking the saved database row.

## [0.3.0.0] - 2026-12-11

PVP major prerelease with changes to the exported scheduler, Inertia page, and OAuth types.

### Added

- **Purpose-scoped field encryption (`haskavel-core`):** Added `Haskavel.Crypto.FieldAead` with RFC 5869 HKDF-SHA256 per-purpose key derivation, AES-256-GCM sealing that authenticates the envelope version, key ID, purpose, and caller AAD, `kid` keyring rotation with previous keys, `needsReencrypt` / `reencryptFieldIfNeeded`, and a `PersistField` `EncryptedField` column wrapper whose `ToJSON` and `HasContract` instances fail at compile time.
- **RFC 6238 TOTP and recovery codes (`haskavel-core`):** Added `Haskavel.Auth.Totp` with pure-Haskell HMAC-SHA1/256/512 TOTP and HOTP, RFC 4648 Base32 secret encoding, `otpauth://` enrollment URIs, constant-time window verification that returns the matched time step for replay rejection, and single-use domain-separated SHA-256 recovery codes built on `Haskavel.Auth.Tokens`.
- **Legacy password verifier hook (`haskavel-core`):** Added `LegacyPasswordVerifier`, `newPasswordHasherWithLegacy`, and `mkLegacyPasswordHash` in `Haskavel.Auth.Password`. Legacy verification runs inside the existing `BoundedRunner`, failed legacy checks still run the dummy Argon2id verification, and the existing `checkNeedsRehash` login path upgrades legacy hashes to Argon2id transparently.
- **Clean app skeleton (`haskavel-cli`):** Added `haskavel new --minimal`, orthogonal to `--db` and `--frontend`, which emits a welcome route, `/api/status`, `/healthz` and `/readyz` probes, auth and session wiring, one baseline PostgreSQL 16 and SQLite 3 migration, the Vite + Inertia shell, smoke tests, and six tailored `.agents/skills/` guides without the demo `Posts` and `Attachments` modules, pages, or twelve demo migrations.
- **HTTP foundations (`haskavel-core`):** Added `Haskavel.Web.Static` for confined `public/static` serving with weak or strong ETags, `304` validators, ordered cache rules, `GET`/`HEAD`, and RFC 9110 single-range `206` / `416` responses; `Haskavel.Web.SignedUrl` for HKDF-style HMAC-SHA256 temporary URLs over method, path, sorted query parameters, and expiry; `Haskavel.Web.Webhook` for timestamped HMAC-SHA256 webhook verification with constant-time comparison and a replay window; `Haskavel.Web.AcceptLanguage` for deterministic locale negotiation; and `Haskavel.Storage.Image` for decoder-free PNG, JPEG, and WebP dimension sniffing with decode-safety caps.
- **OIDC ID token signature verification (`haskavel-oauth`):** Added `Haskavel.OAuth.Jwks` and JWKS-backed verification for compact ID tokens. `RS256` and `ES256` signatures are checked against a bounded five-minute key cache, key rotation refreshes once on an unknown `kid`, and `alg: none` or unsupported algorithms are rejected before claims are trusted. Generic OIDC now requires `OAUTH_OIDC_JWKS_URL`, and Google defaults to `https://www.googleapis.com/oauth2/v3/certs`.
- **Explicit scheduler admission (`haskavel-core`, `haskavel-cli`):** Added `RunStarted` and `scheduleRunStatusCountsAsCompleted` to `Haskavel.Schedule`, and rendered the new status as `started` in `schedule:list`.

- **Dynamic Inertia root shells (`haskavel-inertia`):** Added typed, escaped document head and shell overrides for initial HTML responses.

### Changed

- **Quality hardening (`haskavel-core`):** Rejects empty webhook signing secrets, restricts the `/build/*` rate-limit exemption to GET/HEAD, and scrubs configured secret canaries from worker and scheduler error logs.
- **OAuth PKCE verifier encryption (`haskavel-oauth`):** `encryptCodeVerifier` now delegates to `Haskavel.Crypto.FieldAead` (5-segment `v1.oauth-pkce-v1.<iv>.<ct>.<tag>` envelopes), and `decryptCodeVerifier` still accepts legacy 4-segment envelopes so in-flight login attempts survive the upgrade.
- **CLI JSON manifest (`haskavel-cli`):** `haskavel new --json` now reports `"profile": "full" | "minimal"` alongside `createdCount`, `createdFiles`, `database`, `frontend`, `packageName`, `schemaVersion`, and `targetDir`.

### Fixed

- **HTTP request accounting (`haskavel-core`):** Graceful shutdown releases in-flight request counts on cancellation and preserves the caller’s masking state in the application and response callbacks.

- **Locale negotiation and scheduler metrics (`haskavel-core`):** `Haskavel.Web.AcceptLanguage` now chooses a candidate's matching range by quality before specificity while preserving the most-specific `q=0` exclusion, so a higher-quality primary-language range is no longer masked by a lower-quality regional exact match. Duplicate ranges preserve explicit zero-quality exclusions, and valid decimal forms of `q=1` retain full weight. Background allow-overlap scheduler tasks now report `RunStarted` and are excluded from completed tick metrics until their async work writes a terminal status.

## [0.2.1.0] - 2026-12-07

Backwards-compatible PVP minor release across the `0.2.x` lockstep package series (initial Hackage publication candidate) incorporating full-codebase security, concurrency, lifecycle, frontend, and CLI hardening.

### Added

- **Read-only session loading (`haskavel-core`):** Added nest-safe `withReadOnlySessionLoad` and `isReadOnlySessionLoad` in `Haskavel.Web.Session` so periodic SSE session checks validate revocation, expiry, and idle timeout without refreshing `last_activity_at` across in-memory, PostgreSQL, SQLite, and Redis session stores.
- **Attempt-fenced job worker operations (`haskavel-core`):** Added `renewJobLeaseAttemptPg`, `completeJobAttemptPg`, `scheduleJobRetryAttemptPg`, and `markJobFailedAttemptPg` in `Haskavel.Jobs.Store` (`AND attempts = ?`) so stalled slots cannot overwrite a reclaimed attempt.
- **Secret-scrubbing tracer and dev resource scope (`haskavel-core`):** Added `structuredLogTracerWithAudit` in `Haskavel.Observability` (redacting secret values from `SpanError` before logging) and nest-safe `withDevResourceScope` / `currentDevResourceScope` in `Haskavel.Core.Dev` for per-generation resource teardown during dev reloads.

### Fixed

- **Auth, security, and OAuth (`haskavel-core`, `haskavel-oauth`, `starter`):** Rejected ASCII control characters and backslashes in `sanitizeSafeRelativeUrl`; failed closed on duplicate or unparseable proxy forwarding headers in `resolveProxyContext`; forced `Cache-Control: no-store, private` on all `Set-Cookie` responses; honored per-route `bodyLimitOverrides` in `verifyBrowserCsrfMiddleware`; hardened `extractDatabasePassword` and `isMemorySqliteTarget`; enforced `OAUTH_ENABLED=false`, `APP_URL` fallback parity, and fail-fast OAuth mount config; restricted `BrowserGetRedirect` to `GET` and short-circuited `HEAD` on email verification; pre-checked active reset tokens before Argon2id hashing.
- **Realtime SSE, mail, storage, and optional drivers (`haskavel-core`, `haskavel-driver-s3`, `haskavel-driver-smtp`, `haskavel-driver-redis`):** Scrubbed raw `SessionStoreUnavailable` errors from SSE 503 JSON; fenced mail-relay leases with per-claim random owners; redacted SMTP `DATA`/`AUTH` payloads and avoided blocking `QUIT` on error in vendored `smtp-mail`; rethrew `BodyTooLargeException` in S3 uploads; included `BROADCAST_DRIVER` in Redis driver detection; bounded `SSCAN` and batched Lua session pruning in Redis; scoped PG-NOTIFY publisher connections; normalized trimmed email addresses and tightened RFC 5321 validation.
- **Jobs, workflows, scheduler, data, and lifecycle (`haskavel-core`, `haskavel-test`, `starter`):** Retried unleased `WorkflowPassNotClaimed` races with `JobTransientError`; fixed `drainBgTasks` cancellation and `loopDrainedCleanly` reporting; bracketed worker slot asyncs and coordinated lease reclaim across all slots; reconciled payload `idempotencyKey` on enqueue; propagated mutated session `Set-Cookie` headers on `WebM` errors; removed completed `spawnScopedTask` entries; clamped negative `advanceFakeClock` deltas; held an in-process mutex plus POSIX sidecar lock across the full SQLite migration run; ordered 14-digit timestamp migration versions after 4-digit versions; kept published posts published when a reviewer is deleted (`Published UTCTime (Maybe UserId)`); serialized post publish and delete transitions; fixed `SchemaCheck` cross-table FK warnings, explicit FKs on added columns, and `MissingPrimaryKey` warnings; rethrew `ROLLBACK` failures in `runRollbackTxOnBackend`.
- **Frontend, Inertia/SSR, contracts, Miso, and CLI/deploy (`haskavel-contract`, `haskavel-inertia`, `haskavel-miso`, `haskavel-cli`, `starter`, `deploy`):** Enforced `canEditPost` before validation in `htmlUpdate`; deferred cookie header generation past flash reads and mutations in HTML auth/post controllers; avoided eager session materialization on Inertia 409 conflicts and filtered `extraSharedProps` during partial reloads; gated half-open SSR circuit probes; rejected truncated `Content-Length` EOF and quadratic chunk concatenation in `InertiaSsrClient`; set Vite production `base: "/build/"`, SSR hydration with `createSSRApp`, microtask-coalesced SSE `EventSource` updates, streamed Vite static assets, and required-field dirty tracking in `usePatchForm`; preserved sub-second precision in `rfc3339UtcContract` and validated ISO calendar dates and strict decimal integers in generated `scalars.ts`; fixed `Miso.Client` body-read rejection and callback exception handling; rethrew `SomeAsyncException` in `debounceLoop` and CLI guards; streamed dev proxy SSE responses with reload/shutdown teardown and stripped `Expect`; split drivers store cache mode in CI; forwarded optional driver environment variables in `deploy/docker-compose.yml`; reused existing migrations on `make:model --migration --force`; and added `workflow:*` commands to `defaultProjectCommandNames`.

## [0.2.0.0] - 2026-12-06

Opens the `0.2.0.0` lockstep release series across all nine MIT-licensed native framework packages (`haskavel-contract`, `haskavel-core`, `haskavel-inertia`, `haskavel-test`, `haskavel-cli`, `haskavel-driver-s3`, `haskavel-driver-smtp`, `haskavel-driver-redis`, and `haskavel-oauth`) plus opt-in client-only `haskavel-miso`, hardens PVP and build-plan isolation checks, and completes Stage 5.

### Added

- **Pure zero-C `haskavel-contract` and opt-in Miso/WASM (`haskavel-contract`, `haskavel-miso`, `haskavel-core`, `haskavel-inertia`, `examples/miso-notes`):** Extracted pure zero-C MIT `packages/haskavel-contract` (`Haskavel.Contract`, `Haskavel.Contract.Validation`, `escapeJsonForScriptTag`) into the `0.2.0.0` lockstep train, re-exported `Haskavel.Contract` orphan-free from `haskavel-core` via `reexported-modules` (with `Secret`, `DatabaseUrl`, and `ObjectKey` `HasContract` instances in their home modules), added client-only `arch(wasm32)` MIT `packages/haskavel-miso` (`Haskavel.Miso.{Hydrate,Client,Patch}`), standalone `examples/miso-notes/{shared,server,client}` sharing `Domain.Notes` across native GHC and WebAssembly with zero CPP forks, pinned `cabal.project.wasm` + `cabal.project.wasm.freeze` (`ghc-wasm-meta` `6900cbe85411a6ee8a0b39b6696f224356b1f134`, `FLAVOUR=9.12`, `miso == 1.15.0.0 +aeson -template-haskell`, zero `Miso.Lens.TH`), `scripts/verify-workflows-and-miso.sh`, and `docs/guide/haskell-frontends.md` with measured empirical bundle and rebuild numbers.
- **Durable replayable workflows (`haskavel-core`, `haskavel-cli`, `haskavel-test`, `starter`):** Added migration `0012_create_workflows.sql` (PostgreSQL 16 and SQLite 3 parity tracked in `Haskavel.Data.SchemaCheck`), the non-`MonadIO` `WorkflowM` GADT and runtime (`Haskavel.Workflow.{Types,Store,Engine}` and `Haskavel.Workflow`) with effectively-once `stepTx` vs. at-least-once `activity` (`wf:<id>:<step_seq>`), deterministic `workflowNow`/`workflowUuid`/`workflowRandom`, row-level `FOR UPDATE SKIP LOCKED` lease fencing and advisory-lock `1819436655` global stale-lease reaper (with SQLite 3 restricted to explicit single-worker `--local` mode), non-sequence `patched`/`deprecatePatch` in-flight evolution, bounded `workflow.resume` (`payloadVersion: 1`) continuation passes and durable `sleepUntil` timers, idempotent FIFO `waitForSignal` signals, persisted LIFO saga compensations (`withCompensation`), `workflowCommands` (`workflow:list`, `workflow:inspect`, `workflow:signal`, `workflow:cancel`, audited `workflow:replay --from-step N --confirm`) in `Haskavel.Cli.Workflow`, deterministic `FakeClock` helpers in `Haskavel.Test.Workflow`, `docs/guide/durable-workflows.md`, and the additive `workflows-and-miso-check` CI job.
- **Advanced Inertia v3 subset and transport-free opt-in SSR (`haskavel-core`, `haskavel-inertia`, `starter`):** Added `Deferred`, `Once`, and `Merge` contract wrappers (`deferredField`, `onceField`, `mergeField` emitting TypeScript `field?: T` and `field: T`), lazy `InertiaGetLazy` / `PageWith` handlers (`withDeferredProp`, `withOnceProp`, `withMergeProp`, `withPrependProp`, `withDeepMergeProp`, `withMatchPropsOn`, `withLiveProp`, `withEncryptHistory`, `withClearHistory`), `X-Inertia-Reset` and `X-Inertia-Except-Once-Props` protocol handling, cross-redirect `clearHistoryWeb` / `encryptHistoryWeb` session seams (including starter post-logout history clearing while preserving `haskavel_session` `Max-Age=0`), transport-free `Haskavel.Inertia.Ssr` (zero new dependencies in `haskavel-inertia`, 2 MiB payload validator, loopback URL check, fail-open circuit breaker, secret-audit-before-SSR ordering, and `HEAD` / `X-Inertia` bypass), hardened loopback/Unix-socket starter client (`starter/app/InertiaSsrClient.hs`), conformance fixtures `IC-17` through `IC-21`, and dynamic fixture bijection in `scripts/verify-release-readiness.py`.
- **Optional PKCE OAuth2 and OIDC social login (`haskavel-oauth`):** Added the MIT-licensed `packages/haskavel-oauth` package isolated in `cabal.project.drivers` (`+with-oauth`, zero `jose`/`lens` dependencies) alongside migration `0011_create_oauth_identities.sql` (PG16 + SQLite parity), single-use DB-backed `oauth_login_attempt` storage with AES-256-GCM encrypted PKCE S256 verifiers, pre-registration account-hijack defence (unverified local accounts are never auto-linked), GitHub `GET /user/emails` verification, OIDC Core Section 3.1.3.7 TLS-channel claim validation, CSRF-protected (`419`) link/unlink endpoints with last-login-method lockout protection, `mountSubApp` `routes.ts` flavour parity, `-with-oauth` exit-`2` startup guard, and `docs/guide/oauth-social-login.md`.
- **Realtime SSE channels and multi-channel notifications (`haskavel-core`, `haskavel-inertia`, `haskavel-test`, `haskavel-driver-redis`):** Added stream-safe multiplexed Server-Sent Events (`Haskavel.Broadcast`) aligned with `@inertiajs/core 3.11.0` `liveProps` (`LiveListenerSpec`, `LivePropSpec`, `withLivePropsEnvelope`, and `starter/resources/js/generated/sseLiveTransport.ts`), `withRequestTimeoutExcept`, SSE latency histogram exclusion, fail-closed async `AppM` channel auth (`401`/`403`), open-stream private session revocation (`event: revoked`), dedicated PostgreSQL 16 `LISTEN/NOTIFY` with reconnect/resync and PgBouncer guards, the Valkey Pub/Sub adapter (`Haskavel.Driver.Redis.Broadcast`), transactional multi-channel `TxM` notifications (`0010_create_notifications.sql`, `Haskavel.Notifications`, `notif:<id>:mail` idempotency, `404` IDOR protection, pruning), `Haskavel.Test.{Broadcast,Notifications}`, `docs/guide/realtime-and-notifications.md`, and the additive `realtime-oauth-inertia-v3-check` CI job.
- **Optional Redis / Valkey 8 driver (`haskavel-driver-redis`):** Added the MIT-licensed `packages/haskavel-driver-redis` package in `cabal.project.drivers` (`+with-redis`, over BSD-3-Clause `hedis == 0.16.4`) implementing `redisCacheStore`, hash-backed `redisSessionStore` (with `Clock` + `SessionConfig` parity, `WATCH`/`MULTI`/`EXEC` CAS `saveFlash`, lossless Lua `popFlash`, atomic rotation, and `ZSET` account-session index), atomic fixed-window Lua `redisRateLimiter`, dedicated `RedisPubSubConn` (`PSUBSCRIBE <prefix>bc:*`), real `rediss://` TLS + `REDIS_CA_FILE` validation, single-shard startup guard, `redis:status` / `redis:check` CLI probes, `deploy/docker-compose.yml` `--profile valkey`, `scripts/verify-valkey-driver.sh`, `docs/guide/redis-valkey-drivers.md`, and the additive `redis-valkey-driver-check` CI job.
- **Core external driver and readiness seams (`haskavel-core`):** Added `SharedExternal !Text` to `CacheBackendScope`, `*External !Text` constructors to `CacheDriverMode`, `RateLimitDriverMode`, and `SessionDriver`, `rateLimitFailClosed` (`RATE_LIMIT_FAIL_CLOSED`), `SessionStoreUnavailable` (HTTP `503` handling), `readyzWaiAppWithProbes`, and `withRateLimitMiddlewareWithPolicy`.
- **React 19 + TypeScript Inertia v3 starter (`haskavel-cli`):** `haskavel new <dir> --frontend react` scaffolds a React 19 + `@inertiajs/react ^3.11.0` + Vite 6 + TypeScript application over the unchanged `haskavel-inertia` server adapter and generated `scalars.ts`, `patch.ts`, `types.ts`, and `routes.ts` contracts, including a `ViteDev`-only `/@react-refresh` preamble and a 1:1 `usePatchForm` hook over `diffNullableField` / `applyPatchField`. Vue 3 (`--frontend vue`) remains the byte-identical default.
- **Constructor- and field-aware PVP verification (`scripts/check-pvp.py`):** Tracks constructor names, arities, and record fields for every exported `T (..)` type alongside module export lists, with `--selftest` probes verifying added constructors and fields without a major bump fail with `PVP_BREAKING_CHANGE`.
- **Network-client and WASM plan isolation (`scripts/audit-plan.py`):** Rejects HTTP/TLS/JOSE/WebSocket clients (`http-client`, `http-client-tls`, `tls`, `connection`, `crypton-connection`, `jose`, `jwt`, `websockets`) in the default plan and WASM/Miso packages (`miso`, `jsaddle`, `ghc-experimental`) in both default and drivers plans, backed by `--selftest`.
- **React Inertia documentation and verification:** Added `docs/guide/react-inertia.md`, `docs/tutorial/react-variant.md`, compiled TSX documentation snippet verification (`tsx-01-inertia-patch-form`), `scripts/verify-react-starter.sh`, and the additive `react-starter-check` CI job.

### Changed

- **Breaking (`haskavel-cli`):** Added `FrontendPreset` (`FrontendVue` | `FrontendReact`) and the `newFrontend` / `resFrontend` fields to exported `NewOptions` and `NewProjectResult` records in `Haskavel.Cli.New`, emitting `"frontend": "vue" | "react"` in `haskavel new --json`.
- **Lockstep package series (`0.2.0.0`):** Aligned all nine native MIT framework packages, opt-in `haskavel-miso`, `starter/application.cabal`, `haskavel version`, driver version constants (`s3DriverVersion`, `smtpDriverVersion`, `redisDriverVersion`, `oauthDriverVersion`), and `haskavel new` generated internal bounds (`>= 0.2 && < 0.3`, `tag: v0.2.0.0`).
- **Drivers TLS stack policy (`docs/guide/production-drivers.md`):** Documented the pinned `tls-1.6.0` / `connection-0.3.1` drivers freeze constraint and the zero-`onServerCertificate`-override verification rule for optional TLS drivers.

## [0.1.0.0] - 2026-12-06

Initial public-beta baseline release covering all six MIT-licensed framework libraries (`haskavel-core`, `haskavel-inertia`, `haskavel-test`, `haskavel-cli`, `haskavel-driver-s3`, and `haskavel-driver-smtp`) and the reference starter application.

### Pinned Toolchain Baseline

- GHC `9.10.3` (`base == 4.20.2.0`), `cabal-install` `3.16.1.0`, Haskell Language Server `2.14.0.0`, and Fourmolu `0.17.0.0`.
- Hackage `index-state: 2026-12-04T01:29:38Z` with `195` frozen constraints in `cabal.project.freeze` and `231` frozen constraints in `cabal.project.drivers.freeze` (`195/195` shared parity).
- PostgreSQL `16` (`postgres:16`) for staging, CI, and production, alongside zero-Docker SQLite `3` (`persistent-sqlite == 2.13.3.1`) for local development.
- Node.js `22` (LTS), Vite `6` (`6.4.6`), Vue `3.5` (`3.5.47`), `@inertiajs/vue3` `3.11.0`, TypeScript `5.9.3`, and `vue-tsc` `3.4.0`.
- Tier 1 CI-tested platforms: macOS `15` (`arm64`), Ubuntu `24.04` (`x86_64`), and Debian `bookworm-slim` runtime containers.

### Added

#### Core Runtime (`haskavel-core`)
- Concrete `AppM`, `WebM`, and single-connection `TxM` monads over explicit `AppEnv` capability records with LIFO `ResourceScope` cleanup and compile-time prevention of `MonadIO` or nested transactions inside `TxM`.
- Applicative `EnvReader` startup configuration validation with redacted `Secret` and `DatabaseUrl` newtypes, fail-fast production guards, request timeouts, body limits, and graceful `SIGTERM` drain with `SHUTDOWN_READINESS_GRACE_MS`.
- Cycle-free Servant `NamedRoutes` helpers, `MountedWai` prefix mounting, `Haskavel.Extension` composition, single-source `HasContract`/`ViaContract` JSON and TypeScript codecs, and 3-state `Patch` payloads with optimistic version locking.
- Dual PostgreSQL `16` and SQLite `3` data layer (`Haskavel.Data.*`) with savepoints, constraint error mapping, signed cursor and bounded offset pagination, composable Esqueleto `QueryScope` filters, `O(1)` batch loaders, SQL-first numbered migrations with SHA-256 checksums, advisory locks, and live catalog schema-drift checks.
- Argon2id password hashing over `crypton`, database-backed sessions with privilege-change rotation, single-use tokens, sliding-window login throttling, type-level route `Access` enforcement, pure policy evaluation, CIDR-aware trusted proxies, CSRF protection, and default security headers.
- Streaming `Storage` capability with atomic `.part` staging, incremental SHA-256 hashing, symlink containment, magic-byte upload verification (`Haskavel.Storage.Upload`), and compile-time `ObjectKey` redaction.
- Typed `Haskavel.Mail` rendering over Hamlet HTML and plain-text templates, CRLF/NUL header rejection, local file capture with sandboxed `/_dev/mail` preview, and post-commit / transactional queue handoff.
- Durable PostgreSQL `16` background jobs (`Haskavel.Jobs.*`) with `FOR UPDATE SKIP LOCKED` claims, fenced lease heartbeats, crash takeover, exponential backoff, and poison quarantine.
- Overlap-safe 5-field POSIX cron scheduling over PostgreSQL `16` advisory locks (`Haskavel.Schedule`), typed `Haskavel.Cache` with `Clock` TTLs and production locality guards, and atomic shared `Haskavel.RateLimit` WAI middleware.
- Correlated 7-field JSON logging, strict W3C `traceparent` parsing, vendor-neutral `Tracer` and `MetricsSink` hooks, redacted HTTP `500` `ErrorReferenceId` responses, and `/healthz` plus `/readyz` probes (`Haskavel.Observability`).
- Vite `6` dev and production manifest asset helpers (`Haskavel.Views`, `Haskavel.Views.Vite`) and `Foreign.Store` `BootStore` reload support (`Haskavel.Core.Dev`).

#### Inertia v3 Adapter (`haskavel-inertia`)
- Framework-agnostic Inertia v3 Servant and WAI server adapter (`Haskavel.Inertia`, `Haskavel.Inertia.Protocol`) with compile-time `PageRegistry` verification, partial reloads, flash and validation error bags, asset version mismatch handling, and zero frontend build-tool dependencies.

#### Testing Harness (`haskavel-test`)
- In-process WAI, Inertia, security, mail, job, observability, and contract testing helpers (`Haskavel.Test.*`), controllable `Clock` and capturing fakes, compile-fail test runners, rollback and isolated PostgreSQL plus SQLite test fixtures, N+1 `assertMaxQueries` ceilings, and model factories.

#### Unified CLI (`haskavel-cli`)
- Project scaffolding (`haskavel new` with zero-Docker SQLite default, `--db postgres`, standalone `v0.1.0.0` git tag, and `--framework-path`), dual GHCi + Vite `6` dev supervisor (`haskavel dev`), pure/DB REPL (`haskavel tinker`), four `make:*` generators, `route:list`, `contract:generate`, `migrate*`, `queue:*`, `schedule:*`, `cache:prune`, and `skills:check`.

#### Optional Production Drivers (`haskavel-driver-s3`, `haskavel-driver-smtp`)
- Streaming S3/MinIO `Storage` driver (`haskavel-driver-s3`) over `minio-hs`, isolated strictly in `cabal.project.drivers` with `storage:s3-status` and `storage:s3-check` CLI probes.
- Production STARTTLS/TLS SMTP `Mailer` driver (`haskavel-driver-smtp`) over `mime-mail` and the isolated BSD-3-Clause `vendor/smtp-mail-0.3.0.0/` package in `cabal.project.drivers`, with `mail:smtp-status` and `mail:smtp-check` CLI probes.

#### Deployment, Compatibility, and Verification Tooling
- Multi-stage non-root `deploy/Dockerfile`, PID-1 `deploy/entrypoint.sh`, and `deploy/docker-compose.yml` for default and optional-driver builds.
- Automated plan and freeze parity auditing (`scripts/audit-plan.py`), strict PVP and API surface verification (`scripts/check-pvp.py`, `docs/reference/pvp-manifest.json`), and release-tag readiness verification (`scripts/check-release-plan.py`).
- Compatibility matrix (`docs/reference/compatibility.md`) and dependency upgrade playbook (`docs/guide/upgrading.md`).
