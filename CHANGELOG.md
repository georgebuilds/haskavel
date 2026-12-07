# Changelog

All notable changes to Haskavel are documented in this file.

The format follows [Keep a Changelog](https://keepachangelog.com/en/1.1.0/), and all six MIT-licensed framework packages adhere to the [Haskell Package Versioning Policy (PVP)](https://pvp.haskell.org/) using four-component versions `A.B.C.D`.

## [Unreleased]

## [0.2.0.0] - 2026-12-06

Opens the `0.2.0.0` lockstep release series across all six MIT-licensed framework packages (`haskavel-core`, `haskavel-inertia`, `haskavel-test`, `haskavel-cli`, `haskavel-driver-s3`, and `haskavel-driver-smtp`), hardens PVP and build-plan isolation checks, and adds first-class React 19 + TypeScript Inertia v3 project scaffolding.

### Added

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
- **Lockstep package series (`0.2.0.0`):** Aligned all six MIT framework packages, `starter/application.cabal`, `haskavel version`, driver version constants (`s3DriverVersion`, `smtpDriverVersion`), and `haskavel new` generated internal bounds (`>= 0.2 && < 0.3`, `tag: v0.2.0.0`).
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
