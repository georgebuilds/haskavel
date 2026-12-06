---
description: Honest Stage 0 through Stage 5 roadmap for Haskavel, clearly distinguishing what is shipped and verified today from what is planned across upcoming stages.
---

# Roadmap and status

Haskavel is planned across **six stages** and **33 work squares**, moving from empirical architectural proofs (Stage 0) to a reusable multi-package skeleton (Stage 1), a private product alpha (Stage 2), an operable production-ready stack (Stage 3), a public beta (Stage 4), and demand-led expansion (Stage 5).

::: warning Pre-1.0 development status
Haskavel has completed **Stage 1** (`7 / 7` squares shipped), **Stage 2** (`7 / 7` squares shipped), and **Stage 3 Squares `3.1`, `3.2`, `3.3`, and `3.4`** (`4 / 5` Stage 3 squares shipped: durable PostgreSQL 16 background queue and workers, overlap-safe recurring cron scheduling over advisory locks with typed JSON caching and shared atomic HTTP/API rate limiting, opt-in streaming S3 storage and STARTTLS/TLS SMTP mail drivers isolated in `cabal.project.drivers`, and structured observability, W3C tracing hooks, safe 500 error references, and `/healthz` + `/readyz` probes with graceful-shutdown bypass). Containerized deployment and multi-process chaos drills (`3.5`) are **pending**. Read the tables below before building anything you plan to ship.
:::

## Status at a glance

| Stage | Goal | Squares | Current status |
| --- | --- | ---: | --- |
| **Stage 0** | Prove the architecture | 6 | **Complete (`6 / 6` gates passed)**, preserved in `spike/stage-0/` |
| **Stage 1** | Application skeleton | 7 | **Complete (`7 / 7` squares shipped)**: core packages, config/lifecycle, routing/contracts, data/testing, migrations, Inertia/Vue 3 + Hamlet/HTMX starter (`1.6`), and unified `haskavel` CLI with dual GHCi + Vite 6 `dev`, `new`, `make:*`, `tinker`, and `skills:check` (`1.7`) |
| **Stage 2** | Private product alpha | 7 | **Complete (`7 / 7` shipped)**: Square `2.1` (accounts, Argon2id hashing, database sessions, login throttling, starter auth UI), Square `2.2` (`Haskavel.Validation` applicative field-error accumulation, opaque domain smart constructors, dual-dialect PG/SQLite constraint mapping, end-to-end 3-state `Patch` with generated `patch.ts` and `usePatchForm.ts`, and atomic optimistic `version` locking via migration `0006`), Square `2.3` (type-level `Access` route combinator and `RequireDeclaredAccess`, pure `Policies.Post` and `Policies.Attachment`, `Actions.Posts` policy rechecks, CIDR-validated trusted proxies, secure cookies, Inertia/HTML/multipart CSRF, security headers, per-route body caps, and compile-time + runtime secret-leakage guards), Square `2.4` (streaming `Storage` capability with atomic `.part` renames, incremental SHA-256, symlink containment, `withMaxRequestBodyPolicy`, `Haskavel.Storage.Upload` magic-byte verification and RFC 5987 headers, compile-time `ToJSON`/`HasContract` `ObjectKey` redaction, compensating cleanup outside `TxM`, dual Vue 3 + Hamlet attachment panels, `InMemoryStorage` fault injection, and dual-dialect migration `0007`), Square `2.5` (typed `Haskavel.Mail` with `MailAddress` CRLF rejection, `MailConfig` production safety, Hamlet HTML + Shakespeare plain-text `Mailable` rendering, atomic `fileCaptureMailer` and dev-only sandboxed `/_dev/mail` preview, `Haskavel.Test.Mail` scoped assertions, dual-dialect `enqueueMailTx`/`relayQueuedMailOnce`/`sendMailAfterCommit` handoff outside `TxM`, and five pure starter mail modules with ten templates), Square `2.6` (GitHub Pages docs site with persistent pre-1.0 alpha banner, single-sourced `toolchain.data.ts`, fresh-checkout quickstart, 7-chapter team publishing tutorial, 5 Core Concepts guides, 13-concept Laravel to Haskavel glossary, strict `verify-dist.mjs` base-path and search-index verifier, and automated `.github/workflows/docs.yml` Pages deployment), and Square `2.7` (vendored MIT `persistent-sqlite`, zero-Docker `--db sqlite` default, companion migrations, live SQLite catalog drift checks, and `Production` safety guards) |
| **Stage 3** | Operable application | 5 | **In progress (`4 / 5` shipped)**: Square `3.1` (durable PostgreSQL 16 queue, `FOR UPDATE SKIP LOCKED` workers, lease heartbeats, `SIGKILL`/`SIGTERM` recovery, poison quarantine, `queue:work`/`queue:failed`/`queue:retry`, `Haskavel.Test.Jobs`), Square `3.2` (overlap-safe 5-field POSIX cron scheduler over PostgreSQL 16 advisory locks `1819436653`/`1819436654` with lease-expiry takeover, typed `Haskavel.Cache` with `Clock` TTLs, atomic shared `Haskavel.RateLimit` WAI middleware, dual-dialect migration `0009`, and `schedule:*`/`cache:prune` CLI commands), Square `3.3` (streaming `haskavel-driver-s3` over `minio-hs == 1.7.0`, new MIT `haskavel-driver-smtp` over `smtp-mail == 0.3.0.0` + `mime-mail == 0.5.2`, conditional driver extensions, fail-fast default-build guards, live MinIO + Mailpit proofs, and `storage:s3-*`/`mail:smtp-*` CLI probes), and Square `3.4` (Layer 0 `LogCorrelation` + 7-field `stderrJsonLogger`, `ObservabilityConfig` with `Production` debug-error guard, Layer 1 `Haskavel.Observability` W3C `traceparent`, vendor-neutral `Tracer`/`MetricsSink`, CSPRNG `ErrorReferenceId` 500 redaction across HTML/Inertia/JSON, `/healthz` + `/readyz` with shutdown probe bypass, and `Haskavel.Test.Observability`); Square `3.5` pending |
| **Stage 4** | Public beta | 4 | **Outlined** (supported toolchain matrix, PVP releases, unified Haddock, feature matrix, external pilots) |
| **Stage 5** | Demand-led expansion | 4 | **Sketched** (React Inertia starter, Redis/Valkey drivers, realtime channels, durable workflows) |

## Stage 0: Prove the architecture (Complete)

Every major architectural question was settled empirically inside `spike/stage-0/` before Stage 1 extraction began. Full numbers live in [Stage 0 benchmarks](/reference/stage-0-benchmarks).

| Square | Gate | Status | Outcome |
| --- | --- | --- | --- |
| `0.1` | Gate 5 | **Passed** | Pinned GHC `9.10.3` / Cabal `3.16.1.0` / HLS `2.14.0.0`, macOS arm64 and Linux x86_64 build footprints, MIT-compatible plan audit, isolated S3 driver (`minio-hs-1.7.0`). |
| `0.2` | Gate 4 | **Passed** | Unified `app/` library, offline pure `tinker`, `Foreign.Store` `BootStore`, `342.6 ms` controller / `366.8 ms` Hamlet / `464.7 ms` model reload p50, and 20-reload leak bounds. |
| `0.3` | Gate 1 | **Passed** | Servant `NamedRoutes`, Inertia v3 adapter (`423` LoC browser glue), single-source `ViaContract` JSON/TS codegen, and 4-surface refactor proof. |
| `0.4` | Gate 2 | **Passed** | Single-connection `TxM` (`TX-01..TX-08`) and budgeted custom PostgreSQL queue (`202` LoC, `Q-01..Q-06`) after disqualifying `odd-jobs` and `postgresql-simple-queue`. |
| `0.5` | Gate 3 | **Passed** | Hamlet (`shakespeare`) + `blaze-html` retained over `ihp-hsx-1.5.0` (`4.10` vs `3.70`) across form/HTMX, Inertia root shell, and HTML/plain-text mail without Yesod. |
| `0.6` | Gate 6 | **Passed** | Owned SQL migration runner with SHA-256 history, polling advisory locks, nontransactional concurrent index support, and live catalog drift checks. |

## Stage 1: Application skeleton (Complete: 7 / 7)

Stage 1 extracts the Stage 0 proof into MIT-licensed reusable Cabal packages (`haskavel-core`, `haskavel-inertia`, `haskavel-test`, `haskavel-cli`, `haskavel-driver-s3`) and the reference `starter/` application.

### Shipped in the workspace today

| Square | Area | What ships today |
| --- | --- | --- |
| `1.1` | Multi-package repo and core runtime | Six MIT Cabal packages, optional `cabal.project.drivers` overlay, `Haskavel.Extension`, `Haskavel.Prelude`, thin `haskavel` CLI spine, and macOS/Linux CI matrix with `audit-plan.py`. |
| `1.2` | Config, startup, and `AppM`/`WebM` | Applicative `EnvReader` validation, redacted `Secret` and `DatabaseUrl`, `AppEnv` capability record, signed `haskavel_session` + CSRF `419`, `ResourceScope` LIFO cleanup, request timeouts (`504`), body limits (`413`), and graceful `SIGTERM` drain (`503`). |
| `1.3` | Routing, links, and TS contracts | Cycle-free `Routes.Web`/`Routes.Api`, `MountedWai`, `PageRegistry`, `HasContract`/`ViaContract` codecs, `Patch`, `haskavel route:list`, deterministic `contract:generate [--check] [--json]`, and compile-fail fixtures. |
| `1.4` | Data layer and PostgreSQL testing | Hardened `TxM`, `withSavepoint`, `tryConstraint`, signed cursor and bounded offset pagination, composable Esqueleto `QueryScope`, `O(1)` batch loaders, rollback-scoped and isolated PostgreSQL test fixtures, `assertMaxQueries`, factories, and idempotent seeders. |
| `1.5` | Migration subsystem and drift checks | `Haskavel.Data.Migrations`, `Haskavel.Data.SchemaCheck`, `Haskavel.Cli.Migrate` (`migrate`, `migrate:status`, `migrate:check-drift`, `migrate:draft`), SQL line/column diagnostics, dirty recovery SQL, extension `MigrationSource` support, and CI `postgres-integration`. |
| `1.6` | Inertia/Vue 3 starter and HTML companion | Baseline Inertia v3 protocol (`IN-01..IN-10`), `Haskavel.Views` + `Haskavel.Views.Vite` dev/production manifest loader and safe `/build/assets/` serving (`VT-01..VT-06`), `Haskavel.Test.Inertia`, typed Vue 3 starter CRUD (`Posts/Index`, `Posts/Create`, `Posts/Edit`, `Errors/Status`), Gate 3 Hamlet + HTMX companion pages (`HT-01..HT-06`, `XSS-01..XSS-06`), cross-path parity (`CP-01..CP-07`), and CI `frontend-check`. |
| `1.7` | Unified `haskavel` CLI, dual `dev`, generators, and skills | Deterministic `haskavel new`, dual GHCi + Vite 6 `haskavel dev` supervisor (`pause`/`serve-stale`, fingerprinted `DrainedRebuild`, `DEV_RUNTIME_TEMPLATES` dev/prod guards, 20-reload leak bounds, dual `SIGINT`/`SIGTERM` process-group teardown), offline/DB-scoped `tinker`, all four `make:*` generators with non-overwrite protection and non-destructive `.draft.hs` model snippets, six starter `.agents/skills/` guides, `skills:check`, and CI `cli-and-skills-check`. |

## Stage 2: Private product alpha (Complete: 7 / 7)

All seven Stage 2 squares (`2.1` through `2.7`) are shipped and verified.

| Square | Focus | Status and capabilities |
| --- | --- | --- |
| `2.1` | Accounts and session authentication | **Shipped (`16 / 16` gates)**: Argon2id password hashing via frozen `crypton`, server-backed database sessions, session and CSRF rotation on privilege change, registration, login/logout, email verification, password reset with global session revocation, expiry, sliding-window login throttling, Vue 3 + Hamlet auth pages, and migration `0005`. |
| `2.2` | Validation, smart constructors, and `Patch` | **Shipped (`15 / 15` gates)**: non-monadic applicative `Haskavel.Validation`, opaque domain smart constructors (`PostTitle`, `PostSlug`, `PostSubtitle`, `WordBudget`, `ExpectedVersion`, `EmailAddress`) with compile-fail fixtures, race-free PostgreSQL `23505` and SQLite unique-constraint mapping inside `TxM`, generated `patch.ts` + Vue 3 `usePatchForm.ts` + Server HTML clear sentinels, and atomic optimistic `version` locking via dual-dialect migration `0006`. |
| `2.3` | Policies and browser security defaults | **Shipped (`16 / 16` gates)**: type-level route `Access` combinator with compile-time `RequireDeclaredAccess` and startup `assertAllRoutesDeclareAccess`, `route:list` access metadata, pure `Policies.Post` and `Policies.Attachment`, `Actions.Posts` permission rechecks inside `AppM`/`TxM`, CIDR-aware trusted proxies (`TRUSTED_PROXY_CIDRS`), HTTPS-aware secure cookies, Origin/Fetch-Metadata and constant-time CSRF across Inertia/HTML/multipart forms, default security headers, per-route body limits, and compile-time + runtime secret-leakage guards. |
| `2.4` | File uploads and local storage | **Shipped (`15 / 15` gates)**: streaming `Storage` capability (`storagePutStream`, `storageGetStream`) with atomic `.part` renames, incremental SHA-256, and symlink containment, `withMaxRequestBodyPolicy`, `Haskavel.Storage.Upload` magic-byte sniffing and RFC 5987 download headers, compile-time `ToJSON`/`HasContract` `ObjectKey` redaction, authorized downloads with cross-post IDOR protection, compensating `storageDelete` outside `TxM`, dual Vue 3 + Hamlet attachment panels, `InMemoryStorage` fault injection, and dual-dialect migration `0007`. |
| `2.5` | Typed mail and development capture | **Shipped (`15 / 15` gates)**: `MailConfig` with production safety guards (`MAIL_DRIVER=capture` and placeholder `MAIL_FROM_ADDRESS` rejected), `Haskavel.Mail` (`MailAddress` CRLF/NUL rejection, `Mailable`, Hamlet HTML + Shakespeare plain-text renderers over `appBaseUrl`, atomic `fileCaptureMailer` under `storage/mail-capture/` with structured log token redaction, dev-only sandboxed `/_dev/mail` preview mount, dual-dialect PG/SQLite `enqueueMailTx`/`relayQueuedMailOnce` on existing `job_queue`, and `sendMailAfterCommit`/`runTxWithPostCommitMail`), `Haskavel.Test.Mail` scoped fake assertions, compile-fail `TxM` proof (`SendMailInTxFail.hs`), and five pure starter mail modules (`Layout`, `Welcome`, `VerifyEmail`, `ResetPassword`, `PostPublished`) with ten templates. |
| `2.6` | GitHub Pages docs site and alpha tutorial | **Shipped (`15 / 15` gates)**: persistent pre-1.0 alpha banner (`AlphaBanner.vue`), single-sourced `toolchain.data.ts`, fresh-checkout quickstart, 7-chapter Team Publishing Tutorial (`docs/tutorial/`), 5 Core Concepts guides (`docs/concepts/`), 13-concept Laravel to Haskavel glossary (`docs/reference/laravel-to-haskell.md`), zero-dependency `docs/scripts/verify-dist.mjs` base-path/fragment/asset/search verifier, and automated `.github/workflows/docs.yml` GitHub Pages deployment. |
| `2.7` | Lightweight SQLite zero-config dev profile | **Shipped (`15 / 15` gates)**: vendored MIT `persistent-sqlite == 2.13.3.1` with mandatory pragmas (`foreign_keys = ON`, `WAL`, `synchronous = NORMAL`, `busy_timeout = 5000`), `--db sqlite` (`database/database.sqlite`) as the zero-Docker default for `haskavel new` (`--db postgres` for PostgreSQL 16), dual-dialect companion migrations (`database/migrations/sqlite/`), live SQLite catalog drift checks and draft SQL, `BEGIN IMMEDIATE` `TxM` and SQLite constraint mapping, SQLite test fixtures, and `Production` safety guards (`ALLOW_SQLITE_PRODUCTION=true`). |

## Stage 3: Operable application (In progress: 4 / 5)

Stage 3 proves that applications survive restarts, worker crashes, concurrent deployers, and real production infrastructure.

| Square | Focus | Status and capabilities |
| --- | --- | --- |
| `3.1` | Durable PostgreSQL queue and workers | **Shipped (`16 / 16` gates)**: `Haskavel.Jobs.{Types,Store,Worker}`, `QueueConfig` (11 `QUEUE_*` keys), dual-dialect migration `0008`, atomic `TxM` enqueue with `idempotency_key` deduplication, PostgreSQL 16 `FOR UPDATE SKIP LOCKED` claims, fenced lease heartbeats, `SIGKILL` crash takeover, exponential backoff, poison quarantine, built-in `mail.send` v1 consumer, starter `NotifyPostPublished` (`v1 -> v2`), `queue:work`/`queue:failed`/`queue:retry`, upgraded `make:job`, and `Haskavel.Test.Jobs`. |
| `3.2` | Scheduler, cache, and shared rate limits | **Shipped (`16 / 16` gates)**: dual-dialect migration `0009` (`scheduled_task_run`, `app_cache_entry`, `rate_limit_bucket`), `ScheduleConfig`/`CacheConfig`/`RateLimitConfig` with `Production` local-state and SQLite distributed-lock guards, `Haskavel.Schedule` pure 5-field POSIX `CronExpr` + PostgreSQL 16 advisory locks (`1819436653`/`1819436654`) + expired-lease takeover + `SIGTERM` drain, `Haskavel.Cache` (`CacheKey`, `LocalProcessOnly` vs. `SharedPostgres`, `cacheRemember`/`rememberCached`, bounded STM eviction, atomic PG upserts), `Haskavel.RateLimit` (single-statement race-free PG upserts, CIDR-validated proxy keys, SHA-256 bucket keys, `429` + `X-RateLimit-*` middleware bypassing `/healthz` and `/readyz`), `starter/app/Schedule/Tasks.hs`, and `schedule:list`/`schedule:run`/`schedule:work`/`cache:prune`. |
| `3.3` | Optional production drivers | **Shipped (`16 / 16` gates)**: streaming `haskavel-driver-s3` (`storagePutStream` with bounded SHA-256 and `removeIncompleteUpload` abort cleanup, `storageGetStream` via `Wai.StreamingBody`, `S3Config` TLS and `mkObjectKey` prefix guards, conditional `s3Extension`, `storage:s3-status`/`storage:s3-check`), new MIT `haskavel-driver-smtp` (`SmtpTlsMode`, `buildMimeMail` RFC 2046 multipart with CRLF/NUL rejection and `X-Idempotency-Key`, `newSmtpMailer` with `raceWithDeadline` and redacted `SmtpDeliveryError`, conditional `smtpExtension`, `mail:smtp-status`/`mail:smtp-check`), core `MailExternal` seam, starter fail-fast driver guards, `audit-plan.py` SMTP/MIME isolation, and live MinIO + Mailpit integration proofs. |
| `3.4` | Observability, tracing, and health checks | **Shipped (`16 / 16` gates)**: Layer 0 `LogCorrelation`, `logWithCorrelation`, and 7-field `stderrJsonLogger` in `Haskavel.Services`; `ObservabilityConfig` (`OBS_*` keys with `Production` debug-error guard) in `Haskavel.Config`; `isHealthProbeRequest`, `markDraining`, and `trackInFlightMiddlewareWithBypass` in `Haskavel.Core.Lifecycle`; Layer 1 `Haskavel.Observability` (strict W3C `traceparent` parser/formatter, vendor-neutral `Tracer`/`MetricsSink`, CSPRNG `ErrorReferenceId` 500 redaction across Browser HTML/Inertia/JSON, `withRequestObservabilityMiddleware`, `healthzResponse`, dialect-safe `checkDatabaseReadiness`, and `readyzWaiApp`); `AppEnv.{tracer,metrics}`, `RequestContext.{traceId,spanId}`, worker/scheduler correlation spans, `StatusErrorViewModel` error references, `GET /readyz` in `RootApi` & `route:list --json`, and `Haskavel.Test.Observability`. |
| `3.5` | Containerized deployment and drills | Reproducible slim runtime container bundling the compiled GHC executable, Vite production assets, native shared libraries, and migration CLI, verified with interrupted-migration and load-profiling drills. |

## Stage 4: Public beta (Outlined)

Stage 4 locks compatibility promises, API documentation, and public distribution details.

| Square | Focus | Key planned capabilities |
| --- | --- | --- |
| `4.1` | Toolchain matrix, PVP, and upgrade guides | Tested GHC/Cabal/PostgreSQL/Node support matrix, Haskell Package Versioning Policy (PVP) guarantees for framework libraries, and pinned dependency upgrade notes. |
| `4.2` | Versioned docs, unified Haddock, and doc CI | Cross-linked `cabal haddock-project` output published under `/api/` alongside tagged minor-version docs snapshots (such as `/v0.1/`) and CI compilation of Haskell and Vue code snippets. |
| `4.3` | Feature matrix, conformance, and naming | Published Inertia v3 feature coverage matrix (supported, experimental, unavailable) backed by client-independent fixtures, plus final public framework and CLI naming before MIT release. |
| `4.4` | External pilot applications | Two external pilot apps built end to end, validating the 30-minute authenticated CRUD onboarding target and operator failure-diagnosis workflows. |

## Stage 5: Demand-led expansion (Sketched)

Stage 5 tracks optional ecosystem additions to build only when real applications need them.

| Square | Focus | Key sketched ideas |
| --- | --- | --- |
| `5.1` | React Inertia starter | React + TypeScript starter components, Vite bootstrap, and browser tests reusing the existing `haskavel-inertia` server adapter and generated contracts unchanged. |
| `5.2` | Redis/Valkey drivers | Optional Redis/Valkey packages for shared cache, sessions, and distributed rate limiting (the lightweight SQLite dev profile was pulled forward to Square `2.7`). |
| `5.3` | Realtime, notifications, OAuth, and advanced Inertia | Authenticated broadcasting channels, multi-channel notifications, social login extensions, and advanced Inertia v3 features (deferred props, merging, history encryption, optional SSR). |
| `5.4` | Durable workflows and Haskell-native frontends | Versioned replayable durable workflows and optional Miso or Reflex-DOM integration packages for teams sharing Haskell across server and browser. |

## Related pages

- [Stage 0 benchmarks](/reference/stage-0-benchmarks) documents the empirical proof behind Stage 0's six passed gates.
- [Package map](/reference/packages) lists every package and exposed module shipped in the repository today.
- [Getting started](/guide/getting-started) walks through scaffolding and running an application in the current Stage 2 alpha workspace.
- [Team Publishing Tutorial](/tutorial/) builds the complete multi-user publishing app across seven chapters.
