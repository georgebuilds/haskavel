<p align="center">
  <picture>
    <source media="(prefers-color-scheme: dark)" srcset="docs/public/logo-dark.svg" />
    <source media="(prefers-color-scheme: light)" srcset="docs/public/logo.svg" />
    <img src="docs/public/logo.svg" alt="Haskavel logo" width="220" />
  </picture>
</p>

# Haskavel

[![CI](https://github.com/georgebuilds/haskavel/actions/workflows/ci.yml/badge.svg)](https://github.com/georgebuilds/haskavel/actions/workflows/ci.yml)
[![Docs](https://github.com/georgebuilds/haskavel/actions/workflows/docs.yml/badge.svg)](https://georgebuilds.github.io/haskavel/)
[![codecov](https://codecov.io/gh/georgebuilds/haskavel/graph/badge.svg?branch=main)](https://codecov.io/gh/georgebuilds/haskavel)
[![License: MIT](https://img.shields.io/badge/license-MIT-blue.svg)](LICENSE)

An MIT-licensed, Laravel-inspired full-stack web framework for Haskell.

Haskavel pairs familiar full-stack web ergonomics with static guarantees from GHC: cycle-free Servant named routes, one contract definition driving both Aeson JSON codecs and generated TypeScript declarations, single-connection database transactions, dual SQLite and PostgreSQL 16 support, durable background job workers, overlap-safe scheduling, typed caching, shared rate limiting, correlated observability and health probes, opt-in S3 and SMTP drivers, multi-stage non-root container deployment, and a supervised GHCi + Vite development server.

> **Recommended prerelease:** [Haskavel v0.3.0.0](https://github.com/georgebuilds/haskavel/releases/tag/v0.3.0.0) is the GitHub source prerelease for new projects. Hackage publication is pending. The [v0.1 Public Beta docs](https://georgebuilds.github.io/haskavel/v0.1/) remain available as a historical snapshot.
>
> **Documentation:** [https://georgebuilds.github.io/haskavel/](https://georgebuilds.github.io/haskavel/)

## Quick start (zero Docker)

Install the pinned toolchain (GHC `9.10.3`, Cabal `3.16.1.0`, and native `libpq` / `zlib` / `openssl` headers), then build the CLI from the tagged source and scaffold a SQLite-backed app:

```bash
git clone --branch v0.3.0.0 https://github.com/georgebuilds/haskavel.git
cd haskavel
cabal update
cabal build exe:haskavel
CLI_BIN="$(cabal list-bin -v0 exe:haskavel)"
"$CLI_BIN" new my-app --framework-path "$PWD"
cd my-app
"$CLI_BIN" migrate
"$CLI_BIN" dev --port 3000 --no-vite
```

Keep the v0.3.0.0 demo on loopback. Its post editor accepts anonymous writes. Open `http://127.0.0.1:3000/html/posts`. Follow [Save your first SQLite post](https://georgebuilds.github.io/haskavel/guide/getting-started.html#_4-save-your-first-sqlite-post) to submit the form and reload your saved draft.

Pass `--db postgres` to `haskavel new` when you want a PostgreSQL 16 scaffold from the start. Switching an existing SQLite app to PostgreSQL 16 only requires changing `DB_CONNECTION=postgres` and `DATABASE_URL` in `.env` and running `haskavel migrate`.

## What is included

- **Multi-package architecture:** Ten MIT framework packages across three isolated Cabal plans plus the `starter` reference application: default native `haskavel-contract`, `haskavel-core`, `haskavel-inertia`, `haskavel-test`, and `haskavel-cli` (`cabal.project`); optional native `haskavel-driver-redis`, `haskavel-oauth`, `haskavel-driver-s3`, and `haskavel-driver-smtp` (`cabal.project.drivers`); and client-only WebAssembly `haskavel-miso` (`cabal.project.wasm`). Eight packages are independently eligible for Hackage (`contract`, `core`, `inertia`, `test`, `cli` after the matching public Git tag resolves, `driver-redis`, `oauth`, and WASM-only `miso`), while `haskavel-driver-s3` is held on a pinned upstream `minio-hs` Git commit and `haskavel-driver-smtp` remains a repository overlay with patched `vendor/smtp-mail-0.3.0.0/`. The default build plan does not pull in cloud SDKs, HTTP/TLS clients, SMTP libraries, WASM packages, or copyleft dependencies.
- **Typed configuration and lifecycle:** Applicative environment loading, redacted `Secret` and `DatabaseUrl` wrappers with compile-time serialization guards, LIFO `ResourceScope` cleanup, request timeouts, body size limits, and graceful `SIGTERM` draining.
- **Routes and shared Haskell/TypeScript contracts:** Servant `NamedRoutes` decoupled from controllers, deterministic `contract:generate` emitting `scalars.ts`, `patch.ts`, `types.ts`, `routes.ts`, and `manifest.json` with a CI `--check` mode, and `route:list --json`.
- **Two complete frontend paths:** An Inertia v3 server adapter paired with Vite 6, Vue 3 (`<script setup lang="ts">`), and `usePatchForm`, alongside a server-rendered Hamlet + HTMX companion path.
- **Transactions, migrations, and drift checks:** Opaque single-connection `TxM` transactions with savepoints, constraint translation, cursor/offset pagination, Esqueleto scopes, batch loaders, ordered SQL migrations with SHA-256 history and 1-to-1 PostgreSQL/SQLite parity, and live catalog schema drift verification (`migrate:check-drift`).
- **Authentication and sessions:** Argon2id password hashing via `crypton`, database-backed sessions with privilege-change rotation, email verification, password reset tokens, and persistent login throttling.
- **Applicative validation, smart constructors, and `Patch` updates:** Non-monadic `Validation e a` accumulating all field errors in one pass, opaque domain newtypes (`PostTitle`, `PostSlug`, `PostSubtitle`, `WordBudget`, `ExpectedVersion`, `EmailAddress`), race-free PostgreSQL and SQLite unique-constraint mapping, end-to-end 3-state `Patch` (`Keep | Clear | Set`), and atomic optimistic concurrency.
- **Route access policies and browser security defaults:** Compile-time route access level declarations (`'PublicAccess`, `'GuestOnlyAccess`, `'AuthenticatedAccess`, `'VerifiedAccess`, `'RoleAccess`) verified at the type level, pure resource policies rechecked across HTTP and `AppM` actions, CIDR-aware trusted proxy resolution, Origin and Fetch Metadata checks with constant-time CSRF verification, default browser security headers, per-route body limits, and compile-time plus dev-mode secret leakage guards.
- **Streaming file uploads and local storage:** Non-buffering multipart uploads with MIME allowlist and magic-byte verification, decoder-free PNG/JPEG/WebP dimension sniffing with decode-safety caps, atomic temporary-file staging with incremental SHA-256 hashing, server-generated CSPRNG object keys with compile-time `ToJSON` and `HasContract` guards, compensating cleanup outside `TxM`, authorized chunked downloads with RFC 5987 headers, and an in-memory storage fake with fault injection.
- **Confined static files and capability URLs:** `Haskavel.Web.Static` for symlink-safe serving with weak/strong ETags, `304`, ordered cache rules, and RFC 9110 `206`/`416` byte ranges, plus `Haskavel.Web.SignedUrl` temporary HMAC-SHA256 URLs, `Haskavel.Web.Webhook` timestamped replay-window verification, and deterministic `Accept-Language` negotiation.
- **Typed mail and local capture:** Compile-time `Mailable` templates using Hamlet HTML and Shakespeare plain text, fail-closed CRLF and NUL header validation, atomic `storage/mail-capture/` output with query-token log redaction, a development-only sandboxed `/_dev/mail` inbox preview, transactional handoff via `job_queue` or post-commit dispatch (enforced outside `TxM` at compile time), and scoped `Haskavel.Test.Mail` assertions.
- **Durable PostgreSQL 16 background queues:** Versioned `JobDefinition` contracts, atomic `TxM` `enqueueJobTx` with idempotency deduplication, `SKIP LOCKED` workers with heartbeat leases, crash recovery, graceful `SIGTERM` drain, `queue:work` / `queue:failed` / `queue:retry` CLI commands, and `Haskavel.Test.Jobs` assertions.
- **Overlap-safe scheduler, typed cache, and shared rate limits:** 5-field POSIX cron scheduling (`Haskavel.Schedule`) coordinated over PostgreSQL 16 advisory locks with lease-expiry takeover and `schedule:list` / `schedule:run` / `schedule:work` CLI commands, a typed JSON cache (`Haskavel.Cache`) with `Clock`-driven TTLs and `cache:prune`, and shared atomic HTTP/API fixed-window rate limiting (`Haskavel.RateLimit`) emitting `429` with `Retry-After` and `X-RateLimit-*` headers.
- **Opt-in production drivers and integrations (Redis/Valkey, OAuth2/OIDC, S3, and SMTP):** Valkey 8 / Redis cache, session, rate-limit, and Pub/Sub backends (`packages/haskavel-driver-redis`), PKCE OAuth2 and JWKS-verified OIDC social login (`packages/haskavel-oauth`), streaming S3 and MinIO object storage (`packages/haskavel-driver-s3`), and MIT-licensed STARTTLS/TLS mail delivery (`packages/haskavel-driver-smtp`) isolated strictly under `cabal.project.drivers`, with fail-fast default-build guards and `redis:status` / `redis:check`, `storage:s3-status` / `storage:s3-check`, and `mail:smtp-status` / `mail:smtp-check` CLI probes.
- **Observability, tracing hooks, and health probes:** Correlated 7-field JSON logging across HTTP requests and background workers (`requestId`, `jobId`, `traceId`), strict W3C `traceparent` parsing, vendor-neutral `Tracer` and `MetricsSink` hooks, redacted HTTP `500` responses with CSPRNG `X-Error-Reference` IDs, and `/healthz` + `/readyz` probes with graceful-shutdown bypass.
- **Multi-stage non-root container deployment and chaos drills:** Reproducible `deploy/Dockerfile` (`ENABLE_DRIVERS=false|true`) shipping stripped GHC binaries, Vite 6 assets, SQL migrations, and verified `ldd` closure as UID `10001`, PID-1 role dispatch via `deploy/entrypoint.sh` (`web`, `worker`, `scheduler`, `migrate`, `cli`), `deploy/docker-compose.yml` over PostgreSQL 16, automated chaos drills (`scripts/stage3-chaos-drills.sh`), and sustained load RSS/GC profiling (`scripts/profile-rss-gc.py`).
- **Unified CLI and developer loop:** `haskavel new`, `dev` (supervising GHCi reloads and Vite 6 with clean shutdown), `tinker` (`cabal repl`), `route:list`, `migrate*`, `queue:*`, `schedule:*`, `cache:prune`, `storage:s3-*`, `mail:smtp-*`, `contract:generate`, `skills:check`, and `make:*` generators.

## Repository layout

| Path | Description |
| --- | --- |
| `packages/haskavel-contract` | Pure zero-C shared contract and validation DSL reused across native GHC and `wasm32-wasi` (registry-eligible) |
| `packages/haskavel-core` | Core runtime (`AppM`, `WebM`, `TxM`), config, sessions, auth primitives, validation, migrations, schema checks, queues, workflows, scheduler, cache, rate limiting, routing, and TypeScript contract codegen (registry-eligible) |
| `packages/haskavel-inertia` | Framework-agnostic Inertia v3 server protocol adapter, SSR seam, and page registry (registry-eligible) |
| `packages/haskavel-test` | SQLite and PostgreSQL test database fixtures, query-count assertions, fakes, and compile-fail test helpers (registry-eligible) |
| `packages/haskavel-cli` | Standalone `haskavel` CLI (`new`, `dev`, `tinker`, `migrate*`, `queue:*`, `workflow:*`, `schedule:*`, `cache:prune`, `redis:*`, `storage:s3-*`, `mail:smtp-*`, `route:list`, `make:*`; registry-eligible once the matching public Git tag resolves) |
| `packages/haskavel-driver-redis` | Optional Redis and Valkey 8 cache, session, rate-limit, and Pub/Sub broadcast driver isolated under `cabal.project.drivers` (registry-eligible) |
| `packages/haskavel-oauth` | Optional PKCE OAuth2 and JWKS-verified OIDC social login package isolated under `cabal.project.drivers` (registry-eligible) |
| `packages/haskavel-miso` | Opt-in `arch(wasm32)` client-only Miso 1.15 hydration, CSRF fetch, and `Patch` helpers isolated under `cabal.project.wasm` (registry-eligible, WASM plan) |
| `packages/haskavel-driver-s3` | Optional streaming S3/MinIO storage driver isolated under `cabal.project.drivers` (source release archive; Hackage upload held on pinned upstream `minio-hs` Git commit) |
| `packages/haskavel-driver-smtp` | Optional MIT STARTTLS/TLS SMTP mail driver isolated under `cabal.project.drivers` (repository overlay only with patched `vendor/smtp-mail-0.3.0.0/`) |
| `starter/` | Reference full-stack application (`app/`, `database/migrations/`, `resources/js/`, `resources/views/`, `test/`) |
| `examples/miso-notes/` | Shared Haskell + Miso/WASM notes example (`shared/`, `server/`, `client/`) |
| `deploy/` | Multi-stage `Dockerfile`, PID-1 `entrypoint.sh`, `docker-compose.yml`, and `.env.docker.example` |
| `docs/` | VitePress documentation site and OKF v0.3 knowledge bundle (`docs/knowledge/`) |

## Working on this repository

Build all default packages with warnings treated as errors:

```bash
cabal build all --ghc-options="-Werror"
```

Run the zero-Docker test suite (unit, CLI, compile-fail, and SQLite 3 parity tests):

```bash
cabal test all --test-show-details=direct --test-option='--skip=Postgres'
```

Run the full test suite including live PostgreSQL 16 integration and concurrency tests (with PostgreSQL 16 listening on `127.0.0.1:5432`):

```bash
cabal test all --test-show-details=direct
```

Verify generated TypeScript contracts, Vue 3 typechecking, formatting, dependency licenses, and docs:

```bash
cabal run -v0 exe:starter-cli -- contract:generate --check
npm --prefix starter ci && npm --prefix starter run typecheck && npm --prefix starter run build
find packages starter -name '*.hs' -print0 | xargs -0 fourmolu --mode check
python3 scripts/audit-plan.py --plan dist-newstyle/cache/plan.json
npm --prefix docs ci && npm --prefix docs run build && npm --prefix docs run verify:dist
```

Preview the documentation site locally:

```bash
npm --prefix docs run dev
```

## Sibling projects

| Project | Language | Status | Links |
| --- | --- | --- | --- |
| **Haskavel** | Haskell | Recommended prerelease (v0.3.0.0) | [Docs](https://georgebuilds.github.io/haskavel/) · [GitHub](https://github.com/georgebuilds/haskavel) |
| **Camavel** | OCaml | In development | [More projects](https://georgebuilds.github.io/) |

## License

MIT. See [LICENSE](LICENSE).

Laravel is a registered trademark of Laravel Holdings Inc. Haskavel is an independent open-source project and is not affiliated with or endorsed by Laravel.
