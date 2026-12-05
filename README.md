# Laravel Haskell

[![CI](https://github.com/georgebuilds/laravel-haskell/actions/workflows/ci.yml/badge.svg)](https://github.com/georgebuilds/laravel-haskell/actions/workflows/ci.yml)
[![Docs](https://github.com/georgebuilds/laravel-haskell/actions/workflows/docs.yml/badge.svg)](https://georgebuilds.github.io/laravel-haskell/)
[![License: MIT](https://img.shields.io/badge/license-MIT-blue.svg)](LICENSE)

An MIT-licensed, Laravel-inspired web framework for Haskell.

Laravel Haskell pairs familiar full-stack web ergonomics with static guarantees from GHC: cycle-free Servant named routes, one contract definition driving both Aeson JSON codecs and generated TypeScript declarations, single-connection database transactions, dual SQLite and PostgreSQL 16 support, and a supervised GHCi + Vite development server.

> **Pre-1.0 status:** Laravel Haskell is in active early development. Core runtime, routing, contracts, migrations, authentication, validation, authorization policies, browser security defaults, file uploads and local storage, typed mail with local capture, and the Inertia/Vue 3 + Hamlet starter are working and tested, while durable background workers and optional production drivers are still under active construction.
>
> **Documentation:** [https://georgebuilds.github.io/laravel-haskell/](https://georgebuilds.github.io/laravel-haskell/)

## Quick start (zero Docker)

Install the pinned toolchain (GHC `9.10.3`, Cabal `3.16.1.0`, Node 22+, and native `libpq` / `zlib` / `openssl` headers), then scaffold and boot a new SQLite-backed app from this repository:

```bash
cabal run -v0 exe:laravel-hs -- new my-app
cd my-app
laravel-hs migrate
laravel-hs dev
```

Pass `--db postgres` to `laravel-hs new` when you want a PostgreSQL 16 scaffold from the start. Switching an existing SQLite app to PostgreSQL 16 only requires changing `DB_CONNECTION=postgres` and `DATABASE_URL` in `.env` and running `laravel-hs migrate`.

## What is included

- **Multi-package architecture:** `laravel-hs-core`, `laravel-hs-inertia`, `laravel-hs-test`, `laravel-hs-cli`, an isolated optional `laravel-hs-driver-s3` overlay, and the `starter` reference application. The default build plan does not pull in cloud SDKs or copyleft dependencies.
- **Typed configuration and lifecycle:** Applicative environment loading, redacted `Secret` and `DatabaseUrl` wrappers with compile-time serialization guards, LIFO `ResourceScope` cleanup, request timeouts, body size limits, and graceful `SIGTERM` draining.
- **Routes and shared Haskell/TypeScript contracts:** Servant `NamedRoutes` decoupled from controllers, deterministic `contract:generate` emitting `scalars.ts`, `patch.ts`, `types.ts`, `routes.ts`, and `manifest.json` with a CI `--check` mode, and `route:list --json`.
- **Two complete frontend paths:** An Inertia v3 server adapter paired with Vite 6, Vue 3 (`<script setup lang="ts">`), and `usePatchForm`, alongside a server-rendered Hamlet + HTMX companion path.
- **Transactions, migrations, and drift checks:** Opaque single-connection `TxM` transactions with savepoints, constraint translation, cursor/offset pagination, Esqueleto scopes, batch loaders, ordered SQL migrations with SHA-256 history and 1-to-1 PostgreSQL/SQLite parity, and live catalog schema drift verification (`migrate:check-drift`).
- **Authentication and sessions:** Argon2id password hashing via `crypton`, database-backed sessions with privilege-change rotation, email verification, password reset tokens, and persistent login throttling.
- **Applicative validation, smart constructors, and `Patch` updates:** Non-monadic `Validation e a` accumulating all field errors in one pass, opaque domain newtypes (`PostTitle`, `PostSlug`, `PostSubtitle`, `WordBudget`, `ExpectedVersion`, `EmailAddress`), race-free PostgreSQL and SQLite unique-constraint mapping, end-to-end 3-state `Patch` (`Keep | Clear | Set`), and atomic optimistic concurrency.
- **Route access policies and browser security defaults:** Compile-time route access level declarations (`Public`, `Authenticated`, `AdminOnly`) verified at the type level, pure resource policies rechecked across HTTP and `AppM` actions, CIDR-aware trusted proxy resolution, Origin and Fetch Metadata checks with constant-time CSRF verification, default browser security headers, per-route body limits, and compile-time plus dev-mode secret leakage guards.
- **Streaming file uploads and local storage:** Non-buffering multipart uploads with MIME allowlist and magic-byte verification, atomic temporary-file staging with incremental SHA-256 hashing, server-generated CSPRNG object keys with compile-time `ToJSON` and `HasContract` guards, compensating cleanup outside `TxM`, authorized chunked downloads with RFC 5987 headers, and an in-memory storage fake with fault injection.
- **Typed mail and local capture:** Compile-time `Mailable` templates using Hamlet HTML and Shakespeare plain text, fail-closed CRLF and NUL header validation, atomic `storage/mail-capture/` output with query-token log redaction, a development-only sandboxed `/_dev/mail` inbox preview, transactional handoff via `job_queue` or post-commit dispatch (enforced outside `TxM` at compile time), and scoped `Laravel.Test.Mail` assertions.
- **Unified CLI and developer loop:** `laravel-hs new`, `dev` (supervising GHCi reloads and Vite 6 with clean shutdown), `tinker` (`cabal repl`), `route:list`, `migrate*`, `contract:generate`, and `make:*` generators.

## Repository layout

| Path | Description |
| --- | --- |
| `packages/laravel-hs-core` | Core runtime (`AppM`, `WebM`, `TxM`), config, sessions, auth primitives, validation, migrations, schema checks, routing, and TypeScript contract codegen |
| `packages/laravel-hs-inertia` | Framework-agnostic Inertia v3 server protocol adapter and page registry |
| `packages/laravel-hs-test` | SQLite and PostgreSQL test database fixtures, query-count assertions, fakes, and compile-fail test helpers |
| `packages/laravel-hs-cli` | Standalone `laravel-hs` CLI (`new`, `dev`, `tinker`, `migrate*`, `route:list`, `make:*`) |
| `packages/laravel-hs-driver-s3` | Optional S3 storage driver isolated under `cabal.project.drivers` |
| `starter/` | Reference full-stack application (`app/`, `database/migrations/`, `resources/js/`, `resources/views/`, `test/`) |
| `docs/` | VitePress documentation site |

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
npm --prefix docs ci && npm --prefix docs run build
```

Preview the documentation site locally:

```bash
npm --prefix docs run dev
```

## License

MIT. See [LICENSE](LICENSE).
