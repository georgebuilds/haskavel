---
description: Go from a fresh checkout to a running, verified Haskavel application with zero-Docker SQLite by default or PostgreSQL 16, using haskavel new, migrate, dev, tinker, and cabal test all.
---

<script setup lang="ts">
import { data as pins } from '../.vitepress/toolchain.data'
import { data as workspace } from '../.vitepress/workspace.data'
</script>

# Getting started

Haskavel is an MIT-licensed, Laravel-inspired full-stack web framework for Haskell. New applications created with `haskavel new` default to a zero-config local SQLite database (`database/database.sqlite`) backed by Hackage-pinned `persistent-sqlite`, so you can scaffold, migrate, run tests, and start the live reload loop without Docker or an external database server. PostgreSQL {{ pins.postgres }} remains first-class for staging, CI, and production via `--db postgres` or a `.env` change.

::: info Public Beta v0.1 status
Haskavel is in **Public Beta (`v0.1`)** across the full application and operational stack (accounts and sessions, applicative validation and 3-state `Patch`, type-level route policies and browser security defaults, streaming uploads and local storage, typed mail with `/_dev/mail` capture, dual SQLite and PostgreSQL 16 support, durable PostgreSQL 16 background queue workers, overlap-safe cron scheduling, typed caching, shared rate limits, opt-in S3 and SMTP drivers, correlated JSON observability with `/healthz` and `/readyz` probes, and multi-stage non-root containers). Review the [supported toolchain matrix and PVP policy](/reference/compatibility), <a href="/haskavel/api/index.html" target="_self">unified Haddock API reference</a>, [Inertia v3 feature matrix](/reference/inertia-matrix), and [Beta readiness (v0.1)](/reference/beta-readiness) before building production services.
:::

## 1. Prerequisites

The workspace pins its toolchain so every developer machine and CI runner resolves the exact same package plan. These values are read from root `cabal.project` and `.github/workflows/ci.yml` at docs build time:

| Tool | Pinned version | Source of truth |
| --- | --- | --- |
| GHC | <code>{{ pins.ghc }}</code> | `with-compiler` in `cabal.project` |
| `cabal-install` | <code>{{ pins.cabal }}</code> | `.github/workflows/ci.yml` |
| PostgreSQL | <code>{{ pins.postgres }}</code> | `postgres-integration` service in `.github/workflows/ci.yml` |
| Node.js | <code>{{ pins.node }}</code> | `.github/workflows/ci.yml` |
| Hackage index | <code>{{ workspace.indexState }}</code> | `index-state` in `cabal.project` |
| Fourmolu | <code>{{ workspace.fourmoluVersion }}</code> | `format-check` job in `.github/workflows/ci.yml` |

Install the native C build libraries (`libpq` headers are required at compile time because both `persistent-sqlite` and `persistent-postgresql` compile into `haskavel-core`, enabling `.env`-only switching from SQLite dev to PostgreSQL production):

::: code-group

```sh [macOS (Homebrew)]
brew install pkgconf libpq zlib openssl@3
export PATH="$(brew --prefix libpq)/bin:$HOME/.local/bin:$PATH"
export PKG_CONFIG_PATH="$(brew --prefix libpq)/lib/pkgconfig:$(brew --prefix zlib)/lib/pkgconfig:$(brew --prefix openssl@3)/lib/pkgconfig${PKG_CONFIG_PATH:+:$PKG_CONFIG_PATH}"
```

```sh [Ubuntu 24.04 / Debian]
sudo apt-get update
sudo apt-get install -y --no-install-recommends \
  pkg-config libpq-dev zlib1g-dev libssl-dev libgmp-dev libffi-dev libnuma-dev
```

:::

Install GHC, Cabal, and Haskell Language Server through [GHCup](https://www.haskell.org/ghcup/):

```sh
ghcup install ghc 9.10.3 --set
ghcup install cabal 3.16.1.0 --set
ghcup install hls 2.14.0.0 --set
```

If a native library or port check fails, see [Troubleshooting](/reference/troubleshooting).

## 2. Build the CLI and scaffold a fresh project

From a clean checkout of the Haskavel repository, compile the workspace (the first build compiles Hackage dependencies into your Cabal store; subsequent builds are incremental):

```sh
cabal update
cabal build all --ghc-options="-Werror"
```

Resolve the built `haskavel` binary (or add it to your `PATH`) and scaffold a fresh application in a clean directory:

::: code-group

```sh [SQLite default (zero Docker)]
CLI_BIN="$(cabal list-bin -v0 exe:haskavel)"
"$CLI_BIN" new ./my-publishing-app --framework-path "$PWD"
cd ./my-publishing-app
npm install
```

```sh [PostgreSQL 16]
CLI_BIN="$(cabal list-bin -v0 exe:haskavel)"
"$CLI_BIN" new ./my-publishing-app --db postgres --framework-path "$PWD"
cd ./my-publishing-app
# Review DATABASE_URL in .env before running migrate
npm install
```

```sh [Clean skeleton (SQLite)]
CLI_BIN="$(cabal list-bin -v0 exe:haskavel)"
"$CLI_BIN" new ./my-app --minimal --framework-path "$PWD"
cd ./my-app
npm install
```

:::

The `--minimal` skeleton keeps the welcome route, health probes, auth and session wiring, one baseline migration, and the Vite + Inertia shell while omitting the demo blog modules, pages, and twelve demo migrations. It combines with `--db postgres` and `--frontend react`; replace the `/posts` checks below with `/` when you scaffold with it.

`haskavel new` generates both `.env` (with a fresh 64-character CSPRNG `SESSION_SECRET`) and `.env.example`, copies `cabal.project.freeze` so dependency versions stay deterministic, and creates both PostgreSQL migrations (`database/migrations/`) and SQLite companions (`database/migrations/sqlite/`).

See [Database backends (SQLite & PostgreSQL)](/guide/database-backends) for the SQLite 3 vs. PostgreSQL {{ pins.postgres }} feature matrix, production safety guards (`ALLOW_SQLITE_PRODUCTION=true`), and the upgrade path to PostgreSQL.

## 3. Apply SQL migrations and check schema drift

Run pending migrations, inspect migration status in machine-readable JSON, and verify zero drift between the live database catalog and your Persistent models:

```sh
"$CLI_BIN" migrate
"$CLI_BIN" migrate:status --json
"$CLI_BIN" migrate:check-drift --json
```

On SQLite, `haskavel migrate` creates `database/database.sqlite` automatically, enforces the mandatory SQLite pragmas (`foreign_keys = ON`, `journal_mode = WAL`, `synchronous = NORMAL`, `busy_timeout = 5000`), and applies every pending companion SQL file with SHA-256 checksum tracking.

## 4. Start the supervised dev loop and REPL

Launch the dual GHCi + Vite 6 supervisor from one terminal (pass `--no-vite` if you only want the Haskell backend and server-rendered Hamlet views):

```sh
"$CLI_BIN" dev --port 3000 --vite-url http://127.0.0.1:5173
```

In a second terminal, verify the live reload status header, inspect the Inertia + Vue 3 app at `http://127.0.0.1:3000/posts` and the Hamlet + HTMX companion at `http://127.0.0.1:3000/html/posts`, and inspect the declared routes:

```sh
curl -fsS http://127.0.0.1:3000/healthz
curl -fsS http://127.0.0.1:3000/__dev/reload-status
"$CLI_BIN" route:list
```

Open `haskavel tinker` to evaluate pure domain functions offline without touching the database, or run scoped database queries via `Dev.runTinker` and `Dev.runTinkerTx`:

```sh
"$CLI_BIN" tinker --eval 'Domain.Posts.mkPostTitle "Shipping Alpha"'
# Right (PostTitle "Shipping Alpha")
```

Press <kbd>Ctrl</kbd>+<kbd>C</kbd> in the `haskavel dev` terminal to drain in-flight requests and shut down both GHCi and Vite cleanly.

## 5. Run tests, contract checks, and Vue type-checking

Verify your scaffolded project end to end:

```sh
cabal build all --ghc-options="-Werror"
cabal test all --test-show-details=direct
"$CLI_BIN" contract:generate
"$CLI_BIN" contract:generate --check --json
"$CLI_BIN" skills:check --json
npm run typecheck
npm run build
```

Running `contract:generate` once on a freshly scaffolded project writes the full generated contract set (`scalars.ts`, `patch.ts`, `types.ts`, `routes.ts`, and `manifest.json`) so subsequent `contract:generate --check --json` gates exit `0` with `"upToDate": true`.

When working inside the Haskavel monorepo itself, run the zero-Docker suite (unit, contract, CLI, compile-fail, and SQLite tests) or point `TEST_DATABASE_URL` at PostgreSQL {{ pins.postgres }} for the full PostgreSQL integration suite:

```sh
# Zero-Docker monorepo suite (unit, contract, CLI, compile-fail, and SQLite tests)
cabal test all --test-show-details=direct --test-option='--skip=Postgres'

# Full monorepo suite including PostgreSQL 16 integration tests
docker run --name haskavel-postgres -d \
  -e POSTGRES_USER=postgres \
  -e POSTGRES_PASSWORD=postgres \
  -e POSTGRES_DB=haskavel_test \
  -p 5432:5432 postgres:16

export TEST_DATABASE_URL="postgresql://postgres:postgres@127.0.0.1:5432/haskavel_test"
cabal test all --test-show-details=direct
```

To boot the monorepo's complete reference `starter/` application (including accounts, policies, attachments, and `/_dev/mail` capture) against SQLite with zero Docker:

```sh
export DB_CONNECTION=sqlite
export DB_DATABASE="$PWD/starter/database/database.sqlite"
cabal run -v0 exe:haskavel -- migrate
cabal run -v0 exe:haskavel -- migrate:check-drift --json
npm --prefix starter ci
npm --prefix starter run typecheck
cabal run -v0 exe:haskavel -- dev --port 3000 --vite-url http://127.0.0.1:5173
```

## Where to go next

- Follow the hands-on [Team Publishing Tutorial (Chapter 1: Setup and migrations)](/tutorial/01-setup-and-migrations) to walk through all seven chapters covering migrations `0001..0009`, accounts, validation, `Patch`, policies, uploads, typed mail, and testing.
- Read [Core Concepts](/concepts/) for concise mental models covering `AppM`/`WebM`/`TxM`, `Routes.Web`/`Routes.Api`, cohesive Persistent models, dual frontend parity, and driver isolation.
- Coming from PHP/Laravel? Keep the [Laravel to Haskavel Glossary](/reference/laravel-to-haskell) open beside your editor.

::: tip Historical architectural spike
The frozen architectural proof that preceded package extraction remains archived under `spike/stage-0/` for benchmark reproducibility (see [Stage 0 spike walkthrough](/guide/stage-0-walkthrough) and [Stage 0 benchmarks](/reference/stage-0-benchmarks)). New applications always use `haskavel` from the repository root rather than `spike-dev` or `spike-migrate`.
:::
