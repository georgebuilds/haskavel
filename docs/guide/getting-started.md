---
description: Start a new Laravel Haskell project in four commands with zero-Docker SQLite, or build the multi-package workspace with PostgreSQL 16 and explore routes, contracts, migrations, dev reloads, and tinker.
---

<script setup lang="ts">
import { data } from '../.vitepress/workspace.data'
</script>

# Getting started

Laravel Haskell is an MIT-licensed, Laravel-inspired web framework for Haskell. New applications created with `laravel-hs new` default to a zero-config local SQLite database (`database/database.sqlite`) with vendored `persistent-sqlite`, so you can scaffold, migrate, run tests, and boot the live reload loop with zero Docker containers and zero external database servers. PostgreSQL 16 remains first-class for staging, CI, and production via `--db postgres` or a `.env` change.

::: info Project status
Laravel Haskell has completed **Stage 1** (`7 / 7` squares shipped) and **Stage 2 Squares 2.1, 2.2, 2.3, 2.4, 2.5, and 2.7** (accounts, sessions, applicative validation and `Patch` updates, type-level route policies and browser security defaults, streaming uploads and local storage, typed mail with local capture and `/_dev/mail`, plus the lightweight SQLite zero-config dev profile). Remaining Stage 2 docs publishing (`2.6`) and Stage 3 operational capabilities (durable queue workers and production drivers) are queued next. See [Roadmap and status](/reference/roadmap) before you build anything you plan to ship.
:::

## Quick start: four commands, zero Docker (SQLite default)

Once the `laravel-hs` CLI is built or on your `PATH`, you can create and boot a new full-stack application against SQLite without starting Docker or a database server:

```sh
laravel-hs new my-blog
cd my-blog
laravel-hs migrate
laravel-hs dev
```

What happens automatically:

1. `laravel-hs new my-blog` defaults to `--db sqlite`, generates both `.env` (with a freshly generated 64-character CSPRNG `SESSION_SECRET`) and `.env.example`, adds SQLite `.gitignore` rules, and scaffolds both PostgreSQL migrations (`database/migrations/`) and SQLite companions (`database/migrations/sqlite/`).
2. `laravel-hs migrate` creates `database/database.sqlite` automatically, enforces the four mandatory SQLite pragmas (`foreign_keys = ON`, `journal_mode = WAL`, `synchronous = NORMAL`, `busy_timeout = 5000`), and applies every pending SQLite migration with SHA-256 history tracking.
3. `laravel-hs dev` starts the supervised GHCi reload loop and Vite 6 HMR server (run `npm install` first for Vue 3 HMR, or pass `laravel-hs dev --no-vite` to inspect `/healthz`, `/html/posts`, and the JSON API immediately without Node packages).
4. `cabal test` runs the generated SQLite test suite with zero Docker.

To scaffold a project pre-configured for PostgreSQL 16 instead, pass `--db postgres`:

```sh
laravel-hs new my-blog --db postgres
```

See [Database backends (SQLite & PostgreSQL)](/guide/database-backends) for the complete SQLite 3 vs. PostgreSQL 16 feature matrix, production safety guards (`ALLOW_SQLITE_PRODUCTION=true`), and the 5-step upgrade path to PostgreSQL 16.

## Prerequisites

The workspace pins its toolchain so that every machine and CI runner resolves the same package plan. These values are read directly from `cabal.project` and `.github/workflows/ci.yml` when this site builds:

| Tool | Pinned version | Where the pin lives |
| --- | --- | --- |
| GHC | <code>{{ data.compiler }}</code> | `with-compiler` in `cabal.project` |
| `cabal-install` | <code>{{ data.cabalVersion }}</code> | `.github/workflows/ci.yml` |
| Hackage index | <code>{{ data.indexState }}</code> | `index-state` in `cabal.project` |
| Fourmolu | <code>{{ data.fourmoluVersion }}</code> | `format-check` job in CI |
| Node.js (docs and TypeScript checks) | <code>{{ data.nodeVersion }}</code> or newer | `docs-build` job in CI |

You also need:

- **GHCup** to install GHC, Cabal, and Haskell Language Server `2.14.0.0`.
- **PostgreSQL client headers (`libpq`) and `pkg-config` as a source-build prerequisite.** Both `persistent-sqlite` (using its vendored C amalgamation, requiring no system `libsqlite3-dev`) and `persistent-postgresql` compile into `laravel-hs-core` so switching any app from SQLite dev to PostgreSQL 16 production is a pure `.env` change. No database server or Docker container is required to develop, migrate, or test on SQLite.
- **PostgreSQL 16 (optional for local dev; required for PostgreSQL integration tests and multi-node production).**

::: code-group

```sh [macOS (Homebrew)]
brew install pkgconf libpq zlib openssl@3
export PATH="$(brew --prefix libpq)/bin:$PATH"
export PKG_CONFIG_PATH="$(brew --prefix libpq)/lib/pkgconfig:$(brew --prefix zlib)/lib/pkgconfig:$(brew --prefix openssl@3)/lib/pkgconfig"
```

```sh [Ubuntu 24.04]
sudo apt-get update
sudo apt-get install -y --no-install-recommends \
  pkg-config libpq-dev zlib1g-dev libssl-dev libgmp-dev libffi-dev libnuma-dev
```

:::

Install the Haskell toolchain with GHCup:

```sh
ghcup install ghc 9.10.3 --set
ghcup install cabal 3.16.1.0 --set
ghcup install hls 2.14.0.0 --set
```

If a step fails, [Troubleshooting](/reference/troubleshooting) covers common `libpq`, `pkg-config`, and port conflicts.

## Build and test the repository workspace

Run every command below from the repository root. The first build compiles roughly two hundred Hackage packages and takes several minutes; later builds reuse the Cabal store.

```sh
cabal update
cabal build all --ghc-options="-Werror"
```

Run the test suites. The default non-PostgreSQL run executes unit, contract, CLI, compile-fail, **and all SQLite integration and parity tests** without Docker:

```sh
# Zero-Docker suite: unit, contract, CLI, and SQLite tests
cabal test all --test-show-details=direct --test-option='--skip=Postgres'
```

To also run the full PostgreSQL 16 integration suite (`M-01..M-11`, `D-01..D-05`, `TX-01..TX-08`, and PostgreSQL auth feature tests), start a disposable PostgreSQL 16 container matching CI:

```sh
docker run --name laravel-hs-postgres -d \
  -e POSTGRES_USER=postgres \
  -e POSTGRES_PASSWORD=postgres \
  -e POSTGRES_DB=laravel_hs_test \
  -p 5432:5432 postgres:16

docker exec laravel-hs-postgres createdb -U postgres laravel_hs_dev

export TEST_DATABASE_URL="postgresql://postgres:postgres@127.0.0.1:5432/laravel_hs_test"
cabal test all --test-show-details=direct
```

## Run the starter server and sign in

You can boot the repository's `starter/` application against SQLite immediately without Docker, or against PostgreSQL 16:

::: code-group

```sh [SQLite (zero Docker)]
export DB_CONNECTION=sqlite
export DB_DATABASE=starter/database/database.sqlite
cabal run -v0 exe:laravel-hs -- migrate
cabal run -v0 exe:laravel-hs -- migrate:check-drift --json
cabal run exe:application
```

```sh [PostgreSQL 16]
cp starter/.env.example .env
cabal run -v0 exe:laravel-hs -- migrate
cabal run -v0 exe:laravel-hs -- migrate:check-drift --json
cabal run exe:application
```

:::

The server validates every configuration key in one pass before it opens a socket. A bad value exits with code `2` and a redacted list of every problem, rather than failing on the first key. When it is ready, check the health endpoint and verify that protected API endpoints require authentication:

```sh
curl -fsS http://127.0.0.1:3000/healthz
curl -i http://127.0.0.1:3000/api/auth/me
# HTTP/1.1 401 Unauthorized -> {"error":"Authentication required."}
```

Visit `http://127.0.0.1:3000/register` (or `http://127.0.0.1:3000/html/register`) to create an account, or seed the development accounts (`editor@example.test` and `author@example.test`, both using development-only password `laravel-hs-dev-password` with verified emails) via `Database.Seeders.Starter.runStarterSeeders` in `laravel-hs tinker`. In development mode, outgoing welcome, verification, and password-reset emails are captured atomically under `storage/mail-capture/` and can be inspected at `http://127.0.0.1:3000/_dev/mail` without running an SMTP server. See [Authentication and sessions](/guide/authentication-and-sessions) and [Typed mail and local capture](/guide/mail-and-capture).

## Build and serve the frontend assets

The starter serves both the Inertia v3 + Vue 3 application at `/posts` and the server-rendered Hamlet + HTMX companion at `/html/posts`. Install the starter Node dependencies, type-check the TypeScript and Vue templates, and build the production Vite 6 manifest:

```sh
npm --prefix starter ci
npm --prefix starter run typecheck
npm --prefix starter run build
```

For local development with both Haskell hot reload and Vite 6 HMR together, `laravel-hs dev` supervises GHCi and Vite 6 from one terminal (see [Start the reload loop](#start-the-reload-loop) below). You can also run Vite standalone in a separate terminal when running `exe:application` directly:

```sh
npm --prefix starter run dev
```

With the server running on port `3000`, visit `http://127.0.0.1:3000/posts` for the Vue 3 + Inertia v3 CRUD interface or `http://127.0.0.1:3000/html/posts` for the server-rendered Hamlet + HTMX companion. Press <kbd>Ctrl</kbd>+<kbd>C</kbd> to stop the server cleanly with graceful request drain.

## Inspect routes and regenerate contracts

The `laravel-hs` CLI ships in `packages/laravel-hs-cli`. Project commands are delegated to the application's own `exe:*-cli`, so the framework CLI never depends on application code.

```sh
cabal run -v0 exe:laravel-hs -- list
cabal run -v0 exe:laravel-hs -- route:list
cabal run -v0 exe:laravel-hs -- contract:generate --check --json
cabal run -v0 exe:laravel-hs -- skills:check --json
```

`route:list` prints every Servant route and mounted WAI sub-application with its surface (`inertia:page`, `web:redirect`, `api:json`, or `wai:mount`) and contract. `contract:generate --check` compares `starter/resources/js/generated/` against the Haskell source of truth and exits `3` if anything is stale.

## Start the reload loop

Stop the starter server first so port `3000` is free, then run the dual GHCi + Vite 6 supervisor (or add `--no-vite` for backend-only work):

```sh
export DB_CONNECTION=sqlite
export DB_DATABASE=starter/database/database.sqlite
cabal run -v0 exe:laravel-hs -- dev --port 3000 --vite-url http://127.0.0.1:5173
```

Open `starter/app/Http/Controllers/Posts.hs`, change the success flash message in `update`, and save. The outer HTTP gate keeps port `3000` bound while GHCi recompiles the single changed module and swaps the inner application. SQLite `.sqlite`, `-wal`, `-shm`, `-journal`, and `.migrate.lock` writes are ignored by the watcher so active database queries never trigger reload storms. Every response carries an `X-Laravel-Hs-Reload` header:

```sh
curl -sI http://127.0.0.1:3000/healthz | grep -i x-laravel-hs-reload
curl -fsS http://127.0.0.1:3000/__dev/reload-status
```

## Explore the domain in tinker

`laravel-hs tinker` opens `cabal repl` over the project library. Pure expressions do not touch the database:

```sh
cabal run exe:laravel-hs -- tinker --eval 'Domain.Posts.mkPostTitle "Shipping Stage 2"'
# Right (PostTitle "Shipping Stage 2")
```

For database work, `Dev.runTinker` and `Dev.runTinkerTx` run an `AppM` or `TxM` action against a scoped two-connection pool and close it before returning to the prompt.

## Scaffold a fresh project against a local checkout

When developing from this repository checkout, pass `--framework-path "$PWD"` so the scaffolded project pins the local framework packages and copies `cabal.project.freeze`:

```sh
cabal run -v0 exe:laravel-hs -- new /tmp/my-blog --framework-path "$PWD"
cd /tmp/my-blog
cabal run --project-file=cabal.project -v0 exe:laravel-hs -- migrate
cabal run --project-file=cabal.project -v0 exe:laravel-hs -- dev --no-vite
```

See [CLI and dev workflow](/guide/cli-and-dev-workflow) for all generator flags (`make:controller`, `make:request`, `make:model`, `make:job`), JSON contracts, and `.agents/skills/` validation.

## Where to go next

- Read [Database backends (SQLite & PostgreSQL)](/guide/database-backends) for SQLite pragmas, companion migrations, production safety guards, and moving to PostgreSQL 16.
- Learn how the packages fit together in [Packages and extensions](/guide/packages-and-extensions) and [Architecture and package layers](/concepts/architecture).
- Read [AppM, WebM, and TxM](/concepts/appm-webm-txm) before writing your first handler.
- Read [Migrations and schema drift](/guide/migrations) to apply SQL migrations, draft DDL from Persistent models, and gate pull requests with `migrate:check-drift`.
- Read [Authentication and sessions](/guide/authentication-and-sessions) for Argon2id password hashing, sessions, single-use tokens, and login throttling.
- Read [Typed mail and local capture](/guide/mail-and-capture) to author Hamlet + plain-text `Mailable` emails, inspect `storage/mail-capture/` and `/_dev/mail`, and hand off mail safely outside `TxM`.
- Coming from Laravel? Start with [Laravel to Haskell](/concepts/laravel-to-haskell).
