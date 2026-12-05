---
description: Install the pinned Haskell toolchain, start PostgreSQL 16, build the Stage 1 workspace, run the starter application, and take a first look at routes, contracts, the dev server, and tinker.
---

<script setup lang="ts">
import { data } from '../.vitepress/workspace.data'
</script>

# Getting started

Laravel Haskell is an MIT-licensed, Laravel-inspired web framework for Haskell. It is organized as a multi-package Cabal workspace at the repository root, with a reference application under `starter/`. This page takes you from a fresh checkout to a running server, a regenerated TypeScript contract, a live reload loop, and a REPL session.

::: info Project status
Laravel Haskell has completed **Stage 1** (`7 / 7` squares shipped and verified). Stage 0 passed all six architecture gates, and Stage 1 ships the core packages, typed configuration and lifecycle, routing and contracts, the data layer and PostgreSQL test fixtures, SQL migrations with live catalog drift checks, the Inertia v3 plus Vue 3 starter and Hamlet/HTMX companion views, and the full `laravel-hs` CLI (`new`, dual GHCi + Vite 6 `dev`, `tinker`, `make:*`, `skills:check`, `route:list`, `contract:generate`, and `migrate*`). Authentication, mail delivery, file uploads, durable queue workers, and production drivers are planned for Stage 2 and Stage 3. See [Roadmap and status](/reference/roadmap) before you build anything you plan to ship.
:::

## What you will build

By the end of this page you will have:

1. Built all five default workspace packages with warnings treated as errors.
2. Run the starter's Warp server and fetched a post from its JSON API.
3. Listed every declared route and regenerated the TypeScript contracts.
4. Edited a controller while `laravel-hs dev` reloaded it in place.
5. Evaluated a domain function in `laravel-hs tinker` without starting a server.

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
- **PostgreSQL client libraries** (`libpq`) and `pkg-config`, because `postgresql-libpq` links against them at build time.
- **A PostgreSQL 16 server** for the server, the dev loop, and the integration tests. Pure REPL sessions, `route:list`, and `contract:generate` do not need a running database.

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

Start a disposable PostgreSQL 16 container that matches the CI service, then create a development database next to the test database:

```sh
docker run --name laravel-hs-postgres -d \
  -e POSTGRES_USER=postgres \
  -e POSTGRES_PASSWORD=postgres \
  -e POSTGRES_DB=laravel_hs_test \
  -p 5432:5432 postgres:16

docker exec laravel-hs-postgres createdb -U postgres laravel_hs_dev
```

If a step fails, [Troubleshooting](/reference/troubleshooting) covers the common `libpq`, `pkg-config`, and port conflicts.

## Build and test the workspace

Run every command on this page from the repository root. The first build compiles roughly two hundred Hackage packages and takes several minutes. Later builds reuse the Cabal store.

```sh
cabal update
cabal build all --ghc-options="-Werror"
```

Run the test suites. The non-PostgreSQL subset needs only the compiler:

```sh
# Unit, contract, and compile-fail checks (PostgreSQL may be stopped)
cabal test all --test-show-details=direct --test-option='--skip=Postgres'

# Full suite, including transaction, data-layer, and isolated-schema tests
export TEST_DATABASE_URL="postgresql://postgres:postgres@127.0.0.1:5432/laravel_hs_test"
cabal test all --test-show-details=direct
```

The Stage 1 evidence for Square 1.7 recorded all default test suites passing with PostgreSQL running and with `--skip=Postgres`.

## Run the starter server

The starter reads typed configuration from the live environment and an optional `.env` file in the working directory. Copy the template and start the server:

```sh
cp starter/.env.example .env
cabal run exe:application
```

The server validates every configuration key in one pass before it opens a socket. A bad value exits with code `2` and a redacted list of every problem, rather than failing on the first key. When it is ready, check the health endpoint and fetch the seeded post from a second terminal:

```sh
curl -fsS http://127.0.0.1:3000/healthz
curl -fsS http://127.0.0.1:3000/api/posts/9007199254740993
```

The post ID is `2^53 + 1` on purpose. It is larger than JavaScript's largest safe integer, so the response shows the contract layer at work: IDs and 64-bit integers travel as decimal strings, dates use ISO 8601, and the post status is a tagged union. Formatted for readability, the response looks like this:

```json
{
  "id": "9007199254740993",
  "authorId": "42",
  "title": "Laravel Haskell Starter Post",
  "subtitle": "Typed routing and contracts",
  "embargoDate": "2026-12-10",
  "body": "Single-source contracts keep Haskell and TypeScript aligned.",
  "status": { "tag": "Draft" },
  "wordBudget": "9007199254740993",
  "updatedAt": "2026-12-04T10:00:00Z"
}
```

::: tip Database-backed CRUD with an in-memory unit-test fallback
When the starter server boots with PostgreSQL configured (`DATABASE_URL`), the `/posts`, `/html/posts`, and `/api/posts` controllers persist posts and authors through `Models.Publishing` and `TxM`. Non-PostgreSQL unit tests fall back to an in-memory `TVar` store so `--skip=Postgres` runs without a database server. See [Data layer and PostgreSQL testing](/guide/data-and-testing) and [Frontend, Inertia, and views](/guide/frontend-and-views).
:::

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

With the server running on port `3000`, visit `http://127.0.0.1:3000/posts` for the Vue 3 + Inertia v3 CRUD interface or `http://127.0.0.1:3000/html/posts` for the server-rendered Hamlet + HTMX companion. See [Frontend, Inertia, and views](/guide/frontend-and-views) for the full protocol matrix, manifest versioning, and `DEV_RUNTIME_TEMPLATES` options.

Press <kbd>Ctrl</kbd>+<kbd>C</kbd>. The server stops accepting connections, drains in-flight requests up to `SHUTDOWN_TIMEOUT_SECONDS`, and runs every registered cleanup in reverse order before exiting `0`.

## Inspect routes and regenerate contracts

The `laravel-hs` CLI ships in `packages/laravel-hs-cli`. Project commands are delegated to the starter's own `exe:starter-cli`, so the framework CLI never depends on your application code.

```sh
cabal run -v0 exe:laravel-hs -- list
cabal run -v0 exe:laravel-hs -- route:list
cabal run -v0 exe:laravel-hs -- contract:generate --check --json
cabal run -v0 exe:laravel-hs -- skills:check --json
```

`route:list` prints every Servant route and mounted WAI sub-application with its surface (`inertia:page`, `web:redirect`, `api:json`, or `wai:mount`) and contract. `contract:generate --check` compares `starter/resources/js/generated/` against the Haskell source of truth and exits `3` if anything is stale. Type-check the generated files with the starter's TypeScript configuration:

```sh
npm --prefix starter ci
npm --prefix starter run typecheck
```

[Routing and contracts](/guide/routing-and-contracts) explains each combinator, and the [typed endpoint recipe](/cookbook/typed-endpoint) walks through adding a route end to end.

## Start the reload loop

Stop the starter server first so port `3000` is free, then run the dual GHCi + Vite 6 supervisor (or add `--no-vite` for backend-only work):

```sh
export DATABASE_URL="postgresql://postgres:postgres@127.0.0.1:5432/laravel_hs_test"
cabal run -v0 exe:laravel-hs -- dev --port 3000 --vite-url http://127.0.0.1:5173
```

Open `starter/app/Http/Controllers/Posts.hs`, change the success flash message in `update`, and save. The outer HTTP gate keeps port `3000` bound while GHCi recompiles the single changed module and swaps the inner application. Every response carries an `X-Laravel-Hs-Reload` header that names the generation it was served from:

```sh
curl -sI http://127.0.0.1:3000/healthz | grep -i x-laravel-hs-reload
curl -fsS http://127.0.0.1:3000/__dev/reload-status
```

If you introduce a type error, the gate answers with HTTP `503` and the exact `file:line:col` diagnostic until you fix it. It does not silently keep serving old code. [Reloads and module boundaries](/concepts/reload-and-module-boundaries) explains why.

## Explore the domain in tinker

`laravel-hs tinker` opens `cabal repl` over the project library. Pure expressions do not touch the database, so this works with PostgreSQL stopped:

```sh
cabal run exe:laravel-hs -- tinker --eval 'Domain.Posts.mkPostTitle "Shipping Stage 1"'
# Right (PostTitle "Shipping Stage 1")
```

For database work, `Dev.runTinker` and `Dev.runTinkerTx` run an `AppM` or `TxM` action against a scoped two-connection pool and close it before returning to the prompt.

## Scaffold a fresh project or module

Use `laravel-hs new` to create a standalone full-stack application, and use `make:controller`, `make:request`, `make:model`, and `make:job` to add modules without overwriting hand-edited files:

```sh
cabal run -v0 exe:laravel-hs -- new /tmp/my-blog --framework-path "$PWD"
cabal run -v0 exe:laravel-hs -- --project /tmp/my-blog make:controller Comments --resource --html
cabal run -v0 exe:laravel-hs -- --project /tmp/my-blog make:model Comment --group Publishing --migration
```

See [CLI and dev workflow](/guide/cli-and-dev-workflow) for all generator flags, JSON contracts, and `.agents/skills/` validation.

## Where to go next

- Learn how the packages fit together in [Packages and extensions](/guide/packages-and-extensions) and [Architecture and package layers](/concepts/architecture).
- Read [AppM, WebM, and TxM](/concepts/appm-webm-txm) before writing your first handler.
- Read [Migrations and schema drift](/guide/migrations) to apply SQL migrations, draft DDL from Persistent models, and gate pull requests with `migrate:check-drift`.
- Read [Frontend, Inertia, and views](/guide/frontend-and-views) to work with Inertia v3, Vue 3, Vite 6 manifests, and the Hamlet plus HTMX server HTML companion.
- Coming from Laravel? Start with [Laravel to Haskell](/concepts/laravel-to-haskell).
- Curious about the original proof of concept? The [Stage 0 spike walkthrough](/guide/stage-0-walkthrough) runs the preserved `spike/stage-0/` project.
