---
description: Set up the Stage 0 posts demo, run the GHCi reload server, apply PostgreSQL migrations, and generate TypeScript contracts and route helpers.
---

<script setup lang="ts">
import { data } from '../.vitepress/stage-zero.data'
</script>

# Getting started

Run the posts demo from a local copy of the Laravel Haskell repository. This Stage 0 spike lets you explore a small Haskell web app with Servant named routes, Inertia v3 + Vue 3 contracts, single-connection PostgreSQL transactions (`TxM`) with a durable background worker, and a supervised GHCi reload loop.

::: tip Stage 1 workspace at the repository root
The Stage 1 multi-package Cabal monorepo now lives at the repository root (`packages/laravel-hs-{core,inertia,test,cli}` and `starter/`), while `spike/stage-0/` remains preserved intact for the Stage 0 walkthrough below. See [Packages and extensions](/guide/packages-and-extensions) for the root workspace commands, optional `cabal.project.drivers` isolation, and `laravel-hs` CLI usage, [Configuration and lifecycle](/guide/configuration-and-lifecycle) for typed environment validation, `Secret` redaction, `AppM`/`WebM`, and graceful `SIGTERM` draining, [Routing and contracts](/guide/routing-and-contracts) for cycle-free Servant named routes, `MountedWai`, typed Inertia `Page`/`PageRegistry`, `laravel-hs route:list [--json]`, and `laravel-hs contract:generate [--check]`, [Data layer and PostgreSQL testing](/guide/data-and-testing) for `TxM`, query helpers, batch loaders, isolated PostgreSQL test fixtures (`TEST_DATABASE_URL`), N+1 assertions, factories, and idempotent seeders, and [CLI and dev workflow](/guide/cli-and-dev-workflow) for the supervised `laravel-hs dev --no-vite` GHCi reload server and `laravel-hs tinker`.

From the repository root, run the Stage 1 dev server, tinker REPL, or full test suite against PostgreSQL 16 with:

```sh
export DATABASE_URL="postgresql://postgres:postgres@127.0.0.1:5432/laravel_hs_test"
export TEST_DATABASE_URL="$DATABASE_URL"

cabal run exe:laravel-hs -- dev --no-vite --port 3000
cabal run exe:laravel-hs -- tinker --eval 'Domain.Posts.mkPostTitle "Shipping Stage 1"'
cabal test all --test-show-details=direct
```
:::

## Prerequisites

- GHC and `cabal` from [GHCup](https://www.haskell.org/ghcup/) or your existing Haskell toolchain. Make sure the pinned compiler, <code>{{ data.compiler }}</code>, is on your `PATH`. Cabal reads the pin from `spike/stage-0/cabal.project`.
- PostgreSQL client development libraries (`libpq`) for compiling the spike, plus a running local PostgreSQL database reachable via `DATABASE_URL` when running `spike-dev`, `spike-app`, `spike-worker`, or the PostgreSQL integration tests. Pure REPL sessions (`cabal repl lib:spike-app`), `contract-gen`, and `route-list` do not require PostgreSQL to be running.
- Node.js and `npm` if you want to type-check (`vue-tsc`) and bundle (`vite build`) the Vue 3 + Inertia v3 frontend in `spike/stage-0`.

## Run the posts app

The spike uses Cabal today, and Square 1.7 plans an Artisan-style CLI for Laravel Haskell under the provisional name `laravel-hs`, with commands including `new`, `dev`, `tinker`, and `route:list`.

Copy the sample environment file or export `DATABASE_URL` (defaults live in `spike/stage-0/.env.example`), then start the supervised GHCi reload server on port `3000`.

```sh
cd spike/stage-0
cp .env.example .env
PORT=3000 cabal run exe:spike-dev
```

`spike-dev` binds `http://127.0.0.1:3000` once, keeps a PostgreSQL connection pool inside `BootStore` across compatible edits, watches `app/`, `resources/views/`, and `.env`, and exposes live reload state at `GET /__dev/reload-status`. Set `DEV_ON_COMPILE_ERROR=pause` (default, HTTP `503` diagnostic) or `DEV_ON_COMPILE_ERROR=serve-stale` (explicit header and warning banner) to control compile-error behavior.

Keep the server running. In a second terminal, fetch the seeded post.

```sh
curl -fsS \
  http://127.0.0.1:3000/api/posts/1
```

The JSON response contains the post with string ID `"1"`, title `Welcome to Laravel Haskell`, and tagged status `{"tag":"Draft"}`. Stop the server with <kbd>Ctrl</kbd>+<kbd>C</kbd>, which drains in-flight requests, closes the PostgreSQL pool, and shuts down the child GHCi process group cleanly.

## Generate TypeScript contracts and check the Vue app

From `spike/stage-0`, regenerate `resources/js/generated/{types.ts,routes.ts,manifest.json}` directly from the Haskell `Framework.Contract` and Servant `NamedRoutes` declarations, then run Vue template type-checking and the Vite production build:

```sh
cabal run exe:contract-gen
npm install
npm run typecheck
npm run build
```

`npm run typecheck` executes `vue-tsc --noEmit` with `strict: true` and `exactOptionalPropertyTypes: true` so broken Vue template props or stale route parameter calls fail immediately, even though `vite build` alone is transpile-only.

## Explore domain rules in the REPL

Load the shared `app/` library directly in GHCi without starting the web server or connecting to PostgreSQL:

```sh
cd spike/stage-0
cabal repl lib:spike-app
```

Inside GHCi, pure domain functions such as `Domain.Posts.mkPostTitle` and `Domain.Posts.publishPost` run immediately. For scoped database checks, `Application.runTinker` acquires a small pool via `bracket` and releases every connection before returning to the prompt.

## Inspect the routes

From `spike/stage-0`, run the route inventory (human table or `--json`). This command works with the demo server and PostgreSQL stopped.

```sh
cabal run exe:route-list
cabal run exe:route-list -- --json
```

The table shows each declared route's HTTP method, URI, name, surface (`inertia:page`, `web:redirect`, or `api:json`), and contract target. Look for `api.posts.show` to find the route you just tried.

## Apply PostgreSQL migrations

Use a fresh development database for the migration and worker exercises. Set `DATABASE_URL` in `spike/stage-0/.env` or export it in your shell. From `spike/stage-0`, apply the numbered SQL files and check the live schema against the Persistent models.

```sh
cabal run exe:spike-migrate -- migrate
cabal run -v0 exe:spike-migrate -- status --json
cabal run -v0 exe:spike-migrate -- check-drift --json
```

`status` reports the applied and pending files with their checksums. `check-drift` exits with code `4` when the live schema differs from the models. Run `migrate` explicitly before starting the worker. The web server reads migration history when it starts or reloads.

## Run the background worker and transaction tests

From `spike/stage-0`, start the durable PostgreSQL job worker (`exe:spike-worker`), which claims jobs from `job_queue` using `SELECT ... FOR UPDATE SKIP LOCKED`, renews active leases on a background heartbeat, applies exponential backoff with poison quarantine, and drains in-flight jobs cleanly on `SIGTERM` or <kbd>Ctrl</kbd>+<kbd>C</kbd>:

```sh
cd spike/stage-0
cabal run exe:spike-worker
```

Run the unified Hspec suite for the transaction, worker, migration, and schema-drift checks. The database tests create isolated schemas. `qualify-queue.sh` also checks worker takeover after `SIGKILL` and drain on `SIGTERM`.

```sh
cabal test spike-app-test --test-show-details=direct
bash scripts/qualify-queue.sh
```

## Follow the request

Open these files relative to `spike/stage-0`.

- In `app/Routes/Api.hs` and `app/Routes/Web.hs`, Servant `NamedRoutes` declare the API and browser routes without importing controllers.
- In `app/Application.hs`, Servant `serveWithContext` binds `Routes.Web` and `Routes.Api` to controller handlers.
- In `app/Http/Controllers/Posts.hs`, `apiShow`, `edit`, and `update` execute application logic and return typed contracts or Inertia `Page` responses.
- In `app/Http/Requests/StorePost.hs`, `PostDto`, `PostEditProps`, and `UpdatePostInput` define the single-source `Framework.Contract` codecs shared by Aeson and `types.ts`.
- In `app/Framework/Data/Tx.hs`, `app/Framework/Jobs.hs`, and `app/Jobs/NotifyPostPublished.hs`, `TxM` composes Persistent writes and durable `job_queue` inserts on one borrowed `PG.Connection`, while `spike-worker` renders `Mail.PostPublished` strictly after commit.
- Open `/html/posts/1/edit` to try the server-rendered edit form. It validates and saves the title, subtitle, embargo date, word budget, and Markdown body in the spike's in-memory post store. With `HX-Request: true`, the route returns the form fragment for HTMX clients. The form, Inertia v3 root document, and notification emails use Shakespeare templates and `blaze-html`.
