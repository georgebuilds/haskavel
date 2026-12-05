---
description: Run the preserved Stage 0 spike in spike/stage-0, including the GHCi reload server, contract generation, PostgreSQL migrations, the durable job worker, and the request trace that proved the architecture.
---

<script setup lang="ts">
import { data } from '../.vitepress/stage-zero.data'
</script>

# Stage 0 spike walkthrough

Before any reusable package existed, a single Cabal project under `spike/stage-0/` proved the architecture end to end. It is preserved byte for byte so the [Stage 0 benchmarks](/reference/stage-0-benchmarks) stay reproducible. This page runs it.

::: warning The spike is evidence, not the framework
New work happens in the Stage 1 workspace at the repository root. The spike uses its own module names (`Framework.*` instead of `Laravel.*`) and its own executables (`spike-dev`, `contract-gen`, `route-list`, `spike-migrate`, `spike-worker`). Use [Getting started](/guide/getting-started) for the current framework.
:::

## Why the spike still matters

Stage 0 settled six questions by experiment rather than by preference. Each gate has a binary verdict and a recorded decision:

| Gate | Square | Question | Decision |
| --- | --- | --- | --- |
| 1 | 0.3 | Can Servant carry browser routes, Inertia pages, and shared contracts? | Servant `NamedRoutes`, an Inertia v3 adapter, and one contract for JSON and TypeScript. |
| 2 | 0.4 | Can a transaction share one connection with job inserts? | Opaque single-connection `TxM` and a budgeted PostgreSQL queue with leases and crash recovery. |
| 3 | 0.5 | Which server template engine should the starter use? | Hamlet and `blaze-html`, scoring `4.10` against `3.70` for `ihp-hsx`. |
| 4 | 0.2 | Can GHCi reloads keep resources alive safely? | A supervised GHCi runner with a versioned `Foreign.Store` shell and fingerprinted rebuilds. |
| 5 | 0.1 | Does the dependency plan build on macOS and Linux under MIT terms? | Pinned toolchain, MIT-compatible default plan, isolated S3 driver. |
| 6 | 0.6 | Which migration runner owns schema history? | A small owned runner over `postgresql-simple` with SHA-256 checksums and advisory locks. |

## Prerequisites

- GHC and `cabal` from [GHCup](https://www.haskell.org/ghcup/). The spike pins its own compiler, <code>{{ data.compiler }}</code>, in `spike/stage-0/cabal.project`.
- PostgreSQL client libraries (`libpq`) for compiling, plus a running PostgreSQL database reachable through `DATABASE_URL` for `spike-dev`, `spike-app`, `spike-worker`, and the integration tests. Pure REPL sessions (`cabal repl lib:spike-app`), `contract-gen`, and `route-list` do not need PostgreSQL.
- Node.js and `npm` if you want to type-check (`vue-tsc`) and bundle (`vite build`) the spike's Vue 3 and Inertia v3 frontend.

## Run the posts app

Copy the sample environment file or export `DATABASE_URL` (defaults live in `spike/stage-0/.env.example`), then start the supervised GHCi reload server on port `3000`:

```sh
cd spike/stage-0
cp .env.example .env
PORT=3000 cabal run exe:spike-dev
```

`spike-dev` binds `http://127.0.0.1:3000` once, keeps a PostgreSQL connection pool inside `BootStore` across compatible edits, watches `app/`, `resources/views/`, and `.env`, and exposes live reload state at `GET /__dev/reload-status`. Set `DEV_ON_COMPILE_ERROR=pause` (default, HTTP `503` diagnostic) or `DEV_ON_COMPILE_ERROR=serve-stale` (explicit header and warning banner) to control compile-error behavior. The same design now ships as [`laravel-hs dev`](/guide/cli-and-dev-workflow).

Keep the server running. In a second terminal, fetch the seeded post:

```sh
curl -fsS http://127.0.0.1:3000/api/posts/1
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

`npm run typecheck` runs `vue-tsc --noEmit` with `strict: true` and `exactOptionalPropertyTypes: true`, so broken Vue template props and stale route parameters fail immediately. The Gate 1 evidence showed why this matters: an injected `UserId` passed where a `PostId` was required, and a missing prop reference, both passed `vite build` (exit `0`) because Vite only transpiles, while `vue-tsc` failed with exit `2` and exact diagnostics.

## Explore domain rules in the REPL

Load the shared `app/` library directly in GHCi without starting the web server or connecting to PostgreSQL:

```sh
cd spike/stage-0
cabal repl lib:spike-app
```

Inside GHCi, pure domain functions such as `Domain.Posts.mkPostTitle` and `Domain.Posts.publishPost` run immediately. For scoped database checks, `Application.runTinker` acquires a small pool with `bracket` and releases every connection before returning to the prompt.

## Inspect the routes

From `spike/stage-0`, run the route inventory as a table or as JSON. This command works with the demo server and PostgreSQL stopped:

```sh
cabal run exe:route-list
cabal run exe:route-list -- --json
```

The table shows each declared route's HTTP method, URI, name, surface (`inertia:page`, `web:redirect`, or `api:json`), and contract target. Look for `api.posts.show` to find the route you just called.

## Apply PostgreSQL migrations

Use a fresh development database for the migration and worker exercises. Set `DATABASE_URL` in `spike/stage-0/.env` or export it in your shell, then apply the numbered SQL files and check the live schema against the Persistent models:

```sh
cabal run exe:spike-migrate -- migrate
cabal run -v0 exe:spike-migrate -- status --json
cabal run -v0 exe:spike-migrate -- check-drift --json
```

`status` reports applied and pending files with their checksums. `check-drift` exits `4` when the live schema differs from the models. Run `migrate` explicitly before starting the worker. The web server reads migration history when it starts or reloads.

## Run the background worker and transaction tests

Start the durable PostgreSQL job worker (`exe:spike-worker`). It claims jobs from `job_queue` with `SELECT ... FOR UPDATE SKIP LOCKED`, renews active leases on a background heartbeat, applies exponential backoff with poison quarantine, and drains in-flight jobs on `SIGTERM` or <kbd>Ctrl</kbd>+<kbd>C</kbd>:

```sh
cd spike/stage-0
cabal run exe:spike-worker
```

Run the unified Hspec suite for the transaction, worker, migration, and schema-drift checks. The database tests create isolated schemas. `qualify-queue.sh` also checks worker takeover after `SIGKILL` and drain on `SIGTERM`:

```sh
cabal test spike-app-test --test-show-details=direct
bash scripts/qualify-queue.sh
```

::: info Where the queue went
The durable queue proved Gate 2 inside the spike. The reusable packages ship only the `Laravel.Jobs.JobId` seam today, and the starter's `0002_create_job_queue.sql` migration creates the table that tests use. A supported queue, worker, and scheduler are Stage 3 work on the [roadmap](/reference/roadmap).
:::

## Follow the request

Open these files relative to `spike/stage-0`:

- In `app/Routes/Api.hs` and `app/Routes/Web.hs`, Servant `NamedRoutes` declare the API and browser routes without importing controllers.
- In `app/Application.hs`, Servant `serveWithContext` binds `Routes.Web` and `Routes.Api` to controller handlers.
- In `app/Http/Controllers/Posts.hs`, `apiShow`, `edit`, and `update` run application logic and return typed contracts or Inertia `Page` responses.
- In `app/Http/Requests/StorePost.hs`, `PostDto`, `PostEditProps`, and `UpdatePostInput` define the single-source `Framework.Contract` codecs shared by Aeson and `types.ts`.
- In `app/Framework/Data/Tx.hs`, `app/Framework/Jobs.hs`, and `app/Jobs/NotifyPostPublished.hs`, `TxM` composes Persistent writes and durable `job_queue` inserts on one borrowed `PG.Connection`, while `spike-worker` renders `Mail.PostPublished` strictly after commit.
- Open `/html/posts/1/edit` to try the server-rendered edit form. It validates and saves the title, subtitle, embargo date, word budget, and Markdown body in the spike's in-memory post store. With `HX-Request: true`, the route returns the form fragment for HTMX clients. The form, the Inertia v3 root document, and notification emails use Shakespeare templates and `blaze-html`.

## Map spike modules to Stage 1 packages

| Spike module | Stage 1 home |
| --- | --- |
| `Framework.Contract`, `Framework.Contract.TypeScript` | `Laravel.Contract`, `Laravel.Contract.TypeScript` in `laravel-hs-core` |
| `Framework.Web.Inertia` | `Laravel.Inertia`, `Laravel.Inertia.Protocol` in `laravel-hs-inertia` |
| `Framework.Web.Session` | `Laravel.Web.Session` in `laravel-hs-core` |
| `Framework.Web.RouteInventory` | `Laravel.Routing` in `laravel-hs-core` |
| `Framework.Data.Tx` | `Laravel.Data.Tx` and `Laravel.Data` in `laravel-hs-core` |
| `BootStore`, `cmd/DevMain.hs` | `Laravel.Core.Dev.BootStore`, `Laravel.Core.Dev`, and `Laravel.Cli.Dev` |
| `exe:route-list`, `exe:contract-gen` | `laravel-hs route:list` and `laravel-hs contract:generate` |
| `TestSupport.Postgres` | `Laravel.Test.Database` in `laravel-hs-test` |
