---
description: Go from a fresh checkout to a running, verified Haskavel application with zero-Docker SQLite by default or PostgreSQL 16, using haskavel new, migrate, dev, tinker, and cabal test all.
---

<script setup lang="ts">
import { data as pins } from '../.vitepress/toolchain.data'
import { data as versions } from '../.vitepress/versions.data'
import { data as workspace } from '../.vitepress/workspace.data'
</script>

# Getting started

Build a local publishing app, open its first page, and save a draft in SQLite. This walkthrough uses the full generated scaffold and its server-rendered Hamlet form. You can run it with GHC and Cabal before installing Node or starting a database server.

::: info Recommended prerelease
Start with <a :href="'https://github.com/georgebuilds/haskavel/releases/tag/v' + versions.recommendedVersion">v{{ versions.recommendedVersion }}</a>, a GitHub source prerelease. Hackage publication is pending. For existing v0.2 apps, read the [upgrade guide](/guide/upgrading) before switching.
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

Install GHC and Cabal through [GHCup](https://www.haskell.org/ghcup/):

```sh
ghcup install ghc 9.10.3 --set
ghcup install cabal 3.16.1.0 --set
# Optional editor support
ghcup install hls 2.14.0.0 --set
```

If a native library or port check fails, see [Troubleshooting](/reference/troubleshooting).

## 2. Build the CLI and scaffold a fresh project

Clone the tagged prerelease and compile the CLI. Cabal downloads its dependencies from Hackage and reuses them on later builds.

```sh
git clone --branch v0.3.0.0 https://github.com/georgebuilds/haskavel.git
cd haskavel
cabal update
cabal build exe:haskavel
```

Resolve the built `haskavel` binary (or add it to your `PATH`) and scaffold a fresh application in a clean directory:

```sh
CLI_BIN="$(cabal list-bin -v0 exe:haskavel)"
"$CLI_BIN" new ./my-publishing-app --framework-path "$PWD"
cd ./my-publishing-app
```

The CLI generates a local SQLite configuration in `.env`, a fresh session secret, and a Cabal freeze file. For other scaffolds, see the [CLI reference](/reference/cli) and [database guide](/guide/database-backends).

## 3. Apply SQL migrations and check schema drift

Run pending migrations, inspect migration status in machine-readable JSON, and verify zero drift between the live database catalog and your Persistent models:

```sh
"$CLI_BIN" migrate
"$CLI_BIN" migrate:status --json
"$CLI_BIN" migrate:check-drift --json
```

On a fresh v0.3.0.0 scaffold, the first run prints the created database file and all twelve migrations (the lock wait varies):

```text
Created SQLite database file: database/database.sqlite
Applied 12 migration(s) to schema "main" (lock wait 17 ms):
  0001_create_accounts_and_posts.sql
  0002_create_job_queue.sql
  0003_add_post_subtitle_and_editor_fk.sql
  0004_posts_published_idx_concurrent.sql
  0005_create_auth_sessions_and_tokens.sql
  0006_add_post_slug_and_version.sql
  0007_create_post_attachments.sql
  0008_add_job_queue_correlation_and_lease_idx.sql
  0009_create_scheduler_cache_and_rate_limits.sql
  0010_create_notifications.sql
  0011_create_oauth_identities.sql
  0012_create_workflows.sql
```

`migrate:status --json` reports `"appliedCount": 12`, `"pendingCount": 0`, and `"dirtyCount": 0`. `migrate:check-drift --json` reports `"findingCount": 0`. A second `migrate` run says `Nothing to migrate. Schema "main" is up to date.`

On SQLite, `haskavel migrate` creates `database/database.sqlite` automatically, enforces the mandatory SQLite pragmas (`foreign_keys = ON`, `journal_mode = WAL`, `synchronous = NORMAL`, `busy_timeout = 5000`), and applies every pending companion SQL file with SHA-256 checksum tracking.

## 4. Save your first SQLite post

Tested with the [v0.3.0.0 source tag](https://github.com/georgebuilds/haskavel/tree/v0.3.0.0) on December 12, 2026. From the generated app directory, start the backend and leave it running.

```sh
"$CLI_BIN" dev --port 3000 --no-vite
```

Wait for the first boot to end with a line like the following. The module count, timing, and generation number vary by machine:

```text
[dev] Reloaded gen #1 (initial boot, 16 modules, 12215.8 ms). Serving current code on http://127.0.0.1:3000
```

In a second terminal, check that the page is ready.

```sh
curl -fsS -o /dev/null -w 'Posts page: HTTP %{http_code}\n' http://127.0.0.1:3000/html/posts
# Posts page: HTTP 200
```

The v0.3.0.0 full scaffold is an anonymous, single-user demo. Keep that server on your own loopback interface. In the 0.3.0.1 candidate, the local browser prompts for the username `editor` and the project’s randomly generated `DEMO_EDITOR_PASSWORD` from its private `.env` when you open the editor. Production mode disables demo mutations. For a multi-user application, follow the [accounts and authorization tutorial](/tutorial/02-accounts-and-auth).

1. Open [the posts page](http://127.0.0.1:3000/html/posts). A fresh database shows **Posts**, **No posts yet**, and **Create post**.
2. Choose **Create post**. Enter `My first SQLite post` for **Title**, `500` for **Word budget**, and `Saved from the browser.` for **Body markdown**. Leave the optional fields empty.
3. Submit with **Create post**. The edit page shows **Edit post: My first SQLite post**. Reload that page, then choose **Back to all posts**. The list shows your title, draft status, and word budget of **500**.

If you have the SQLite shell, run this read-only query from the generated app directory to see the row the browser saved.

```sh
sqlite3 -readonly database/database.sqlite "SELECT title, word_budget FROM post_record WHERE title = 'My first SQLite post';"
# My first SQLite post|500
```

## 5. Try Vue and the REPL

Stop the backend with Ctrl+C. To explore the Vue frontend, install the pinned Node version above, then run these commands in the original terminal.

```sh
npm install
"$CLI_BIN" dev --port 3000 --vite-url http://127.0.0.1:5173
```

Open [the Vue posts page](http://127.0.0.1:3000/posts) to see the same draft. Stop the dev server before running the CLI in the same terminal.

Open `haskavel tinker` to evaluate pure domain functions offline without touching the database, or run scoped database queries via `Dev.runTinker` and `Dev.runTinkerTx`:

```sh
"$CLI_BIN" tinker --eval 'Domain.Posts.mkPostTitle "Shipping Alpha"'
# Right (PostTitle "Shipping Alpha")
```

## 6. Run tests, contract checks, and Vue type-checking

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
