---
description: Scaffold a fresh Laravel Haskell project, inspect and apply migrations 0001 through 0004, seed starter accounts and posts, launch laravel-hs dev, and evaluate domain functions in tinker.
---

# Chapter 1: Setup and migrations

## Goal and prerequisites

In this chapter you will scaffold a fresh Laravel Haskell application, inspect the first four numbered SQL migrations (`0001..0004`) along with their SQLite companions, run migrations and schema drift verification, seed initial accounts and posts, boot the dual GHCi + Vite 6 development server, and evaluate pure domain code in `laravel-hs tinker`.

Make sure you have completed [Getting started](/guide/getting-started) and built `exe:laravel-hs` from the repository root:

```sh
cabal build all --ghc-options="-Werror"
CLI_BIN="$(cabal list-bin -v0 exe:laravel-hs)"
```

## Files touched

In a freshly scaffolded project (`./team-press`) and in the reference `starter/` workspace, this chapter covers:

- `.env` and `.env.example` (runtime configuration and database connection selection)
- `database/migrations/0001_create_accounts_and_posts.sql` through `0004_posts_published_idx_concurrent.sql`
- `database/migrations/sqlite/0001_create_accounts_and_posts.sql` through `0004_posts_published_idx_concurrent.sql`
- `database/seeders/Database/Seeders/Starter.hs` (`Database.Seeders.Starter`)
- `app/Routes/Web.hs`, `app/Routes/Api.hs`, and `app/Domain/Posts.hs`
- `app/Dev.hs` (`Dev.runTinker` and `Dev.runTinkerTx`)

## Step-by-step implementation

### 1. Scaffold the application

Create a fresh application outside the repository checkout. By default `laravel-hs new` configures local SQLite (`--db sqlite`) so you do not need Docker; pass `--db postgres` if you prefer PostgreSQL 16 from the start:

::: code-group

```sh [SQLite default (zero Docker)]
"$CLI_BIN" new ./team-press --framework-path /path/to/laravel-haskell
cd ./team-press
npm install
```

```sh [PostgreSQL 16]
"$CLI_BIN" new ./team-press --db postgres --framework-path /path/to/laravel-haskell
cd ./team-press
# Confirm DATABASE_URL in .env points to an existing PostgreSQL 16 database
npm install
```

:::

Inspect `.env`: `laravel-hs new` generates a fresh 64-character CSPRNG `SESSION_SECRET` automatically alongside `.env.example`.

### 2. Review migrations `0001` through `0004`

Laravel Haskell uses SQL-first numbered migrations rather than destructive auto-migration. Inspect the first four migrations under `database/migrations/` (and their matching SQLite companions under `database/migrations/sqlite/`):

| Migration file | Purpose | Transaction mode |
| --- | --- | --- |
| `0001_create_accounts_and_posts.sql` | Creates `account_record` and `post_record` with foreign keys and status constraints | Transactional |
| `0002_create_job_queue.sql` | Creates `job_queue` with `payload_version`, `idempotency_key`, and lease columns | Transactional |
| `0003_add_post_subtitle_and_editor_fk.sql` | Adds nullable `subtitle` and `editor_id` foreign key to `post_record` | Transactional |
| `0004_posts_published_idx_concurrent.sql` | Adds a published-posts index using `-- migrate:no-transaction` for `CREATE INDEX CONCURRENTLY` on PostgreSQL | Non-transactional on PG |

Migration `0004` starts with `-- migrate:no-transaction` on PostgreSQL so PostgreSQL allows `CREATE INDEX CONCURRENTLY` without failing inside a transaction block. On SQLite, the companion file creates the equivalent standard index cleanly.

### 3. Apply migrations and verify zero schema drift

Apply all pending migrations, inspect the applied checksums as JSON, and verify that the live database catalog matches your Persistent models:

```sh
"$CLI_BIN" migrate
"$CLI_BIN" migrate:status --json
"$CLI_BIN" migrate:check-drift --json
```

`migrate:check-drift` compares every table and column in your live database against the registered Persistent `EntityDef` declarations (ignoring `schema_migrations` and framework-owned tables) and exits `0` when zero findings remain.

### 4. Inspect routes and seed initial records

List every declared Servant route and mounted WAI prefix without starting the server:

```sh
"$CLI_BIN" route:list
```

In the reference `starter/` workspace, seed the idempotent development accounts (`editor@example.test` and `author@example.test`, both with verified emails and development password `laravel-hs-dev-password`) and initial posts via `Database.Seeders.Starter`:

```sh
# From the repository root (against SQLite or PostgreSQL configured in .env)
cabal run -v0 exe:laravel-hs -- tinker --eval 'Dev.runTinker Database.Seeders.Starter.runStarterSeeders'
```

### 5. Boot `laravel-hs dev` and test `tinker`

Start the supervised GHCi + Vite 6 development loop (add `--no-vite` if you want backend-only work without Vite HMR):

```sh
"$CLI_BIN" dev --port 3000 --vite-url http://127.0.0.1:5173
```

The outer HTTP gate keeps `http://127.0.0.1:3000` bound while GHCi compiles individual changed modules and swaps the inner WAI application in place. In a second terminal, open `laravel-hs tinker` to evaluate pure domain constructors offline without connecting to the database:

```sh
"$CLI_BIN" tinker --eval 'Domain.Posts.mkPostTitle "Shipping Team Press"'
```

You can also run database queries inside a bracket-scoped two-connection pool using `Dev.runTinker` (`AppM`) or `Dev.runTinkerTx` (`TxM`), which closes its pool before returning to the prompt.

## Observable checkpoint

Confirm every assertion below exits cleanly before moving to Chapter 2:

1. **Zero schema drift**:
   ```sh
   "$CLI_BIN" migrate:check-drift --json
   # Expect exit code 0 and "findingCount": 0
   ```
2. **Supervised reload gate is healthy**:
   ```sh
   curl -fsS http://127.0.0.1:3000/healthz
   curl -fsS http://127.0.0.1:3000/__dev/reload-status
   ```
3. **Both frontend paths render**:
   - Visit `http://127.0.0.1:3000/posts` in a browser to see the Inertia v3 + Vue 3 posts index (in `starter/`, sign in first with `editor@example.test` / `laravel-hs-dev-password`, covered in Chapter 2).
   - Visit `http://127.0.0.1:3000/html/posts` to verify the server-rendered Hamlet + HTMX companion renders the exact same posts list.
4. **Offline domain evaluation in tinker**:
   ```sh
   "$CLI_BIN" tinker --eval 'Domain.Posts.mkPostTitle "Hello Publishing"'
   # Right (PostTitle "Hello Publishing")
   ```

## Next chapter and related core concept

- **Next**: [Chapter 2: Accounts and session auth](/tutorial/02-accounts-and-auth)
- **Related core concept**: [Cohesive models and Esqueleto scopes](/concepts/models-and-queries) and [Migrations and schema drift](/guide/migrations)
