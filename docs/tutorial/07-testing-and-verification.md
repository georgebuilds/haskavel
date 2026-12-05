---
description: Verify the entire team publishing application with pure unit tests, SQLite tests, rollback and isolated PostgreSQL tests, N+1 query ceilings, vue-tsc type-checking, contract drift checks, schema drift checks, and skills validation.
---

# Chapter 7: Testing and verification

## Goal and prerequisites

In this final chapter you will run every verification layer shipped with Laravel Haskell: pure unit and QuickCheck tests, zero-Docker SQLite tests, rollback-scoped PostgreSQL tests (`withRollbackTxTest`), multi-connection isolated PostgreSQL tests (`withIsolatedDbTest`), N+1 query ceiling assertions (`assertMaxQueries`), in-memory `Laravel.Test.Mail` and `InMemoryStorage` fakes, Vue template type-checking (`vue-tsc`), contract drift checks, migration drift checks, and `.agents/skills/` validation.

Complete [Chapter 6: Typed mail and dev capture](/tutorial/06-typed-mail-and-capture) before running the complete verification gate.

## Files touched

- `packages/laravel-hs-test/src/Laravel/Test/Database.hs` (`withRollbackTxTest`, `withIsolatedDbTest`, `assertMaxQueries`, `assertQueryCount`)
- `packages/laravel-hs-test/src/Laravel/Test/Mail.hs` and `packages/laravel-hs-test/src/Laravel/Test.hs` (`mkTestAppEnv`, `InMemoryStorage`, `FakeClock`, `CapturingLogger`)
- `starter/test/Main.hs` and `starter/test/Fixtures/CompileFail/*`
- `starter/package.json` (`npm run typecheck`, `npm run build`)

## Step-by-step implementation

### 1. Choose the right database test fixture

Laravel Haskell separates fast single-connection tests from multi-connection tests at the Haskell type level:

| Test style | Helper | Database required | When to use |
| --- | --- | --- | --- |
| **Pure unit & property** | Hspec + QuickCheck | None | Smart constructors (`PostTitle`, `PostSlug`, `EmailAddress`), `Policies.Post`, `Mailable` rendering, `HasContract` round-trips |
| **In-memory fakes** | `mkTestAppEnv`, `withScopedMailFake`, `InMemoryStorage` | None | `AppM` services, mail capture assertions, upload fault injection, `FakeClock` expiry checks |
| **Zero-Docker SQLite** | `withSqliteTestDb` / `withMigratedSqliteSchema` / `withSqliteRollbackTest` | None (in-process SQLite) | Fast local persistence, auth, `Patch`, optimistic `version`, attachment, and migration checks |
| **Rollback-scoped PostgreSQL** | `withRollbackTxTest` (`RollbackTestEnv`) | PostgreSQL 16 | Fast `TxM` query, scope, pagination, and savepoint tests; `RollbackTestEnv` omits `Pool SqlBackend` so opening a second connection fails compilation |
| **Multi-connection isolated PostgreSQL** | `withIsolatedDbTest` (`TestDbEnv`) | PostgreSQL 16 | Full WAI/HTTP tests, concurrent `version` conflicts, migration runner (`M-01..M-11`), and catalog drift (`D-01..D-05`) |

### 2. Guard list pages against N+1 regressions

Wrap list queries and batch loaders in `assertMaxQueries` from `Laravel.Test.Database`:

```haskell
assertMaxQueries env.queryCounter 2 $ do
  posts <- loadAuthorsForPosts postEntities
  pure posts
```

When a query regression exceeds the budget, `assertMaxQueries` fails the spec with a numbered dump of every SQL statement executed during the block.

### 3. Run the complete zero-Docker verification sequence

On any freshly scaffolded project (or inside the monorepo without Docker), run the full compiler, test, contract, drift, skills, and frontend checks:

```sh
# 1. Strict Haskell build with -Werror
cabal build all --ghc-options="-Werror"

# 2. Unit, contract, CLI, compile-fail, and SQLite suites (zero Docker)
cabal test all --test-show-details=direct --test-option='--skip=Postgres'

# 3. Generated TypeScript contracts and route helpers stay in sync
cabal run -v0 exe:laravel-hs -- contract:generate --check --json

# 4. SQL migration history matches Persistent models with zero drift
export DB_CONNECTION=sqlite
export DB_DATABASE="$PWD/starter/database/database.sqlite"
cabal run -v0 exe:laravel-hs -- migrate
cabal run -v0 exe:laravel-hs -- migrate:check-drift --json

# 5. Starter .agents/skills/ guides pass validation
cabal run -v0 exe:laravel-hs -- skills:check --json

# 6. TypeScript and Vue SFC template typecheck + production Vite 6 bundle
npm --prefix starter ci
npm --prefix starter run typecheck
npm --prefix starter run build
```

### 4. Run the full PostgreSQL 16 integration suite

When PostgreSQL 16 is available locally (or in CI), export `TEST_DATABASE_URL` and run every test suite including rollback-scoped and isolated PostgreSQL specs:

```sh
export TEST_DATABASE_URL="postgresql://postgres:postgres@127.0.0.1:5432/laravel_hs_test"
cabal test all --test-show-details=direct
```

## Observable checkpoint

Your application is verified end to end when every command in the final gate exits `0`:

- `cabal build all --ghc-options="-Werror"` exits `0` with zero compiler warnings.
- `cabal test all --test-show-details=direct` (or `--test-option='--skip=Postgres'` without Docker) passes every unit, compile-fail, N+1, auth, validation, policy, upload, mail, and database spec.
- `laravel-hs contract:generate --check --json` reports `"upToDate": true` and exits `0`.
- `laravel-hs migrate:check-drift --json` reports `"findingCount": 0` and exits `0`.
- `laravel-hs skills:check --json` reports `"findingCount": 0` and exits `0`.
- `npm --prefix starter run typecheck` (`vue-tsc --noEmit` with `exactOptionalPropertyTypes: true`) and `npm --prefix starter run build` exit `0`.

## Next steps and related core concepts

You have completed the full seven-chapter Team Publishing Tutorial. Continue exploring with:

- [Core Concepts](/concepts/) for deeper mental models on `AppM`/`WebM`/`TxM`, `PageRegistry`, cohesive models, dual frontend parity, and optional driver isolation.
- [Choose a testing strategy](/cookbook/testing-strategies) and [N+1-free list queries](/cookbook/n-plus-one-free-queries) for reusable cookbook recipes.
- [Laravel-to-Haskell Glossary](/reference/laravel-to-haskell) for a side-by-side reference of every Laravel primitive and its Laravel Haskell equivalent.
