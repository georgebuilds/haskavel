---
description: Practical fixes for common Laravel Haskell setup, build, PostgreSQL, HLS, Fourmolu, contract drift, compile-fail, migration recovery, and dev-server issues.
---

<script setup lang="ts">
import { data } from '../.vitepress/workspace.data'
</script>

# Troubleshooting

This page collects the concrete failure modes encountered in local development and CI across macOS arm64 and Ubuntu 24.04, together with the exact commands that fix them.

## Native C library and `pkg-config` errors

`postgresql-libpq`, `zlib`, and TLS packages link against native C libraries during `cabal build`. If Cabal fails while configuring `postgresql-libpq` with `pg_config not found` or missing `libpq` / `openssl` / `zlib` headers, install and export the native dependencies for your platform.

::: code-group

```sh [macOS (Homebrew)]
brew install pkgconf libpq zlib openssl@3
export PATH="$(brew --prefix libpq)/bin:$PATH"
export PKG_CONFIG_PATH="$(brew --prefix libpq)/lib/pkgconfig:$(brew --prefix zlib)/lib/pkgconfig:$(brew --prefix openssl@3)/lib/pkgconfig${PKG_CONFIG_PATH:+:$PKG_CONFIG_PATH}"
```

```sh [Ubuntu 24.04]
sudo apt-get update
sudo apt-get install -y --no-install-recommends \
  pkg-config libpq-dev zlib1g-dev libssl-dev libgmp-dev libffi-dev libnuma-dev postgresql-client
```

:::

Verify that `pg_config` and `pkg-config` resolve before retrying `cabal build`:

```sh
pg_config --version
pkg-config --modversion libpq zlib openssl
```

::: info Benign macOS Homebrew linker warnings
On macOS, `ld` may warn that Homebrew `libpq` or `zlib` bottles were built for a slightly newer macOS SDK minor version than the running kernel. This warning was recorded in Stage 0 Gate 5 and does not break linking or test execution.
:::

## PostgreSQL 16 setup and test database connection errors

### Starting a local PostgreSQL 16 container

If PostgreSQL integration tests fail with `connection refused` on `127.0.0.1:5432` or `database "laravel_hs_test" does not exist`, start a `postgres:16` container matching `.github/workflows/ci.yml` and create the development database alongside it:

```sh
docker run --name laravel-hs-postgres -d \
  -e POSTGRES_USER=postgres \
  -e POSTGRES_PASSWORD=postgres \
  -e POSTGRES_DB=laravel_hs_test \
  -p 5432:5432 postgres:16

docker exec laravel-hs-postgres createdb -U postgres laravel_hs_dev
```

If port `5432` is already bound by another PostgreSQL installation on your machine, map a different host port (for example `-p 5433:5432`) and point both `TEST_DATABASE_URL` and `DATABASE_URL` at it:

```sh
export TEST_DATABASE_URL="postgresql://postgres:postgres@127.0.0.1:5433/laravel_hs_test"
export DATABASE_URL="postgresql://postgres:postgres@127.0.0.1:5433/laravel_hs_dev"
```

`defaultTestDbConfig` checks `TEST_DATABASE_URL` first, then `DATABASE_URL`, and falls back to `postgresql://postgres:postgres@127.0.0.1:5432/laravel_hs_test`.

### Running tests without PostgreSQL (`--skip=Postgres`)

Every PostgreSQL-dependent Hspec group includes `Postgres` in its description. When PostgreSQL is stopped or unavailable, skip only those groups and still run all unit, contract, CLI, and compile-fail tests:

```sh
cabal test all --test-show-details=direct --test-option='--skip=Postgres'
```

## Haskell Language Server (`hie.yaml`) indexing issues

The repository includes an explicit multi-component `hie.yaml` at the root mapping every package library, executable, and test directory to its exact Cabal component.

If your editor reports missing modules, cradle errors, or GHC version mismatches:

1. Confirm that GHC `{{ data.compiler }}`, Cabal `{{ data.cabalVersion }}`, and HLS `2.14.0.0` are active in your shell:

```sh
ghc --version
cabal --version
haskell-language-server-wrapper --version
```

2. Run `cabal build all` once from the repository root so `dist-newstyle/` contains compiled package metadata and dependencies.
3. Verify the cradle directly from the command line:

```sh
haskell-language-server-wrapper typecheck starter/app/Application.hs
```

4. If you opened `starter/` or `packages/laravel-hs-core/` directly as the workspace folder instead of the repository root, reopen the repository root so HLS loads the root `hie.yaml` and `cabal.project`.

## Fourmolu formatting check failures

CI pins Fourmolu `{{ data.fourmoluVersion }}` and validates every Haskell file under `packages/` and `starter/` against `fourmolu.yaml`. Different Fourmolu minor versions format multi-line expressions differently, so install the pinned release rather than the newest version on Hackage.

Check formatting locally with the exact CI command:

```sh
find packages starter -name '*.hs' -print0 | xargs -0 fourmolu --mode check
```

Reformat modified files in place:

```sh
find packages starter -name '*.hs' -print0 | xargs -0 fourmolu --mode inplace
```

## Contract generation and drift (`contract:generate --check`)

### Exit code `3`: generated files are missing or stale

When you change a route in `Routes.Web` or `Routes.Api`, or change a `HasContract` definition in `Http.Requests.*`, `laravel-hs contract:generate --check` exits `3` and lists every missing or out-of-date file under `starter/resources/js/generated/`.

Regenerate the TypeScript files and verify them with `vue-tsc`:

```sh
cabal run -v0 exe:laravel-hs -- contract:generate
cabal run -v0 exe:laravel-hs -- contract:generate --check
npm --prefix starter ci
npm --prefix starter run typecheck
```

### Exit code `2`: contract validation or fixture error

Exit code `2` from `contract:generate` indicates a structural or fixture failure rather than simple drift:

- **`ConflictingDeclDefinition`:** two contracts declare different TypeScript definitions under the same `tsTypeName`. Give each contract a distinct name or share one `ValueContract`.
- **Missing or invalid manual fixture:** a type registered with `manualOverrideContract` is missing from the project's `[SomeManualContract]` list, its `fixtureRelPath` file does not exist on disk, `goldenSamples` is empty, or a sample failed to round-trip against the fixture JSON. Update the golden JSON file under `starter/test/Fixtures/Contracts/` and re-run.

## Compile-fail fixture debugging

`Laravel.Test.CompileFail` (`assertGhcCompileFails` and `assertTscCompileFails`) invokes `ghc` or `tsc` / `vue-tsc` as a subprocess against intentionally broken fixtures under `starter/test/Fixtures/CompileFail/`.

- **GHC fixture fails with "Could not find module `Laravel.Data.Tx`":** build the workspace first (`cabal build all`) so `dist-newstyle/` exposes the package environment and compiled interfaces that the fixture runner passes via `ghcExtraArgs`.
- **Fixture unexpectedly succeeds:** confirm that the test fixture actually violates the invariant being guarded and check the exact substrings expected in `ghcExpectedSubstrings`.
- **TypeScript or Vue compile-fail fixtures break `npm --prefix starter run typecheck`:** verify that `starter/tsconfig.json` excludes `test/Fixtures/CompileFail/**` so negative fixtures run only inside `assertTscCompileFails`.

## Migration errors and dirty-state recovery

### History integrity failures (exit code `2`)

Before executing any SQL, `migrate` and `migrate:status` validate the `schema_migrations` table against the files discovered on disk:

- **`MigrationChecksumMismatch`:** an already-applied `.sql` file was edited after deployment. Revert the edit to restore the original SHA-256 checksum, and put your schema change in a new forward-only migration file.
- **`MissingAppliedMigrationFile`:** a file recorded in `schema_migrations` was deleted or renamed. Restore the original filename.
- **`MigrationOutOfOrder`:** a pending file's version sorts lexicographically before the newest applied version (for example, adding a 4-digit `0005_*.sql` file after a 14-digit timestamp file). Renumber the new file to sort after the latest applied version.

### `CREATE INDEX CONCURRENTLY` fails with SQLSTATE `25001`

PostgreSQL refuses to run `CREATE INDEX CONCURRENTLY` inside a transaction block. Add `-- migrate:no-transaction` as the first line of the file. If the file contains multiple statements, separate each statement with a standalone `-- migrate:statement` line so PostgreSQL does not wrap them in an implicit transaction.

### Recovering from `DirtyNonTransactionalMigration`

If a `-- migrate:no-transaction` migration fails partway through (for example, `CREATE UNIQUE INDEX CONCURRENTLY` encounters duplicate rows), PostgreSQL cannot roll it back. The runner leaves the file marked `failed_dirty` in `schema_migrations`, exits `3`, and refuses all subsequent `migrate` and `migrate:status` runs with exit `2` until the schema is cleaned up.

Follow this exact recovery sequence:

1. Inspect the `cause` field in the JSON error output (or the `stderr` diagnostic) and fix the underlying data or SQL problem, such as removing duplicate rows.
2. Run each statement listed in `recoverySql` individually outside a transaction block, because `DROP INDEX CONCURRENTLY` also refuses transaction blocks:

```sh
psql "$DATABASE_URL" -c 'DROP INDEX CONCURRENTLY IF EXISTS "public"."dirty_index";'
psql "$DATABASE_URL" -c "DELETE FROM \"public\".schema_migrations WHERE version = '0005' AND state = 'failed_dirty';"
```

3. If the SQL file itself needed a fix, edit it now. Editing is safe once the `failed_dirty` row is deleted.
4. Re-run `migrate` and confirm a clean status:

```sh
cabal run -v0 exe:laravel-hs -- migrate
cabal run -v0 exe:laravel-hs -- migrate:status
```

### Advisory lock timeout (exit code `3`)

`AdvisoryLockTimeout` means another `migrate` process held the schema advisory lock longer than `--lock-timeout-ms` (default `30000` ms). Wait for the active deployer to finish or raise `--lock-timeout-ms` for a slow index build.

### Schema drift (exit code `4`)

`migrate:check-drift` exits `4` when the live PostgreSQL catalog disagrees with the registered Persistent `EntityDef` list. Inspect the `findings` array (`MissingDatabaseColumn`, `UnmappedDatabaseTable`, `ColumnTypeMismatch`, `NullabilityMismatch`, `ForeignKeyDeleteRuleMismatch`, and so on). Either run pending migrations (`migrate`), draft and review a new migration (`migrate:draft --write`), update the Persistent model, or add a framework-managed table to `extraFrameworkTables`.

## `laravel-hs dev` and configuration errors

### Startup fails with exit code `2` (`UnsafeProductionDefault` or `DotEnvParseError`)

- In `APP_ENV=production`, `decodeCoreConfig` rejects missing or placeholder values for `APP_BASE_URL` (must be `https://` unless `APP_ALLOW_INSECURE_BASE_URL=true`), `DATABASE_URL` (must not equal the local `laravel_hs_dev` default), and `SESSION_SECRET` (must be at least 32 UTF-8 bytes and must not match the development placeholder in `starter/.env.example`). Generate a fresh secret with `openssl rand -hex 32`.
- `DotEnvParseError` reports the exact file path and line number when `.env` or `LARAVEL_ENV_FILE` has invalid syntax, is not valid UTF-8, or points to a missing explicit path.

### Browser receives HTTP `503` during `laravel-hs dev`

Under the default `pause` policy, any GHC compile error causes the outer HTTP gate to return `503` with `X-Laravel-Hs-Reload: failed-paused; last-good-gen=N` and the exact `file:line:col` diagnostic. Save a valid fix and the gate automatically recovers to `serving-current` without dropping the pool. If you intentionally want the last good generation served during edits, pass `--on-error serve-stale` (or set `DEV_ON_COMPILE_ERROR=serve-stale`).

### `poolRevision` increments on ordinary controller edits

Inspect `GET http://127.0.0.1:3000/__dev/reload-status`. Compatible controller edits should keep `poolRevision` unchanged. If `poolRevision` increments, either a `ConfigFingerprint` key changed in `.env`, a Persistent `EntityDef` changed, or `schema_migrations` history changed. See [Environment variables](/reference/configuration#configfingerprint-inputs) for the exact list of keys in `ConfigFingerprint`.

### `MissingCliExecutable` from `laravel-hs`

`laravel-hs` delegates project commands to `starter-cli`, `<package>-cli`, or the first executable whose name ends in `-cli` in the discovered `.cabal` file. If you run `laravel-hs` outside the repository or in a custom project, pass `--project DIR` (or set `LARAVEL_HS_PROJECT_DIR`) and verify that the `.cabal` file declares a `*-cli` executable stanza.

## Optional drivers overlay and plan audit failures

Always build `cabal.project.drivers` into its own build directory so the drivers plan does not pollute `dist-newstyle/`:

```sh
cabal build all --project-file=cabal.project.drivers --builddir=dist-newstyle-drivers --ghc-options="-Werror"
```

- **`audit-plan.py` reports a cloud SDK or driver hit on the default plan:** check that `cabal.project` keeps `flags: -with-s3` and that no default package added a cloud dependency.
- **`--check-freeze-parity` reports version drift:** update `cabal.project.freeze` and `cabal.project.drivers.freeze` together so every shared package stays on the exact same version.

## Related pages

- [Getting started](/guide/getting-started) walks through initial toolchain installation and verification.
- [Environment variables](/reference/configuration) lists every configuration key, default, and production safety check.
- [Errors and status codes](/reference/error-handling) maps every HTTP status and database error type.
- [Migrations and schema drift](/guide/migrations) covers migration safety guarantees and recovery workflows in full detail.
