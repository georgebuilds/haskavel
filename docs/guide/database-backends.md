---
description: Configure SQLite 3 for zero-Docker local development and fast tests, understand mandatory pragmas and companion migrations, compare SQLite vs. PostgreSQL 16 capabilities, and upgrade cleanly to PostgreSQL 16 for production.
---

# Database backends (SQLite & PostgreSQL)

Laravel Haskell ships both **PostgreSQL 16** (`persistent-postgresql`) and **SQLite 3** (vendored MIT `persistent-sqlite == 2.13.3.1`) inside `laravel-hs-core`. New projects created with `laravel-hs new` default to SQLite (`database/database.sqlite`) so first-time onboarding and local tests require zero Docker containers, while staging and production deployments remain PostgreSQL-16-first with zero Haskell code changes required to switch.

## Configuration and dialect precedence

Applications select their backend through typed environment variables validated by `Laravel.Config.decodeCoreConfig`:

| Variable | Accepted values | Dev / Test behavior | Production rule |
| --- | --- | --- | --- |
| `DB_CONNECTION` | `sqlite \| postgres \| postgresql` | Optional. If omitted: inferred as `DbSqlite` when `DATABASE_URL` starts with `sqlite:` or when `DB_DATABASE` is set without `DATABASE_URL`; otherwise inferred as `DbPostgres` (100% Stage 1 backwards compatibility). | If `DbSqlite` is resolved, boot fails with `UnsafeProductionDefault` unless `ALLOW_SQLITE_PRODUCTION=true` is explicitly set. Mismatched `DB_CONNECTION` and `DATABASE_URL` schemes fail with `InvalidEnvValue`. |
| `DB_DATABASE` | File path or `:memory:` | Used when `DbSqlite` is active and `DATABASE_URL` is unset. Defaults to `database/database.sqlite`. Normalized to `sqlite:<path>` / `sqlite:///abs/path` / `sqlite::memory:`. | Explicit path required when `DB_CONNECTION=sqlite` and `DATABASE_URL` is unset. `:memory:` is unconditionally rejected with `UnsafeProductionDefault`. |
| `DATABASE_URL` | `postgresql://...`, libpq `key=value`, or `sqlite:...` | Takes precedence over `DB_DATABASE`. For `DbPostgres`, defaults to `postgresql://postgres:postgres@127.0.0.1:5432/laravel_hs_dev`. | Required without defaults for `DbPostgres`; rejects local dev placeholder. |
| `ALLOW_SQLITE_PRODUCTION` | `true \| false \| 1 \| 0 \| yes \| no` | Ignored outside `Production`. | Defaults to `false`. Must be `true` alongside a persistent file path for single-node SQLite production; emits a structured `LogWarn` on boot. |
| `DB_SQLITE_BUSY_TIMEOUT_MS` | Integer in `100..60000` | Defaults to `5000` ms. | Defaults to `5000` ms. Included in `computeConfigFingerprint` so changes trigger `DrainedRebuild`. |
| `QUEUE_WORKERS_ENABLED` & `SCHEDULER_DISTRIBUTED_LOCKS` | Boolean (Stage 3 forward guard) | Default to `false`. | Setting either flag to `true` while `dbDialect == DbSqlite` always fails fast with `UnsafeProductionDefault`, even when `ALLOW_SQLITE_PRODUCTION=true`. |

Default pool sizes are tuned per dialect:

- **SQLite (`DbSqlite`):** `2` connections in `Development` and `Production` (one writer plus concurrent WAL readers), `1` connection in `Test`, and strictly clamped to `1` connection for `:memory:` targets so checkouts never observe isolated empty databases.
- **PostgreSQL (`DbPostgres`):** `4` in `Development`, `2` in `Test`, and `10` in `Production`.

## Mandatory SQLite pragmas

Every physical SQLite connection opened by `Laravel.Data.Sqlite` runs four mandatory pragmas before entering the pool or executing migrations:

1. `PRAGMA busy_timeout = 5000;` (or `DB_SQLITE_BUSY_TIMEOUT_MS`) so concurrent writers wait instead of throwing immediate `SQLITE_BUSY`.
2. `PRAGMA foreign_keys = ON;` on every connection checkout so `ON DELETE RESTRICT`, `ON DELETE CASCADE`, and `ON DELETE SET NULL` behave identically to PostgreSQL.
3. `PRAGMA journal_mode = WAL;` for concurrent reads alongside a single writer across `laravel-hs dev`, `laravel-hs migrate`, and `laravel-hs tinker`.
4. `PRAGMA synchronous = NORMAL;` for crash-safe WAL durability without per-transaction full disk `fsync` stalls.

Transactions in `TxM` start with `BEGIN IMMEDIATE` on SQLite so write locks are reserved upfront and fully honor `busy_timeout` rather than failing on mid-transaction lock upgrades.

## Dual-dialect SQL migrations (`database/migrations/sqlite/`)

Laravel Haskell never attempts fragile regex or AST transpilation of PostgreSQL DDL into SQLite DDL. Instead:

- **Canonical PostgreSQL migrations** stay in `database/migrations/NNNN_<slug>.sql` with untouched SHA-256 checksums.
- **SQLite companion migrations** live in `database/migrations/sqlite/NNNN_<slug>.sql` with 1-to-1 version and filename parity.
- **Portable opt-in:** Simple ANSI DDL files may place `-- migrate:dialect=portable` on one of their first two lines to run directly on both PostgreSQL and SQLite without a separate companion file.
- **Automatic parity checks:** On SQLite, a missing companion without `-- migrate:dialect=portable` fails discovery with `MissingSqliteMigrationCompanion` (exit `1`), and an extra file in `sqlite/` without a matching canonical migration fails with `OrphanSqliteMigration` (exit `1`).
- **No orphan files on read-only commands:** `laravel-hs migrate` and `laravel-hs dev` auto-create `database/database.sqlite` when missing, while `migrate:status`, `migrate:check-drift`, and `migrate:draft` never create empty database files on disk.
- **Drafting for SQLite:** Running `laravel-hs migrate:draft --write` while configured for SQLite generates single-column `ALTER TABLE ... ADD COLUMN` statements, `CREATE UNIQUE INDEX`, and manual review warnings for existing-table foreign keys, writing directly into `database/migrations/sqlite/`.

## SQLite 3 vs. PostgreSQL 16 feature matrix

| Capability | SQLite 3 (dev & single-node) | PostgreSQL 16 (production default) | Behavior notes |
| --- | --- | --- | --- |
| Persistent models & Esqueleto scopes | Full parity | Full parity | Same `Models.*`, `QueryScope`, cursor/offset pagination, and `batchLoadEntitiesByKey`. |
| `TxM` transactions & nested `withSavepoint` | Full parity | Full parity | SQLite uses `BEGIN IMMEDIATE` + WAL + `busy_timeout`; `withTxPgConn` throws `PostgresOnlyOperationInSqlite`. |
| `tryConstraint` & `DbConstraintError` mapping | Full parity | Full parity | Maps SQLite `2067`/`1555`/`787`/`275`/`1299` alongside PostgreSQL `23505`/`23503`/`23514`/`23502` with savepoint rollback. |
| Foreign key cascades & constraints | Full parity | Full parity | Enforced via mandatory `PRAGMA foreign_keys = ON` on every connection. |
| Auth sessions, tokens, & login throttling | Single-node parity | Multi-node parity | Works identically on SQLite for local dev and single-node apps; multi-instance shared state requires PostgreSQL 16. |
| SQL migrations, SHA-256 history, & `schemaFingerprint` | Full parity | Full parity | SQLite reads `database/migrations/sqlite/` (or `-- migrate:dialect=portable`) and drives `DrainedRebuild` in `laravel-hs dev`. |
| `migrate:check-drift` & `migrate:draft` | Full parity | Full parity | SQLite inspects `sqlite_master` and PRAGMAs (`table_info`, `index_list`, `index_info`, `foreign_key_list`). |
| `CREATE INDEX CONCURRENTLY` | Not supported | Supported | SQLite companions use transactional `CREATE INDEX`; online non-blocking index builds require PostgreSQL 16. |
| Distributed advisory locks (`pg_try_advisory_lock`) | Local file lock only | Supported | SQLite uses `BEGIN IMMEDIATE` and `.migrate.lock` on the local filesystem; cross-host locking requires PostgreSQL 16. |
| Stage 3 multi-worker queues (`FOR UPDATE SKIP LOCKED`) | Not supported | Required | SQLite allows inserting `job_queue` rows in dev; enabling multi-worker queues or distributed scheduler locks refuses to boot on SQLite. |
| Full-text search | FTS5 (dialect-specific) | `tsvector` / GIN (dialect-specific) | Portable `lower_ ... like` scopes work on both; dialect-specific indexes belong in dialect migration files. |
| Production deployment guard | Opt-in only | Default | SQLite in `APP_ENV=production` requires `ALLOW_SQLITE_PRODUCTION=true` plus a persistent file path and logs `LogWarn`. |

## SQLite vs. PostgreSQL test helpers

`Laravel.Test.Database` exposes parallel fixtures sharing the exact same `TestDbEnv`, `MigratedTestSchema`, `RollbackTestEnv`, and `QueryCounter` types:

- **Zero-Docker SQLite tests:** `defaultSqliteTestConfig`, `withSqliteTestDb` (supporting `SqliteTempFile` for WAL multi-connection tests and `SqliteInMemory` for single-connection in-memory tests), `withMigratedSqliteSchema`, and `withSqliteRollbackTest`. `PRAGMA` statements are filtered out of `QueryCounter` so `assertMaxQueries` and `assertQueryCount` stay exact.
- **PostgreSQL 16 tests:** `defaultTestDbConfig`, `withIsolatedDbTest`, `withMigratedSchema`, and `withRollbackTxTest` remain unchanged and run in the CI `postgres-integration` job.

Keep `"Postgres"` out of Hspec `describe` titles for SQLite specs so they run automatically in `cabal test all --test-option='--skip=Postgres'`, and include `"Postgres"` in `describe` titles for tests that require a live PostgreSQL 16 server.

## Upgrading from SQLite dev to PostgreSQL 16 production

Switching an existing application from local SQLite development to PostgreSQL 16 requires zero Haskell code changes:

1. Provision a PostgreSQL 16 database (via Docker, Homebrew, or your staging/production host).
2. Update `.env` or production environment variables: set `DB_CONNECTION=postgres`, set `DATABASE_URL=postgresql://user:pass@host:5432/dbname?sslmode=require`, remove `DB_DATABASE`, and ensure `SESSION_SECRET` is a unique secret of at least 32 UTF-8 bytes.
3. Run `laravel-hs migrate` against PostgreSQL 16 to apply the canonical `database/migrations/0001..NNNN` files under `pg_try_advisory_lock`.
4. Run `laravel-hs migrate:check-drift --json` and verify `findingCount: 0`.
5. Run the full test suite against `TEST_DATABASE_URL` and deploy.
