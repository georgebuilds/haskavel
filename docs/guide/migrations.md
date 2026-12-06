---
description: Write reviewed SQL migrations, apply them safely with migrate, inspect history with migrate:status, gate pull requests with migrate:check-drift, draft SQL from Persistent models with migrate:draft, and recover from failed nontransactional migrations.
---

# Migrations

Haskavel changes the database schema only through reviewed SQL files that you commit to the repository and apply with an explicit command. The migration engine lives in `Haskavel.Data.Migrations` and `Haskavel.Data.SchemaCheck` inside `haskavel-core`, the reusable command builders live in `Haskavel.Cli.Migrate` inside `haskavel-cli`, and the starter wires them into `starter-cli` (and therefore into `haskavel`).

::: warning Server boot does not migrate
The HTTP server, `haskavel dev`, and `Haskavel.Core.App` do not run migrations, Persistent's `runMigration`, or any other automatic DDL. A deploy that forgets to run `migrate` fails loudly through `migrate:check-drift` in CI instead of silently rewriting a production schema.
:::

## How the pieces fit

| Piece | Package | Responsibility |
| --- | --- | --- |
| `Haskavel.Data.Migrations` | `haskavel-core` | Discovers files from every source, verifies SHA-256 history, takes the advisory lock, runs SQL with precise error locations, records dirty markers, and computes the schema fingerprint. |
| `Haskavel.Data.SchemaCheck` | `haskavel-core` | Reads the live PostgreSQL or SQLite catalog, compares it with your Persistent `EntityDef` list, and renders draft SQL without executing it. |
| `Haskavel.Cli.Migrate` | `haskavel-cli` | Builds the `migrate`, `migrate:status`, `migrate:check-drift`, and `migrate:draft` commands with flags, JSON output, and exit codes. |
| `starter/database/migrations/` | `starter` | The application's reviewed SQL files (`0001` through `0009`, with SQLite companions under `sqlite/`). |
| `starter/cmd/CliMain.hs` | `starter` | Binds the starter configuration, extension registry, and `allStarterEntityDefs` to the commands. |

Neither `haskavel-core` nor `haskavel-cli` depends on `starter/`. Your own application wires the same builders in the same way (see [Wiring the commands into your application](#wiring-the-commands-into-your-application)).

## Writing a migration

### File names

Every migration is a `.sql` file whose name starts with a version and continues with a lowercase slug:

| Style | Pattern | Example |
| --- | --- | --- |
| Sequential | `^[0-9]{4}_[a-z0-9_]+\.sql$` | `0008_add_post_tags.sql` |
| UTC timestamp | `^[0-9]{14}_[a-z0-9_]+\.sql$` | `20261204130000_add_audit_log.sql` |

The runner sorts every discovered file by `(version, filename)` across all sources and applies pending files in that order. A filename that does not match either pattern stops the run with `InvalidMigrationFilename` (exit `1`) before any SQL executes. Two files that share a version, whether they live in the same directory or come from different sources, stop the run with `DuplicateMigrationVersion` (exit `1`), also before any SQL executes.

Pick one style per directory. Versions compare as text, so a new 4-digit file sorts before existing 14-digit files and the runner rejects it as out of order. `migrate:draft --write` follows this rule for you.

### Transactional migrations (the default)

A migration runs inside one transaction together with the insert of its `schema_migrations` row. If any statement fails, PostgreSQL rolls back both the DDL and the history row, so the schema stays exactly as it was:

```sql
-- starter/database/migrations/0003_add_post_subtitle_and_editor_fk.sql
ALTER TABLE post_record
  ADD COLUMN subtitle TEXT NULL,
  ADD COLUMN editor_id BIGINT NULL REFERENCES account_record(id) ON DELETE SET NULL;
```

Do not put `BEGIN`, `COMMIT`, or `ROLLBACK` in a migration. The runner owns the transaction.

### Nontransactional migrations for `CREATE INDEX CONCURRENTLY`

Some statements, most importantly `CREATE INDEX CONCURRENTLY`, refuse to run inside a transaction block (SQLSTATE `25001`). Mark those files with `-- migrate:no-transaction` on the first line:

```sql
-- starter/database/migrations/0004_posts_published_idx_concurrent.sql
-- migrate:no-transaction
CREATE INDEX CONCURRENTLY IF NOT EXISTS idx_post_record_published_at
  ON post_record (published_at DESC)
  WHERE status_tag = 'Published';
```

When a nontransactional file contains more than one statement, separate them with standalone `-- migrate:statement` lines. Each block runs on its own in autocommit mode, and PostgreSQL would otherwise wrap a multi-statement string in an implicit transaction and reject `CONCURRENTLY` again:

```sql
-- migrate:no-transaction
-- migrate:statement
CREATE INDEX CONCURRENTLY IF NOT EXISTS idx_post_record_author ON post_record (author_id);
-- migrate:statement
CREATE INDEX CONCURRENTLY IF NOT EXISTS idx_post_record_reviewer ON post_record (reviewer_id);
```

Blocks that contain only comments or blank lines are skipped, so `statementIndex` in error reports counts executable blocks starting at `1`. Before the first block runs, the runner records the file as `failed_dirty`; it updates the row to `applied` only after every block succeeds. See [Recovering from a dirty migration](#recovering-from-a-dirty-migration).

### Forward-only history

Migrations are forward-only. Haskavel does not generate down migrations, because automatic reversal of destructive DDL is not safe to promise. To undo a change, write a new migration.

Never edit or delete a migration after it has been applied anywhere that matters. The runner stores a SHA-256 checksum of each applied file (computed over UTF-8 content with `\r\n` normalized to `\n`) and refuses to continue when the file changes or disappears.

## The `schema_migrations` table

The runner creates the history table inside the target schema, while it holds the advisory lock, the first time it applies a migration:

```sql
CREATE TABLE IF NOT EXISTS schema_migrations (
  version TEXT PRIMARY KEY,
  filename TEXT NOT NULL,
  origin TEXT NOT NULL DEFAULT 'directory:database/migrations',
  checksum_sha256 TEXT NOT NULL CHECK (checksum_sha256 ~ '^[0-9a-f]{64}$'),
  transactional BOOLEAN NOT NULL,
  state TEXT NOT NULL CHECK (state IN ('applied', 'failed_dirty')),
  applied_at TIMESTAMPTZ,
  execution_ms BIGINT
);
```

`origin` records where each file came from, such as `directory:database/migrations` or `embedded:source-2`. History tables created by the Stage 0 spike do not have this column; `migrate` adds it with `ALTER TABLE ... ADD COLUMN IF NOT EXISTS` under the lock before it reads history, and the read-only `migrate:status` reports the default origin until then.

`schema_migrations`, `job_queue`, `job_outbox`, `auth_session`, `auth_token`, `login_attempt`, `scheduled_task_run`, `app_cache_entry`, and `rate_limit_bucket` are framework-owned tables. Drift checks ignore them (see `frameworkOwnedTables`).

## Running the commands

Run the commands through `haskavel` from anywhere inside the repository. It discovers the starter project and delegates to `starter-cli`, passing arguments through and returning the exit code verbatim:

```sh
export DATABASE_URL=postgresql://postgres:postgres@127.0.0.1:5432/haskavel_dev

cabal run -v0 exe:haskavel -- migrate
cabal run -v0 exe:haskavel -- migrate:status
cabal run -v0 exe:haskavel -- migrate:check-drift
cabal run -v0 exe:haskavel -- migrate:draft
```

You can also call the starter binary directly, which is what CI does:

```sh
CLI_BIN="$(cabal list-bin -v0 exe:starter-cli)"
(cd starter && "$CLI_BIN" migrate --json)
```

The commands read `DATABASE_URL` through the starter's typed configuration (live environment variables take precedence over a `.env` file in the working directory). Configuration errors exit `1`. `haskavel list --json` shows all four commands with `"scope": "project"`.

### Command reference

| Command | Flags | What it does |
| --- | --- | --- |
| `migrate` | `--schema NAME`, `--migrations-dir PATH`, `--lock-timeout-ms N`, `--json` | Verifies history, takes the advisory lock, and applies every pending migration in order. |
| `migrate:status` | `--schema NAME`, `--migrations-dir PATH`, `--json` | Reports applied, pending, and dirty files plus the schema fingerprint inside a read-only transaction. |
| `migrate:check-drift` | `--schema NAME`, `--json` | Compares the live catalog with your Persistent models and exits `4` on any finding. |
| `migrate:draft` | `--name SLUG`, `--write`, `--timestamp`, `--schema NAME`, `--migrations-dir PATH`, `--json` | Prints draft SQL for review, or writes it to a new file with `--write`. It does not execute DDL. |

Flag details:

- `--schema NAME` targets a PostgreSQL schema other than `public`. The schema must already exist; the runner does not create it. The connection's `search_path` is pinned to that schema alone, so unqualified DDL affects only it.
- `--migrations-dir PATH` replaces the application migrations directory. Extension sources stay in place.
- `--lock-timeout-ms N` bounds the wait for the advisory lock (default `30000`).
- `--name SLUG` must match `^[a-z0-9_]+$`. Without it, `migrate:draft` uses the suggested slug from the report (for example `create_account_record_and_post_record`).
- Every value flag also accepts the `--flag=value` spelling, and `--help` prints the usage line.

### Exit codes

| Exit | Meaning | Emitted by |
| --- | --- | --- |
| `0` | Success. For `migrate:check-drift`, zero findings. | All four commands |
| `1` | Invalid flags, invalid configuration, connection failure, nonexistent schema, invalid filename, duplicate version, invalid slug, or an existing draft target. | All four commands |
| `2` | Integrity failure: checksum mismatch, missing applied file, out-of-order version, or a pre-existing `failed_dirty` marker. | `migrate`, `migrate:status` |
| `3` | Advisory lock timeout, SQL failure (rolled back), a live nontransactional failure (left `failed_dirty`), or a catalog query failure. | All four commands |
| `4` | One or more drift findings. | `migrate:check-drift` |

### JSON output

With `--json`, stdout receives exactly one JSON document followed by a newline, with keys sorted lexicographically and `"schemaVersion": 1`. stderr stays empty on exit `0`. Human-readable output (without `--json`) goes to stdout, and human-readable errors go to stderr, so scripts can parse stdout even when a command fails.

::: code-group

```json [migrate]
{
  "appliedCount": 9,
  "appliedFiles": [
    "0001_create_accounts_and_posts.sql",
    "0002_create_job_queue.sql",
    "0003_add_post_subtitle_and_editor_fk.sql",
    "0004_posts_published_idx_concurrent.sql",
    "0005_create_auth_sessions_and_tokens.sql",
    "0006_add_post_slug_and_version.sql",
    "0007_create_post_attachments.sql",
    "0008_add_job_queue_correlation_and_lease_idx.sql",
    "0009_create_scheduler_cache_and_rate_limits.sql"
  ],
  "databaseSchema": "public",
  "lockWaitMs": 1,
  "schemaVersion": 1
}
```

```json [migrate:status]
{
  "databaseSchema": "public",
  "dirtyMigrations": [],
  "migrationSources": ["directory:database/migrations"],
  "migrations": [
    {
      "appliedAt": "2026-12-05T00:33:49.15286Z",
      "checksumMatches": true,
      "checksumSha256": "524bb1e2a525eaa482718d6c4c12d80709f6de276f98c5045e0dd3e78be618e6",
      "executionMs": 10,
      "expectedChecksumSha256": "524bb1e2a525eaa482718d6c4c12d80709f6de276f98c5045e0dd3e78be618e6",
      "filename": "0001_create_accounts_and_posts.sql",
      "origin": "directory:database/migrations",
      "status": "applied",
      "transactional": true,
      "version": "0001"
    }
  ],
  "schemaFingerprint": "sha256:17bdb2b15e0b9ebb039e3c29c99f7493e2e09aeaffe425d0fc0cc18c12a0e177",
  "schemaVersion": 1,
  "summary": {
    "appliedCount": 9,
    "checksumMismatchCount": 0,
    "dirtyCount": 0,
    "pendingCount": 0
  }
}
```

```json [migrate:check-drift]
{
  "databaseSchema": "public",
  "findingCount": 1,
  "findings": [
    {
      "actual": "CASCADE",
      "column": "editor_id",
      "expected": "SET NULL",
      "kind": "ForeignKeyDeleteRuleMismatch",
      "table": "post_record"
    }
  ],
  "schemaVersion": 1
}
```

```json [migrate:draft --write]
{
  "databaseSchema": "public",
  "draftSql": "-- DRAFT: review before committing.\n...",
  "hasChanges": true,
  "schemaVersion": 1,
  "statementsCount": 1,
  "suggestedSlug": "alter_post_record",
  "warnings": [],
  "writtenPath": "database/migrations/0005_add_post_subtitle.sql"
}
```

```json [error envelope]
{
  "details": {
    "filename": "0005_rollback.sql",
    "location": {
      "columnNumber": 8,
      "detail": null,
      "hint": null,
      "lineNumber": 5,
      "message": "column \"missing_column\" of relation \"rollback_canary\" does not exist",
      "sqlState": "42703",
      "statementExcerpt": "UPDATE rollback_canary\n   SET missing_column = 'boom'\n WHERE id = 1;",
      "statementIndex": 1,
      "statementPosition": 186
    }
  },
  "error": "MigrationSqlError",
  "schemaVersion": 1
}
```

:::

The `error` field of the envelope is one of `InvalidArguments`, `InvalidMigrationConfig`, `InvalidMigrationFilename`, `DuplicateMigrationVersion`, `MissingAppliedMigrationFile`, `MigrationChecksumMismatch`, `MigrationOutOfOrder`, `AdvisoryLockTimeout`, `MigrationSqlError`, `DirtyNonTransactionalMigration`, `MigrationFileExists`, `DatabaseQueryError`, or `UnexpectedError`.

## Safety guarantees

### Integrity checks before any SQL runs

Before it applies anything, `migrate` compares the recorded history with the files on disk:

| Problem | Error | Exit |
| --- | --- | --- |
| An applied file changed after it was applied | `MigrationChecksumMismatch` (with both SHA-256 values) | `2` |
| An applied file is missing from every source | `MissingAppliedMigrationFile` | `2` |
| A pending file sorts before the newest applied version | `MigrationOutOfOrder` | `2` |
| A file is still marked `failed_dirty` | `DirtyNonTransactionalMigration` with `cause: null` | `2` |

In each case the command exits without running pending SQL, so a branch with a tampered history cannot slip a new migration through.

### Concurrent deployers and the advisory lock

`migrate` serializes concurrent runs (for example, two release pods starting at once) with a PostgreSQL session advisory lock keyed by the target schema. It polls `pg_try_advisory_lock` every 25 ms instead of blocking in `pg_advisory_lock`. Each unsuccessful poll finishes its statement and releases its snapshot, which matters because a waiting session that holds a snapshot would deadlock `CREATE INDEX CONCURRENTLY` running in the session that owns the lock. The second deployer waits, then finds nothing pending and exits `0` with `appliedCount: 0`. If the lock is not available within `--lock-timeout-ms`, the command exits `3` with `AdvisoryLockTimeout`. Closing the connection always releases the lock.

### SQL error locations

When a statement fails, the runner reads PostgreSQL's structured diagnostics and reports the SQLSTATE, message, detail, hint, 1-based character offset (`statementPosition`), the 1-based `lineNumber` and `columnNumber` inside the migration file, the block number (`statementIndex`), and a short excerpt of the failing line with one line of context on each side. Some errors, such as `ALTER TABLE ... DROP COLUMN` on a missing column, do not carry a position; in that case the line and column are `null` and the excerpt shows the start of the failing block. Given this migration:

```sql
-- 0005_rollback.sql
CREATE TABLE rollback_canary (id BIGINT PRIMARY KEY, label TEXT NOT NULL);
INSERT INTO rollback_canary (id, label)
  VALUES (1, 'kept only if committed');
UPDATE rollback_canary
   SET missing_column = 'boom'
 WHERE id = 1;
```

`migrate --json` exits `3` with the error envelope shown above (and `rollback_canary` does not exist afterward), while `migrate` without `--json` prints a compiler-style diagnostic to stderr:

```text
0005_rollback.sql:5:8: SQL error 42703 in statement block 1: column "missing_column" of relation "rollback_canary" does not exist
  | UPDATE rollback_canary
  |    SET missing_column = 'boom'
  |  WHERE id = 1;
The transaction was rolled back unless the file is marked -- migrate:no-transaction.
```

## Recovering from a dirty migration

A nontransactional migration can fail halfway, for example when `CREATE UNIQUE INDEX CONCURRENTLY` finds duplicate rows. PostgreSQL cannot roll that back, so the runner leaves the `failed_dirty` row in place, lists every invalid index (`NOT pg_index.indisvalid`) in the target schema, and prints exact recovery SQL. `migrate` exits `3`:

```json
{
  "details": {
    "cause": { "details": { "filename": "0005_dirty_unique.sql", "location": { "sqlState": "23505" } }, "error": "MigrationSqlError" },
    "filename": "0005_dirty_unique.sql",
    "invalidIndexes": ["dirty_index"],
    "recoverySql": [
      "DROP INDEX CONCURRENTLY IF EXISTS \"public\".\"dirty_index\";",
      "DELETE FROM \"public\".schema_migrations WHERE version = '0005' AND state = 'failed_dirty';"
    ]
  },
  "error": "DirtyNonTransactionalMigration",
  "schemaVersion": 1
}
```

(The `cause.details.location` object is abbreviated here; it contains every field shown in the error envelope above.)

Until someone cleans up, every `migrate` and `migrate:status` run fails fast with exit `2` and `cause: null`, which keeps later deploys from building on a half-applied change. To recover:

1. Read `cause` to understand why the statement failed, and fix the data or the SQL. In the example above, remove the duplicate rows.
2. Review the `recoverySql` statements, then run each one on its own (outside a transaction, because `DROP INDEX CONCURRENTLY` also refuses transaction blocks), for example with `psql "$DATABASE_URL" -c '<statement>'`.
3. If the migration file itself was wrong, edit it now. Editing is safe here because the `DELETE` removed its history row.
4. Run `migrate` again. The file applies from the start, which is why nontransactional statements should be idempotent (`IF NOT EXISTS`, `IF EXISTS`).

## Migrations from extensions

Extensions contribute migrations through `extMigrations`, using the `MigrationSource` type from `Haskavel.Extension`:

```haskell
data MigrationSource
  = MigrationDirectory !FilePath
  | MigrationEmbedded ![(Text, Text)] -- (filename, SQL)
```

`withExtensionMigrations` appends every source registered in an `ExtensionRegistry` after the application's own sources:

```haskell
import Haskavel.Data.Migrations (defaultMigrationConfig, withExtensionMigrations)

migrationConfig :: DatabaseUrl -> ExtensionRegistry -> MigrationConfig
migrationConfig url registry =
  withExtensionMigrations registry (defaultMigrationConfig url)
```

All sources share one version space. The runner sorts files from every directory and embedded list together, records each file's `origin` (`directory:<path>` or `embedded:source-<n>`, where `n` is the 1-based position of the source in `migrationSources`), and rejects a version collision between any two sources with `DuplicateMigrationVersion` before it executes SQL. Extension authors should prefer 14-digit timestamp versions so that their files do not collide with an application's sequential numbering.

## Checking for drift

`migrate:check-drift` reads the live catalog inside a `REPEATABLE READ READ ONLY` transaction and compares it with the `[EntityDef]` list the application registers (`allStarterEntityDefs` in the starter). It checks tables, columns, column types, nullability, primary keys, unique constraints (an inline `UNIQUE`, a named `CONSTRAINT ... UNIQUE`, and a valid non-partial `CREATE UNIQUE INDEX` all count), foreign keys, and `ON DELETE` rules. Partial and expression unique indexes do not satisfy a Persistent `Unique` constraint.

| Finding `kind` | Triggered when |
| --- | --- |
| `MissingDatabaseTable` | A model's table does not exist in the target schema. |
| `UnmappedDatabaseTable` | A table exists that no model maps and that is not framework-owned. |
| `MissingDatabaseColumn` | A model field's column is missing. |
| `UnmappedDatabaseColumn` | A column exists on a mapped table that no model field maps. |
| `ColumnTypeMismatch` | The column type does not match the field's SQL type (for example `expected: "text or varchar"`, `actual: "int4"`). |
| `NullabilityMismatch` | `NULL` versus `NOT NULL` differs from the model's `Maybe` usage. |
| `MissingPrimaryKey` | The primary key columns differ from the model's key. |
| `MissingUniqueConstraint` | A `Unique` declaration does not have a matching constraint or valid non-partial unique index. |
| `MissingForeignKeyConstraint` | A reference field or `Foreign` declaration does not have a matching foreign key. |
| `ForeignKeyDeleteRuleMismatch` | The foreign key exists but its `ON DELETE` rule differs from the model's `OnDeleteCascade`, `OnDeleteSetNull`, and so on. |

Tables listed in `frameworkOwnedTables` (`schema_migrations`, `job_queue`, `job_outbox`, `auth_session`, `auth_token`, `login_attempt`, `scheduled_task_run`, `app_cache_entry`, and `rate_limit_bucket`) are ignored. An application can ignore more tables through `extraFrameworkTables` in `MigrateCliConfig`.

## Drafting SQL from your models

`migrate:draft` compares your Persistent models with the live catalog (or an empty schema) and prints SQL for you to review. It reads the catalog inside a read-only transaction, so PostgreSQL itself rejects any write, and it does not execute the SQL it prints:

```text
-- DRAFT: review before committing.
-- Generated by migrate:draft against PostgreSQL schema "public".
-- This command does not execute DDL automatically.
-- Review defaults, indexes, CHECK constraints, and lock impact before applying.

ALTER TABLE "post_record"
  ADD COLUMN "subtitle" TEXT NULL,
  ADD COLUMN "editor_id" BIGINT NULL REFERENCES "account_record"("id") ON DELETE SET NULL;
```

Persistent's metadata covers less than PostgreSQL's DDL, so the draft follows fixed review rules:

| Change | What the draft contains | Review rule |
| --- | --- | --- |
| New model table | A complete `CREATE TABLE` with `BIGSERIAL PRIMARY KEY`, mapped column types, `NULL` / `NOT NULL`, `DEFAULT` clauses from `default=`, `UNIQUE`, and `REFERENCES ... ON DELETE ...`. Tables are ordered so that referenced tables come first. | Review `CHECK` constraints, defaults, and names before committing. |
| Missing column | `ALTER TABLE ... ADD COLUMN ...` | A `NOT NULL` column without `default=` produces a `ManualReviewRequired` warning: add a default or backfill existing rows first. |
| Missing unique or foreign key | `ALTER TABLE ... ADD CONSTRAINT ...` | A `ManualReviewRequired` warning suggests `CREATE UNIQUE INDEX CONCURRENTLY` or `NOT VALID` plus `VALIDATE CONSTRAINT` for large tables. |
| Unmapped table or column, type change, nullability change, `ON DELETE` rewrite | A commented `-- REVIEW:` line only. | A `DestructiveChangeOmitted`, `TypeChangeOmitted`, or `ManualReviewRequired` warning. The draft does not emit `DROP TABLE`, `DROP COLUMN`, or `ALTER COLUMN ... TYPE`, so a forgotten model import cannot draft destructive SQL. |
| Partial or expression indexes, `CONCURRENTLY`, `CHECK` constraints, triggers, data backfills | Nothing. | Persistent does not describe these; write them by hand (use `-- migrate:no-transaction` for concurrent indexes). |

With `--write`, the command saves the draft as a new file in the migrations directory and reports the path in `writtenPath`:

- If the directory does not contain 14-digit timestamp files and `--timestamp` is not set, the file gets the next sequential number (`0010_add_post_tags.sql` after `0009`).
- Otherwise the file gets the current UTC time as `YYYYMMDDHHMMSS_<slug>.sql`, moved past the newest existing timestamp if necessary so it always sorts last.
- The command refuses to overwrite an existing file, and it also refuses when a migration with the same slug already exists in the directory. Both cases exit `1` with `MigrationFileExists`.
- When the schema already matches the models, nothing is written and `writtenPath` is `null`.

The same filename rule is available to other tools as `Haskavel.Cli.Migrate.nextMigrationFilename`.

A typical loop looks like this:

```sh
# 1. Change a Persistent model, then draft SQL against your development database.
cabal run -v0 exe:haskavel -- migrate:draft --write --name add_post_tags

# 2. Review and edit starter/database/migrations/0008_add_post_tags.sql.

# 3. Apply it and confirm that the catalog matches the models.
cabal run -v0 exe:haskavel -- migrate
cabal run -v0 exe:haskavel -- migrate:check-drift
```

## The schema fingerprint

`migrate:status` reports `schemaFingerprint`, a `sha256:` digest over the ordered `(version, checksum, state)` history rows and a canonical witness of your models (`modelWitness`). `readSchemaFingerprint` returns the same value, and `haskavel dev` uses it to rebuild the database pool whenever either the SQL history or the model metadata changes.

## Wiring the commands into your application

`Haskavel.Cli.Migrate` (re-exported by `Haskavel.Cli.Command`) exposes one record and four builders:

```haskell
data MigrateCliConfig = MigrateCliConfig
  { loadMigrationConfig :: !(IO MigrationConfig)
  , appEntityDefs :: ![EntityDef]
  , extraFrameworkTables :: ![Text]
  , defaultMigrationsDir :: !FilePath
  }

migrationCommands :: MigrateCliConfig -> [CliCommand]
```

The starter registers them next to `route:list` and `contract:generate` in `starter/cmd/CliMain.hs`:

```haskell
let migrationsDir = normalise (starterRoot </> "database" </> "migrations")
    migCliCfg =
      MigrateCliConfig
        { loadMigrationConfig = loadStarterMigrationConfig migrationsDir
        , appEntityDefs = allStarterEntityDefs
        , extraFrameworkTables = []
        , defaultMigrationsDir = migrationsDir
        }
    builtIns =
      [ routeListCommand allRoutes allMounts
      , contractGenerateCommand genCfg
      ]
        <> migrationCommands migCliCfg
```

`loadStarterMigrationConfig` loads the typed starter configuration, points the application source at `database/migrations`, and appends extension sources with `withExtensionMigrations starterExtensions`. Configuration errors become `InvalidMigrationConfig`, so the commands exit `1`.

## Testing and CI

The starter's PostgreSQL suites prove the guarantees on this page against a real PostgreSQL 16 server. `Feature.MigrationRunnerSpec` covers probes `M-01` through `M-11` (fresh install, idempotent rerun, tamper and missing-file rejection, two racing `starter-cli migrate` processes, rollback diagnostics, dirty recovery, JSON contracts, extension sources, an upgrade from the committed `starter/test/Fixtures/Migrations/snapshot_0002.sql`, and draft non-execution) plus `haskavel` delegation of exit codes `0` through `4`. `Feature.SchemaDriftSpec` covers drift probes `D-01` through `D-05`. Each probe runs in its own disposable schema from `Haskavel.Test.Database.withEmptyTestSchema`, without a wrapping transaction, so `CREATE INDEX CONCURRENTLY` and multi-process locking behave as they do in production:

```sh
export TEST_DATABASE_URL=postgresql://postgres:postgres@127.0.0.1:5432/haskavel_test
cabal test application-test --test-show-details=direct --test-option='--match=Postgres Feature.MigrationRunnerSpec'
cabal test application-test --test-show-details=direct --test-option='--match=Postgres Feature.SchemaDriftSpec'
```

Every PostgreSQL-dependent group has `Postgres` in its name, so `--test-option='--skip=Postgres'` runs the remaining suites without a database.

In CI, the `postgres-integration` job runs `cabal test all` against a `postgres:16` service container and then checks the CLI on a fresh database: `migrate:draft` proposes changes without creating tables, `migrate` applies nine files (`0001..0009`), `migrate:status` reports nine applied and zero pending, `migrate:check-drift` reports zero findings, `migrate:draft` reports `hasChanges: false`, and an unmapped canary table makes `migrate:check-drift` exit `4`. Add the same `migrate:check-drift --json` step to your own pipeline to block pull requests whose models and migrations disagree.
