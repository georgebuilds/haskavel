---
name: migrations-and-schema
description: Use when authoring SQL migrations, concurrent indexes, schema drift checks, or draft migrations.
---

# Migrations and Schema

## Explicit SQL migrations (`Laravel.Data.Migrations`)
- Store reviewed SQL migrations under `database/migrations/` using deterministic sequential prefixes (`0001_...sql`) or UTC timestamps (`--timestamp`).
- Do not rely on automatic boot-time schema sync; apply schema changes explicitly with `laravel-hs migrate`.
- Treat applied migration files as immutable because the runner verifies SHA-256 checksums on every run.

## Concurrent indexes and statement directives
- Place `CREATE INDEX CONCURRENTLY` and other non-transactional DDL in files starting with `-- migrate:no-transaction` and separate statements with `-- migrate:statement`.
- Inspect migration history with `laravel-hs migrate:status --json` to detect pending or `failed_dirty` rows.

## Drift detection and drafts (`Laravel.Data.SchemaCheck`)
- Compare live PostgreSQL catalogs against Persistent `EntityDef` records using `laravel-hs migrate:check-drift --json` (exit code `4` indicates drift).
- Generate non-destructive review SQL with `laravel-hs migrate:draft --name <slug>` without executing DDL automatically.
