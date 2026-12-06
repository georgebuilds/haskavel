---
description: Run overlap-safe POSIX cron schedules over PostgreSQL 16 advisory locks, store typed JSON values with Haskavel.Cache and Clock-controlled TTLs, and enforce shared HTTP/API fixed-window rate limits with Haskavel.RateLimit.
---

# Scheduling, cache, and rate limits

`haskavel-core` ships three operational capabilities backed by PostgreSQL 16 (with explicit process-local defaults for `development` and `test`) without requiring Redis or external broker dependencies:

- **`Haskavel.Schedule`**: an overlap-safe 5-field POSIX cron scheduler using PostgreSQL 16 advisory locks (`1819436653` for tick leadership and `1819436654` for per-task overlap prevention) and automatic crashed-node lease takeover.
- **`Haskavel.Cache`**: a typed JSON cache interface with validated `CacheKey` values, mandatory positive TTLs driven by `Clock`, stale-JSON self-healing in `cacheRemember` / `rememberCached`, and explicit `LocalProcessOnly` vs. `SharedPostgres` scoping.
- **`Haskavel.RateLimit`**: shared fixed-window HTTP and API rate limiting with single-statement atomic PostgreSQL 16 upserts, CIDR-validated client IP resolution, SHA-256 bucket key hashing, standard `X-RateLimit-*` / `Retry-After` headers, and automatic `/healthz`, `/readyz`, and `/build/*` exemptions.

## Process-local vs. shared PostgreSQL 16 boundaries

Silent in-memory defaults cause multi-instance production bugs when two replicas run the same scheduled task twice, drift on cached values, or allow callers to multiply rate-limit budgets across instances. Haskavel makes the boundary explicit in types, configuration validation, startup logs, and CLI exit codes:

| Capability | `LocalProcessOnly` mode | `SharedPostgres` mode | Production and SQLite guard |
| --- | --- | --- | --- |
| Recurring scheduler (`Haskavel.Schedule`) | `schedule:run --local` evaluates due tasks inside one process without PostgreSQL advisory locks (`development` and `test` only). | `schedule:work` and distributed `schedule:run` coordinate tick leadership (`1819436653`), per-task overlap (`1819436654` plus `idx_scheduled_task_run_active`), and `(task_name, scheduled_for)` uniqueness in PostgreSQL 16. | Setting `SCHEDULER_DISTRIBUTED_LOCKS=true` on SQLite fails configuration decoding with `UnsafeProductionDefault`. `schedule:work` and distributed `schedule:run` fail closed on SQLite with exit `1`. `schedule:run --local` fails in `production` with exit `2`. |
| Typed cache (`Haskavel.Cache`) | `CACHE_DRIVER=memory` (default in `development` and `test`): bounded STM map with earliest-expiry eviction and deterministic `Clock` TTL checks. | `CACHE_DRIVER=postgres` (default in `production`): atomic PostgreSQL 16 `app_cache_entry` JSONB upserts shared across replicas (and single-node SQLite companion table in dev/test). | `APP_ENV=production` rejects `CACHE_DRIVER=memory` with `UnsafeProductionDefault` unless `ALLOW_LOCAL_STATE_IN_PRODUCTION=true` is explicitly configured, which emits a `LogWarn` alert on startup. |
| Rate limiter (`Haskavel.RateLimit`) | `RATE_LIMIT_DRIVER=memory` (default in `development` and `test`): STM fixed-window counters with `Clock` rollover. | `RATE_LIMIT_DRIVER=postgres` (default in `production`): atomic single-statement PostgreSQL 16 `rate_limit_bucket` upsert without race conditions across replicas. | `APP_ENV=production` rejects `RATE_LIMIT_DRIVER=memory` with `UnsafeProductionDefault` unless `ALLOW_LOCAL_STATE_IN_PRODUCTION=true` is explicitly configured (emitting `LogWarn` on startup). |

## Database schema (`0009_create_scheduler_cache_and_rate_limits.sql`)

Migration `0009_create_scheduler_cache_and_rate_limits.sql` (with its SQLite 3 companion under `database/migrations/sqlite/`) creates three framework-owned infrastructure tables registered in `Haskavel.Data.SchemaCheck.frameworkOwnedTables`:

- `scheduled_task_run`: records every distributed task execution with a partial unique active index `idx_scheduled_task_run_active` on `(task_name) WHERE status = 'running'` (for `SkipIfRunning`), a unique tick index `(task_name, scheduled_for)`, and an expired-lease index for crash recovery.
- `app_cache_entry`: stores validated cache keys (`1..250` characters), JSONB payloads, and `expires_at` timestamps with an expiry index for `cache:prune`.
- `rate_limit_bucket`: stores hashed `bucket_key` values (`<rule>:<sha256-hex>`), fixed-window `window_start`, bounded `hit_count`, and `expires_at` timestamps.

## Recurring task scheduler (`Haskavel.Schedule`)

### 5-field POSIX cron syntax

`parseCronExpr` parses standard 5-field UTC cron expressions (`minute hour day-of-month month day-of-week`):

- Supports wildcards (`*`), exact integers, inclusive ranges (`a-b`), steps (`*/s`, `a-b/s`, `a/s` with `s >= 1`), and comma-separated lists.
- Normalizes both `0` and `7` to Sunday (`0`) in the day-of-week field.
- Follows POSIX day-of-month / day-of-week matching: when both fields are restricted (neither is `*`), a timestamp matches when either condition holds; when either field is `*`, both must hold.
- Evaluates strictly in UTC via `isDueAt` and minute boundaries via `floorToMinute`.

```haskell snippet=hs-11-cron-schedule
checkQuarterHourSchedule :: UTCTime -> Either CronParseError Bool
checkQuarterHourSchedule now = do
  expr <- parseCronExpr "*/15 * * * *"
  pure (isDueAt expr now)
```

### Registering tasks

The starter defines four recurring tasks in `starter/app/Schedule/Tasks.hs` (`starterScheduleRegistry`):

1. `maintenance.prune-expired-sessions` (`*/15 * * * *`, `SkipIfRunning`): calls `env.sessionStore.pruneExpiredSessions`.
2. `maintenance.prune-login-attempts` (`0 * * * *`, `SkipIfRunning`): calls `env.loginThrottle.pruneOldAttempts (86400 * 7)`.
3. `maintenance.prune-cache-and-rate-limits` (`*/10 * * * *`, `SkipIfRunning`): calls `env.cache.cachePruneExpired` and `env.rateLimiter.pruneExpiredBuckets`.
4. `publishing.digest-dispatch` (`0 9 * * *`, `SkipIfRunning`): enqueues a durable `publishing.daily_digest` background job inside `TxM` via `enqueueJobTx`, propagating `ctx.schedCorrelationId` and a minute-scoped `idempotency_key`.

### Distributed locking, overlap protection, and crash recovery

In `ScheduleDistributedPostgres` mode (`schedule:work` and `schedule:run`), every tick runs against PostgreSQL 16:

1. Acquires tick leadership lock `pg_try_advisory_lock(1819436653, 1)` on a dedicated pool connection. If another replica holds leadership, the tick returns immediately with `tickAcquiredLeadership = False`.
2. Sweeps abandoned `running` and `running_concurrent` rows where `lease_expires_at <= now`, transitioning them to `timed_out` so `idx_scheduled_task_run_active` is freed automatically after a node crash.
3. For each due `SkipIfRunning` task, acquires per-task overlap lock `pg_try_advisory_lock(1819436654, hashtext(task_name))` and inserts a `running` row with `ON CONFLICT DO NOTHING RETURNING id`. If an active run is still executing, the tick records `RunSkippedOverlap`; if the same minute already ran, it records `RunSkippedAlreadyRan`.
4. For `AllowOverlap` tasks, inserts `status = 'running_concurrent'` with `ON CONFLICT (task_name, scheduled_for) DO NOTHING RETURNING id`, preserving `idx_scheduled_task_run_active` strictly for `SkipIfRunning` tasks while still deduplicating identical minute ticks across replicas.
5. Executes the task in `AppM` bounded by `raceWithDeadline`, updates `scheduled_task_run` with final status and duration, and releases both advisory locks cleanly (destroying the pooled connection via `destroyResource` if unlocking ever fails).

### Scheduler CLI commands

```sh
# Inspect registered recurring tasks
haskavel schedule:list --json

# Evaluate due tasks once with PostgreSQL 16 advisory locks
haskavel schedule:run --json

# Evaluate due tasks once locally without PG locks (development and test only)
haskavel schedule:run --local --json

# Run continuous distributed scheduler loop with graceful SIGTERM drain
haskavel schedule:work --tick-seconds 15 --json
```

## Typed JSON cache (`Haskavel.Cache`)

`Haskavel.Cache` exposes a small typed JSON cache capability embedded in `AppEnv.cache`:

```haskell snippet=hs-07-schedule-cache-obs
key <- either (liftIO . throwIO) pure (mkCacheKey "posts:published:count")
total <- rememberCached key 300 $ do
  runTxReadOnly countPublishedPostsTx
```

- **Key validation (`mkCacheKey`)**: requires `1..250` characters and rejects whitespace and ASCII control or NUL characters.
- **Explicit `Clock` TTLs**: `cachePut`, `cacheRememberWith`, `cacheRemember`, and `rememberCached` require a strictly positive `NominalDiffTime` TTL (`<= 0` throws `CacheInvalidTtl`). Expiry comparisons always bind `clock.nowUtc` so `FakeClock` controls cache expiration deterministically in tests.
- **Stale-JSON self-healing**: if a cached JSON value fails `FromJSON` after a schema change, `cacheRememberWith` deletes the stale key, logs a `LogWarn` (`cache.decode_miss` with key name only, omitting payload bytes), recomputes the value, and writes the refreshed JSON back to the store.
- **Bounded memory store**: `newLocalMemoryCache` sweeps expired keys when at capacity and evicts the earliest-expiring entry if still full so local memory stays bounded.
- **Explicit pruning**: run `haskavel cache:prune --json` (or rely on the `maintenance.prune-cache-and-rate-limits` scheduled task) to delete expired rows from `app_cache_entry`.

## Shared HTTP and API rate limiting (`Haskavel.RateLimit`)

`starter/app/Application.hs` mounts `withRateLimitMiddleware` ahead of `withBrowserSecurityDefaults` with default `api` (`/api/*`) and `web` (all other non-exempt paths) fixed-window rules:

- **Race-free PostgreSQL 16 upserts**: `postgresRateLimiter` uses a single `INSERT ... ON CONFLICT (bucket_key) DO UPDATE ... RETURNING hit_count, expires_at` statement that resets expired windows and increments `hit_count` atomically without lost updates across concurrent replicas.
- **Spoof-proof subject keys**: `principalOrIpRateLimitKey` keys authenticated callers by `acct:<accountId>` and guests by `ip:<clientIp>` resolved through CIDR-validated `resolveProxyContext`. Untrusted peers cannot bypass limits by forging `X-Forwarded-For`.
- **Hashed storage keys**: `mkRateLimitBucketKey` stores `<rule>:<sha256-hex>` so raw IP addresses and account IDs do not sit in cleartext inside `rate_limit_bucket`.
- **Standard headers and responses**: allowed responses include `X-RateLimit-Limit`, `X-RateLimit-Remaining`, and `X-RateLimit-Reset`. Exceeded requests return HTTP `429 Too Many Requests` with `Retry-After` and `X-RateLimit-*` headers (JSON for `/api/*`, `X-Inertia: true`, and `Accept: application/json`; escaped HTML for browser pages) and emit a `LogWarn` without logging raw IPs.
- **Probe and asset bypass**: `isRateLimitExemptRequest` always bypasses `GET`/`HEAD` `/healthz`, `GET`/`HEAD` `/readyz`, and `/build/*` static assets so health checks and frontend bundles are not throttled.

## Related pages

- [Queues and background jobs](/guide/queues-and-jobs) explains `enqueueJobTx`, worker leases, and durable background consumers triggered by scheduled tasks.
- [Configuration and lifecycle](/guide/configuration-and-lifecycle) covers production startup guards and graceful `SIGTERM` draining.
- [Environment variables](/reference/configuration) lists all scheduler, cache, and rate-limit configuration keys.
- [haskavel CLI](/reference/cli) documents the `schedule:*` and `cache:prune` commands and JSON output schemas.
