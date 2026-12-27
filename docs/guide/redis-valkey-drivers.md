---
description: Configure Haskavel's optional MIT Redis and Valkey 8/9 driver (haskavel-driver-redis) for shared cache, sessions, atomic Lua rate limits, TLS rediss:// verification, outage policies, and Pub/Sub.
---

# Redis and Valkey 8/9 drivers

PostgreSQL 16 handles shared caching, server-backed sessions, and atomic fixed-window rate limiting out of the box with zero extra infrastructure. When a multi-node deployment needs dedicated in-memory shared state backed by standalone, Sentinel, or managed single-shard **Valkey 8/9** or **Redis 7**, opt in through `cabal.project.drivers` (`+with-redis`), which adds the standalone MIT package **`packages/haskavel-driver-redis`** over BSD-3-Clause `hedis == 0.16.4`.

Default `cabal.project` and `cabal.project.freeze` never pull in `hedis` or any Redis client library.

::: warning Single-shard topology scope (v1)
`haskavel-driver-redis` targets standalone, Sentinel, and managed single-shard Valkey 8/9 / Redis 7 primaries. Multi-slot Redis Cluster deployments (`cluster_enabled:1`) are rejected cleanly at startup with exit code `2` so multi-key Lua session scripts cannot fail at runtime with `CROSSSLOT`.
:::

## Build and verify with `+with-redis`

Keep default development on `cabal.project` and compile optional drivers into a separate build directory (`dist-newstyle-drivers`):

```sh
# Build the optional drivers overlay with +with-s3, +with-smtp, and +with-redis
cabal build all \
  --project-file=cabal.project.drivers \
  --builddir=dist-newstyle-drivers \
  --ghc-options="-Werror"

# Verify zero Redis/hedis packages in default plan and shared freeze parity
python3 scripts/audit-plan.py --plan dist-newstyle/cache/plan.json
python3 scripts/audit-plan.py --check-freeze-parity cabal.project.freeze cabal.project.drivers.freeze

# Run the live plaintext + rediss:// TLS + cluster + outage Valkey 8/9 harness
bash scripts/verify-valkey-driver.sh
```

## Runtime driver selection and fail-fast guards

Select Redis/Valkey independently per capability via environment variables:

| Environment variable | Built-in values | External driver value | Default-binary (`-with-redis`) behavior |
| --- | --- | --- | --- |
| `CACHE_DRIVER` | `memory`, `postgres` | `redis` | Exits `2` with `ExtensionConfigError` naming `cabal.project.drivers` and `+with-redis`. |
| `SESSION_DRIVER` | `memory`, `postgres` | `redis` | Exits `2` with `ExtensionConfigError` naming `cabal.project.drivers` and `+with-redis`. |
| `RATE_LIMIT_DRIVER` | `memory`, `postgres` | `redis` | Exits `2` with `ExtensionConfigError` naming `cabal.project.drivers` and `+with-redis`. |

When built with `+with-redis` but configured for PostgreSQL or in-memory drivers, applications boot cleanly without requiring `REDIS_URL`.

## Configuration, prefix hygiene, and TLS (`rediss://`)

| Environment variable | Default | Validation and security rule |
| --- | --- | --- |
| `REDIS_URL` | Required when any Redis driver is active | Redacted `RedisUrl` wrapper (`Show` and error strings never leak passwords). Accepts `redis://` or `rediss://`. In `APP_ENV=production`, plaintext `redis://` is rejected with `UnsafeProductionDefault` unless `REDIS_ALLOW_INSECURE_PLAINTEXT=true` is set explicitly. |
| `REDIS_CA_FILE` | Empty (system CA store) | Optional PEM certificate bundle path for private-CA or self-signed `rediss://` Valkey/Redis servers. Full certificate chain and SNI hostname verification always remain active; `onServerCertificate` is never overridden. |
| `REDIS_KEY_PREFIX` | `haskavel:` | Bounded ASCII `[A-Za-z0-9:_-]` (`<= 64` chars, zero whitespace or control characters) that **must end with `:`** so adjacent namespaces such as `app:` and `app2:` never collide. |
| `REDIS_MAX_CONNECTIONS` | `16` | Integer in `1..256`, mapped onto the `hedis` connection pool and closed deterministically when leaving `ResourceScope`. |
| `REDIS_CONNECT_TIMEOUT_MS` | `2000` | Integer in `100..30000` milliseconds. |
| `REDIS_COMMAND_TIMEOUT_MS` | `1500` | Integer in `50..15000` milliseconds bounding every cache, session, and rate-limit command. |
| `RATE_LIMIT_FAIL_CLOSED` | `false` | When `false`, Redis rate-limiter outages fail open with a warning log and `rate_limit.backend.error` metric. When `true`, rate-limited routes return HTTP `503 Service Unavailable`. |

Example production configuration over TLS with a private CA bundle:

```sh
APP_ENV=production
CACHE_DRIVER=redis
SESSION_DRIVER=redis
RATE_LIMIT_DRIVER=redis
RATE_LIMIT_FAIL_CLOSED=false
REDIS_URL=rediss://default:replace-with-secret@valkey.internal:6380/0
REDIS_CA_FILE=/etc/ssl/certs/valkey-ca.pem
REDIS_KEY_PREFIX=myapp:prod:
REDIS_MAX_CONNECTIONS=24
```

## Capabilities and key layout

- **Shared cache (`redisCacheStore` / `redisCacheStoreWithObs`):**
  - Tagged `SharedExternal "redis"` under `<prefix>cache:<cacheKey>` using millisecond `PSETEX`.
  - TTLs shorter than `1ms` raise `CacheInvalidTtl` deterministically.
  - Corrupt JSON payloads self-heal by deleting the key only if its stored bytes still match the corrupt value, emitting a `cache.redis.corrupt_payload` warning, and returning `Nothing`.
- **Hash-backed sessions (`redisSessionStore`):**
  - Stored at `<prefix>sess:<sha256(sessionId)>` as a Redis hash (`csrf`, `acct`, `flash`, `intended`, `ip`, `ua`, `createdAt`, `expiresAt`, `lastActivityAt`). Raw cookie IDs never appear in Redis keys.
  - Preserves exact `Clock` and `SessionConfig` parity with `postgresSessionStore` across idle expiry, hard absolute lifetime expiry despite continuous activity, and `touchInterval` throttling (`PEXPIRE` refreshed to `min(idleTimeout, expiresAt - now)`).
  - `saveFlash` uses a bounded `WATCH`/`MULTI`/`EXEC` compare-and-set retry loop on a single connection so concurrent flash writers never lose updates.
  - `popFlash` runs a single atomic Lua script (`HGET`/`HSET` on the opaque `flash` field without Lua `cjson` decode/encode round-trips), preserving empty JSON arrays and `intendedUrl` cleanly.
  - `rotateSession` creates the replacement hash, updates the per-account sorted set `<prefix>acct_sess:<accountId>`, and deletes the old session key atomically in one Lua script.
  - `revokeAccountSessions` prunes expired entries via `ZREMRANGEBYSCORE`, deletes live session hashes, and returns strictly live revoked counts. Deleting an account via `deleteAccountAndRevokeSessions` explicitly revokes all of its Redis sessions.
- **Atomic fixed-window rate limiting (`redisRateLimiter`):**
  - Keys use `<prefix>rl:<ruleName>:<sha256(subject)>` via `mkRateLimitBucketKey` so raw client IPs and account IDs never sit in cleartext.
  - Executes one atomic fixed-window Lua script (`INCR`, `PTTL`, repairing `PEXPIRE` whenever `PTTL < 0` so keys never wedge permanently without a TTL) and emits HTTP `429` with `Retry-After` and `X-RateLimit-*` headers.
  - Note that Redis TTLs advance on Valkey/Redis server time rather than an injected Haskell `Clock`.
- **Dedicated Pub/Sub seam (`Haskavel.Driver.Redis.PubSub`):**
  - `acquireRedisPubSubConn` opens a dedicated single-connection `RedisPubSubConn` strictly outside the command pool, namespaces channels under `<prefix>bc:<channel>`, subscribes with `PSUBSCRIBE <prefix>bc:*` with automatic reconnect backoff, and cancels cleanly on `ResourceScope` exit.

## Outage policies and `/readyz` readiness probes

| Capability | Behavior during a Valkey / Redis outage |
| --- | --- |
| **Cache** | Degrades to a cache miss (`Nothing`) with a structured `cache.redis.backend_error` warning log and `cache.backend.error` metric. Never returns HTTP `500`. |
| **Rate limiting** | Fails open by default (`RATE_LIMIT_FAIL_CLOSED=false`) with `http.rate_limit.backend_error` warning log and `rate_limit.backend.error` metric, or returns HTTP `503 Service Unavailable` when `RATE_LIMIT_FAIL_CLOSED=true`. |
| **Sessions** | Throws `SessionStoreUnavailable`, translated by `withRequestObservabilityMiddleware` into HTTP `503 Service Unavailable` (`Cache-Control: no-store`, `Retry-After: 5`) rather than fabricating a guest session or returning `500`. |
| **Health probes** | `/healthz` continues returning HTTP `200` (pure liveness). When `SESSION_DRIVER=redis`, `/readyz` uses `readyzWaiAppWithProbes` to report `checks.redis: "unreachable"` with HTTP `503` and recovers automatically once Valkey returns. |

## CLI probes and Docker Compose profile

`redisExtension` registers two canonical `schemaVersion: 1` JSON CLI commands:

```sh
# Redacted host, port, TLS flag, prefix, and pool bounds (0 leaked passwords)
haskavel redis:status --json

# Live single-shard check, PING, and PSETEX/GET/DEL round-trip under <prefix>health:probe:<nonce>
haskavel redis:check --json
```

Start an optional Valkey 8/9 service alongside PostgreSQL in `deploy/docker-compose.yml` using the `valkey` profile (default `docker compose up` does not launch Valkey):

```sh
docker compose -f deploy/docker-compose.yml --profile valkey up -d valkey
```
