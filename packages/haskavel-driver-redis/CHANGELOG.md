# Revision history for haskavel-driver-redis

## 0.4.0.0 -- YYYY-MM-DD

- Align with the 0.4 series. The public API does not change.

## 0.3.0.2 -- 2026-12-27

- Verify opt-in cache, session, rate limiting, and Pub/Sub behavior on Valkey 8 and 9.

## 0.3.0.1 -- 2026-12-12

- Compare the previously read bytes before removing a corrupt cache entry so a concurrent write survives.

* Aligned the package version with Haskavel 0.3.0.1.

## 0.3.0.0 -- 2026-12-11

* Aligned with the Haskavel `0.3.0.0` release.

## 0.2.1.0 -- 2026-12-07

* Honored `isReadOnlySessionLoad` in `redisSessionStore`, included `BROADCAST_DRIVER` in `isRedisDriverRequested`, and replaced unbounded `SMEMBERS` with bounded `SSCAN` and batched Lua account pruning.
* Updated `redisDriverVersion` to `haskavel-driver-redis/0.2.1.0` on the `0.2.1.0` lockstep release train.

## 0.2.0.0 -- 2026-12-06

* Initial optional MIT release of `haskavel-driver-redis` (8 exposed modules) isolated in `cabal.project.drivers` (`+with-redis`, over BSD-3-Clause `hedis == 0.16.4`).
* Provides `redisCacheStore`, hash-backed `redisSessionStore` (`Clock` + `SessionConfig` parity, `WATCH`/`MULTI`/`EXEC` CAS `saveFlash`, lossless Lua `popFlash`, atomic rotation, and `ZSET` account-session index), atomic fixed-window Lua `redisRateLimiter`, dedicated `RedisPubSubConn` (`PSUBSCRIBE <prefix>bc:*`), `Haskavel.Driver.Redis.Broadcast` (`redisBroadcastTransport` / `acquireRedisBroadcastBroker`), strict `rediss://` TLS + `REDIS_CA_FILE` validation, single-shard startup guards, `/readyz` readiness probe, and `redis:status` / `redis:check` CLI commands.
* See the repository root changelog for the full cross-package release summary: https://github.com/georgebuilds/haskavel/blob/main/CHANGELOG.md
