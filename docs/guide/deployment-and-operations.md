---
description: Build and run slim, non-root Haskavel production containers across web, worker, scheduler, and migrate roles with GHCRTS tuning, zero-downtime readiness drains, chaos drills, and RSS/GC profiling.
---

# Deployment and operations

Haskavel packages your compiled Haskell server (`application`), project CLI (`starter-cli`), Vite 8 production assets, and SQL migrations into one reproducible, non-root `debian:trixie-slim` container image. One image dispatches every runtime role (`web`, `worker`, `scheduler`, `migrate`, `cli`) over PostgreSQL 16 so web servers, background workers, schedulers, and migration jobs never drift in version or configuration.

## Multi-stage container build

`deploy/Dockerfile` uses three isolated stages so build toolchains never enter the production runtime layer:

1. **`frontend-builder` (`node:22-trixie-slim`):** installs `starter/` dependencies via `npm ci`, runs `npm run typecheck && npm run build`, and verifies `starter/public/build/manifest.json`.
2. **`haskell-builder` (`debian:trixie-slim`):** installs exact GHC `9.12.5` and Cabal `3.18.2.0` via GHCup (without Stack or HLS), compiles `exe:application` and `exe:starter-cli` with `-Werror` against the frozen dependency plan, audits `dist-newstyle/cache/plan.json` via `scripts/audit-plan.py`, and strips both executables with `strip --strip-unneeded`.
3. **`runtime` (`debian:trixie-slim`):** installs only the verified runtime shared libraries, creates system user `app` (UID `10001`, GID `10001`), copies the stripped binaries, `/app/public/build/`, `/app/database/migrations/`, and `/app/deploy/entrypoint.sh`, checks `ldd` closure, and drops to `USER 10001:10001`.

### Building default and optional driver images

The default build (`ENABLE_DRIVERS=false`) compiles strictly from `cabal.project` and `cabal.project.freeze`, so cloud SDKs and SMTP libraries do not enter the image:

```bash
# Default MIT runtime image (local storage + log mail)
DOCKER_BUILDKIT=1 docker build -f deploy/Dockerfile -t haskavel:default .

# Optional production drivers image (haskavel-driver-s3 + haskavel-driver-smtp)
DOCKER_BUILDKIT=1 docker build -f deploy/Dockerfile --build-arg ENABLE_DRIVERS=true -t haskavel:drivers .
```

The default and drivers freezes pin identical versions for all shared dependencies. The Dockerfile installs dependency layers separately from application source so BuildKit can reuse them across source edits.

If you attempt to boot `haskavel:default` with `STORAGE_DRIVER=s3` or `MAIL_DRIVER=smtp`, startup fails fast with exit code `2` before binding a socket.

### Runtime shared-library closure and security posture

The final runtime stage installs only the native libraries required by the compiled binaries and health probe:

- `libpq5` (PostgreSQL client library)
- `libssl3t64` and `ca-certificates` (TLS and system trust store)
- `zlib1g`, `libgmp10`, `libffi8`, and `libnuma1` (GHC runtime and compression)
- `curl` (Docker `HEALTHCHECK` against `/healthz`)

The builder retries transient GHCup download failures and verifies the pinned installer checksum.

The runtime image does not contain `ghc`, `cabal`, `gcc`, `node`, `npm`, or Haskell source files. During the build, the runtime stage verifies that `ldd /app/bin/application` and `ldd /app/bin/starter-cli` report zero `not found` libraries, marks binaries and `entrypoint.sh` read-only (`0555`), and grants write access only to `/app/storage`.

## PostgreSQL compatibility and volume rehearsal

The PostgreSQL CI matrix runs the migration, queue lease, scheduler, and workflow tests on versions 16 and 19. The supplied Compose stack uses PostgreSQL 16. A PostgreSQL major upgrade requires a separate volume and a verified restore or `pg_upgrade` before any cutover.

To rehearse backup and restore against fresh local Docker volumes, run:

```sh
cabal build exe:starter-cli
bash scripts/rehearse-postgres-upgrade.sh
```

The rehearsal uses the PostgreSQL 16 volume at `/var/lib/postgresql/data` and the PostgreSQL 19 volume at `/var/lib/postgresql`. It checks that 19 rejects the old volume, restores an account, session, and expired job lease, rejects a damaged archive and a conflicting schema, and then confirms both clusters can restart against their own data. It removes the disposable volumes on exit.

## Role dispatch via `deploy/entrypoint.sh`

`deploy/entrypoint.sh` dispatches container roles using POSIX `exec` so the compiled Haskell process runs directly as PID 1 and receives `SIGTERM` and `SIGINT` immediately without shell signal swallowing:

| Role argument | Executed command | Typical restart policy |
| --- | --- | --- |
| `web` (default) | `/app/bin/application "$@"` | `unless-stopped` / Deployment |
| `worker` | `/app/bin/starter-cli queue:work "$@"` | `unless-stopped` / Deployment |
| `scheduler` | `/app/bin/starter-cli schedule:work "$@"` | `unless-stopped` / Deployment |
| `migrate` | `/app/bin/starter-cli migrate "$@"` | `no` / one-shot Job |
| `cli` | `/app/bin/starter-cli "$@"` | one-shot admin command |

Passing an unrecognized role prints an error to `stderr` and exits with code `2`.

## Production Compose topology

`deploy/docker-compose.yml` wires a production-shaped PostgreSQL 16 topology from a single image, documented alongside `deploy/.env.docker.example`:

- `postgres`: `postgres:16-alpine` (`haskavel_prod`) with a `pg_isready` health check.
- `migrate`: one-shot init container (`["migrate"]`, `restart: "no"`) that runs after `postgres` is healthy and exits `0` before application services start.
- `web`: HTTP server (`["web"]`) waiting on `migrate` completion (`service_completed_successfully`), with `stop_grace_period: 25s` and `SHUTDOWN_READINESS_GRACE_MS=1500`.
- `worker`: background queue worker (`["worker", "--queue", "default,mail", "--concurrency", "4"]`) with `QUEUE_WORKERS_ENABLED=true` and `stop_grace_period: 30s`.
- `scheduler`: distributed cron scheduler (`["scheduler", "--tick-seconds", "15"]`) with `SCHEDULER_DISTRIBUTED_LOCKS=true` and `stop_grace_period: 20s`.
- `minio` and `mailpit` (under `profiles: ["drivers"]`): local S3 and SMTP targets for verifying `haskavel:drivers`.

```bash
cp deploy/.env.docker.example deploy/.env.docker
# Edit deploy/.env.docker and replace SESSION_SECRET and POSTGRES_PASSWORD
docker compose --env-file deploy/.env.docker -f deploy/docker-compose.yml up -d
```

Production startup fails fast with exit code `2` before binding a port if placeholder secrets, accidental SQLite defaults without opt-in, `MAIL_DRIVER=capture`, `OBS_EXPOSE_DEBUG_ERRORS=true`, or process-local cache/rate-limit memory stores are left enabled.

## Zero-downtime rollout and health probes

Migrations never execute automatically inside the `web` server boot path. Follow this rollout order in Kubernetes, Nomad, ECS, or Docker Compose:

1. **Run `migrate` as a one-shot step.** Concurrent deployers serialize automatically on PostgreSQL advisory lock `1819436652`. Failed transactional migrations roll back cleanly without leaving partial DDL. Run `cli migrate:check-drift --json` when you want an explicit schema verification gate.
2. **Start new `web` replicas and wait for `GET /readyz` (`200`).** Shift load-balancer traffic only after `/readyz` reports `{"status":"ready","checks":{"shutdown":"accepting","database":"ok"}}`.
3. **Send `SIGTERM` to old `web` replicas.** With `SHUTDOWN_READINESS_GRACE_MS=1500` (or higher to match your load balancer's readiness probe interval), `installShutdownHandlersWithDrainGrace` immediately marks the process as draining:
   - `GET /readyz` flips to `503` with `{"status":"draining","checks":{"shutdown":"draining","database":"skipped"}}` and `Cache-Control: no-store`.
   - `GET /healthz` continues returning `200` so the orchestrator does not hard-kill the pod mid-drain.
   - New non-health requests receive `503`, while already in-flight HTTP requests finish cleanly.
   - Once the grace window elapses, Warp closes the listening socket, finishes draining active requests up to `SHUTDOWN_TIMEOUT_SECONDS`, runs LIFO `ResourceScope` cleanups, and exits `0`.
4. **Roll `worker` and `scheduler` replicas with `SIGTERM`.** Workers stop claiming new jobs, finish active jobs within `QUEUE_DRAIN_TIMEOUT_SECONDS`, and exit `0`. Schedulers finish any active tick, release advisory locks `1819436653` and `1819436654`, and exit `0`.

### `/healthz` vs. `/readyz` probe configuration

| Probe | Endpoint | Touches DB? | Behavior during `SIGTERM` drain | Recommended orchestrator role |
| --- | --- | --- | --- | --- |
| Liveness | `GET /healthz` | No | Returns `200` (`Cache-Control: no-store`) | Container `HEALTHCHECK` / Kubernetes `livenessProbe` |
| Readiness | `GET /readyz` | Bounded `SELECT 1` (`OBS_READINESS_TIMEOUT_MS`) | Immediately flips to `503 draining` without querying DB | Load balancer health check / Kubernetes `readinessProbe` |

Both probes bypass `withRateLimitMiddleware` and `trackInFlightMiddlewareWithBypass` so probe traffic never triggers HTTP `429` throttling and never stalls shutdown drain.

## GHC RTS tuning (`GHCRTS`)

`exe:application` compiles with `-threaded -rtsopts "-with-rtsopts=-N -T"`, allowing runtime tuning through the `GHCRTS` environment variable without recompiling. The container image sets:

```sh
GHCRTS="-N -T -Iw60 -A32m"
```

- `-N`: enables threaded runtime capabilities. GHC sizes bare `-N` from `sched_getaffinity` (host CPU count) rather than Linux cgroup v2 `cpu.max`. On high-core hosts where containers run with a CPU quota (such as 2 vCPUs), set `-N<vcpus>` explicitly (for example `GHCRTS="-N2 -T -Iw60 -A32m"`) so per-capability nurseries stay proportional to the container's CPU and memory budget.
- `-T`: enables lightweight RTS GC statistics collection (`GHC.Stats`).
- `-Iw60`: triggers an idle major GC after 60 seconds of inactivity so quiet containers return unused heap memory.
- `-A32m`: sets a 32 MiB allocation nursery per capability to keep allocation throughput high while bounding resident memory.

When profiling a container under load, append `-s` (`GHCRTS="-N2 -T -Iw60 -A32m -s"`) so GHC prints GC productivity, collection counts, and maximum live residency to `stderr` on clean `SIGTERM` exit.

## Automated chaos drills and RSS/GC profiling

The repository ships both fast PostgreSQL 16 Hspec drills (`starter/test/Feature/OperationalChaosSpec.hs`) and a full containerized chaos harness (`scripts/stage3-chaos-drills.sh`) paired with a stdlib-only load and memory profiler (`scripts/profile-rss-gc.py`):

```bash
# Run the full containerized suite (image hardening, Compose smoke, and CH-01..CH-09)
scripts/stage3-chaos-drills.sh

# Run a single drill or subset against local images
scripts/stage3-chaos-drills.sh --only CH-06
scripts/stage3-chaos-drills.sh --only CH-08,CH-09

# Run the RSS and GHC RTS GC profiler directly against a running production stack
python3 scripts/profile-rss-gc.py \
  --url http://127.0.0.1:3000 \
  --requests 2000 \
  --concurrency 16 \
  --jobs 200 \
  --container my-web-container \
  --postgres-container my-postgres-container
```

The nine operational drills verify:

- **`CH-01`**: Concurrent `migrate` containers serialize on lock `1819436652`; a failing transactional migration rolls back cleanly with zero partial DDL and zero schema drift after recovery.
- **`CH-02`**: 24 jobs across competing workers survive a mid-job `SIGKILL` of Worker A, expired-lease takeover by Worker B, and stale-worker fencing with zero lost jobs.
- **`CH-03`**: A poison job exhausts `max_attempts`, quarantines to `status = 'failed'` without starving siblings, appears in `queue:failed --json`, and completes after `queue:retry <id>`.
- **`CH-04`**: Competing scheduler instances serialize tick leadership (`1819436653`), skip overlapping `SkipIfRunning` executions (`1819436654`), and take over after expired-lease crashes.
- **`CH-05`**: Two independent `web` containers enforce one exact shared PostgreSQL 16 rate-limit ceiling (`429` + `Retry-After`) while keeping `/healthz` and `/readyz` exempt.
- **`CH-06`**: `SIGTERM` flips `/readyz` to `503 draining` within `500 ms` while `/healthz` stays `200`, draining an active in-flight HTTP request and active worker job with exit code `0`.
- **`CH-07`**: `X-Request-Id` and W3C `traceparent` correlate HTTP logs, `job_queue.correlation_id`, and worker JSON logs (`jobId`), while production `500` responses redact internals behind `X-Error-Reference`.
- **`CH-08`**: `haskavel:drivers` passes `storage:s3-check`, `mail:smtp-check`, MinIO streaming attachment round-trips, and queued Mailpit delivery with `X-Idempotency-Key`, while `haskavel:default` rejects `STORAGE_DRIVER=s3` and `MAIL_DRIVER=smtp` with exit code `2`.
- **`CH-09`**: 2,000 mixed HTTP requests across 16 concurrent clients plus 200+ background jobs complete with zero `5xx` errors, peak RSS at or below `256 MiB`, bounded post-cooldown residency (`<= warmup * 1.25 + 16 MiB`), and GHC RTS GC productivity at or above `80%`.

## Diagnosing production failures

When an unhandled exception occurs in `APP_ENV=production`, `withRequestObservabilityMiddleware` returns a redacted HTTP `500` response carrying both `X-Error-Reference: err_<16-hex>` and `X-Request-Id` without leaking SQL text, file paths, or secrets.

To trace an incident end to end across `web` and `worker` container logs:

1. Grab the `X-Error-Reference` (for `500` errors) or `X-Request-Id` from the user report or edge proxy log.
2. Filter structured `stderr` JSON logs by `fields.errorReference` or `requestId` to locate `http.request.unhandled_exception` or `http.request.completed` along with its `traceId`.
3. Follow the same `requestId` and `traceId` into `job_queue.correlation_id` and `worker` JSON logs (`job.claimed`, `job.retried`, `job.failed`, `job.completed`) carrying `jobId`.
4. Inspect quarantined background work with `docker compose exec worker /app/deploy/entrypoint.sh cli queue:failed --json` and replay fixed jobs with `queue:retry <job-id> --json`.

## Related pages

- [Observability and health probes](/guide/observability-and-health) covers JSON log fields, W3C `traceparent`, `Tracer`/`MetricsSink`, and `/healthz` + `/readyz`.
- [Queues and background jobs](/guide/queues-and-jobs) explains `SKIP LOCKED` leases, heartbeats, and `queue:*` commands.
- [Production drivers (S3 and SMTP)](/guide/production-drivers) details `haskavel-driver-s3` and `haskavel-driver-smtp` configuration.
- [Environment variables](/reference/configuration) lists every configuration key and production safety guard.
