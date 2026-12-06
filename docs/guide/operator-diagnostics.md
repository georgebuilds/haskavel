---
description: Production incident triage runbook for Haskavel applications using shipped CLI diagnostics, /healthz and /readyz probes, and correlated 7-field JSON logs.
---

# Operator diagnostics

This runbook documents how an on-call operator isolates and recovers from common production incidents using only Haskavel's shipped CLI commands, HTTP health probes, and structured JSON logs on `stderr`. It does not require attaching a debugger, reading framework internals, or editing database tables manually.

## Quick symptom-to-command triage matrix

| Symptom | First signal to check | Shipped diagnostic command or probe | Recovery action |
| --- | --- | --- | --- |
| Release image fails queries with missing table or column errors | SQL errors or deployment rollout logs | `haskavel migrate:status --json` and `haskavel migrate:check-drift --json` (exit `4` on drift) | Run `haskavel migrate`, then verify `migrate:check-drift --json` exits `0` |
| Background job stops processing or alerts on failures | Originating HTTP `X-Request-Id` and worker `stderr` JSON logs | Filter worker logs by `requestId` for `job.failed`, then run `haskavel queue:failed --json` | Fix the underlying dependency or config fault, run `haskavel queue:retry <job-id> --json`, then drain with `queue:work --once --json` |
| User reports HTTP `500` in production | Response headers `X-Error-Reference` (`err_<16-hex>`) and `X-Request-Id` | Filter app `stderr` JSON logs by `fields.errorReference` and `message == "http.request.unhandled_exception"` | Inspect scrubbed exception context, resolve root cause, and confirm zero leaked secrets |
| Load balancer or orchestrator marks pods unhealthy | `GET /healthz` and `GET /readyz` HTTP codes and JSON payloads | Compare `/healthz` (`200 ok`) against `/readyz` (`503 not_ready` vs. `503 draining`) | Distinguish PostgreSQL connectivity outages (`database: "unreachable"`) from normal rollout drains (`database: "skipped"`) |
| Clients report HTTP `429 Too Many Requests` during traffic bursts | Response `Retry-After` and `X-RateLimit-*` headers plus `stderr` logs | Run `haskavel route:list --json` and `haskavel schedule:list --json`; poll `/healthz` and `/readyz` | Verify probes stay `200`, inspect burst client keys in JSON logs, and confirm traffic resumes when the window expires |

## 1. Schema drift and unapplied migrations

When a new application container rolls out before its SQL migrations have been applied, queries fail or schema-check probes report missing tables or columns.

### Diagnose

Inspect pending migration history and run the live PostgreSQL catalog drift check:

```sh
haskavel migrate:status --json
haskavel migrate:check-drift --json
```

`migrate:check-drift --json` exits with code `4` whenever the live database schema diverges from the compiled Persistent entities, emitting structured `findings` with `kind`, `table`, and `detail` fields.

### Recover and verify

Apply pending migrations using the single-deployer advisory lock, then confirm zero pending migrations and zero drift findings:

```sh
haskavel migrate --json
haskavel migrate:status --json
haskavel migrate:check-drift --json
```

Expected healthy state: `migrate:status --json` reports `"pendingCount": 0`, and `migrate:check-drift --json` exits `0` with `"findings": []`.

## 2. Quarantined background jobs and replay

When a background job exhausts `max_attempts`, the worker quarantines the row in `job_queue` with `status = 'failed'` and logs a structured `job.failed` event carrying `requestId`, `traceId`, and `jobId`.

### Diagnose

Start from the originating HTTP `X-Request-Id` and filter worker JSON logs on `stderr` with `jq`:

```sh
jq -c --arg rid "$REQUEST_ID" \
  'select(.requestId == $rid and .message == "job.failed") | {timestamp, level, requestId, traceId, jobId, fields}' \
  worker.stderr.jsonl
```

List quarantined jobs and inspect structured `lastError` payloads directly from PostgreSQL:

```sh
haskavel queue:failed --json
```

### Recover and verify

After resolving the underlying fault (for example restoring a mail relay, storage endpoint, or downstream service), requeue the failed job by ID (or `--all`) and verify processing:

```sh
haskavel queue:retry <job-id> --json
haskavel queue:work --once --json
haskavel queue:failed --json
```

Expected healthy state: `queue:retry` reports `"retriedCount": 1`, `queue:work --once --json` reports `"succeeded": 1` and `"failed": 0`, and `queue:failed --json` returns `"failedJobs": []`.

## 3. Production HTTP `500` correlation and secret redaction

In `APP_ENV=production`, unhandled exceptions never render stack traces, SQL snippets, or environment secrets in HTTP responses. Instead, Haskavel emits a CSPRNG `X-Error-Reference` header (`err_<16-hex>`) alongside `X-Request-Id` and logs the matching `http.request.unhandled_exception` error record on `stderr` with configured secret values scrubbed to `<REDACTED>`.

### Diagnose

Capture `X-Error-Reference` and `X-Request-Id` from the failing response or edge proxy logs, then correlate the exact `stderr` JSON log entry:

```sh
jq -c --arg ref "$ERROR_REFERENCE" \
  'select(.message == "http.request.unhandled_exception" and .fields.errorReference == $ref)' \
  app.stderr.jsonl
```

Verify the matched entry contains all seven canonical JSON log keys (`timestamp`, `level`, `message`, `requestId`, `jobId`, `traceId`, `fields`) and that `SESSION_SECRET`, `DATABASE_URL`, and driver credentials never appear in either the HTTP body or `stderr`.

## 4. Database outage vs. graceful `SIGTERM` rollout drain

Haskavel separates process liveness (`/healthz`) from dependency readiness (`/readyz`) so orchestrators do not restart healthy pods during transient database blips and remove terminating pods from load balancers before closing connections.

### Decision tree

| `/healthz` | `/readyz` | `/readyz` JSON payload | Meaning and operator action |
| --- | --- | --- | --- |
| `200` | `200` | `{"status":"ready","checks":{"database":"ok","shutdown":"accepting"}}` | Pod is healthy and accepting traffic. |
| `200` | `503` | `{"status":"not_ready","checks":{"database":"unreachable","shutdown":"accepting"}}` | Process is alive, but PostgreSQL is unreachable or timed out (`OBS_READYZ_TIMEOUT_MS`). Check database health and network reachability; `/readyz` returns `200` automatically once connectivity recovers. |
| `200` | `503` | `{"status":"draining","checks":{"database":"skipped","shutdown":"draining"}}` | Pod received `SIGTERM` and is draining in-flight requests during `SHUTDOWN_READINESS_GRACE_MS` before exiting with code `0`. Do not treat this as a database outage. |
| Non-`200` or connection refused | Non-`200` or connection refused | N/A | Process is down or unresponsive; inspect container exit code and `stderr` logs. |

### Verify probe state

```sh
curl -i http://127.0.0.1:3000/healthz
curl -i http://127.0.0.1:3000/readyz
```

## 5. Shared PostgreSQL rate-limit bursts

When `RATE_LIMIT_DRIVER=postgres` is enabled, HTTP and API buckets are enforced atomically in `rate_limit_bucket` across all application replicas. Exceeding the configured window returns HTTP `429 Too Many Requests` with `Retry-After`, `X-RateLimit-Limit`, `X-RateLimit-Remaining`, and `X-RateLimit-Reset` headers.

Health probes (`/healthz` and `/readyz`) always bypass rate limiting so traffic spikes do not trigger false orchestrator restarts.

### Diagnose

Verify declared routes and scheduled maintenance tasks, then inspect throttled responses and JSON logs:

```sh
haskavel route:list --json
haskavel schedule:list --json
curl -i http://127.0.0.1:3000/healthz
curl -i http://127.0.0.1:3000/readyz
jq -c 'select(.fields.status == 429 or (.message | ascii_downcase | contains("rate_limit")))' app.stderr.jsonl
```

Confirm normal requests return `200` once the `Retry-After` window elapses, and run `haskavel cache:prune --json` or verify the scheduled maintenance task is pruning expired buckets.

## CLI exit code reference

| Exit code | Meaning |
| --- | --- |
| `0` | Command succeeded cleanly (`0` drift findings, `0` failed checks). |
| `1` | Unexpected runtime, database connection, or I/O error. |
| `2` | Invalid CLI usage, invalid environment configuration, or non-overwrite generator refusal. |
| `4` | Schema drift detected by `migrate:check-drift`. |

## Automated verification (`operator-diagnosis-drill.sh`)

All five incident workflows above are verified continuously against live PostgreSQL 16 by `scripts/operator-diagnosis-drill.sh`:

```sh
scripts/operator-diagnosis-drill.sh --json-summary /tmp/od-summary.json
scripts/operator-diagnosis-drill.sh --only OD-02
```

See [Beta readiness (v0.1)](/reference/beta-readiness) for measured drill results and [Observability and health probes](/guide/observability-and-health) for configuration keys.
