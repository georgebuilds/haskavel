---
description: Every environment variable Haskavel and the starter read, with types, defaults per mode, validation rules, redaction, production safety checks, and which keys feed the ConfigFingerprint that triggers dev rebuilds.
---

# Environment variables

This page lists every environment variable read by `haskavel-core`, the starter application, the `haskavel` CLI, the test fixtures, and the optional S3 and SMTP production drivers. For how loading and validation work, read [Configuration and lifecycle](/guide/configuration-and-lifecycle).

## Precedence

`Haskavel.Config.loadConfigSource` merges three sources, highest first:

1. **The live process environment.** A key set to an empty string is present-but-empty. It does not fall back to `.env`, and required validators reject it.
2. **A `.env` file.** By default `.env` in the working directory, ignored if missing. Set `HASKAVEL_ENV_FILE` to use another path. An explicit path that is missing, unreadable, not UTF-8, or malformed fails startup with `DotEnvParseError`.
3. **Typed defaults.** Only for non-secret settings, and some defaults change with `APP_ENV`.

Every error is reported together, with the key, the source (`process env`, `.env:PATH`, or `default`), the expected format, and a `[redacted]` marker where the value is secret.

## Core keys (`CoreConfig`)

| Key | Type | `development` default | `test` default | `production` default | Rule |
| --- | --- | --- | --- | --- | --- |
| `APP_ENV` | mode | `development` | | | `development`, `test`, or `production`, case-insensitive |
| `APP_NAME` | text | `Haskavel` | same | same | Non-blank text |
| `APP_BASE_URL` (alias `APP_URL`) | URL | `http://127.0.0.1:3000` | same | **required** | Must start with `http://` or `https://` and must not end with `/`. Production requires `https://` |
| `APP_ALLOW_INSECURE_BASE_URL` | boolean | `false` | same | same | Allows an `http://` base URL in production |
| `HTTP_HOST` | text | `127.0.0.1` | same | `0.0.0.0` | Non-blank bind address |
| `PORT` | integer | `3000` | same | same | `1` to `65535` |
| `HTTP_REQUEST_TIMEOUT_SECONDS` | seconds | `30` | same | same | Greater than `0` |
| `HTTP_MAX_BODY_BYTES` | bytes | `1048576` | same | same | At least `1024` |
| `SHUTDOWN_TIMEOUT_SECONDS` | seconds | `15` | same | same | Greater than `0` |
| `TRUST_PROXY_HEADERS` | boolean | `false` | same | same | When true, trusted peers may supply `X-Forwarded-For` and `X-Forwarded-Proto`. Production requires non-empty `TRUSTED_PROXY_CIDRS` |
| `TRUSTED_PROXY_CIDRS` | CIDR list | empty | same | empty (required if `TRUST_PROXY_HEADERS=true`) | Comma-separated IPv4 (`a.b.c.d/0..32`) and IPv6 (`addr/0..128`) CIDRs; malformed entries fail with `InvalidEnvValue` |
| `DB_CONNECTION` | dialect | `sqlite` (or inferred from `DATABASE_URL`) | same | `postgres` (or explicit `sqlite` with opt-in) | `sqlite` or `postgres`; inferred from `DATABASE_URL` when unset |
| `DB_DATABASE` | path | `database/database.sqlite` | `:memory:` | **required** (when `DB_CONNECTION=sqlite`) | SQLite file path (or `:memory:` outside production) used when `DATABASE_URL` is unset |
| `DATABASE_URL` | secret URL | local `sqlite:` or `haskavel_dev` URL | same | **required** | PostgreSQL URI/libpq string or `sqlite:<path>` URL. Production rejects the development placeholder and `:memory:` |
| `DB_SQLITE_BUSY_TIMEOUT_MS` | milliseconds | `5000` | same | same | `100` to `60000`; applied via `PRAGMA busy_timeout` on SQLite connections |
| `ALLOW_SQLITE_PRODUCTION` | boolean | `false` | same | `false` | Must be `true` to permit single-node SQLite in `APP_ENV=production` |
| `QUEUE_WORKERS_ENABLED` | boolean | `false` | same | `false` | Refused with `UnsafeProductionDefault` when `true` on SQLite (requires PostgreSQL 16) |
| `QUEUE_NAMES` | CSV list | `default,mail` | same | same | Comma-separated queue names matching `^[a-z0-9_.:-]+$` (max 64 chars each); must list at least one queue |
| `QUEUE_WORKER_CONCURRENCY` | integer | `4` | same | same | `1` to `64`; `BoundedRunner` concurrent job slot cap |
| `QUEUE_POLL_INTERVAL_MS` | milliseconds | `500` | same | same | `50` to `60000`; idle poll sleep (interrupted immediately on shutdown) |
| `QUEUE_LEASE_SECONDS` | seconds | `60` | same | same | At least `5`; must be strictly greater than `QUEUE_HEARTBEAT_SECONDS` |
| `QUEUE_HEARTBEAT_SECONDS` | seconds | `20` | same | same | At least `1`; must be strictly less than `QUEUE_LEASE_SECONDS` (`InvalidEnvValue` otherwise) |
| `QUEUE_DEFAULT_MAX_ATTEMPTS` | integer | `5` | same | same | `1` to `50` |
| `QUEUE_DEFAULT_TIMEOUT_SECONDS` | seconds | `60` | same | same | At least `1`; default per-job deadline enforced via `raceWithDeadline` |
| `QUEUE_BACKOFF_BASE_SECONDS` | seconds | `2` | same | same | At least `1` |
| `QUEUE_BACKOFF_MAX_SECONDS` | seconds | `300` | same | same | At least `QUEUE_BACKOFF_BASE_SECONDS` (`InvalidEnvValue` when smaller than base) |
| `QUEUE_DRAIN_TIMEOUT_SECONDS` | seconds | `25` | same | same | At least `1`; graceful drain budget after `SIGTERM`/`SIGINT` |
| `SCHEDULER_DISTRIBUTED_LOCKS` | boolean | `false` | `false` | `true` (PG) / `false` (SQLite) | Refused with `UnsafeProductionDefault` when `true` on SQLite (requires PostgreSQL 16) |
| `SCHEDULER_TICK_SECONDS` | seconds | `15` | same | same | `1` to `3600`; interval between `schedule:work` ticks |
| `SCHEDULER_LEASE_SECONDS` | seconds | `120` | same | same | `5` to `86400`; default task lease duration before stale-lease takeover |
| `CACHE_DRIVER` | driver | `memory` | `memory` | `postgres` | `memory` or `postgres`; `memory` is refused in `production` with `UnsafeProductionDefault` unless `ALLOW_LOCAL_STATE_IN_PRODUCTION=true` |
| `CACHE_DEFAULT_TTL_SECONDS` | seconds | `300` | same | same | At least `1`; default TTL for cache entries |
| `RATE_LIMIT_DRIVER` | driver | `memory` | `memory` | `postgres` | `memory` or `postgres`; `memory` is refused in `production` with `UnsafeProductionDefault` unless `ALLOW_LOCAL_STATE_IN_PRODUCTION=true` |
| `RATE_LIMIT_API_MAX_REQUESTS` | integer | `60` | same | same | `1` to `100000`; max requests per window for `/api/*` routes |
| `RATE_LIMIT_API_WINDOW_SECONDS` | seconds | `60` | same | same | `1` to `86400`; fixed window duration for `/api/*` routes |
| `RATE_LIMIT_WEB_MAX_REQUESTS` | integer | `120` | same | same | `1` to `100000`; max requests per window for browser routes |
| `RATE_LIMIT_WEB_WINDOW_SECONDS` | seconds | `60` | same | same | `1` to `86400`; fixed window duration for browser routes |
| `ALLOW_LOCAL_STATE_IN_PRODUCTION` | boolean | `false` | same | `false` | Explicit single-instance opt-in allowing `CACHE_DRIVER=memory` or `RATE_LIMIT_DRIVER=memory` in `production` (emits `LogWarn` on boot) |
| `OBS_SERVICE_NAME` | text | slug of `APP_NAME` | same | same | Non-blank ASCII `[a-z0-9._-]`, max 64 chars; control characters fail with `InvalidEnvValue` |
| `OBS_REQUEST_LOGS` | boolean | `true` | same | same | Controls `http.request.completed` access log emission in `withRequestObservabilityMiddleware` |
| `OBS_TRACING_ENABLED` | boolean | `true` | same | same | Gates `structuredLogTracer` span emission and `traceparent` response echoing |
| `OBS_READINESS_TIMEOUT_MS` | milliseconds | `1500` | same | same | `100` to `30000` ms; bounds `SELECT 1` inside `GET /readyz` |
| `OBS_EXPOSE_DEBUG_ERRORS` | boolean | `true` | `true` | `false` | Refused with `UnsafeProductionDefault` when `true` in `production` |
| `SESSION_SECRET` | secret bytes | built-in development key | same | **required** | At least 32 UTF-8 bytes. Production rejects known placeholder values |
| `SESSION_DRIVER` | driver | `postgres` | `memory` | `postgres` | `postgres` (SQL-backed for PostgreSQL and SQLite) or `memory`; `memory` is refused in production |
| `SESSION_IDLE_MINUTES` | minutes | `120` | same | same | `1` to `525600` |
| `SESSION_ABSOLUTE_HOURS` | hours | `168` | same | same | `1` to `8760`; must be `>= SESSION_IDLE_MINUTES` |
| `SESSION_TOUCH_INTERVAL_SECONDS` | seconds | `60` | same | same | Greater than `0`; minimum interval between `last_activity_at` updates |
| `AUTH_ARGON2_MEMORY_KIB` | KiB | `19456` | `1024` | `19456` | Production requires `>= 19456` |
| `AUTH_ARGON2_ITERATIONS` | integer | `2` | `1` | `2` | Production requires `>= 2` |
| `AUTH_ARGON2_PARALLELISM` | integer | `1` | same | same | `1` to `4` |
| `AUTH_HASH_CONCURRENCY` | integer | `2` | same | same | `1` to `16`; `BoundedRunner` concurrency cap for Argon2id work |
| `AUTH_LOGIN_MAX_ATTEMPTS` | integer | `5` | same | same | `1` to `100`; failed logins per email and client IP before HTTP `429` |
| `AUTH_LOGIN_IP_MAX_ATTEMPTS` | integer | `25` | same | same | `1` to `500`; failed logins per client IP across all emails |
| `AUTH_LOGIN_WINDOW_SECONDS` | seconds | `900` | same | same | At least `10`; sliding throttle window |
| `AUTH_VERIFY_TOKEN_TTL_MINUTES` | minutes | `60` | same | same | `5` to `1440`; email verification token lifetime |
| `AUTH_RESET_TOKEN_TTL_MINUTES` | minutes | `60` | same | same | `5` to `1440`; password reset token lifetime |
| `ASSET_VERSION` | text | `dev` | same | `v1` | Non-blank; sent as the Inertia asset version |
| `DB_POOL_MAX_CONNECTIONS` (alias `DB_POOL_MAX`) | integer | `4` | `2` | `10` | `1` to `200` |
| `DB_POOL_IDLE_SECONDS` | seconds | `30` | `30` | `60` | At least `1` |
| `DB_POOL_STRIPES` | integer | unset | unset | unset | Optional, `1` to `64` |
| `LOG_LEVEL` | level | `debug` | `warn` | `info` | `debug`, `info`, `warn`, or `error` |
| `MAIL_DRIVER` | driver | `capture` | `log` | `log` | `log`, `capture`, or `smtp`; `capture` is refused in production with `UnsafeProductionDefault`; `smtp` decodes to `MailExternal "smtp"` and requires a binary built with `cabal.project.drivers` (`+with-smtp`) |
| `MAIL_FROM_ADDRESS` | email | `noreply@example.test` | same | **required** | Valid `local@domain.tld` without CRLF/NUL; production refuses missing or placeholder `noreply@example.test` |
| `MAIL_FROM_NAME` | text | `APP_NAME` | same | same | Non-blank text without CRLF/NUL; defaults to `APP_NAME` |
| `MAIL_CAPTURE_DIR` | path | `storage/mail-capture` | same | same | Path without NUL bytes or `..` traversal segments |

Booleans accept `true`, `false`, `1`, `0`, `yes`, and `no`. Text keys with a default reject a present-but-blank value instead of silently using the default.

::: warning The starter's .env.example is for development only
`starter/.env.example` sets a 64-character hexadecimal `SESSION_SECRET` that is on the production placeholder list. It works in `development` and `test`, and production startup rejects it on purpose. Generate a fresh secret for every deployed environment, for example with `openssl rand -hex 32`.
:::

## Production safety rules

When `APP_ENV=production`, `decodeCoreConfig` refuses to boot with values that are only safe on a laptop. Each refusal is an `UnsafeProductionDefault` error:

| Key | Refused when |
| --- | --- |
| `APP_BASE_URL` | Missing, or not `https://` while `APP_ALLOW_INSECURE_BASE_URL` is not `true` |
| `DATABASE_URL` / `DB_DATABASE` | Missing, equal to the development placeholder `postgresql://postgres:postgres@127.0.0.1:5432/haskavel_dev`, or `:memory:` SQLite |
| `ALLOW_SQLITE_PRODUCTION` | Not `true` when booting `APP_ENV=production` on SQLite |
| `QUEUE_WORKERS_ENABLED` / `SCHEDULER_DISTRIBUTED_LOCKS` | Set to `true` while using SQLite (requires PostgreSQL 16) |
| `CACHE_DRIVER` / `RATE_LIMIT_DRIVER` | Set to `memory` in production while `ALLOW_LOCAL_STATE_IN_PRODUCTION` is not `true` |
| `OBS_EXPOSE_DEBUG_ERRORS` | Set to `true` in production |
| `SESSION_SECRET` | Missing, or equal to a known placeholder such as the built-in development key, the starter's example value, `changeme`, or `secret` |
| `SESSION_DRIVER` | Set to `memory` in production |
| `AUTH_ARGON2_MEMORY_KIB` / `AUTH_ARGON2_ITERATIONS` | Below production floor (`19456` KiB / `2` iterations) |
| `TRUSTED_PROXY_CIDRS` | Empty when `TRUST_PROXY_HEADERS=true` |
| `MAIL_DRIVER` | Set to `capture` in production |
| `MAIL_FROM_ADDRESS` | Missing, or equal to the placeholder `noreply@example.test` |
| `S3_ENDPOINT` / `S3_USE_SSL` | `http://` or `S3_USE_SSL=false` when `STORAGE_DRIVER=s3` unless `S3_ALLOW_INSECURE_HTTP=true` |
| `SMTP_TLS_MODE` / `SMTP_DEFAULT_FROM` | `SMTP_TLS_MODE=plain` or placeholder `noreply@example.test` when `MAIL_DRIVER=smtp` |

The process prints every error to `stderr` and exits `2` before opening a socket or a database pool.

## Redaction

| Key | How it is protected |
| --- | --- |
| `SESSION_SECRET` | Stored as `Secret ByteString`. `Show` prints `<REDACTED>`, `ToJSON` is a compile error, comparison is constant time, and errors are marked `[redacted]` |
| `DATABASE_URL` | Stored as `DatabaseUrl`. The startup summary shows it through `redactDatabaseUrl`, which masks the password in both URI and `password=...` forms |
| `S3_ACCESS_KEY_ID`, `S3_SECRET_ACCESS_KEY` | Wrapped in `Secret Text` by `haskavel-driver-s3`; redacted in `Show`, logs, and `storage:s3-status` |
| `SMTP_PASSWORD` | Wrapped in `Maybe (Secret Text)` by `haskavel-driver-smtp`; redacted in `Show`, `SmtpDeliveryError`, logs, and `mail:smtp-status` |
| `ObjectKey` (storage keys) | Opaque key type whose `ToJSON` and `HasContract` instances fail compilation; starter responses expose only public `downloadUrl` links |

`renderRedactedSummary` prints a startup banner with the mode, name, base URL, listen address, limits, redacted database URL, `sessionSecret: <REDACTED>`, pool size, and log level.

## ConfigFingerprint inputs

`computeConfigFingerprint` hashes resource-affecting fields with SHA-256 and encodes the digest as Base16. During `haskavel dev`, a changed fingerprint triggers a drained rebuild that closes and reopens the pool.

| Included in the fingerprint | Not included |
| --- | --- |
| `APP_ENV`, `APP_BASE_URL`, `HTTP_HOST`, `PORT`, `HTTP_REQUEST_TIMEOUT_SECONDS`, `HTTP_MAX_BODY_BYTES`, `SHUTDOWN_TIMEOUT_SECONDS`, `TRUST_PROXY_HEADERS`, `TRUSTED_PROXY_CIDRS`, `DB_CONNECTION` (`dbDialect`), `DATABASE_URL` / `DB_DATABASE`, `DB_SQLITE_BUSY_TIMEOUT_MS`, `SESSION_SECRET`, `ASSET_VERSION`, `DB_POOL_MAX_CONNECTIONS`, `DB_POOL_IDLE_SECONDS`, `DB_POOL_STRIPES`, `SESSION_*` and `AUTH_*` (`auth`), `MAIL_DRIVER`, `MAIL_FROM_ADDRESS`, `MAIL_FROM_NAME`, `MAIL_CAPTURE_DIR`, all `QUEUE_*` (`queue`), all `SCHEDULER_*` (`schedule`), `CACHE_*` (`cache`), `RATE_LIMIT_*` (`rateLimit`), `ALLOW_LOCAL_STATE_IN_PRODUCTION`, and all `OBS_*` (`observability`) | `APP_NAME`, `LOG_LEVEL`, and application keys such as `POSTS_PER_PAGE` |

Changing a key in the right-hand column takes effect on the next compatible reload without rebuilding the pool.

## Starter application keys

`starter/app/Config.hs` decodes these alongside `CoreConfig` in the same applicative pass:

| Key | Type | Default | Rule |
| --- | --- | --- | --- |
| `SUPPORT_EMAIL` | text | `support@example.test` | Non-blank text |
| `POSTS_PER_PAGE` | integer | `20` | Positive integer |
| `STORAGE_DRIVER` | driver | `local` | `local` or `s3`; `s3` fails fast with `ExtensionConfigError` on a default binary without `+with-s3` |
| `STORAGE_LOCAL_ROOT` | path | `storage/app` | Non-blank filesystem path without NUL bytes |
| `UPLOAD_MAX_FILE_BYTES` | bytes | `5242880` (`5 MiB`) | Positive 64-bit integer (`> 0`) |
| `UPLOAD_MAX_REQUEST_BYTES` | bytes | `10485760` (`10 MiB`) | Positive 64-bit integer `>= UPLOAD_MAX_FILE_BYTES` |
| `VITE_MANIFEST_PATH` | path | `public/build/manifest.json` | Non-blank path to the Vite production manifest |
| `VITE_BUILD_DIR` | path | `public/build` | Non-blank directory served by `viteStaticAssetsMount` at `/build` |
| `SHUTDOWN_READINESS_GRACE_MS` | milliseconds | `0` (`1500` in Compose) | Non-negative integer (`>= 0`); keeps `/healthz=200` and `/readyz=503 draining` after `SIGTERM` before closing the Warp listen socket |

## Container runtime defaults

`deploy/Dockerfile` bakes production-safe runtime environment defaults into the slim image (all overridable per deployment):

| Key | Container default | Purpose |
| --- | --- | --- |
| `APP_ENV` | `production` | Enables strict production config guards and 500 redaction |
| `HTTP_HOST` / `PORT` | `0.0.0.0` / `3000` | Binds the container listener on port `3000` |
| `VITE_MANIFEST_PATH` / `VITE_BUILD_DIR` | `/app/public/build/manifest.json` / `/app/public/build` | Serves compiled Vite 6 assets bundled from the frontend builder stage |
| `STORAGE_LOCAL_ROOT` | `/app/storage/app` | Writable non-root local storage root owned by UID `10001` |
| `GHCRTS` | `-N -T -Iw60 -A32m` | Container-aware capabilities, RTS stats, 60 s idle GC, and 32 MiB nursery |

## Dev server keys

`haskavel dev` reads these from the live environment first, then from the project's `.env`. Command-line flags override both.

| Key | Flag | Default | Purpose |
| --- | --- | --- | --- |
| `PORT` | `--port` | `3000` | Outer HTTP gate port |
| `DEV_ON_COMPILE_ERROR` | `--on-error` | `pause` | `pause` returns `503` with a diagnostic, `serve-stale` keeps serving the last good generation with a banner |
| `VITE_DEV_SERVER_URL` | `--vite-url` | `http://127.0.0.1:5173` | Vite 6 HMR origin supervised by `haskavel dev` in its own POSIX process group (use `--no-vite` to disable) |
| `DEV_RUNTIME_TEMPLATES` | | off | `1` lets Hamlet edits advance the generation without recompiling, in development only |

## CLI and test keys

| Key | Read by | Purpose |
| --- | --- | --- |
| `HASKAVEL_PROJECT_DIR` | `haskavel` | Start project discovery from this directory instead of the current one. `--project DIR` takes precedence |
| `HASKAVEL_ENV_FILE` | `Haskavel.Config` | Use an explicit `.env` path |
| `TEST_DATABASE_URL` | `defaultTestDbConfig` | Admin URL for PostgreSQL test fixtures. Falls back to `DATABASE_URL`, then `postgresql://postgres:postgres@127.0.0.1:5432/haskavel_test` |

## Optional starter Inertia SSR keys

Validated at startup by `InertiaSsrClient.parseInertiaSsrConfigForMode` when `INERTIA_SSR_ENABLED=true` (disabled by default; `haskavel-inertia` itself stays transport-free with zero HTTP/TLS/JS dependencies):

| Key | Default | Rule |
| --- | --- | --- |
| `INERTIA_SSR_ENABLED` | `false` | Boolean opt-in enabling the loopback/Unix-socket SSR client on initial non-`HEAD` HTML document responses |
| `INERTIA_SSR_URL` | `http://127.0.0.1:13714/render` | Must start with `http://` or `unix://` without userinfo (`@`), whitespace, or control characters; `Production` refuses non-loopback HTTP endpoints unless `INERTIA_SSR_ALLOW_REMOTE=true` |
| `INERTIA_SSR_TIMEOUT_MS` | `500` | Positive integer strictly less than `SERVER_REQUEST_TIMEOUT * 1000` milliseconds |
| `INERTIA_SSR_ALLOW_REMOTE` | `false` | Explicit opt-in permitting non-loopback `INERTIA_SSR_URL` endpoints in `Production` |
| `INERTIA_SSR_FAILURE_THRESHOLD` | `3` | Positive integer consecutive SSR failures before the fail-open circuit breaker opens |
| `INERTIA_SSR_COOLDOWN_MS` | `30000` | Positive integer cooldown window in milliseconds while the circuit breaker stays open (zero SSR daemon calls, automatic CSR fallback) |

## Optional S3 driver keys

Validated conditionally by `s3Extension` only when `STORAGE_DRIVER=s3` on a binary built with `cabal.project.drivers` (`+with-s3`):

| Key | Default | Rule |
| --- | --- | --- |
| `S3_ENDPOINT` | **required** | Must begin with `http://` or `https://` with a non-empty host. Production refuses `http://` unless `S3_ALLOW_INSECURE_HTTP=true` |
| `S3_REGION` | **required** | Non-blank region identifier (for example `us-east-1`) |
| `S3_BUCKET` | **required** | Bucket name (`3..63` chars, no whitespace, slashes, or control characters) |
| `S3_ACCESS_KEY_ID` | **required** | Wrapped in `Secret Text` (`errRedacted = True`) |
| `S3_SECRET_ACCESS_KEY` | **required** | Wrapped in `Secret Text` (`errRedacted = True`) |
| `S3_USE_SSL` | derived from `S3_ENDPOINT` scheme | Boolean override; production refuses `false` unless `S3_ALLOW_INSECURE_HTTP=true` |
| `S3_ALLOW_INSECURE_HTTP` | `false` | Explicit opt-in permitting `http://` / `S3_USE_SSL=false` in production |
| `S3_PATH_STYLE` | `true` | Boolean flag for path-style endpoint routing (MinIO default) |
| `S3_KEY_PREFIX` | unset | Optional key prefix normalized and validated through `mkObjectKey` segment rules |

## Optional SMTP driver keys

Validated conditionally by `smtpExtension` only when `MAIL_DRIVER=smtp` on a binary built with `cabal.project.drivers` (`+with-smtp`):

| Key | Default | Rule |
| --- | --- | --- |
| `SMTP_HOST` | **required** | Non-blank hostname or IP literal without whitespace or control characters |
| `SMTP_PORT` | `587` (`starttls`), `465` (`tls`), `1025` (`plain`) | Integer in `1..65535` |
| `SMTP_TLS_MODE` | `starttls` | `starttls`, `tls`, or `plain`; production refuses `plain` with `UnsafeProductionDefault` |
| `SMTP_USERNAME` | unset | Optional username; must be paired with `SMTP_PASSWORD` |
| `SMTP_PASSWORD` | unset | Wrapped in `Maybe (Secret Text)` (`errRedacted = True`); required when `SMTP_USERNAME` is set |
| `SMTP_TIMEOUT_SECONDS` | `15` | Seconds in `1..300`, enforced via `raceWithDeadline` on every send and probe |
| `SMTP_HELO_DOMAIN` | derived from `APP_BASE_URL` or `localhost` | Non-blank ASCII domain passed in `EHLO` |
| `SMTP_DEFAULT_FROM` | falls back to `MAIL_FROM_ADDRESS` or `noreply@example.test` | Validated email or named sender without CRLF/NUL; production refuses placeholder `noreply@example.test` |

## `.env` syntax

`parseDotEnv` accepts:

```sh
# Full-line comments and blank lines
APP_NAME="Haskavel"          # inline comments outside quotes
export PORT=3000                    # optional export prefix
SESSION_SECRET='single quotes are literal'
GREETING="double quotes support \n, \r, \t, \", and \\ escapes"
```

Any other syntax is a `DotEnvParseError` with the file path and line number.

## Related pages

- [Configuration and lifecycle](/guide/configuration-and-lifecycle) explains `EnvReader` and startup ordering.
- [Package a reusable extension](/cookbook/reusable-extension) shows how extensions validate their own keys.
- [Troubleshooting](/reference/troubleshooting) covers common configuration errors.
