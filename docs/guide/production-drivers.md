---
description: Enable and configure Haskavel's optional MIT production drivers for streaming S3/MinIO object storage and STARTTLS/TLS SMTP mail delivery via cabal.project.drivers.
---

# Production drivers (S3 and SMTP)

Haskavel keeps the default native workspace (`cabal.project` and `cabal.project.freeze`: five MIT framework packages plus the reference `starter` application) lightweight, fast to compile, and completely free of cloud object-storage, SMTP, Redis/Valkey, and OAuth/OIDC client libraries. When you are ready to run against S3-compatible object storage, a production SMTP relay, Valkey 8/9 / Redis 7, or OAuth2/OIDC social login, opt in through `cabal.project.drivers`, which adds four standalone MIT packages (plus the repository's patched `vendor/smtp-mail-0.3.0.0/` transport):

- **`packages/haskavel-driver-s3`** (`Haskavel.Driver.S3`, Cabal flag `+with-s3`): streaming S3 and MinIO `Storage` implementation over pinned upstream `minio-hs` and `conduit`.
- **`packages/haskavel-driver-smtp`** (`Haskavel.Driver.Smtp`, Cabal flag `+with-smtp`): production STARTTLS and implicit TLS `Mailer` implementation over patched `smtp-mail == 0.3.0.0` (`crypton-connection`) and `mime-mail == 0.5.2`.
- **`packages/haskavel-driver-redis`** (`Haskavel.Driver.Redis`, Cabal flag `+with-redis`): shared Valkey 8/9 / Redis 7 `CacheStore`, `SessionStore`, `RateLimiter`, and dedicated `RedisPubSubConn` implementation over `hedis == 0.16.4`. See [Redis and Valkey 8/9 drivers](/guide/redis-valkey-drivers) for full configuration, TLS `rediss://`, outage policies, and CLI probes.
- **`packages/haskavel-oauth`** (`Haskavel.OAuth`, Cabal flag `+with-oauth`): PKCE OAuth2 and JWKS-verified OIDC social login integration. See [OAuth2 and OIDC social login](/guide/oauth-social-login) for provider setup, attempt storage, and linking policies.

## Build and audit the drivers overlay

Keep daily development on the default plan and use a separate build directory (`dist-newstyle-drivers`) whenever you build with production drivers:

```sh
# Build the default framework libraries, S3 and SMTP drivers, and starter
cabal build haskavel-contract haskavel-core haskavel-inertia haskavel-test haskavel-cli \
  haskavel-driver-s3 haskavel-driver-smtp application \
  --project-file=cabal.project.drivers \
  --builddir=dist-newstyle-drivers \
  --ghc-options="-Werror"

# Run driver and starter tests (zero-Docker unit profile)
cabal test haskavel-driver-s3-test haskavel-driver-smtp-test application-test \
  --project-file=cabal.project.drivers \
  --builddir=dist-newstyle-drivers \
  --test-show-details=direct \
  --test-option='--skip=Postgres'

# Audit licenses and verify zero version drift across shared freeze pins
python3 scripts/audit-plan.py \
  --plan dist-newstyle-drivers/cache/plan.json \
  --allow-cloud --allow-mpl
python3 scripts/audit-plan.py \
  --check-freeze-parity cabal.project.freeze cabal.project.drivers.freeze
```

`scripts/audit-plan.py` enforces three independent guarantees:

1. The default plan (`dist-newstyle/cache/plan.json`) contains zero cloud SDKs, zero `smtp-mail` or `mime-mail` packages, zero HTTP/TLS/JOSE/WebSocket network clients (`http-client`, `tls`, `connection`, `jose`, `websockets`), zero `haskavel-driver-*` packages, and zero non-permissive licenses.
2. Neither the default plan nor `cabal.project.drivers` pulls in browser WASM / Miso packages (`miso`, `jsaddle`, `ghc-experimental`).
3. Every Hackage constraint shared between `cabal.project.freeze` and `cabal.project.drivers.freeze` pins the exact same version (`0` drift).

### Candidate transport dependencies

The v0.3.0.0 optional-driver freeze includes the legacy `connection`, `x509` and `x509-validation` packages covered by [HSEC-2026-0008](https://haskell.github.io/security-advisories/advisory/HSEC-2026-0008.html). Since 0.3.0.1, the drivers overlay selects `tls 2.6.5`, `crypton-connection 0.4.6`, `http-client-tls 0.4.0`, `crypton-x509 1.11.1` and `crypton-x509-validation 1.11.0`. S3 and SMTP keep their existing TLS verification and production configuration checks. Redis uses the maintained certificate store and system trust packages.

The S3 driver’s public `buildConnectInfo` returns the upstream MinIO type. The source overlay pins [minio-hs commit 3e665784](https://github.com/minio/minio-hs/commit/3e665784228cba7261560c104b8f1d928e7b5bd4) to acquire its maintained TLS connection adapter. Hackage’s released `minio-hs 1.7.0` still requires the legacy adapter. Standalone S3 registry publication is on hold pending a compatible upstream release. SMTP uses the repository’s patched BSD-licensed source.

### Post-quantum key exchange

With the versions pinned in the 0.3.0.2 and 0.4.0.0 driver freezes, the S3, SMTP, Redis and OAuth packages can offer hybrid post-quantum key exchange (X25519MLKEM768) on their outbound TLS connections. It is used only when the server they connect to supports it too.

Other dependency versions may not offer it. This covers the key exchange only. Certificates still use classical signatures.

## Runtime selection and fail-fast behavior

Driver selection is controlled at runtime by `STORAGE_DRIVER` (`local` or `s3`) and `MAIL_DRIVER` (`capture`, `log`, or `smtp`):

| Build plan | `STORAGE_DRIVER` | `MAIL_DRIVER` | Startup behavior |
| --- | --- | --- | --- |
| Default (`cabal.project`) | `local` (default) | `capture` / `log` | Boots with `localDiskStorage` and `fileCaptureMailer` / `logCaptureMailer`. |
| Default (`cabal.project`) | `s3` | Any | Fails fast at config decode (exit `2`) with `ExtensionConfigError` naming `cabal.project.drivers` and `+with-s3`. |
| Default (`cabal.project`) | Any | `smtp` | Fails fast at config decode (exit `2`) with `ExtensionConfigError` naming `cabal.project.drivers` and `+with-smtp`. |
| Drivers (`cabal.project.drivers`) | `local` (default) | `capture` / `log` | Boots cleanly without requiring `S3_*` or `SMTP_*` environment variables. |
| Drivers (`cabal.project.drivers`) | `s3` | `smtp` | Validates `S3_*` and `SMTP_*` applicatively, wires `newS3Storage` and `newSmtpMailer` inside `ResourceScope`, and exposes driver CLI probes. |

Compose the optional extensions in your application composition root and acquire driver capabilities inside a `ResourceScope`:

```haskell snippet=hs-08-drivers-s3-smtp
driverExtensions :: [Extension]
driverExtensions = [s3Extension, smtpExtension]

acquireDriverCapabilities ::
  ResourceScope ->
  AppEnvMode ->
  Logger ->
  S3Config ->
  SmtpConfig ->
  IO (Storage, Mailer)
acquireDriverCapabilities scope mode logger s3Cfg smtpCfg = do
  s3Storage <- newS3Storage scope s3Cfg
  smtpMailer <- newSmtpMailer scope mode logger smtpCfg
  pure (s3Storage, smtpMailer)
```

## Streaming S3 and MinIO storage (`haskavel-driver-s3`)

`Haskavel.Driver.S3.newS3Storage` implements every method of `Haskavel.Services.Storage` with the same behavioral contract as `localDiskStorage`, so starter attachment controllers work unchanged on S3 or MinIO:

- **`storagePutStream`**: streams chunks directly through a bounded `ConduitT` into `minio-hs` multipart `putObject`, accumulating exact `Int64` byte counts and incremental SHA-256 digests without buffering full uploads in memory. Exceeding `maxBytes` aborts immediately before `completeMultipartUpload`, executes best-effort `removeIncompleteUpload` cleanup so zero orphan multipart parts survive, and returns `Left (StorageLimitExceeded maxBytes)`.
- **`storageGetStream`**: calls `statObject` before committing HTTP response headers so missing keys return `Left (ObjectNotFound key)`, then streams object chunks through `Wai.StreamingBody` inside a scoped `ResourceT` that releases the HTTP socket automatically on EOF or client disconnect.
- **`storagePut` / `storageGet` / `storageDelete` / `storageExists`**: handle single PUTs, strict reads, idempotent deletes (treating missing objects as `Right ()`), and HEAD existence checks.

### S3 configuration and production TLS rules

Set `STORAGE_DRIVER=s3` along with the required `S3_*` variables:

```sh
STORAGE_DRIVER=s3
S3_ENDPOINT=https://s3.us-east-1.amazonaws.com
S3_REGION=us-east-1
S3_BUCKET=my-app-uploads
S3_ACCESS_KEY_ID=your-access-key
S3_SECRET_ACCESS_KEY=your-secret-key
S3_USE_SSL=true
S3_PATH_STYLE=false
S3_KEY_PREFIX=production/uploads
```

- `S3_ACCESS_KEY_ID` and `S3_SECRET_ACCESS_KEY` are wrapped in `Secret Text`, render `<REDACTED>` in `Show`, and compare in constant time.
- `S3_PATH_STYLE` is validated against `minio-hs`'s addressing behavior (`false` for dot-free AWS `*.amazonaws.com` endpoints, `true` for MinIO, R2, Spaces, or dotted buckets); mismatched settings fail fast at config validation and startup.
- In `APP_ENV=production`, `http://` endpoints and `S3_USE_SSL=false` are rejected with `UnsafeProductionDefault` unless `S3_ALLOW_INSECURE_HTTP=true` is explicitly enabled for private internal MinIO networks.
- `S3_KEY_PREFIX` strips outer slashes and validates every segment with `mkObjectKey`, rejecting `..`, NUL bytes, control characters, backslashes, and `.tmp`.

### S3 CLI probes

```sh
# Print redacted endpoint, region, bucket, TLS, and prefix settings
haskavel storage:s3-status --json

# Probe endpoint connectivity and bucket existence (10s deadline; exit 0 ok, 1 unreachable/missing, 2 invalid config)
haskavel storage:s3-check --json
```

## Production SMTP mail delivery (`haskavel-driver-smtp`)

`Haskavel.Driver.Smtp.newSmtpMailer` implements `Haskavel.Services.Mailer` for transactional email delivery, designed to pair with the durable `mail.send` background queue worker:

- **Fail-closed validation before wire I/O**: `buildMimeMail` validates every `MailMessage` through `Haskavel.Mail.validateMailMessage` before opening a TCP socket, rejecting CRLF (`\r`, `\n`), NUL (`\0`), control characters, malformed addresses, and blank subjects or bodies with `MailError`.
- **RFC 2046 multipart MIME**: emits `multipart/alternative` with UTF-8 `text/plain` first and UTF-8 `text/html` last, plus `X-Idempotency-Key` whenever `mailIdempotencyKey` is present.
- **Strict TLS and bounded deadlines**: `SmtpStartTls` (default port `587`) and `SmtpImplicitTls` (default port `465`) verify server certificates against the system CA store. Every send runs inside `raceWithDeadline` with `bracket` socket teardown.
- **Worker retry integration**: connection, TLS, authentication, protocol, and timeout failures throw typed `SmtpDeliveryError` (with passwords redacted) and log metadata-only `mail.smtp.failed` entries so the `mail.send` worker transitions the job to `retry` with exponential backoff.

### SMTP configuration and production TLS rules

Set `MAIL_DRIVER=smtp` along with your relay settings:

```sh
MAIL_DRIVER=smtp
MAIL_FROM_ADDRESS=hello@example.com
MAIL_FROM_NAME="Editorial Team"

SMTP_HOST=smtp.example.com
SMTP_PORT=587
SMTP_TLS_MODE=starttls
SMTP_USERNAME=relay-user
SMTP_PASSWORD=replace-with-relay-secret
SMTP_TIMEOUT_SECONDS=15
SMTP_HELO_DOMAIN=app.example.com
SMTP_DEFAULT_FROM=hello@example.com
```

- `SMTP_PORT` defaults by TLS mode: `587` for `starttls`, `465` for `tls`, and `1025` for `plain`.
- `SMTP_USERNAME` and `SMTP_PASSWORD` must be configured as a pair; supplying only one fails with `InvalidEnvValue`. `SMTP_PASSWORD` is stored as `Maybe (Secret Text)`.
- In `APP_ENV=production`, `SMTP_TLS_MODE=plain` and placeholder `noreply@example.test` sender addresses are rejected with `UnsafeProductionDefault`. `newSmtpMailer` also refuses `Production` + `SmtpPlainDevOnly` at runtime with `SmtpUnsafeProductionTls`.

### SMTP CLI probes

```sh
# Print redacted host, port, TLS mode, timeout, HELO domain, default From, and hasAuth boolean
haskavel mail:smtp-status --json

# Open TCP + EHLO + TLS/STARTTLS, run optional AUTH LOGIN, send NOOP (expect 250), and QUIT cleanly
haskavel mail:smtp-check --json
```

## Local verification with MinIO and Mailpit

You can exercise real streaming S3 uploads, multipart abort cleanup, SMTP delivery, and `mail.send` worker retries locally against ephemeral MinIO and Mailpit containers:

```sh
docker run -d --rm --name lh-minio -p 127.0.0.1:9000:9000 -p 127.0.0.1:9001:9001 \
  -e MINIO_ROOT_USER=minioadmin -e MINIO_ROOT_PASSWORD=minioadmin \
  cgr.dev/chainguard/minio@sha256:7cba7a29c46ea160cf4680fec4071732fb46837c2ef403bd322cd8ed8a7c2589 server /data --console-address ":9001"

docker run -d --rm --name lh-mailpit -p 127.0.0.1:1025:1025 -p 127.0.0.1:8025:8025 \
  axllent/mailpit:v1.24.1

DATABASE_URL=postgresql://postgres:postgres@127.0.0.1:5432/haskavel_test \
TEST_DATABASE_URL=postgresql://postgres:postgres@127.0.0.1:5432/haskavel_test \
S3_TEST_ENDPOINT=http://127.0.0.1:9000 \
S3_TEST_REGION=us-east-1 \
S3_TEST_BUCKET=haskavel-test \
S3_TEST_ACCESS_KEY=minioadmin \
S3_TEST_SECRET_KEY=minioadmin \
SMTP_TEST_HOST=127.0.0.1 \
SMTP_TEST_PORT=1025 \
MAILPIT_API_URL=http://127.0.0.1:8025 \
cabal test haskavel-driver-s3-test haskavel-driver-smtp-test application-test \
  --project-file=cabal.project.drivers \
  --builddir=dist-newstyle-drivers \
  --test-show-details=direct

docker stop lh-minio lh-mailpit
```

## Related pages

- [Packages and extensions](/guide/packages-and-extensions) covers the workspace layout and `Haskavel.Extension` composition.
- [File uploads and local storage](/guide/uploads-and-storage) explains the streaming `Storage` capability and attachment controllers.
- [Typed mail and local capture](/guide/mail-and-capture) covers `Mailable` templates and post-commit handoff.
- [Queues and background jobs](/guide/queues-and-jobs) explains how the `mail.send` worker executes `Mailer.sendMail` outside `TxM`.
- [Environment variables](/reference/configuration) lists every `S3_*` and `SMTP_*` key.
