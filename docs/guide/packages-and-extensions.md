---
description: Explore the multi-package Cabal monorepo, optional cloud driver isolation, Haskavel.Prelude, typed Extension registration, and the haskavel CLI.
---

# Packages and extensions

Haskavel is organized as an MIT-licensed multi-package Cabal monorepo at the repository root, targeting `ghc-9.10.3`, `cabal-install 3.16.1.0`, and `haskell-language-server 2.14.0.0` with a shared `hie.yaml` cradle and `fourmolu.yaml` formatter configuration.

## Default native workspace

The root `cabal.project` builds five MIT-licensed framework packages plus the reference starter application, with zero cloud SDKs and zero JavaScript frontend framework dependencies:

| Package | Path | Responsibility |
| --- | --- | --- |
| `haskavel-contract` | `packages/haskavel-contract` | Pure zero-C shared contract DSL (`Haskavel.Contract`, `Haskavel.Contract.Validation`, `escapeJsonForScriptTag`) reused across native GHC and `wasm32-wasi`. |
| `haskavel-core` | `packages/haskavel-core` | Core runtime types (depending on and re-exporting `haskavel-contract`), `Haskavel.Prelude`, `Haskavel.Extension`, `Haskavel.Services`, lifecycle scopes, and subsystem seams. |
| `haskavel-inertia` | `packages/haskavel-inertia` | Framework-agnostic Inertia v3 Servant and WAI server adapter (depending on `haskavel-core`) without Vue or React dependencies. |
| `haskavel-test` | `packages/haskavel-test` | Reusable controllable `FakeClock`, capturing `Logger` and `Mailer`, in-memory `Storage` fakes, and SQLite/PostgreSQL fixtures (depending on `haskavel-core` and `haskavel-inertia`). |
| `haskavel-cli` | `packages/haskavel-cli` | `Haskavel.Cli.Command`, canonical sorted-key `Haskavel.Cli.Json`, `Haskavel.Cli.Project` delegation, and `exe:haskavel` (depending on `haskavel-core` and `haskavel-inertia`). |
| `application` | `starter` | Reference Laravel-shaped starter app rooted at `app/`, with `exe:application`, `exe:starter-cli`, and `application-test`. |

External Hackage dependencies compile at `optimization: 1` while workspace packages compile at `optimization: False` (`-O0`) for fast edit-compile cycles. The preserved Stage 0 proof under `spike/stage-0/` stays outside the root `cabal.project`.

## Root build, test, and audit commands

Run all builds, tests, and audits from the repository root:

```sh
cabal build all --ghc-options="-Werror"
cabal test all --test-show-details=direct
python3 scripts/audit-plan.py --plan dist-newstyle/cache/plan.json
```

`scripts/audit-plan.py` inspects `dist-newstyle/cache/plan.json` and verifies that the default plan does not include any cloud SDK packages, does not include any optional `haskavel-driver-*` packages, and only depends on permissive MIT-compatible licenses.

## Optional production driver isolation (`cabal.project.drivers`)

Optional native integrations live in separate MIT Cabal packages excluded from `cabal.project` and root `hie.yaml`: `packages/haskavel-driver-s3` (streaming S3/MinIO object storage over pinned upstream `minio-hs`), `packages/haskavel-driver-smtp` (STARTTLS/TLS SMTP mail delivery over patched `vendor/smtp-mail-0.3.0.0`), `packages/haskavel-driver-redis` (Redis and Valkey 8 cache, sessions, rate limiting, and Pub/Sub), and `packages/haskavel-oauth` (PKCE OAuth2 and JWKS-verified OIDC login). Client-only `packages/haskavel-miso` stays in `cabal.project.wasm`. The four native integrations are enabled through `cabal.project.drivers`, which activates the manual `with-s3`, `with-smtp`, `with-redis`, and `with-oauth` flags on `starter/application.cabal`:

```sh
cabal build haskavel-contract haskavel-core haskavel-inertia haskavel-test haskavel-cli \
  haskavel-driver-s3 haskavel-driver-smtp haskavel-driver-redis haskavel-oauth application \
  --project-file=cabal.project.drivers \
  --builddir=dist-newstyle-drivers \
  --ghc-options="-Werror"

cabal test haskavel-driver-s3-test haskavel-driver-smtp-test \
  haskavel-driver-redis-test haskavel-oauth-test application-test \
  --project-file=cabal.project.drivers \
  --builddir=dist-newstyle-drivers \
  --test-show-details=direct

python3 scripts/audit-plan.py \
  --plan dist-newstyle-drivers/cache/plan.json \
  --allow-cloud --allow-mpl

python3 scripts/audit-plan.py \
  --check-freeze-parity cabal.project.freeze cabal.project.drivers.freeze
```

`--check-freeze-parity` asserts that every Hackage constraint shared by `cabal.project.freeze` and `cabal.project.drivers.freeze` pins the exact same version. See [Production drivers (S3 and SMTP)](/guide/production-drivers) for full streaming S3, SMTP TLS, fail-fast startup guards, and CLI probe instructions.

## Optional `Haskavel.Prelude`

`Haskavel.Prelude` is small and strictly opt-in. It re-exports a safe `Prelude` subset (hiding partial functions such as `head`, `tail`, `init`, `last`, `read`, `maximum`, `minimum`, and `(!!)`) alongside ubiquitous types (`Text`, `ByteString`, `Map`, `Set`, `UTCTime`, `Day`) and core runtime types (`AppM`, `WebM`, `TxM`, and `Patch`). Every public module works identically with standard `Prelude` and explicit qualified imports under `NoImplicitPrelude`.

## Typed `Haskavel.Extension` hooks

Extensions wire routes, CLI commands, configuration validators, migration sources, and scoped resource acquisition through immutable `Extension` values rather than global mutable state or string-keyed service locators:

- `composeExtensions` validates all extensions deterministically in registration order, accumulating blank or duplicate names, invalid or overlapping `MountedWai` prefixes, and blank or duplicate `CliCommand` names.
- `validateExtensionConfigs` runs every extension's `extConfig` check against a shared `ConfigSource` and accumulates all `ConfigError` values.
- `acquireExtensions` executes each `extAcquire` hook under a `ResourceScope`, running registered cleanups in strict LIFO order on normal exit or when a later extension throws.

## The `haskavel` CLI and two-phase project delegation

`packages/haskavel-cli` ships `exe:haskavel` without depending on `starter/`. It provides workspace commands (`list`, `version`) and delegates project-specific commands (including `Extension.extCommands`) to the discovered project's CLI binary (`exe:starter-cli` in `starter/`):

```sh
cabal run exe:haskavel -- list
cabal run exe:haskavel -- list --json
cabal run exe:haskavel -- version
```

Delegation uses a two-phase protocol so Cabal build output does not corrupt machine-readable `stdout`:

1. `cabal build -v0 <projCliTarget>` runs with both `stdout` and `stderr` routed to parent `stderr`.
2. `cabal list-bin -v0 <projCliTarget>` resolves the compiled binary path, and `haskavel` executes that binary directly in the project directory.

In `--json` mode, `stdout` emits a single LF-terminated UTF-8 JSON document with lexicographically sorted keys and `"schemaVersion": 1`. Structured CLI errors use the unified envelope `{ "details": ..., "error": "...", "schemaVersion": 1 }`. Exit codes `0` through `4` are preserved verbatim from delegated project commands:

| Exit code | Meaning |
| --- | --- |
| `0` | Command succeeded. |
| `1` | Runtime, project discovery, or build failure before delegation. |
| `2` | Unknown command, invalid CLI usage, or validation conflict. |
| `3` | Forwarded verbatim from delegated project commands (for example, contract drift or SQL failure). |
| `4` | Forwarded verbatim from delegated project commands (for example, live schema drift). |
