---
description: Explore the multi-package Cabal monorepo, optional cloud driver isolation, Laravel.Prelude, typed Extension registration, and the laravel-hs CLI.
---

# Packages and extensions

Laravel Haskell is organized as an MIT-licensed multi-package Cabal monorepo at the repository root, targeting `ghc-9.10.3`, `cabal-install 3.16.1.0`, and `haskell-language-server 2.14.0.0` with a shared `hie.yaml` cradle and `fourmolu.yaml` formatter configuration.

## Default five-package workspace

The root `cabal.project` builds five local packages with zero cloud SDKs and zero JavaScript frontend framework dependencies:

| Package | Path | Responsibility |
| --- | --- | --- |
| `laravel-hs-core` | `packages/laravel-hs-core` | Core runtime types, `Laravel.Prelude`, `Laravel.Extension`, `Laravel.Services`, lifecycle scopes, and subsystem seams. |
| `laravel-hs-inertia` | `packages/laravel-hs-inertia` | Framework-agnostic Inertia v3 Servant and WAI server adapter without Vue or React dependencies. |
| `laravel-hs-test` | `packages/laravel-hs-test` | Reusable controllable `FakeClock`, capturing `Logger` and `Mailer`, and in-memory `Storage` fakes. |
| `laravel-hs-cli` | `packages/laravel-hs-cli` | `Laravel.Cli.Command`, canonical sorted-key `Laravel.Cli.Json`, `Laravel.Cli.Project` delegation, and `exe:laravel-hs`. |
| `application` | `starter` | Reference Laravel-shaped starter app rooted at `app/`, with `exe:application`, `exe:starter-cli`, and `application-test`. |

External Hackage dependencies compile at `optimization: 1` while workspace packages compile at `optimization: False` (`-O0`) for fast edit-compile cycles. The preserved Stage 0 proof under `spike/stage-0/` stays outside the root `cabal.project`.

## Root build, test, and audit commands

Run all builds, tests, and audits from the repository root:

```sh
cabal build all --ghc-options="-Werror"
cabal test all --test-show-details=direct
python3 scripts/audit-plan.py --plan dist-newstyle/cache/plan.json
```

`scripts/audit-plan.py` inspects `dist-newstyle/cache/plan.json` and verifies that the default plan does not include any cloud SDK packages, does not include any optional `laravel-hs-driver-*` packages, and only depends on permissive MIT-compatible licenses.

## Optional cloud driver isolation (`cabal.project.drivers`)

Optional service drivers live in separate Cabal packages excluded from `cabal.project` and root `hie.yaml`. `packages/laravel-hs-driver-s3` wraps `minio-hs` and is enabled only through `cabal.project.drivers`, which activates the manual `with-s3` flag on `starter/application.cabal`:

```sh
cabal build all \
  --project-file=cabal.project.drivers \
  --builddir=dist-newstyle-drivers \
  --ghc-options="-Werror"

cabal test laravel-hs-driver-s3-test application-test \
  --project-file=cabal.project.drivers \
  --builddir=dist-newstyle-drivers \
  --test-show-details=direct

python3 scripts/audit-plan.py \
  --plan dist-newstyle-drivers/cache/plan.json \
  --allow-cloud --allow-mpl

python3 scripts/audit-plan.py \
  --check-freeze-parity cabal.project.freeze cabal.project.drivers.freeze
```

`--check-freeze-parity` asserts that every Hackage constraint shared by `cabal.project.freeze` and `cabal.project.drivers.freeze` pins the exact same version.

## Optional `Laravel.Prelude`

`Laravel.Prelude` is small and strictly opt-in. It re-exports a safe `Prelude` subset (hiding partial functions such as `head`, `tail`, `init`, `last`, `read`, `maximum`, `minimum`, and `(!!)`) alongside ubiquitous types (`Text`, `ByteString`, `Map`, `Set`, `UTCTime`, `Day`) and core runtime types (`AppM`, `WebM`, `TxM`, and `Patch`). Every public module works identically with standard `Prelude` and explicit qualified imports under `NoImplicitPrelude`.

## Typed `Laravel.Extension` hooks

Extensions wire routes, CLI commands, configuration validators, migration sources, and scoped resource acquisition through immutable `Extension` values rather than global mutable state or string-keyed service locators:

- `composeExtensions` validates all extensions deterministically in registration order, accumulating blank or duplicate names, invalid or overlapping `MountedWai` prefixes, and blank or duplicate `CliCommand` names.
- `validateExtensionConfigs` runs every extension's `extConfig` check against a shared `ConfigSource` and accumulates all `ConfigError` values.
- `acquireExtensions` executes each `extAcquire` hook under a `ResourceScope`, running registered cleanups in strict LIFO order on normal exit or when a later extension throws.

## The `laravel-hs` CLI and two-phase project delegation

`packages/laravel-hs-cli` ships `exe:laravel-hs` without depending on `starter/`. It provides workspace commands (`list`, `version`) and delegates project-specific commands (including `Extension.extCommands`) to the discovered project's CLI binary (`exe:starter-cli` in `starter/`):

```sh
cabal run exe:laravel-hs -- list
cabal run exe:laravel-hs -- list --json
cabal run exe:laravel-hs -- version
```

Delegation uses a two-phase protocol so Cabal build output does not corrupt machine-readable `stdout`:

1. `cabal build -v0 <projCliTarget>` runs with both `stdout` and `stderr` routed to parent `stderr`.
2. `cabal list-bin -v0 <projCliTarget>` resolves the compiled binary path, and `laravel-hs` executes that binary directly in the project directory.

In `--json` mode, `stdout` emits a single LF-terminated UTF-8 JSON document with lexicographically sorted keys and `"schemaVersion": 1`. Structured CLI errors use the unified envelope `{ "details": ..., "error": "...", "schemaVersion": 1 }`. Exit codes `0` through `4` are preserved verbatim from delegated project commands:

| Exit code | Meaning |
| --- | --- |
| `0` | Command succeeded. |
| `1` | Runtime, project discovery, or build failure before delegation. |
| `2` | Unknown command, invalid CLI usage, or validation conflict. |
| `3` | Forwarded verbatim from delegated project commands (for example, contract drift or SQL failure). |
| `4` | Forwarded verbatim from delegated project commands (for example, live schema drift). |
