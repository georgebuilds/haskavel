---
description: Supported compiler, Cabal, database, Node, and OS matrix for Haskavel, along with Haskell Package Versioning Policy (PVP) guarantees, vendored SMTP distribution rules, and release-tag workflows.
---

<script setup lang="ts">
import { data as pins } from '../.vitepress/toolchain.data'
</script>

# Compatibility and PVP policy

The native framework packages test a single pinned compiler, build-tool, database, frontend, and operating-system matrix on every commit so applications do not drift into unverified transitive Hackage combinations. The ten MIT framework packages follow the [Haskell Package Versioning Policy (PVP)](https://pvp.haskell.org/) starting from release `{{ pins.releaseVersion }}`.

Miso targets wasm32-wasi GHC 9.12.4.20261206. Its separate freeze selects Miso 1.15.0.0 with `+aeson -template-haskell` and `text -simdutf`. The patch supports the Miso 1.15 series. See [the source-archive build recipes](/guide/public-distribution#build-the-downloaded-archives-with-the-supported-freezes).

## Tested toolchain support matrix

Every version in this table is read at docs build time from `cabal.project`, `cabal.project.freeze`, `cabal.project.drivers.freeze`, `.github/workflows/ci.yml`, `starter/package-lock.json`, `packages/haskavel-core/haskavel-core.cabal`, and `docs/reference/pvp-manifest.json`.

| Component | Pinned version | Support tier | Authoritative source |
| --- | --- | --- | --- |
| Workspace version | `{{ pins.releaseVersion }}` (target tag `{{ pins.releaseTag }}`) | Tier 1 (CI) | `packages/haskavel-*/haskavel-*.cabal`, `CHANGELOG.md` |
| Native GHC | `{{ pins.ghc }}` (`base == 4.21.3.0`) | Tier 1 (CI) | `cabal.project`, `.github/workflows/ci.yml`, `deploy/Dockerfile` |
| WebAssembly GHC | `wasm32-wasi-ghc 9.12.4.20261206` (9.12 flavour) | Miso and shared contracts | `cabal.project.wasm`, `.github/workflows/ci.yml` |
| `cabal-install` | `{{ pins.cabal }}` | Tier 1 (CI) | `.github/workflows/ci.yml`, `deploy/Dockerfile` |
| Haskell Language Server (HLS) | `{{ pins.hls }}` | v0.3.0.1 / GHC 9.10.3 | `docs/reference/pvp-manifest.json`, `docs/guide/getting-started.md` |
| Fourmolu formatter | `{{ pins.fourmolu }}` | Tier 1 (CI) | `.github/workflows/ci.yml` (`format-check`, SHA-256 verified) |
| Hackage `index-state` | `{{ pins.indexState }}` (`{{ pins.defaultFreezeCount }}` default / `{{ pins.driversFreezeCount }}` drivers pins) | Tier 1 (CI) | `cabal.project`, `cabal.project.freeze`, `cabal.project.drivers.freeze` |
| PostgreSQL | `{{ pins.postgres }}` | Tier 1 (CI) | `postgres-integration` matrix. The production Compose database uses 16. |
| SQLite (dev default) | `{{ pins.sqlite }}` (bundled via `persistent-sqlite == {{ pins.persistentSqlite }}`) | Tier 1 (Dev) | `cabal.project.freeze` (bundled SQLite amalgamation, `-systemlib`) |
| Node.js | `{{ pins.node }}` (LTS) | Tier 1 (CI) | `.github/workflows/ci.yml`, `.github/workflows/docs.yml`, `deploy/Dockerfile` |
| Frontend stack | Vite `{{ pins.viteMajor }}` (`{{ pins.vite }}`), Vue `{{ pins.vue }}`, `@inertiajs/vue3` `{{ pins.inertiaVue3 }}`, TypeScript `{{ pins.typescript }}`, `vue-tsc` `{{ pins.vueTsc }}` | Tier 1 (CI) | `starter/package.json`, `starter/package-lock.json` |
| Operating systems | macOS `15` (`arm64`), Ubuntu `24.04` (`x86_64`), Debian `trixie-slim` runtime container | Tier 1 (CI) | `.github/workflows/ci.yml`, `deploy/Dockerfile` |

## Platform support tiers

- **Tier 1 (CI-tested):** Built with `-Werror` and tested on every pull request across macOS `15` (`arm64`) and Ubuntu `24.04` (`x86_64`), plus `debian:trixie-slim` multi-stage runtime containers. Regressions on Tier 1 targets block merge.
- **Tier 2 (Best-effort community):** Other Linux distributions (Debian 12+, Fedora, Arch) and Linux `arm64` hosts running the exact pinned GHC `{{ pins.ghc }}`, Cabal `{{ pins.cabal }}`, PostgreSQL `{{ pins.postgres }}`, and Node.js `{{ pins.node }}` versions. Reproducible bug reports are accepted, although CI does not gate on those host distributions yet.
- **Compiler bounds:** The source freezes and the `v0.3.0.2` and `v0.4.0.0` releases target GHC 9.12.5. The `v0.3.0.1` release pins 9.10.3. GHC 9.14 ships `base` 4.22, while the package bounds require `base <4.22`.
- **Unsupported configurations:** Unpinned floating Hackage builds without `index-state` or freeze files, native Windows toolchains without WSL2, and SQLite in `APP_ENV=production` without an explicit `ALLOW_SQLITE_PRODUCTION=true` opt-in.

## Native system dependencies

Because `haskavel-core` compiles both `persistent-sqlite` (with bundled SQLite `{{ pins.sqlite }}`) and `persistent-postgresql`, `libpq` development headers and `pkg-config` are required at compile time so applications can switch from SQLite development to PostgreSQL through `.env` alone:

- **macOS (Homebrew):** `pkgconf`, `libpq`, `zlib`, `openssl@3` (export `PKG_CONFIG_PATH` and `PATH` for keg-only `libpq`).
- **Ubuntu 24.04 / Debian:** `pkg-config`, `libpq-dev`, `zlib1g-dev`, `libssl-dev`, `libgmp-dev`, `libffi-dev`, `libnuma-dev`.
- **Runtime container (`debian:trixie-slim`):** `ca-certificates`, `curl`, `libffi8`, `libgmp10`, `libnuma1`, `libpq5`, `libssl3t64`, `zlib1g` (without compilers, Node.js, or build headers).

## Haskell Package Versioning Policy (PVP) guarantees

All ten MIT framework packages share an aligned four-component version `A.B.C.D` (`{{ pins.releaseVersion }}`) and declare explicit PVP lower and upper bounds on every dependency in every library, executable, and test-suite stanza.

| Version bump | Permitted API changes | Required updates in the same PR |
| --- | --- | --- |
| **Breaking major** (`A.B`, e.g. `0.1.x.y` to `0.2.0.0`) | Removing or renaming an exposed module, function, type, constructor, or record field; changing a type signature incompatibly; narrowing a typeclass instance or adding a required method without a default. | Bump all aligned `haskavel-*` package versions and internal `>= A.B && < A.(B+1)` bounds, update root `CHANGELOG.md` and per-package changelogs, add a migration section to [Upgrading and dependency pins](/guide/upgrading), update `haskavel new` scaffold tags/bounds, and regenerate `docs/reference/pvp-manifest.json`. |
| **Backwards-compatible minor** (`C`, e.g. `0.1.0.0` to `0.1.1.0`) | Adding new exposed modules, functions, types, or non-breaking helpers while keeping every existing exposed module and exported symbol intact. | Bump `C` (resetting `D` to `0`), document additions in root `CHANGELOG.md` and affected per-package changelogs, and regenerate `docs/reference/pvp-manifest.json`. |
| **Patch** (`D`, e.g. `0.1.0.0` to `0.1.0.1`) | Bug fixes, documentation fixes, internal performance improvements, and test additions that do not alter exposed module lists or export lists. | Bump `D`, record the fix in `CHANGELOG.md`, and update the manifest header via `--write-baseline`. |

### Internal module stability note

`Haskavel.Data.Tx.Internal` in `haskavel-core` is exposed strictly for test harnesses (`haskavel-test`) and is excluded from re-exports in `Haskavel.Data` and `Haskavel.Prelude`. Application code should not import `*.Internal` modules directly. Breaking changes to `*.Internal` modules are still tracked in `docs/reference/pvp-manifest.json` so maintainers make an explicit versioning decision.

### Automated PVP verification with `scripts/check-pvp.py`

Every pull request runs `scripts/check-pvp.py` against the nine native framework packages:

```sh
python3 scripts/check-pvp.py --json-out /tmp/pvp-report.json
```

The checker verifies complete Hackage `.cabal` metadata (`homepage`, `bug-reports`, `tested-with: GHC == {{ pins.ghc }}`, `extra-doc-files: CHANGELOG.md`, `source-repository head` with `subdir:`, and byte-identical `LICENSE` files), validates strict PVP lower and upper bounds against `cabal.project.freeze` and `cabal.project.drivers.freeze`, compares all exposed module export lists plus constructor and record-field shapes for every exported `T (..)` type against `docs/reference/pvp-manifest.json` (verified with `python3 scripts/check-pvp.py --selftest`), runs `cabal check` with zero warnings across those packages and the starter application, and builds clean `cabal sdist` tarballs in a temporary directory.

When intentionally updating the public API surface after bumping the appropriate PVP version component, refresh the baseline manifest with:

```sh
python3 scripts/check-pvp.py --write-baseline
```

## Distribution policy for `vendor/smtp-mail-0.3.0.0/`

`haskavel-driver-smtp` uses the vendored BSD-3-Clause `smtp-mail-0.3.0.0`, adapted for the pinned network library and maintained TLS adapter. The S3 source overlay uses an unreleased upstream MinIO commit. See the [candidate transport dependencies](/guide/production-drivers#candidate-transport-dependencies).

To keep the core framework cleanly MIT-licensed and isolated from optional driver trade-offs, Haskavel enforces three rules:

1. **Strict overlay isolation:** `vendor/smtp-mail-0.3.0.0/` appears exclusively in `cabal.project.drivers` and is excluded from default `cabal.project`. `scripts/audit-plan.py` rejects `smtp-mail`, `mime-mail`, `minio-hs`, and `haskavel-driver-*` if any of them enter the default install plan.
2. **Preserved upstream attribution:** `vendor/smtp-mail-0.3.0.0/LICENSE` (BSD-3-Clause) and `vendor/smtp-mail-0.3.0.0/PATCH.md` remain intact, and `cabal.project.drivers` scopes `ghc-options: -Wwarn` strictly to `package smtp-mail` while CI builds the native framework packages with `-Werror`.
3. **SMTP distribution channel:** Applications enabling SMTP consume `haskavel-driver-smtp` via `cabal.project.drivers` or a git `source-repository-package` stanza referencing both `subdir: packages/haskavel-driver-smtp` and `subdir: vendor/smtp-mail-0.3.0.0` at tag `{{ pins.releaseTag }}`. `haskavel-driver-smtp` is not uploaded to Hackage as a standalone tarball until upstream `smtp-mail` (or a compatible permissive SMTP library) co-resolves cleanly on Hackage alongside `minio-hs` without local patches. Its `cabal check` and `cabal sdist` checks still run on every PR to catch packaging regressions immediately.

## Pre-tag vs. post-tag `haskavel new` workflows

`haskavel new <app>` generates a standalone `cabal.project` with a git `source-repository-package` block pointing to `https://github.com/georgebuilds/haskavel.git` at `tag: {{ pins.releaseTag }}` with the five core subdirectories (`packages/haskavel-contract`, `packages/haskavel-core`, `packages/haskavel-inertia`, `packages/haskavel-test`, `packages/haskavel-cli`).

- **Before `{{ pins.releaseTag }}` is tagged on GitHub (or while testing local framework edits):** Pass `--framework-path /path/to/haskavel` to `haskavel new` so Cabal builds directly against your local checkout and copies `cabal.project.freeze`.
- **After `{{ pins.releaseTag }}` is tagged on GitHub:** Run `haskavel new my-app` without `--framework-path`; Cabal fetches the tagged core packages cleanly without requiring a local monorepo checkout. Because this default scaffold fetches `tag: {{ pins.releaseTag }}` from GitHub even when the libraries are on Hackage, the public Git tag must exist and resolve before `haskavel-cli` is uploaded to Hackage.

### Release-plan verification with `scripts/check-release-plan.py`

Maintainers verify tag, scaffold template, Dockerfile, driver version, freeze parity, and `CHANGELOG.md` alignment on every PR with `scripts/check-release-plan.py`:

```sh
cabal build exe:haskavel
CLI_BIN="$(cabal list-bin -v0 exe:haskavel)"
python3 scripts/check-release-plan.py --cli-bin "$CLI_BIN" --json-out /tmp/release-plan-report.json
```

Pass `--require-git-tag` when verifying an annotated `{{ pins.releaseTag }}` tag right before publication. The check then also requires a real date in every changelog.

## Related pages

- [Upgrading and dependency pins](/guide/upgrading) provides the step-by-step playbook for upgrading releases and bumping `index-state` with `{{ pins.defaultFreezeCount }}/{{ pins.defaultFreezeCount }}` freeze parity.
- [Getting started](/guide/getting-started) walks through installing the pinned toolchain and scaffolding a new app.
- [Package map](/reference/packages) lists every workspace package and exposed module.
