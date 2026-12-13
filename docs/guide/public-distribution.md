---
description: Haskavel's published 0.3.0.1 Hackage packages, source prereleases, Cabal archives, CLI installation workflow, and optional driver boundaries.
---

<script setup lang="ts">
import { data as pins } from '../.vitepress/toolchain.data'
</script>

# Public distribution and packaging

This workspace maintains the ten MIT-licensed framework packages at aligned version `{{ pins.releaseVersion }}`, alongside the `haskavel` CLI and the reference `starter/` application. CI verifies package metadata and release archives with `scripts/verify-release-readiness.py`, `scripts/check-pvp.py`, `scripts/check-release-plan.py`, and `scripts/audit-plan.py`.

## Published `0.3.0.1` library packages on Hackage

Seven `0.3.0.1` framework library packages are live on Hackage:

- **Native default and test libraries (GHC `{{ pins.ghc }}`):**
  - [`haskavel-contract-0.3.0.1`](https://hackage.haskell.org/package/haskavel-contract-0.3.0.1): pure zero-C shared contract, `Patch`, and validation DSL.
  - [`haskavel-core-0.3.0.1`](https://hackage.haskell.org/package/haskavel-core-0.3.0.1): core runtime (`AppM`, `WebM`, `TxM`), configuration, sessions, auth, SQLite and PostgreSQL migrations, durable queues, workflows, scheduler, cache, rate limiting, Servant routing, and TypeScript codegen.
  - [`haskavel-inertia-0.3.0.1`](https://hackage.haskell.org/package/haskavel-inertia-0.3.0.1): framework-agnostic Inertia v3 Servant and WAI server adapter.
  - [`haskavel-test-0.3.0.1`](https://hackage.haskell.org/package/haskavel-test-0.3.0.1): SQLite and PostgreSQL test database fixtures, query-count budgets, fakes, and compile-fail helpers.
- **Native optional integrations (GHC `{{ pins.ghc }}`):**
  - [`haskavel-driver-redis-0.3.0.1`](https://hackage.haskell.org/package/haskavel-driver-redis-0.3.0.1): Valkey 8 and Redis 7 cache, session, rate-limit, and Pub/Sub broadcast driver.
  - [`haskavel-oauth-0.3.0.1`](https://hackage.haskell.org/package/haskavel-oauth-0.3.0.1): PKCE OAuth2 and JWKS-verified OIDC social login.
- **WebAssembly client library (`wasm32-wasi` GHC `9.12.4.20261206`):**
  - [`haskavel-miso-0.3.0.1`](https://hackage.haskell.org/package/haskavel-miso-0.3.0.1): `arch(wasm32)` Miso 1.15 hydration, CSRF fetch, and `Patch` helpers consuming `haskavel-contract-0.3.0.1`.

The remaining three `0.3.0.1` packages have distinct distribution gates:

- **`haskavel-cli` (`0.3.0.1`):** Held from Hackage until the public `v0.3.0.1` Git tag resolves on GitHub, because standalone `haskavel new` without `--framework-path` writes a `source-repository-package` stanza pinned to `tag: v0.3.0.1`. Until that public tag and CLI upload are verified, build `exe:haskavel` (`haskavel 0.3.0.1`) from the GitHub checkout and pass `--framework-path "$PWD"`.
- **`haskavel-driver-s3` (`0.3.0.1`):** Distributed as a standalone source archive and repository package, held from Hackage while `cabal.project.drivers` pins an unmerged upstream `minio-hs` Git commit (`3e665784228cba7261560c104b8f1d928e7b5bd4`).
- **`haskavel-driver-smtp` (`0.3.0.1`):** Repository-overlay package under `cabal.project.drivers` paired with the patched BSD-3-Clause `vendor/smtp-mail-0.3.0.0/` transport.

### Tested native Hackage consumer entry point

Install the [native toolchain and `libpq` / `zlib` / `openssl` headers](/guide/getting-started#_1-prerequisites), run `cabal update` so your local Hackage index includes `0.3.0.1` (`index-state` at or after `2026-12-13T16:16:24Z`), and build against the published native packages (`haskavel-test`, `haskavel-driver-redis`, and `haskavel-oauth` can be added directly to `build-depends` as needed):

```bash
mkdir -p hello-hackage/app && cd hello-hackage
cat > cabal.project <<'EOF'
packages: .
with-compiler: ghc-9.10.3
EOF
cat > hello-hackage.cabal <<'EOF'
cabal-version: 3.4
name:          hello-hackage
version:       0.1.0.0
license:       MIT
build-type:    Simple

executable hello-hackage
  default-language: GHC2021
  default-extensions: OverloadedStrings
  hs-source-dirs: app
  main-is: Main.hs
  build-depends:
    , base              >= 4.18 && < 4.22
    , haskavel-contract == 0.3.0.1
    , haskavel-core     == 0.3.0.1
    , haskavel-inertia  == 0.3.0.1
EOF
cat > app/Main.hs <<'EOF'
module Main (main) where

import Haskavel.Contract (Patch (..), escapeJsonForScriptTag)
import Haskavel.Inertia (emptyPageRegistry, pageRegistryComponentNames)

main :: IO ()
main =
  putStrLn $
    "Haskavel 0.3.0.1 ready: patch="
      <> show (Set ("SQLite" :: String))
      <> " escaped="
      <> show (escapeJsonForScriptTag "</script>")
      <> " pages="
      <> show (length (pageRegistryComponentNames emptyPageRegistry))
EOF
cabal update
cabal run -v0 hello-hackage
# Haskavel 0.3.0.1 ready: patch=Set "SQLite" escaped="\\u003c/script\\u003e" pages=0
```

### Separate WebAssembly consumer prerequisites (`haskavel-miso-0.3.0.1`)

`haskavel-miso-0.3.0.1` uses a separate WebAssembly compiler and package closure and does not enter native GHC plans. Install the [pinned `ghc-wasm-meta` WASM toolchain](/guide/haskell-frontends) (`wasm32-wasi-ghc 9.12.4.20261206` and `wasm32-wasi-cabal`), run `wasm32-wasi-cabal update`, and include `constraints: miso +aeson -template-haskell, text -simdutf` in your WASM `cabal.project` when depending on `haskavel-contract == 0.3.0.1` and `haskavel-miso == 0.3.0.1`.

## GitHub prerelease downloads and source CLI setup

The [GitHub releases page](https://github.com/georgebuilds/haskavel/releases) provides standalone source archives for `haskavel-contract`, `haskavel-core`, `haskavel-inertia`, `haskavel-test`, `haskavel-cli`, `haskavel-driver-s3`, `haskavel-driver-redis`, `haskavel-oauth`, and `haskavel-miso`. Download `SHA256SUMS.txt` alongside the archives and run `sha256sum -c SHA256SUMS.txt` from the download directory. To build from downloaded archives without Hackage, extract the packages you need and list them together under `packages:` in a Cabal project so Cabal resolves their Haskavel dependencies locally. The CLI uses the native toolchain and Miso uses the WASM overlay. The tagged repository provides the preconfigured build plans, including the SMTP driver and its patched dependency.

For new full-stack applications before the public `v0.3.0.1` Git tag and `haskavel-cli` Hackage upload are verified, follow the [Quickstart](/guide/getting-started) from the repository checkout (`haskavel 0.3.0.1` with `--framework-path`):

```sh
git clone https://github.com/georgebuilds/haskavel.git
cd haskavel
cabal update
cabal build exe:haskavel
CLI_BIN="$(cabal list-bin -v0 exe:haskavel)"
"$CLI_BIN" version
# haskavel 0.3.0.1
"$CLI_BIN" new ../my-publishing-app --framework-path "$PWD"
```

### Build the downloaded archives with the supported freezes

From the directory containing the v0.3.0.0 GitHub release assets, first run `sha256sum -c SHA256SUMS.txt`. For the native CLI, include contract, core, Inertia, test and CLI. The following project builds the five default native packages. See the [driver transport notice](/guide/production-drivers#candidate-transport-dependencies) before using the v0.3.0.0 optional drivers. Install the [native toolchain and libpq headers](/guide/getting-started#_1-prerequisites) before building.

```bash
tag=v0.3.0.0
version=${tag#v}
mkdir native
for package in contract core inertia test cli; do
  tar -xzf "haskavel-$package-$version.tar.gz" -C native
done
curl -fsSL "https://raw.githubusercontent.com/georgebuilds/haskavel/$tag/cabal.project.freeze" -o native/cabal.project.freeze
cat > native/cabal.project <<'PROJECT'
packages: haskavel-*/*.cabal
with-compiler: ghc-9.10.3
index-state: 2026-12-04T01:29:38Z
tests: False
PROJECT
(cd native && cabal build all && cabal run exe:haskavel -- version --json)
```

For the `0.3.0.1` archives, the six published native Hackage libraries (`haskavel-contract`, `haskavel-core`, `haskavel-inertia`, `haskavel-test`, `haskavel-driver-redis`, and `haskavel-oauth`) and `haskavel-cli` validate against `cabal.project.drivers.freeze` and index state `2026-12-12T23:23:31Z` (or newer Hackage index states after `2026-12-13T16:16:24Z` when consuming the published libraries directly from Hackage). The `haskavel-driver-s3` source overlay requires the exact pinned upstream `minio-hs` commit (`3e665784228cba7261560c104b8f1d928e7b5bd4`) and is verified separately from the registry-published group.

Miso uses a separate compiler, freeze and package closure. Install the [pinned WASM toolchain](/guide/haskell-frontends) and run the following from the same download directory.

```bash
tag=v0.3.0.0
version=${tag#v}
mkdir wasm
for package in contract miso; do
  tar -xzf "haskavel-$package-$version.tar.gz" -C wasm
done
curl -fsSL "https://raw.githubusercontent.com/georgebuilds/haskavel/$tag/cabal.project.wasm.freeze" -o wasm/cabal.project.freeze
cat > wasm/cabal.project <<'PROJECT'
packages: haskavel-*/*.cabal
index-state: 2026-12-07T00:50:20Z
constraints: miso +aeson -template-haskell, text -simdutf
tests: False
PROJECT
source "$HOME/.ghc-wasm/env"
(cd wasm && wasm32-wasi-cabal build all)
```

## Package versions and build plans

All ten framework packages share version `{{ pins.releaseVersion }}`. The [package map](/reference/packages) reads each version from its Cabal file.

| Build plan | Packages | Standalone release archives |
| --- | --- | --- |
| Default native (GHC {{ pins.ghc }}) | `haskavel-contract`, `haskavel-core`, `haskavel-inertia`, `haskavel-test`, `haskavel-cli` | Five |
| Native drivers (GHC {{ pins.ghc }}) | `haskavel-driver-s3`, `haskavel-driver-redis`, `haskavel-oauth` | Three |
| Native drivers (GHC {{ pins.ghc }}) | `haskavel-driver-smtp` | Source tag with patched `smtp-mail` |
| WebAssembly (wasm32-wasi GHC 9.12.4.20261206) | `haskavel-miso`, using the shared `haskavel-contract` archive | One additional archive |

The release contains nine standalone archives across these build plans. The WASM compiler and its separate freeze file are documented in [Miso and WebAssembly](/guide/haskell-frontends).

### Registry publication order

Registry publication follows this dependency and tag order, waiting for each required predecessor to appear in the Hackage index before uploading its dependents (steps 1 through 4 are complete and live on Hackage for `0.3.0.1`; steps 5 and 6 remain gated on the final CLI tag release step):

1. `haskavel-contract` (`0.3.0.1` published on Hackage)
2. `haskavel-core` (after `haskavel-contract`; `0.3.0.1` published on Hackage) and `haskavel-miso` in its separate WASM plan (after `haskavel-contract`; `0.3.0.1` published on Hackage)
3. `haskavel-inertia`, `haskavel-driver-redis`, and `haskavel-oauth` (each after `haskavel-core`; `0.3.0.1` published on Hackage)
4. `haskavel-test` (after `haskavel-core` and `haskavel-inertia`; `0.3.0.1` published on Hackage)
5. Create and push the reviewed public Git tag `{{ pins.releaseTag }}` (and the nine release archives with `SHA256SUMS.txt`) on `https://github.com/georgebuilds/haskavel.git`, then verify that `git ls-remote --tags https://github.com/georgebuilds/haskavel.git refs/tags/{{ pins.releaseTag }}` resolves publicly before uploading `haskavel-cli`.
6. `haskavel-cli` (after `haskavel-core` and `haskavel-inertia` are indexed and public tag `{{ pins.releaseTag }}` resolves on GitHub, because standalone `haskavel new <app>` without `--framework-path` writes a `source-repository-package` block pinned to `tag: {{ pins.releaseTag }}`)

`haskavel-driver-s3` is held because its source overlay requires the exact unreleased MinIO commit, and `haskavel-driver-smtp` remains a repository-overlay-only package with its patched `smtp-mail`. Neither held package blocks the steps above. Fresh registry consumers must use a Hackage `index-state` timestamp at or after `2026-12-13T16:16:24Z` so the uploaded `0.3.0.1` libraries are present in the index.

## Source tarballs (`cabal sdist`) and per-package changelogs

Cabal forbids parent-directory traversal (`../CHANGELOG.md`) in `extra-doc-files` during `cabal sdist`. Each framework package therefore stores its own `CHANGELOG.md` and `LICENSE` inside its package directory (`packages/<pkg>/`).

To verify clean `cabal check` (`0` warnings) and inspect the nine native source tarballs locally (the eight native release archives plus repository-overlay `haskavel-driver-smtp`; client-only `haskavel-miso` is packaged separately from `cabal.project.wasm`):

```sh
python3 scripts/verify-release-readiness.py --json-out /tmp/release-readiness.json
```

`scripts/verify-release-readiness.py` builds `cabal sdist` tarballs into a temporary directory for both `cabal.project` and `cabal.project.drivers`, then inspects every archive with Python `tarfile` to confirm:

- `<pkg>-{{ pins.releaseVersion }}/LICENSE` matches the root MIT `LICENSE` byte-for-byte.
- `<pkg>-{{ pins.releaseVersion }}/CHANGELOG.md` is bundled and documents `{{ pins.releaseVersion }}`.
- `haskavel-inertia-{{ pins.releaseVersion }}.tar.gz` bundles all twenty-one `test/Fixtures/Conformance/ic-*.json` conformance fixtures so extracted tarball builds run `cabal test haskavel-inertia-test` offline.
- None of the tarballs leak `.git/`, `.notes/`, `dist-newstyle/`, `node_modules/`, or `.env` files.

The v0.3.0.0 core notification and OAuth integration tests use the tagged repository’s `starter/database/migrations` directory. In 0.3.0.1 both archives carry the PostgreSQL and SQLite migration files, and core also includes its eight compile-failure examples. Release CI extracts contract, core and OAuth into a temporary project and runs the full core and OAuth suites against those package-local fixtures with PostgreSQL configured. For the SQLite-only core suite, add `--test-option=--skip=Postgres` to `cabal test haskavel-core-test`. The PostgreSQL lifecycle tests require the test database described in the [database guide](/guide/database-backends). The v0.3.0.0 CLI tests also rely on workspace module manifests and an application for tinker. In 0.3.0.1 workspace parity runs in repository CI, the CLI tests create an isolated tinker application, and release CI tests the extracted CLI archive before generating the SQLite app.

## Distributing and installing the `haskavel` CLI

Applications scaffolded with `haskavel new` consume the five default framework packages (`haskavel-contract`, `haskavel-core`, `haskavel-inertia`, `haskavel-test`, `haskavel-cli`) through a git `source-repository-package` stanza pinned to tag `{{ pins.releaseTag }}`:

- **From a local checkout (pre-tag or local framework work):** Build `cabal build exe:haskavel` and pass `--framework-path /path/to/haskavel` to `haskavel new my-app`. The generated `cabal.project` references your local checkout and copies `cabal.project.freeze` so builds remain reproducible without network tag fetches.
- **Once the matching GitHub tag exists:** Install or run `haskavel` built from tag `{{ pins.releaseTag }}` (or from Hackage once `haskavel-cli` is uploaded after that public tag resolves) and run `haskavel new my-app` without `--framework-path`. Cabal resolves the five framework subdirectories directly from `https://github.com/georgebuilds/haskavel.git` at `tag: {{ pins.releaseTag }}`.

See [Compatibility and PVP policy](/reference/compatibility#pre-tag-vs-post-tag-haskavel-new-workflows) and [haskavel CLI](/reference/cli) for full command flags and JSON schemas.

## Optional driver overlay and `vendor/smtp-mail-0.3.0.0/` policy

Keeping optional cloud and mail transport dependencies out of the default build plan is a core design invariant:

1. **The seven registry-eligible native packages (`haskavel-contract`, `haskavel-core`, `haskavel-inertia`, `haskavel-test`, `haskavel-cli`, `haskavel-driver-redis`, and `haskavel-oauth`) use Hackage for external dependencies** with zero vendored source packages or Git overrides. In `cabal.project.drivers`, `haskavel-driver-s3` adds a `source-repository-package` pin to upstream `minio-hs` commit `3e665784228cba7261560c104b8f1d928e7b5bd4` until a compatible `minio-hs` release reaches Hackage. Supply the Haskavel packages from the archives, Hackage, or Git tag according to the build plan.
2. **`haskavel-driver-smtp` builds an MIT sdist.** Its repository overlay includes the patched BSD-3-Clause `vendor/smtp-mail-0.3.0.0/` using `crypton-connection`. See the vendor directory’s `PATCH.md` and `LICENSE` for the modifications and copyright notice.

3. **`vendor/smtp-mail-0.3.0.0/` does not enter default `cabal.project` or `cabal.project.freeze`**, enforced on every pull request by both `scripts/audit-plan.py` and `scripts/verify-release-readiness.py`. Adopters enabling SMTP reference both `subdir: packages/haskavel-driver-smtp` and `subdir: vendor/smtp-mail-0.3.0.0` in their `cabal.project` until an upstream Hackage release resolves alongside `minio-hs` without local patches.

## Naming, licensing, security, and trademark policy

- **Settled public naming:** The framework is **Haskavel**, the CLI executable is **`haskavel`**, the GitHub repository is `https://github.com/georgebuilds/haskavel`, and the documentation site is published under `/haskavel/`.
- **MIT License:** Root `LICENSE` and the per-package `LICENSE` files ship the MIT License. By contributing via pull requests, contributors agree to the MIT terms in `CONTRIBUTING.md`.
- **Security disclosures:** Private security reports are handled through GitHub Security Advisories as documented in `SECURITY.md` (`https://github.com/georgebuilds/haskavel/security/advisories/new`).
- **Laravel trademark non-affiliation:** Laravel is a registered trademark of Laravel Holdings Inc. Haskavel is an independent open-source project and is not affiliated with or endorsed by Laravel. This notice is verified across `README.md`, the documentation site banner and footer, and `llms.txt`.

## Automated audit with `scripts/verify-release-readiness.py`

Run both the negative self-test suite and the full repository audit locally:

```sh
python3 scripts/verify-release-readiness.py --selftest
python3 scripts/verify-release-readiness.py --json-out /tmp/release-readiness.json
```

The audit verifies six domains in one pass:

1. Settled `Haskavel` and `haskavel` naming with zero stale brand tokens.
2. MIT `LICENSE`, `SECURITY.md`, `CONTRIBUTING.md`, and Laravel trademark non-affiliation disclaimers.
3. Zero leaked internal planning labels across root docs, `.cabal` files, changelogs, active `docs/` pages, `llms.txt` / `llms-full.txt`, and public Haddock comments in `packages/*/src/`.
4. Native package `cabal check` (`0` warnings), Hackage metadata, and strict PVP bounds.
5. Native package `cabal sdist` tarball integrity (including all 21 conformance fixtures in `haskavel-inertia`).
6. Exact `21 / 21` bijection between [Inertia v3 feature matrix](/reference/inertia-matrix) and `packages/haskavel-inertia/test/Fixtures/Conformance/`, plus `vendor/smtp-mail-0.3.0.0/` isolation.

## Related pages

- [Inertia v3 feature matrix](/reference/inertia-matrix) documents every supported, experimental, and unavailable protocol capability with 1:1 fixture citations.
- [Compatibility and PVP policy](/reference/compatibility) lists the pinned toolchain matrix and PVP compatibility rules.
- [Production drivers (S3 and SMTP)](/guide/production-drivers) walks through enabling and configuring the optional drivers overlay.
