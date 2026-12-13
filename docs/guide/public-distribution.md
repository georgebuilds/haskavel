---
description: Haskavel's MIT source prereleases, Cabal archives and CLI installation, with package and optional driver details.
---

<script setup lang="ts">
import { data as pins } from '../.vitepress/toolchain.data'
</script>

# Public distribution and packaging

This checkout prepares the MIT-licensed framework packages at aligned version `{{ pins.releaseVersion }}`. The workspace also provides the `haskavel` CLI and a reference `starter/` application. CI verifies the source packages with `scripts/verify-release-readiness.py`, `scripts/check-pvp.py`, `scripts/check-release-plan.py`, and `scripts/audit-plan.py`.

## GitHub prerelease downloads

The [GitHub releases page](https://github.com/georgebuilds/haskavel/releases) provides standalone source archives for `haskavel-contract`, `haskavel-core`, `haskavel-inertia`, `haskavel-test`, `haskavel-cli`, `haskavel-driver-s3`, `haskavel-driver-redis`, `haskavel-oauth`, and `haskavel-miso`. Download `SHA256SUMS.txt` alongside the archives and run `sha256sum -c SHA256SUMS.txt` from the download directory. The GitHub prerelease provides the Haskavel packages while Hackage publication is pending. To build from the archives, extract the packages you need and list them together under `packages:` in a Cabal project so Cabal can resolve their Haskavel dependencies locally. The CLI uses the native toolchain and Miso uses the WASM overlay. The tagged repository provides the preconfigured build plans, including the SMTP driver and its patched dependency.

For new applications use the [Quickstart](/guide/getting-started) from the recommended GitHub prerelease. To put the CLI on your PATH from the same tag:

```sh
git clone --branch v0.3.0.0 https://github.com/georgebuilds/haskavel.git
cd haskavel
cabal update
cabal install exe:haskavel
haskavel version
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

For the 0.3.0.1 review artifacts, the native registry-compatible group under verification adds `haskavel-driver-redis` and `haskavel-oauth` to those five packages. Use the candidate's `cabal.project.drivers.freeze` and index state `2026-12-12T23:23:31Z`. Its S3 source overlay requires the exact unreleased MinIO commit. The registry-compatible group and the source-only S3 plan are verified separately. All registry publication awaits the release decision.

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

When the release decision permits registry publication, publish in this dependency and tag order, waiting for each required predecessor to appear in the Hackage index before uploading its dependents:

1. `haskavel-contract`
2. `haskavel-core` (after `haskavel-contract`) and `haskavel-miso` in its separate WASM plan (after `haskavel-contract`)
3. `haskavel-inertia`, `haskavel-driver-redis`, and `haskavel-oauth` (each after `haskavel-core`)
4. `haskavel-test` (after `haskavel-core` and `haskavel-inertia`)
5. Create and push the reviewed public Git tag `{{ pins.releaseTag }}` (and the nine release archives with `SHA256SUMS.txt`) on `https://github.com/georgebuilds/haskavel.git`, then verify that `git ls-remote --tags https://github.com/georgebuilds/haskavel.git refs/tags/{{ pins.releaseTag }}` resolves publicly before uploading `haskavel-cli`.
6. `haskavel-cli` (after `haskavel-core` and `haskavel-inertia` are indexed and public tag `{{ pins.releaseTag }}` resolves on GitHub, because standalone `haskavel new <app>` without `--framework-path` writes a `source-repository-package` block pinned to `tag: {{ pins.releaseTag }}`)

`haskavel-driver-s3` is held because its source overlay requires the exact unreleased MinIO commit, and `haskavel-driver-smtp` remains a repository-overlay-only package with its patched `smtp-mail`. Neither held package blocks the steps above. Fresh registry consumers must use a Hackage `index-state` timestamp that includes the uploaded packages. Recheck Hackage package-name ownership immediately before the first upload; none of the Haskavel package names exists on Hackage as of the 0.3.0.1 candidate.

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
