---
description: Public MIT distribution model for Haskavel v0.1, covering all six framework packages, cabal sdist tarballs, CLI installation, naming and Laravel trademark policy, and isolated optional driver overlays.
---

<script setup lang="ts">
import { data as pins } from '../.vitepress/toolchain.data'
</script>

# Public distribution and packaging

Haskavel releases its MIT-licensed framework packages at aligned version `{{ pins.releaseVersion }}`. The workspace also provides the `haskavel` CLI and a reference `starter/` application. CI verifies the source packages with `scripts/verify-release-readiness.py`, `scripts/check-pvp.py`, `scripts/check-release-plan.py`, and `scripts/audit-plan.py`.

## GitHub prerelease downloads

The [GitHub releases page](https://github.com/georgebuilds/haskavel/releases) provides standalone source archives for `haskavel-contract`, `haskavel-core`, `haskavel-inertia`, `haskavel-test`, `haskavel-cli`, `haskavel-driver-s3`, `haskavel-driver-redis`, `haskavel-oauth`, and `haskavel-miso`. Download `SHA256SUMS.txt` alongside the archives and run `sha256sum -c SHA256SUMS.txt` from the download directory. The GitHub prerelease provides the Haskavel packages while Hackage publication is pending. To build from the archives, extract the packages you need and list them together under `packages:` in a Cabal project so Cabal can resolve their Haskavel dependencies locally. The CLI uses the native toolchain and Miso uses the WASM overlay. The tagged repository provides the preconfigured build plans, including the SMTP driver and its patched dependency.

To install the CLI from the tagged repository using the pinned native toolchain:

```sh
git clone --branch v0.3.0.0 https://github.com/georgebuilds/haskavel.git
cd haskavel
cabal install exe:haskavel
haskavel version
```

## Core and production storage and mail packages

All six reusable packages declare `license: MIT`, `license-file: LICENSE`, `extra-doc-files: CHANGELOG.md`, `tested-with: GHC == {{ pins.ghc }}`, strict PVP lower and upper bounds on every dependency, and complete Hackage metadata (`homepage`, `bug-reports`, and `source-repository head`).

| Package | Build plan | Tarball contents verified by `verify-release-readiness.py` | Distribution notes |
| --- | --- | --- | --- |
| `haskavel-core` | Default (`cabal.project`) | `LICENSE`, `CHANGELOG.md`, `haskavel-core.cabal`, 50 exposed modules | Uses the local `haskavel-contract` package and Hackage dependencies with zero cloud SDKs, SMTP libraries, or copyleft packages. |
| `haskavel-inertia` | Default (`cabal.project`) | `LICENSE`, `CHANGELOG.md`, `haskavel-inertia.cabal`, all 21 `test/Fixtures/Conformance/ic-*.json` files | Framework-agnostic Inertia v3 server adapter without Vue, React, Node.js, or Template Haskell dependencies. |
| `haskavel-test` | Default (`cabal.project`) | `LICENSE`, `CHANGELOG.md`, `haskavel-test.cabal` | SQLite and PostgreSQL test harnesses, query-count assertions, and fakes. |
| `haskavel-cli` | Default (`cabal.project`) | `LICENSE`, `CHANGELOG.md`, `haskavel-cli.cabal`, library and `executable haskavel` | Standalone CLI binary (`new`, `dev`, `tinker`, `migrate*`, `queue:*`, `schedule:*`, `make:*`, `skills:check`). |
| `haskavel-driver-s3` | Drivers overlay (`cabal.project.drivers`) | `LICENSE`, `CHANGELOG.md`, `haskavel-driver-s3.cabal` | Opt-in MIT streaming S3 and MinIO driver using the local `haskavel-core` package and Hackage dependencies. |
| `haskavel-driver-smtp` | Drivers overlay (`cabal.project.drivers`) | `LICENSE`, `CHANGELOG.md`, `haskavel-driver-smtp.cabal` | Opt-in MIT STARTTLS/TLS SMTP driver; pairs with vendored `vendor/smtp-mail-0.3.0.0/` under `cabal.project.drivers` (see policy below). |

## Source tarballs (`cabal sdist`) and per-package changelogs

Cabal forbids parent-directory traversal (`../CHANGELOG.md`) in `extra-doc-files` during `cabal sdist`. Each of the six framework packages therefore stores its own synchronized `CHANGELOG.md` and `LICENSE` inside its package directory (`packages/<pkg>/`).

To verify clean `cabal check` (`0` warnings) and inspect all six source tarballs locally:

```sh
python3 scripts/verify-release-readiness.py --json-out /tmp/release-readiness.json
```

`scripts/verify-release-readiness.py` builds `cabal sdist` tarballs into a temporary directory for both `cabal.project` and `cabal.project.drivers`, then inspects every archive with Python `tarfile` to confirm:

- `<pkg>-{{ pins.releaseVersion }}/LICENSE` matches the root MIT `LICENSE` byte-for-byte.
- `<pkg>-{{ pins.releaseVersion }}/CHANGELOG.md` is bundled and documents `{{ pins.releaseVersion }}`.
- `haskavel-inertia-{{ pins.releaseVersion }}.tar.gz` bundles all twenty-one `test/Fixtures/Conformance/ic-*.json` conformance fixtures so extracted tarball builds run `cabal test haskavel-inertia-test` offline.
- None of the tarballs leak `.git/`, `.notes/`, `dist-newstyle/`, `node_modules/`, or `.env` files.

## Distributing and installing the `haskavel` CLI

Applications scaffolded with `haskavel new` consume the four core packages (`haskavel-core`, `haskavel-inertia`, `haskavel-test`, `haskavel-cli`) through a git `source-repository-package` stanza pinned to tag `{{ pins.releaseTag }}`:

- **From a local checkout (pre-tag or local framework work):** Build `cabal build exe:haskavel` and pass `--framework-path /path/to/haskavel` to `haskavel new my-app`. The generated `cabal.project` references your local checkout and copies `cabal.project.freeze` so builds remain reproducible without network tag fetches.
- **From a published GitHub tag (`{{ pins.releaseTag }}`):** Install or run `haskavel` built from tag `{{ pins.releaseTag }}` and run `haskavel new my-app` without `--framework-path`. Cabal resolves the four core subdirectories directly from `https://github.com/georgebuilds/haskavel.git` at `tag: {{ pins.releaseTag }}`.

See [Compatibility and PVP policy](/reference/compatibility#pre-tag-vs-post-tag-haskavel-new-workflows) and [haskavel CLI](/reference/cli) for full command flags and JSON schemas.

## Optional driver overlay and `vendor/smtp-mail-0.3.0.0/` policy

Keeping optional cloud and mail transport dependencies out of the default build plan is a core design invariant:

1. **The native packages without SMTP use Hackage for external dependencies** with zero vendored source packages. Supply the Haskavel packages from the archives or Git tag.
2. **`haskavel-driver-smtp` builds a clean MIT `cabal sdist` tarball**, while its `cabal.project.drivers` overlay pins locally patched BSD-3-Clause `vendor/smtp-mail-0.3.0.0/` to stay compatible with frozen `network >= 3.2.10` and `minio-hs-1.7.0` (`tls-1.6.0`). See `vendor/smtp-mail-0.3.0.0/PATCH.md` and `vendor/smtp-mail-0.3.0.0/LICENSE` for exact patch notes and upstream copyright attribution.
3. **`vendor/smtp-mail-0.3.0.0/` does not enter default `cabal.project` or `cabal.project.freeze`**, enforced on every pull request by both `scripts/audit-plan.py` and `scripts/verify-release-readiness.py`. Adopters enabling SMTP reference both `subdir: packages/haskavel-driver-smtp` and `subdir: vendor/smtp-mail-0.3.0.0` in their `cabal.project` until an upstream Hackage release resolves alongside `minio-hs` without local patches.

## Naming, licensing, security, and trademark policy

- **Settled public naming:** The framework is **Haskavel**, the CLI executable is **`haskavel`**, the GitHub repository is `https://github.com/georgebuilds/haskavel`, and the documentation site is published under `/haskavel/`.
- **MIT License:** Root `LICENSE` and all six per-package `LICENSE` files ship the MIT License. By contributing via pull requests, contributors agree to the MIT terms in `CONTRIBUTING.md`.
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
4. Six-package `cabal check` (`0` warnings), Hackage metadata, and strict PVP bounds.
5. Six-package `cabal sdist` tarball integrity (including all 21 conformance fixtures in `haskavel-inertia`).
6. Exact `21 / 21` bijection between [Inertia v3 feature matrix](/reference/inertia-matrix) and `packages/haskavel-inertia/test/Fixtures/Conformance/`, plus `vendor/smtp-mail-0.3.0.0/` isolation.

## Related pages

- [Inertia v3 feature matrix](/reference/inertia-matrix) documents every supported, experimental, and unavailable protocol capability with 1:1 fixture citations.
- [Compatibility and PVP policy](/reference/compatibility) lists the pinned toolchain matrix and PVP compatibility rules.
- [Production drivers (S3 and SMTP)](/guide/production-drivers) walks through enabling and configuring the optional drivers overlay.
