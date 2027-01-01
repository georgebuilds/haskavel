---
okf_version: "0.3"
title: "Haskavel Knowledge Bundle"
description: "Runtime and integration contracts for the Haskavel framework."
x-knopher:
  require_version: "0.3"
  require_root_fields: [title, description]
  require_fields: [title, tags, generated.at]
  require_extension_prefix: true
  check_orphans: true
  check_index_coverage: true
  fail_on_unresolved: true
---

# Haskavel Knowledge Bundle

The `v0.3.0.2` source prerelease uses GHC 9.12.5 and offers nine checksummed Cabal archives. The source and registry install commands are in the [public distribution guide](https://georgebuilds.github.io/haskavel/guide/public-distribution.html).

Eight `0.3.0.2` packages are published on Hackage: [`haskavel-contract-0.3.0.2`](https://hackage.haskell.org/package/haskavel-contract-0.3.0.2), [`haskavel-core-0.3.0.2`](https://hackage.haskell.org/package/haskavel-core-0.3.0.2), [`haskavel-inertia-0.3.0.2`](https://hackage.haskell.org/package/haskavel-inertia-0.3.0.2), [`haskavel-test-0.3.0.2`](https://hackage.haskell.org/package/haskavel-test-0.3.0.2), [`haskavel-cli-0.3.0.2`](https://hackage.haskell.org/package/haskavel-cli-0.3.0.2), [`haskavel-driver-redis-0.3.0.2`](https://hackage.haskell.org/package/haskavel-driver-redis-0.3.0.2), [`haskavel-oauth-0.3.0.2`](https://hackage.haskell.org/package/haskavel-oauth-0.3.0.2), and WebAssembly [`haskavel-miso-0.3.0.2`](https://hackage.haskell.org/package/haskavel-miso-0.3.0.2) (compiled under the separate `wasm32-wasi-ghc` overlay). For a fresh full-stack application, install `haskavel-cli-0.3.0.2` from Hackage (`cabal install -w ghc-9.12.5 haskavel-cli-0.3.0.2`), run `haskavel new` against the public [v0.3.0.2 prerelease tag](https://github.com/georgebuilds/haskavel/releases/tag/v0.3.0.2), and use the full SQLite scaffold to submit and reload a post in the [Quickstart](https://georgebuilds.github.io/haskavel/guide/getting-started.html). The [v0.1 documentation](https://georgebuilds.github.io/haskavel/v0.1/) remains a historical snapshot.

The `0.3.0.2` generated Posts editor uses a per-project `DEMO_EDITOR_PASSWORD` credential in development and disables demo writes in production for both SQLite and PostgreSQL. Create and verify the matching public GitHub tag before uploading `haskavel-cli` to Hackage so standalone `haskavel new` resolves its tagged framework source. The [public distribution guide](https://georgebuilds.github.io/haskavel/guide/public-distribution.html) documents native and WASM consumer setups and package boundaries: `haskavel-driver-s3` is held from Hackage while `cabal.project.drivers` pins an unmerged upstream `minio-hs` Git commit, and `haskavel-driver-smtp` remains a repository-only overlay with patched `vendor/smtp-mail-0.3.0.0/`.

- [HTTP request handling](http-request-handling.md)
- [OAuth ID token algorithms](oauth-id-token-algorithms.md)
- [OAuth sign-in identity](oauth-sign-in-identity.md)
- [Source toolchain and service compatibility](source-toolchain.md)
- [TOTP enrolments](totp-enrolments.md)
- [Activity log](log.md)
