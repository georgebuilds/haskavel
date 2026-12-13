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

Seven `0.3.0.1` library packages are published on Hackage: [`haskavel-contract-0.3.0.1`](https://hackage.haskell.org/package/haskavel-contract-0.3.0.1), [`haskavel-core-0.3.0.1`](https://hackage.haskell.org/package/haskavel-core-0.3.0.1), [`haskavel-inertia-0.3.0.1`](https://hackage.haskell.org/package/haskavel-inertia-0.3.0.1), [`haskavel-test-0.3.0.1`](https://hackage.haskell.org/package/haskavel-test-0.3.0.1), [`haskavel-driver-redis-0.3.0.1`](https://hackage.haskell.org/package/haskavel-driver-redis-0.3.0.1), [`haskavel-oauth-0.3.0.1`](https://hackage.haskell.org/package/haskavel-oauth-0.3.0.1), and WebAssembly [`haskavel-miso-0.3.0.1`](https://hackage.haskell.org/package/haskavel-miso-0.3.0.1) (compiled under the separate `wasm32-wasi-ghc` overlay). For a fresh full-stack application before the public `v0.3.0.1` Git tag and `haskavel-cli` Hackage upload are verified, build `haskavel 0.3.0.1` from the default `main` checkout with `--framework-path` and use the full SQLite scaffold to submit and reload a post in the [Quickstart](https://georgebuilds.github.io/haskavel/guide/getting-started.html) (the earlier [v0.3.0.0 source prerelease](https://github.com/georgebuilds/haskavel/releases/tag/v0.3.0.0) and [v0.1 documentation](https://georgebuilds.github.io/haskavel/v0.1/) remain historical snapshots).

The `0.3.0.1` generated Posts editor uses a per-project `DEMO_EDITOR_PASSWORD` credential in development and disables demo writes in production for both SQLite and PostgreSQL. Create and verify the matching public GitHub tag before uploading `haskavel-cli` to Hackage so standalone `haskavel new` resolves its tagged framework source. The [public distribution guide](https://georgebuilds.github.io/haskavel/guide/public-distribution.html) documents native and WASM consumer setups and package boundaries: `haskavel-driver-s3` is held from Hackage while `cabal.project.drivers` pins an unmerged upstream `minio-hs` Git commit, and `haskavel-driver-smtp` remains a repository-only overlay with patched `vendor/smtp-mail-0.3.0.0/`.

- [HTTP request handling](http-request-handling.md)
- [Activity log](log.md)
