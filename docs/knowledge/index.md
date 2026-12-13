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

For a fresh application, start with the [v0.3.0.0 source prerelease](https://github.com/georgebuilds/haskavel/releases/tag/v0.3.0.0) and use the full SQLite scaffold to submit and reload a post in the [Quickstart](https://georgebuilds.github.io/haskavel/guide/getting-started.html). The [v0.1 documentation](https://georgebuilds.github.io/haskavel/v0.1/) is a historical snapshot.

The workspace targets 0.3.0.1. Its generated Posts editor uses a per-project credential in development and disables demo writes in production for both SQLite and PostgreSQL. During release preparation, use `--framework-path` to scaffold from that checkout. Create and verify the matching public GitHub tag before uploading `haskavel-cli` to Hackage so standalone `haskavel new` resolves its tagged framework source. The [archive build guide](https://georgebuilds.github.io/haskavel/guide/public-distribution.html) gives separate native and WASM freezes and package lists. The candidate S3 transport requires a pinned upstream source commit. Standalone S3 registry publication awaits a compatible upstream dependency.

- [HTTP request handling](http-request-handling.md)
- [Activity log](log.md)
