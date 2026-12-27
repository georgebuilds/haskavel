---
type: "concept"
title: "Source toolchain and service compatibility"
tags: ["build", "deployment", "postgresql", "frontend"]
generated:
  by: "workflow:compatibility"
  at: "2026-12-27T00:00:00Z"
---

# Source toolchain and service compatibility

The native source checkout uses GHC 9.12.5 and cabal-install 3.18.2.0. The native and optional drivers projects resolve at one Hackage index state and pin identical versions for shared dependencies. GHC 9.14 introduces `base` 4.22 and is outside the current package bounds. The `v0.3.0.2` source prerelease uses these native pins. The `v0.3.0.1` scaffold retains GHC 9.10.3. The Miso overlay has a separate compiler, Hackage snapshot, and freeze.

The release builder and non-root runtime both use Debian 13. Cold builds retry transient GHCup download failures with the same checksum verification. PostgreSQL 16 and 19 run the data, migration, and lease integration suite. The disposable major-version rehearsal tests archive restore and rollback with an account, a session, and an expired lease. Production Compose uses PostgreSQL 16, with Valkey 8 available under its opt-in profile. CI exercises Valkey 8 and 9 using the same cache, session, rate limit, and Pub/Sub suite.

Source-generated Vue and React starters use Vite 8 and require Node 22.12+ or Node 20.19+ on the Node 20 line. Vue uses TypeScript 6 because the installed Volar packages require TypeScript below 7. React initializes Fast Refresh from the entry module and loads page modules on demand.
