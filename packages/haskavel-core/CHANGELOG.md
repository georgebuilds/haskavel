# Revision history for haskavel-core

## 0.2.0.0 -- 2026-12-06

* Aligned with the `0.2.0.0` lockstep release train alongside constructor- and field-aware PVP verification.
* Added external driver seams (`SharedExternal` in `CacheBackendScope`, `*External` constructors on `CacheDriverMode`, `RateLimitDriverMode`, and `SessionDriver`), `rateLimitFailClosed`, `SessionStoreUnavailable` HTTP `503` handling, `readyzWaiAppWithProbes`, and `withRateLimitMiddlewareWithPolicy`.

## 0.1.0.0 -- 2026-12-06

* Initial public-beta release of `haskavel-core` (38 exposed modules).
* Provides concrete `AppM`, `WebM`, and single-connection `TxM` monads, applicative `EnvReader` configuration with redacted `Secret` and `DatabaseUrl` newtypes, `ResourceScope` LIFO lifecycle cleanup, and graceful shutdown handling.
* Ships Servant `NamedRoutes` helpers, `Haskavel.Extension` composition, single-source `HasContract`/`ViaContract` JSON and TypeScript codecs, `Haskavel.Validation` with 3-state `Patch`, dual PostgreSQL 16 and SQLite 3 data/migration/drift layers, authentication, sessions, policies, CSRF/security middleware, streaming uploads, typed mail capture, durable background jobs, advisory-lock scheduling, typed caching, shared rate limiting, correlated JSON observability, `/healthz` + `/readyz` probes, and Vite 6 view helpers.
* See the repository root changelog for the full cross-package release summary: https://github.com/georgebuilds/haskavel/blob/main/CHANGELOG.md
