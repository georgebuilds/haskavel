---
description: Understand how Haskavel keeps the default MIT workspace (five framework packages plus the reference starter) free of cloud SDKs via cabal.project.drivers, wires extensions deterministically through Haskavel.Extension, and audits plans and licenses in CI.
---

# Packages and optional driver isolation

Full-stack web frameworks accumulate heavy optional integrations over time: S3 object stores, SMTP/HTTP mail providers, and external queue or cache clients. Pulling cloud SDKs into the default workspace inflates cold builds, adds dozens of transitive dependencies, and introduces non-MIT license complexity for developers who only need local disk storage and a SQL database.

## Default MIT workspace versus `cabal.project.drivers`

The root `cabal.project` builds five MIT-licensed framework packages plus the reference starter application with `flags: -with-s3 -with-smtp -with-redis -with-oauth`:

| Package | Path | Responsibility |
| --- | --- | --- |
| `haskavel-contract` | `packages/haskavel-contract` | Pure zero-C shared contract DSL (`Haskavel.Contract`, `Haskavel.Contract.Validation`) reused across native GHC and `wasm32-wasi` |
| `haskavel-core` | `packages/haskavel-core` | Core runtime (depending on `haskavel-contract`): config, lifecycle, `AppM`/`WebM`, re-exported contracts, routing, `TxM`/data, migrations, auth, policies, security, uploads, typed mail, workflows, dev reload runtime |
| `haskavel-inertia` | `packages/haskavel-inertia` | Frontend-agnostic Inertia v3 server adapter (`Page`, `PageRegistry`, `InertiaRuntime`, browser CSRF combinators) |
| `haskavel-test` | `packages/haskavel-test` | Fakes (`FakeClock`, `InMemoryStorage`, `CapturingLogger`), `Haskavel.Test.Mail`, PostgreSQL/SQLite fixtures, factories, and `assertMaxQueries` |
| `haskavel-cli` | `packages/haskavel-cli` | Unified `haskavel` CLI (`new`, `dev`, `tinker`, `make:*`, `route:list`, `contract:generate`, `migrate*`, `workflow:*`, `skills:check`) |
| `application` | `starter` | Reference multi-user team publishing application |

Optional native drivers and integrations live outside the default graph in an explicit overlay file (`cabal.project.drivers`, while client-only `haskavel-miso` lives in `cabal.project.wasm`) guarded by manual Cabal flags:

```text
import: cabal.project

packages:
  packages/haskavel-driver-s3
  packages/haskavel-driver-smtp
  packages/haskavel-driver-redis
  packages/haskavel-oauth
  vendor/smtp-mail-0.3.0.0

package application
  flags: +with-s3 +with-smtp +with-redis +with-oauth
```

Building the overlay uses a separate build directory (`--project-file=cabal.project.drivers --builddir=dist-newstyle-drivers`) so the default build cache stays untouched and lightweight.

## Deterministic wiring with `Haskavel.Extension`

Instead of implicit runtime service providers that mutate global state, reusable packages and optional drivers expose a typed `Extension` value (`Haskavel.Extension`) combined via `composeExtensions`:

- **Configuration (`extConfig`)**: Contributes applicative `EnvReader` validators so missing or malformed extension env keys report together at startup.
- **Scoped startup (`extAcquire`)**: Acquires handles inside the application's `ResourceScope` and registers LIFO cleanups so shutdown and `haskavel dev` rebuilds release resources cleanly.
- **HTTP mounts (`extRoutes`)**: Declares `MountedWai` prefixes checked for collisions by `validateMountedPrefixes` and listed in `haskavel route:list`.
- **CLI commands (`extCommands`)**: Contributes typed `CliCommand` subcommands (such as `storage:s3-status`) discovered automatically by `haskavel`.
- **SQL migrations (`extMigrations`)**: Supplies `MigrationSource` directories or embedded SQL files merged into global version ordering via `withExtensionMigrations`.

Because `Haskavel.Extension` sits at Layer 2 of `haskavel-core`'s strict downward import DAG (zero `.hs-boot` files), extensions integrate without creating circular imports.

## Automated CI plan and license enforcement (`scripts/audit-plan.py`)

Boundary rules are enforced mechanically in `.github/workflows/ci.yml` on every pull request and push to `main`:

- `python3 scripts/audit-plan.py --plan dist-newstyle/cache/plan.json` fails CI if any cloud SDK (`amazonka*`, `minio-hs`, `aws*`), any `haskavel-driver-*` package, or any incompatible license enters the default build plan.
- The `drivers-check` job separately builds `cabal.project.drivers`, audits it with `--allow-cloud --allow-mpl`, and runs `--check-freeze-parity cabal.project.freeze cabal.project.drivers.freeze` to prove enabling an optional driver does not silently alter shared package versions.

## Deep-dive guides

- [Packages and extensions](/guide/packages-and-extensions) shows the exact build, overlay, and audit commands.
- [Architecture and package layers](/concepts/architecture) details the Layer 0 through Layer 4 import hierarchy.
- [Package a reusable extension](/cookbook/reusable-extension) walks through authoring a custom `Extension` end to end.
- [Package map](/reference/packages) lists every exposed module read live from the repository `.cabal` files.
