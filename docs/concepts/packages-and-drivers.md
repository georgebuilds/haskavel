---
description: Understand how Haskavel keeps the five-package MIT default workspace free of cloud SDKs via cabal.project.drivers, wires extensions deterministically through Haskavel.Extension, and audits plans and licenses in CI.
---

# Packages and optional driver isolation

Full-stack web frameworks accumulate heavy optional integrations over time: S3 object stores, SMTP/HTTP mail providers, and external queue or cache clients. Pulling cloud SDKs into the default workspace inflates cold builds, adds dozens of transitive dependencies, and introduces non-MIT license complexity for developers who only need local disk storage and a SQL database.

## Five-package MIT default workspace versus `cabal.project.drivers`

The root `cabal.project` builds exactly five MIT-licensed packages with `flags: -with-s3`:

| Package | Path | Responsibility |
| --- | --- | --- |
| `haskavel-core` | `packages/haskavel-core` | Core runtime: config, lifecycle, `AppM`/`WebM`, contracts, routing, `TxM`/data, migrations, auth, policies, security, uploads, typed mail, dev reload runtime |
| `haskavel-inertia` | `packages/haskavel-inertia` | Frontend-agnostic Inertia v3 server adapter (`Page`, `PageRegistry`, `InertiaRuntime`, browser CSRF combinators) |
| `haskavel-test` | `packages/haskavel-test` | Fakes (`FakeClock`, `InMemoryStorage`, `CapturingLogger`), `Haskavel.Test.Mail`, PostgreSQL/SQLite fixtures, factories, and `assertMaxQueries` |
| `haskavel-cli` | `packages/haskavel-cli` | Unified `haskavel` CLI (`new`, `dev`, `tinker`, `make:*`, `route:list`, `contract:generate`, `migrate*`, `skills:check`) |
| `application` | `starter` | Reference multi-user team publishing application |

Optional cloud or third-party drivers live outside the default graph in an explicit overlay file (`cabal.project.drivers`) guarded by manual Cabal flags:

```text
import: cabal.project

packages:
  packages/haskavel-driver-s3

package application
  flags: +with-s3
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
