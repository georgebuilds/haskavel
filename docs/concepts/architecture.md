---
description: How Laravel Haskell is split into six MIT-licensed Cabal packages, why the core stays free of cloud SDKs, how modules inside laravel-hs-core import strictly downward, and how optional drivers join through an overlay project.
---

# Architecture and package layers

Laravel Haskell borrows Laravel's conventions, not its runtime model. A Laravel application resolves services from a container at runtime. A Laravel Haskell application wires explicit values together in one composition root and lets GHC check every connection. This page explains the shape that results: a handful of packages, a strict import order inside the core, and optional drivers that never enter the default build.

## The request path

The responsibilities below are listed in the order a request meets them. They describe ownership, not the exact middleware order.

```text
Browser (Vue page, HTML form, or API client)
  │
  ▼
WAI and Warp ─────────────── withMaxRequestBody, withRequestTimeout, trackInFlightMiddleware
  │
  ▼
mountSubApp ──────────────── MountedWai prefixes from extensions and the application
  │
  ▼
Servant NamedRoutes ──────── Routes.Web (InertiaGet, BrowserPut, BrowserDelete)
  │                          Routes.Api (ReqBody, ViaContract responses)
  ▼
Handlers ─────────────────── WebM (sessions, CSRF, flash) or AppM (stateless JSON)
  │
  ├── Pure domain rules ──── Domain.Posts: mkPostTitle, publishPost
  │
  └── transaction ────────── TxM: one connection, one transaction
          │
          ▼
      Persistent and Esqueleto ──► PostgreSQL
```

The composition root is `starter/app/Application.hs`. It is the only module that imports both the route declarations and the controllers. It builds the Servant server, hoists `WebM` and `AppM` handlers into Servant's `Handler`, mounts WAI sub-applications, and wraps the result in the timeout and body-limit middleware.

## Six packages, one repository

The workspace is a single Git repository with a small number of Cabal packages. Each package exists because something needs to depend on it independently or because its build cost needs isolating:

| Package | Path | Depends on | Why it is separate |
| --- | --- | --- | --- |
| `laravel-hs-core` | `packages/laravel-hs-core` | Hackage only | The runtime every application needs: config, lifecycle, `AppM`, contracts, routing metadata, data layer, sessions, and the dev runtime. |
| `laravel-hs-inertia` | `packages/laravel-hs-inertia` | `laravel-hs-core` | A server-side Inertia v3 adapter. It does not depend on Vue, React, or Node.js, so a future React starter can reuse it. |
| `laravel-hs-test` | `packages/laravel-hs-test` | core, inertia | Fakes, PostgreSQL fixtures, factories, and compile-fail helpers. Applications depend on it only from test suites. |
| `laravel-hs-cli` | `packages/laravel-hs-cli` | core, inertia | The `laravel-hs` executable and command library. It does not depend on the starter. |
| `application` | `starter` | core, inertia, cli (and test for tests) | The reference Laravel-shaped application. It is the template for new projects. |
| `laravel-hs-driver-s3` | `packages/laravel-hs-driver-s3` | core, `minio-hs` | An optional storage driver that proves cloud SDKs can stay out of the default plan. |

Five packages appear in the root `cabal.project`. The driver joins only through `cabal.project.drivers`. The [package map](/reference/packages) lists every exposed module, read live from the `.cabal` files.

::: tip Dependencies point inward
`laravel-hs-cli` can run `route:list` and `contract:generate` for any project because it never imports project code. The starter passes its route inventory, page registry, and contract declarations into `Laravel.Cli.Command` values inside its own `exe:starter-cli`. `laravel-hs` then finds that executable and delegates to it. See [the CLI reference](/reference/cli#project-discovery-and-delegation).
:::

## Why the core stays free of cloud SDKs

Laravel's "batteries included" promise is easy to misread as "every application compiles every integration." In Haskell that would be expensive: the Stage 0 footprint measurements showed that adding the S3 driver to a cold macOS build added 30 packages and 48 seconds, and on the Linux reference machine it added 31 packages and 713 seconds.

The workspace enforces the boundary mechanically rather than by convention:

- `cabal.project` lists five packages and sets `flags: -with-s3` on the starter.
- `scripts/audit-plan.py --plan dist-newstyle/cache/plan.json` fails if the resolved plan contains a cloud SDK, any `laravel-hs-driver-*` package, or a license outside the permissive MIT-compatible set.
- CI runs that audit on macOS and Linux for every pull request and every push to `main`, and separately builds and audits the driver overlay with `--allow-cloud --allow-mpl`.
- `--check-freeze-parity cabal.project.freeze cabal.project.drivers.freeze` proves that adding a driver does not silently change the version of any shared dependency.

Every framework package, the starter, and these docs are MIT licensed, matching Laravel, Inertia, and Vue.

## The optional driver overlay

`cabal.project.drivers` imports the default project and adds the driver package:

```text
import: cabal.project

packages:
  packages/laravel-hs-driver-s3

package application
  flags: +with-s3
```

With the flag on, the starter compiles with `-DWITH_S3_DRIVER`, and `starterExtensionList` registers `s3Extension`. That one value contributes a config validator for the `S3_*` keys, a scoped acquisition hook, and a `storage:s3-status` CLI command. Nothing else in the application changes. Build the overlay into its own directory so the two plans never share a cache:

```sh
cabal build all --project-file=cabal.project.drivers --builddir=dist-newstyle-drivers
```

::: warning The S3 driver is an isolation proof
`Laravel.Driver.S3` proves that a driver can be wired, configured, and audited in isolation. Its `newS3Storage` capability does not upload objects yet. Production storage operations are Stage 3 work on the [roadmap](/reference/roadmap).
:::

## Import layers inside `laravel-hs-core`

A framework core that grows square by square can drift into import cycles. `laravel-hs-core` prevents that with a strict downward import order and zero `.hs-boot` files. The layers below reflect the real imports in the current source:

| Layer | Modules | May import |
| --- | --- | --- |
| 0: leaves | `Laravel.Auth`, `Laravel.Contract`, `Laravel.Jobs`, `Laravel.Services`, `Laravel.Views`, `Laravel.Config.Secret`, `Laravel.Core.Dev.BootStore`, `Laravel.Data.Tx.Internal` | Hackage packages only |
| 1: primitives | `Laravel.Config`, `Laravel.Core.Lifecycle`, `Laravel.Web.Session`, `Laravel.Data.Tx` | Layer 0 |
| 2: extension hook | `Laravel.Extension` | `Laravel.Config` and `Laravel.Core.Lifecycle` only |
| 3: subsystems | `Laravel.Core.App`, `Laravel.Routing`, `Laravel.Contract.TypeScript`, `Laravel.Data`, `Laravel.Data.Migrations`, `Laravel.Data.SchemaCheck`, `Laravel.Core.Dev` | Layers 0 to 2 and earlier subsystems |
| 4: convenience | `Laravel.Prelude` | Anything below; nothing inside the core imports it |

Two consequences are worth knowing:

1. `Laravel.Extension` cannot see `Laravel.Core.App` or `Laravel.Routing`. That is why `MountedWai` lives in `Laravel.Extension` and `Laravel.Routing` re-exports it, and why extension hooks receive a `CoreConfig` and a `ResourceScope` rather than a full `AppEnv`.
2. `Laravel.Core.Dev.BootStore` is a leaf. The reload supervisor restarts GHCi whenever this module recompiles, so keeping it free of other framework imports means ordinary framework edits do not force a restart. See [Reloads and module boundaries](/concepts/reload-and-module-boundaries).

## A Laravel-shaped application directory

The starter is an ordinary Cabal package whose library is rooted at `app/`. Directory names follow Laravel so the layout is familiar, but every module is a normal Haskell module listed in `application.cabal`:

| Path | Module | Laravel counterpart |
| --- | --- | --- |
| `app/Application.hs` | `Application` | `bootstrap/app.php` and service providers |
| `app/Config.hs` | `Config` | `config/*.php` |
| `app/Routes/Web.hs`, `app/Routes/Api.hs` | `Routes.Web`, `Routes.Api` | `routes/web.php`, `routes/api.php` |
| `app/Http/Controllers/Posts.hs` | `Http.Controllers.Posts` | `app/Http/Controllers/PostController.php` |
| `app/Http/Requests/StorePost.hs` | `Http.Requests.StorePost` | `app/Http/Requests/StorePostRequest.php` and API resources |
| `app/Domain/Posts.hs` | `Domain.Posts` | Domain logic that Laravel often keeps on the model |
| `app/Models/Accounts.hs`, `app/Models/Publishing.hs` | `Models.Accounts`, `Models.Publishing` | `app/Models/*.php` |
| `app/Policies/Post.hs` | `Policies.Post` | `app/Policies/PostPolicy.php` |
| `app/Dev.hs` | `Dev` | `php artisan tinker` helpers |
| `database/migrations/*.sql` | (SQL files) | `database/migrations/*.php` |
| `database/seeders/Database/Seeders/Starter.hs` | `Database.Seeders.Starter` | `database/seeders/DatabaseSeeder.php` |
| `cmd/Main.hs`, `cmd/CliMain.hs` | `exe:application`, `exe:starter-cli` | `public/index.php`, `artisan` |

The library, both executables, and the test suite share one compiled `app/` library. That is what lets `cabal repl`, the CLI, the server, and the tests run exactly the same code.

## Shared language defaults

The starter enables a small, consistent set of GHC extensions through a `common shared-opts` stanza so every module reads the same way: `DataKinds`, `DerivingStrategies`, `DerivingVia`, `DuplicateRecordFields`, `NoFieldSelectors`, `OverloadedRecordDot`, `OverloadedStrings`, `StrictData`, and `TypeFamilies`, under `GHC2021` with `-Wall` and related warnings.

In practice this means:

- Record fields are read with dot syntax (`env.config.server.port`), and two records can share a field name such as `id` or `title`.
- `StrictData` makes record fields strict by default, which avoids building up lazy thunks in long-lived values.
- Persistent model modules re-enable `FieldSelectors` locally because the Template Haskell it generates expects selector functions.

## Related pages

- [AppM, WebM, and TxM](/concepts/appm-webm-txm) explains the three monads on the request path.
- [Packages and extensions](/guide/packages-and-extensions) covers the root build, audit, and driver commands.
- [Package map](/reference/packages) lists every module in every package.
