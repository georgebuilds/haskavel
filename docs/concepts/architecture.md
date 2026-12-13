---
description: How Haskavel organizes its ten MIT-licensed framework packages and reference starter application, why the default plan stays free of cloud SDKs, how modules inside haskavel-core import strictly downward, and how optional drivers join through an overlay project.
---

# Architecture and package layers

Haskavel borrows Laravel's conventions, not its runtime model. A Laravel application resolves services from a container at runtime. A Haskavel application wires explicit values together in one composition root and lets GHC check every connection. This page explains the shape that results: a handful of packages, a strict import order inside the core, and optional drivers that never enter the default build.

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

## Ten framework packages and the reference starter

The workspace is a single Git repository with ten MIT-licensed framework packages and one reference starter application. Each package exists because something needs to depend on it independently or because its build cost or target toolchain needs isolating:

| Package | Path | Depends on | Why it is separate |
| --- | --- | --- | --- |
| `haskavel-contract` | `packages/haskavel-contract` | Hackage only (zero C libraries) | Pure shared contract DSL (`Haskavel.Contract`, `Haskavel.Contract.Validation`) reused across native GHC and `wasm32-wasi`. |
| `haskavel-core` | `packages/haskavel-core` | `haskavel-contract` | The runtime every native application needs: config, lifecycle, `AppM`, re-exported contracts, routing metadata, SQLite/PostgreSQL data layer, sessions, queues, workflows, and the dev runtime. |
| `haskavel-inertia` | `packages/haskavel-inertia` | `haskavel-core` | A server-side Inertia v3 adapter without Vue, React, or Node.js dependencies, shared by Vue 3 and React 19 frontends. |
| `haskavel-test` | `packages/haskavel-test` | `haskavel-core`, `haskavel-inertia` | Fakes, SQLite and PostgreSQL fixtures, query-count assertions, and compile-fail helpers. Applications depend on it only from test suites. |
| `haskavel-cli` | `packages/haskavel-cli` | `haskavel-core`, `haskavel-inertia` | The `haskavel` executable and command library. It does not depend on the starter. |
| `application` | `starter` | `haskavel-core`, `haskavel-inertia`, `haskavel-cli` (and `haskavel-test` for tests) | The reference Laravel-shaped application. It is the template baseline for new projects. |
| `haskavel-driver-s3` | `packages/haskavel-driver-s3` | `haskavel-core`, `minio-hs` | Optional streaming S3 and MinIO storage driver isolated under `cabal.project.drivers`. |
| `haskavel-driver-smtp` | `packages/haskavel-driver-smtp` | `haskavel-core`, `smtp-mail` (and `haskavel-test` for tests) | Optional STARTTLS/TLS SMTP mail driver isolated under `cabal.project.drivers`. |
| `haskavel-driver-redis` | `packages/haskavel-driver-redis` | `haskavel-core`, `hedis` | Optional Redis and Valkey 8 cache, session, rate-limit, and Pub/Sub broadcast driver isolated under `cabal.project.drivers`. |
| `haskavel-oauth` | `packages/haskavel-oauth` | `haskavel-core` | Optional PKCE OAuth2 and JWKS-verified OIDC social login integration isolated under `cabal.project.drivers`. |
| `haskavel-miso` | `packages/haskavel-miso` | `haskavel-contract`, `miso` | Opt-in `arch(wasm32)` client-only Miso hydration, CSRF fetch, and `Patch` helpers built under `cabal.project.wasm`. |

Five framework packages plus `starter` appear in the root `cabal.project`. The four optional native integrations join only through `cabal.project.drivers`, and `haskavel-miso` builds under `cabal.project.wasm`. The [package map](/reference/packages) lists every exposed module, read live from the `.cabal` files.

::: tip Dependencies point inward
`haskavel-cli` can run `route:list` and `contract:generate` for any project because it never imports project code. The starter passes its route inventory, page registry, and contract declarations into `Haskavel.Cli.Command` values inside its own `exe:starter-cli`. `haskavel` then finds that executable and delegates to it. See [the CLI reference](/reference/cli#project-discovery-and-delegation).
:::

## Why the core stays free of cloud SDKs

Laravel's "batteries included" promise is easy to misread as "every application compiles every integration." In Haskell that would be expensive: the Stage 0 footprint measurements showed that adding the S3 driver to a cold macOS build added 30 packages and 48 seconds, and on the Linux reference machine it added 31 packages and 713 seconds.

The workspace enforces the boundary mechanically rather than by convention:

- `cabal.project` lists the five default framework packages plus `starter` and sets `flags: -with-s3 -with-smtp -with-redis -with-oauth` on `application`.
- `scripts/audit-plan.py --plan dist-newstyle/cache/plan.json` fails if the resolved plan contains a cloud SDK, HTTP/TLS/OAuth client stack, WASM library, any `haskavel-driver-*` or `haskavel-oauth` package, or a license outside the permissive MIT-compatible set.
- CI runs that audit on macOS and Linux for every pull request and every push to `main`, and separately builds and audits the driver overlay with `--allow-cloud --allow-mpl`.
- `--check-freeze-parity cabal.project.freeze cabal.project.drivers.freeze` proves that adding a driver does not silently change the version of any shared dependency.

Every framework package, the starter, and these docs are MIT licensed, matching Laravel, Inertia, and Vue.

## The optional driver overlay

`cabal.project.drivers` imports the default project and adds the four optional native packages plus the patched SMTP transport overlay:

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

With the manual flags enabled, `starter` registers the corresponding extensions (`s3Extension`, `smtpExtension`, Redis session/cache/rate-limit/broadcast wiring, and OAuth WAI mounts), contributing startup config validators, scoped resource acquisition hooks, and CLI probe commands (`storage:s3-status`, `storage:s3-check`, `mail:smtp-status`, `mail:smtp-check`, `redis:status`, and `redis:check`). Build the overlay into its own directory so the two plans do not share a build cache:

```sh
cabal build all --project-file=cabal.project.drivers --builddir=dist-newstyle-drivers
```

::: info Production storage and mail drivers
`Haskavel.Driver.S3.newS3Storage` implements streaming `putObject`, `getObject`, `deleteObject`, and `existsObject` operations over S3 and MinIO (`cabal.project.drivers` pins upstream `minio-hs` via `source-repository-package`), and `Haskavel.Driver.Smtp.newSmtpMailer` implements STARTTLS/TLS mail delivery. See [Production drivers (S3 and SMTP)](/guide/production-drivers), [Redis and Valkey 8 drivers](/guide/redis-valkey-drivers), and [OAuth2 and OIDC social login](/guide/oauth-social-login).
:::

## Import layers inside `haskavel-core`

A framework core that grows square by square can drift into import cycles. `haskavel-core` prevents that with a strict downward import order and zero `.hs-boot` files. The layers below reflect the real imports in the current source:

| Layer | Modules | May import |
| --- | --- | --- |
| 0: leaves | `Haskavel.Auth`, `Haskavel.Contract`, `Haskavel.Jobs`, `Haskavel.Services`, `Haskavel.Views`, `Haskavel.Config.Secret`, `Haskavel.Core.Dev.BootStore`, `Haskavel.Data.Tx.Internal` | Hackage packages only |
| 1: primitives | `Haskavel.Config`, `Haskavel.Core.Lifecycle`, `Haskavel.Web.Session`, `Haskavel.Data.Tx` | Layer 0 |
| 2: extension hook | `Haskavel.Extension` | `Haskavel.Config` and `Haskavel.Core.Lifecycle` only |
| 3: subsystems | `Haskavel.Core.App`, `Haskavel.Routing`, `Haskavel.Contract.TypeScript`, `Haskavel.Data`, `Haskavel.Data.Migrations`, `Haskavel.Data.SchemaCheck`, `Haskavel.Core.Dev` | Layers 0 to 2 and earlier subsystems |
| 4: convenience | `Haskavel.Prelude` | Anything below; nothing inside the core imports it |

Two consequences are worth knowing:

1. `Haskavel.Extension` cannot see `Haskavel.Core.App` or `Haskavel.Routing`. That is why `MountedWai` lives in `Haskavel.Extension` and `Haskavel.Routing` re-exports it, and why extension hooks receive a `CoreConfig` and a `ResourceScope` rather than a full `AppEnv`.
2. `Haskavel.Core.Dev.BootStore` is a leaf. The reload supervisor restarts GHCi whenever this module recompiles, so keeping it free of other framework imports means ordinary framework edits do not force a restart. See [Reloads and module boundaries](/concepts/reload-and-module-boundaries).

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
