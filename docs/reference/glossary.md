---
description: An A-to-Z glossary of Haskavel types, monads, CLI concepts, contract combinators, reload mechanisms, and testing fixtures with internal cross-links.
---

# Glossary

This glossary defines the core types, conventions, and runtime mechanisms used across Haskavel. Every entry links to the guide, concept, or reference page that explains it in depth. Coming from PHP/Laravel? See the [Laravel to Haskavel glossary](/reference/laravel-to-haskell) for a side-by-side concept map.

## A

### `AppEnv`
The immutable record of application capabilities constructed once at startup (or rebuilt during a `DrainedRebuild` in `haskavel dev`). It holds `CoreConfig`, an optional PostgreSQL `Pool SqlBackend`, and explicit service capabilities (`clock`, `logger`, `mailer`, `storage`), replacing Laravel's runtime service container. See [AppM, WebM, and TxM](/concepts/appm-webm-txm) and [Laravel to Haskell](/concepts/laravel-to-haskell).

### `AppHttpError`
The structured sum type in `Haskavel.Core.App` for expected HTTP failures (`NotFoundError`, `ValidationError`, `UnauthorizedError`, `ForbiddenError`, `ConflictError`, `RequestTimeoutError`, and `PayloadTooLargeError`). `hoistAppMToHandler` and `hoistWebMToHandler` catch synchronous `AppHttpError` values and render predictable JSON responses while letting asynchronous exceptions propagate. See [Errors and status codes](/reference/error-handling).

### `AppM`
A concrete `ReaderT AppEnv IO` monad used by stateless JSON API handlers, background logic, and services that read `AppEnv` capabilities and invoke `transaction` without carrying a browser session or HTTP request context. See [AppM, WebM, and TxM](/concepts/appm-webm-txm).

## B

### `BootStore`
The Layer 0 leaf module `Haskavel.Core.Dev.BootStore` that stores a versioned `InnerShell` in `Foreign.Store` slot `0` so live resources (such as the PostgreSQL connection pool and inner Warp listener) survive GHCi `:reload` cycles. Because `BootStore` does not import any other framework module, ordinary edits do not force a GHCi child restart. See [Reloads and module boundaries](/concepts/reload-and-module-boundaries).

### `BoundedRunner`
A concurrency helper in `Haskavel.Core.Lifecycle` that bounds background or fan-out work inside a `ResourceScope` so tasks shut down cleanly on drain or cancellation. See [Configuration and lifecycle](/guide/configuration-and-lifecycle).

### `BrowserForm` and `BrowserDelete`
Servant route combinators in `Haskavel.Inertia` (`BrowserPost`, `BrowserPut`, `BrowserPatch`, and `BrowserDelete`) for CSRF-protected browser mutations. They verify `X-XSRF-TOKEN` or `X-CSRF-Token` in constant time, return `419 Page Expired` on mismatch without executing the handler, decode request bodies through `HasContract`, and return `303 See Other` redirects via `redirectSeeOther`. See [Routing and contracts](/guide/routing-and-contracts) and [Errors and status codes](/reference/error-handling).

## C

### `CliCommand` and `CommandRegistry`
The command abstraction in `Haskavel.Extension` and `Haskavel.Cli.Command` used to register workspace, project, and extension subcommands (such as `route:list`, `contract:generate`, `migrate`, and `storage:s3-status`). Extensions contribute `CliCommand` values through `extCommands`. See [haskavel CLI](/reference/cli) and [Package a reusable extension](/cookbook/reusable-extension).

### `CompatibleSwap`
The fast reload path in `haskavel dev` used when both `ConfigFingerprint` and `SchemaFingerprint` remain unchanged after `:reload`. The runtime builds a new `Wai.Application` against the existing `AppEnv` and swaps it into an `IORef` without closing the PostgreSQL pool or incrementing `poolRevision`. See [Reloads and module boundaries](/concepts/reload-and-module-boundaries).

### `ConfigFingerprint`
A SHA-256 Base16 digest computed by `computeConfigFingerprint` over resource-affecting `CoreConfig` fields (`APP_ENV`, `APP_BASE_URL`, `HTTP_HOST`, `PORT`, timeouts, body limit, `DATABASE_URL`, `SESSION_SECRET`, `ASSET_VERSION`, and database pool settings). When this digest changes during `haskavel dev`, the supervisor performs a `DrainedRebuild`. See [Environment variables](/reference/configuration#configfingerprint-inputs).

### `Contract`, `HasContract`, and `ViaContract`
The single-source serialization and TypeScript generation system in `Haskavel.Contract`. Implementing `HasContract` once with applicative combinators (`objectContract`, `reqField`, `nullableField`, `optField`, `patchField`, `taggedSumContract`, `idContract`) drives both Aeson `ToJSON`/`FromJSON` (via `deriving (ToJSON, FromJSON) via (ViaContract MyType)`) and deterministic TypeScript generation in `types.ts`. See [Type-safe contracts](/concepts/type-safe-contracts).

### `CoreConfig`
The typed framework configuration record decoded from the live process environment, an optional `.env` file, and mode-aware defaults by `Haskavel.Config.decodeCoreConfig`. Production mode enforces safety checks against missing or placeholder secrets and insecure base URLs. See [Environment variables](/reference/configuration).

### `CursorSigningKey`
An HMAC-SHA256 key derived from `CoreConfig.sessionSecret` with domain prefix `"haskavel:cursor:v1:"` via `deriveCursorSigningKey`. `paginateCursor` signs and verifies keyset pagination tokens in constant time so clients cannot forge or tamper with cursor payloads. See [Data layer and PostgreSQL testing](/guide/data-and-testing).

## D

### `DatabaseUrl`
An opaque wrapper in `Haskavel.Config.Secret` that holds a PostgreSQL URI or libpq connection string and prevents accidental secret leakage in logs or startup banners. `redactDatabaseUrl` masks passwords in both URI and `password=...` formats. See [Environment variables](/reference/configuration#redaction).

### `DrainedRebuild`
The full reload path in `haskavel dev` triggered when `ConfigFingerprint` or `SchemaFingerprint` changes. The outer HTTP gate marks the state as `draining-rebuilding`, waits for in-flight requests up to `--drain-timeout-ms`, releases the previous `ResourceScope` (closing the PostgreSQL pool and cancelling scoped workers), acquires fresh resources, and increments `poolRevision`. See [Reloads and module boundaries](/concepts/reload-and-module-boundaries).

## E

### `EnvReader`
The applicative configuration decoder in `Haskavel.Config` that validates all environment keys in a single pass and accumulates every `ConfigError` together instead of failing on the first invalid key. Applications and extensions compose their own decoders with `decodeCoreConfig`. See [Configuration and lifecycle](/guide/configuration-and-lifecycle).

### `Extension` and `ExtensionRegistry`
Haskavel's typed replacement for Laravel service providers, defined in `Haskavel.Extension`. Each `Extension` can contribute configuration validation, `ResourceScope` startup acquisition, `MountedWai` sub-applications, `CliCommand` entries, and `MigrationSource` definitions. `composeExtensions` combines them into an `ExtensionRegistry`. See [Package a reusable extension](/cookbook/reusable-extension).

## F

### `Factory` and `FactorySeq`
Deterministic test-data builders in `Haskavel.Test.Factory`. `mkFactory` defines a pure indexed constructor (`Word64 -> a`), `withOverride` customizes fields, `buildOne`/`buildMany` create pure values, and `createOne`/`createMany` or `createInApp` (backed by an atomic `FactorySeq`) insert rows in `TxM` or `AppM`. See [Data layer and PostgreSQL testing](/guide/data-and-testing).

### `FlashBag`
One-hop session state stored in the signed `haskavel_session` cookie (`Haskavel.Web.Session`) carrying `success`, `notice`, and `error` messages, validation error maps (default or scoped by `X-Inertia-Error-Bag`), and secret-stripped `oldInput`. Flash data is consumed and cleared on the next `GET` render. See [Errors and status codes](/reference/error-handling).

### `Foreign.Store`
A GHC runtime store (`foreign-store` package) that persists a pointer across GHCi `:reload` commands. `BootStore` keeps the `InnerShell` in slot `0` so live pools and listeners stay alive across compatible edits. See [Reloads and module boundaries](/concepts/reload-and-module-boundaries).

## H

### `Hamlet`
The compile-time HTML templating language from the `shakespeare` package, paired with `blaze-html` and selected by the template benchmark over `ihp-hsx` for server-rendered forms, the Inertia v3 root document, and HTML/plain-text emails without importing Yesod. See [Stage 0 benchmarks](/reference/stage-0-benchmarks#gate-3-template-engine-scorecard-square-0-5).

## I

### `Inertia v3`, `InertiaGet`, `InertiaRuntime`, and `Page`
The server-side Inertia v3 protocol implementation in `packages/haskavel-inertia` (`Haskavel.Inertia` and `Haskavel.Inertia.Protocol`). `InertiaGet "Component" PropsType` declares a typed page route, handlers return `Page "Component" PropsType` via `page props`, and `InertiaRuntime` renders either the initial HTML document (`<script type="application/json" data-page="app">`) or the `X-Inertia: true` JSON envelope, handling `409 Conflict` version mismatches and partial reloads automatically. See [Routing and contracts](/guide/routing-and-contracts).

### `InnerShell`
The record stored in `BootStore` (`Foreign.Store` slot `0`) during `haskavel dev`. It tracks `generation`, `poolRevision`, in-flight request counts, current reload status, `configFingerprint`, `schemaFingerprint`, `dbPool`, `releaseResources`, `scopedWorkers`, the `IORef Wai.Application`, and the ephemeral loopback Warp port. See [Reloads and module boundaries](/concepts/reload-and-module-boundaries).

## L

### `Layer DAG`
The strict downward import hierarchy enforced inside `haskavel-core` with zero `.hs-boot` files: Layer 0 leaves (`Auth`, `Contract`, `Jobs`, `Services`, `Views`, `Config.Secret`, `Core.Dev.BootStore`, `Data.Tx.Internal`), Layer 1 primitives (`Config`, `Core.Lifecycle`, `Web.Session`, `Data.Tx`), Layer 2 extension hook (`Extension`), Layer 3 subsystems (`Core.App`, `Routing`, `Contract.TypeScript`, `Data`, `Data.Migrations`, `Data.SchemaCheck`, `Core.Dev`), and Layer 4 convenience prelude (`Prelude`). See [Architecture and package layers](/concepts/architecture#import-layers-inside-haskavel-core).

## M

### `ManualContractMeta`
The escape hatch in `Haskavel.Contract` (`manualOverrideContract`) for wire formats that cannot be expressed with standard combinators, such as `ExternalPermalink`. It requires a hand-written encoder, decoder, TypeScript definition, non-empty `goldenSamples`, and a committed golden fixture JSON file verified during `contract:generate`. See [Type-safe contracts](/concepts/type-safe-contracts#manual-overrides-with-golden-fixtures).

### `MigrationSource`
A sum type in `Haskavel.Extension` representing where SQL migrations live: either a filesystem directory (`MigrationDirectory FilePath`) or an embedded list of `(filename, sql)` pairs (`MigrationEmbedded [(Text, Text)]`). `withExtensionMigrations` merges extension sources into the same global version ordering as the application's `database/migrations/` directory. See [Migrations and schema drift](/guide/migrations#migrations-from-extensions).

### `MountedWai`
A typed mount declaration (`mountWai pathSegments label waiApp`) defined in `Haskavel.Extension` and re-exported by `Haskavel.Routing`. It lets extensions or applications mount arbitrary WAI sub-applications at fixed path prefixes while appearing in `haskavel route:list` as surface `wai:mount`. See [Routing and contracts](/guide/routing-and-contracts).

## N

### `NamedRoutes`
Servant's record-of-routes pattern (`Routes.Web` and `Routes.Api`) used to declare URL paths, HTTP verbs, captures, query parameters, and response types without importing controllers. The same route record drives Servant server wiring, type-checked Haskell links (`webLinks`, `apiLinks`), `route:list`, and generated TypeScript helpers (`routes.ts`). See [Routing and contracts](/guide/routing-and-contracts).

## O

### `ObjectKey`
A validated storage key type in `Haskavel.Services` constructed via `mkObjectKey`. It rejects path traversal segments, leading slashes, and control characters before any storage capability reads or writes bytes. See [AppM, WebM, and TxM](/concepts/appm-webm-txm).

## P

### `PageRegistry`
A value derived from a Servant `NamedRoutes` API via `pageRegistryFromApi` (`Haskavel.Inertia`) that indexes every `InertiaGet` component name and its `HasContract` props type. `contract:generate` uses the `PageRegistry` to discover page prop contracts automatically and append shared Inertia fields (`errors`, `flash`, `csrfToken`). See [Routing and contracts](/guide/routing-and-contracts) and [Type-safe contracts](/concepts/type-safe-contracts).

### `Patch` (`Keep`, `Clear`, `Set`)
A three-state type in `Haskavel.Contract` (re-exported by `Haskavel.Prelude`) for partial update payloads: `Keep` means the JSON key was omitted (preserve existing value), `Clear` means the JSON key was explicitly `null` (clear to `Nothing`), and `Set a` means a new value was provided. See [Type-safe contracts](/concepts/type-safe-contracts#patch-three-states-for-partial-updates).

### `poolRevision`
A monotonic integer inside `InnerShell` reported by `GET /__dev/reload-status`. It starts at `1` on `InitialBoot`, stays unchanged on `CompatibleSwap` reloads, and increments only when a `DrainedRebuild` closes and recreates the PostgreSQL connection pool. See [Reloads and module boundaries](/concepts/reload-and-module-boundaries).

### `Principal`
The authenticated caller identity in `Haskavel.Auth`, loaded from server-backed sessions (`postgresSessionStore`) and evaluated by route `Access` combinators (`Haskavel.Auth.Policy`) and pure resource policies (`Policies.Post`, `Policies.Attachment`). See [Authentication and sessions](/guide/authentication-and-sessions) and [Policies and browser security defaults](/guide/policies-and-security).

## Q

### `QueryCounter`
An instrumentation handle in `Haskavel.Test.Database` that records every non-transaction-control SQL statement logged by `persistent-postgresql`. Pair it with `assertMaxQueries` or `assertQueryCount` to catch N+1 regressions with a numbered dump of executed SQL statements. See [N+1-free list queries](/cookbook/n-plus-one-free-queries) and [Choose a testing strategy](/cookbook/testing-strategies).

### `QueryScope`
A composable filter wrapper (`QueryScope r` over `SqlExpr (Entity r) -> SqlExpr (Value Bool)`) in `Haskavel.Data`. Combine scopes with `matchAll`, `andScope`, `orScope`, `notScope`, `optionalScope`, and `whereScopes` inside Esqueleto queries and pagination helpers. See [Data layer and PostgreSQL testing](/guide/data-and-testing).

## R

### `RequestContext`
The per-request record carried by `WebM` (`Haskavel.Core.App`), containing the WAI `Request`, request ID, client IP (honoring `TRUST_PROXY_HEADERS`), active `Principal`, session/CSRF state, and flash mutations. See [AppM, WebM, and TxM](/concepts/appm-webm-txm).

### `ResourceScope`
A deterministic LIFO resource manager in `Haskavel.Core.Lifecycle` (`withResourceScope`, `registerCleanup`). Every acquired database pool, extension handle, or worker registers its cleanup in the scope so shutdown, `DrainedRebuild`, and `tinker` exit release resources in reverse acquisition order even under exceptions or asynchronous cancellation. See [Configuration and lifecycle](/guide/configuration-and-lifecycle).

### `RollbackTestEnv`
The intentionally restricted environment passed to single-connection rollback tests (`runRollbackTxTest` and `withRollbackTxTest` in `Haskavel.Test.Database`). It exposes the schema name, `QueryCounter`, and fake handles, and deliberately omits `Pool SqlBackend` and `AppEnv` so a rollback test fails to compile if it tries to open a second connection or commit. See [Choose a testing strategy](/cookbook/testing-strategies).

### `RouteMeta`
The normalized metadata record produced by `Haskavel.Routing` for each declared Servant endpoint or `MountedWai` prefix (method, URI, route name, surface, path captures, query parameters, Inertia component, and request/response contract names). It feeds `haskavel route:list [--json]` and `routes.ts` generation. See [haskavel CLI](/reference/cli#route-list).

## S

### `SchemaFingerprint`
A `sha256:` digest computed by `Haskavel.Data.Migrations` (`readSchemaFingerprint`) over the ordered applied `schema_migrations` rows `(version, checksum, state)` and a canonical witness of the registered Persistent `EntityDef` metadata (`modelWitness`). `haskavel dev` compares it on reload to trigger a `DrainedRebuild` whenever SQL history or models change. See [Migrations and schema drift](/guide/migrations#the-schema-fingerprint).

### `Secret`
An opaque wrapper (`Secret a`) in `Haskavel.Config.Secret` with a hidden constructor, a redacted `Show` instance (`<REDACTED>`), a compile-time `ToJSON` error, and constant-time equality (`secretEquals`). Used for `SESSION_SECRET` and S3 credentials. See [Environment variables](/reference/configuration#redaction).

## T

### `TestDbEnv`
The environment passed to multi-connection isolated PostgreSQL tests (`withIsolatedDbTest` and `withIsolatedTestDb` in `Haskavel.Test.Database`). It holds an `AppEnv`, a query-counted `Pool SqlBackend`, `QueryCounter`, `TestHandles`, and schema/database URLs, all cleaned up automatically in `bracket`. See [Choose a testing strategy](/cookbook/testing-strategies).

### `TxM`
The opaque single-connection PostgreSQL transaction monad in `Haskavel.Data.Tx`. Because `TxM` does not implement `MonadIO`, `MonadUnliftIO`, or `MonadTrans`, arbitrary I/O and nested pool checkouts fail at compile time. Run `TxM` blocks from `AppM` with `transaction` or `transaction_`, use `runSql`/`runSqlStrictList` for Persistent and Esqueleto queries, and use `withSavepoint` or `tryConstraint` for recoverable nested failures. See [AppM, WebM, and TxM](/concepts/appm-webm-txm) and [Data layer and PostgreSQL testing](/guide/data-and-testing).

## W

### `WebM`
A concrete `ReaderT (AppEnv, RequestContext) IO` monad used by browser and Inertia handlers in `Routes.Web`. It has access to everything in `AppM` (via `liftAppM`) plus request metadata, signed sessions, CSRF tokens, and flash helpers (`flashSuccess`, `flashErrors`). See [AppM, WebM, and TxM](/concepts/appm-webm-txm).

### `withSavepoint` and `tryConstraint`
Savepoint helpers in `Haskavel.Data.Tx` that isolate recoverable SQL errors inside an active `TxM` transaction so PostgreSQL does not abort the outer transaction (SQLSTATE `25P02`). `tryConstraint` runs a write inside a savepoint and translates SQLSTATE `23505`, `23503`, `23514`, and `23502` into typed `DbConstraintError` values. See [Data layer and PostgreSQL testing](/guide/data-and-testing#savepoints-and-constraint-handling) and [Errors and status codes](/reference/error-handling#database-and-transaction-errors).
