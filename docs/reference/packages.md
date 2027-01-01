---
description: Every Cabal package in the Haskavel workspace with its version, license, components, and exposed modules read live from the .cabal files, plus a guide to what each module does and the license and plan audit policy.
---

<script setup lang="ts">
import { data } from '../.vitepress/workspace.data'

const apiPackages = new Set([
  'haskavel-contract',
  'haskavel-core',
  'haskavel-inertia',
  'haskavel-test',
  'haskavel-cli',
  'haskavel-driver-s3',
  'haskavel-driver-smtp',
  'haskavel-driver-redis',
  'haskavel-oauth',
])

const isApiPackage = (name: string) => apiPackages.has(name)
const packageApiHref = (name: string) => `/haskavel/api/${name}/index.html`
const moduleApiHref = (pkgName: string, modName: string) =>
  `/haskavel/api/${pkgName}/${modName.replace(/\./g, '-')}.html`
</script>

# Package map

This page is generated in part from the repository itself. The package table below is read from `cabal.project`, `cabal.project.drivers`, `cabal.project.wasm`, and each package's `.cabal` file every time the site builds, so it always matches the code. Browse full cross-linked type signatures and hyperlinked sources in the <a href="/haskavel/api/index.html" target="_self">unified Haddock API reference</a>.

## Packages

<table>
  <thead>
    <tr>
      <th>Package</th>
      <th>Path</th>
      <th>Version</th>
      <th>License</th>
      <th>Plan</th>
      <th>Components</th>
    </tr>
  </thead>
  <tbody>
    <tr v-for="pkg in data.packages" :key="pkg.name">
      <td>
        <a v-if="isApiPackage(pkg.name)" :href="packageApiHref(pkg.name)" target="_self"><code>{{ pkg.name }}</code></a>
        <code v-else>{{ pkg.name }}</code>
      </td>
      <td><code>{{ pkg.path }}</code></td>
      <td><code>{{ pkg.version }}</code></td>
      <td>{{ pkg.license }}</td>
      <td>{{ pkg.plan }}</td>
      <td>
        <span v-if="pkg.modules.length">library</span>
        <span v-for="exe in pkg.executables" :key="exe">, <code>exe:{{ exe }}</code></span>
        <span v-for="suite in pkg.testSuites" :key="suite">, <code>test:{{ suite }}</code></span>
      </td>
    </tr>
  </tbody>
</table>

The default plan pins <code>{{ data.compiler }}</code> at Hackage index state <code>{{ data.indexState }}</code>, and `cabal.project.freeze` holds <strong>{{ data.freezeConstraintCount }}</strong> exact version constraints.

## Exposed modules by package

<div v-for="pkg in data.packages" :key="pkg.name">
  <h3 :id="'modules-' + pkg.name">{{ pkg.name }}</h3>
  <p>
    {{ pkg.synopsis }}
    <template v-if="isApiPackage(pkg.name)">
      (<a :href="packageApiHref(pkg.name)" target="_self">Haddock API</a>)
    </template>
  </p>
  <ul class="lh-module-list">
    <li v-for="mod in pkg.modules" :key="mod">
      <a v-if="isApiPackage(pkg.name)" :href="moduleApiHref(pkg.name, mod)" target="_self"><code>{{ mod }}</code></a>
      <code v-else>{{ mod }}</code>
    </li>
  </ul>
</div>

## Module guide

### `haskavel-contract`

| Module | Responsibility | Learn more |
| --- | --- | --- |
| `Haskavel.Contract` | Pure zero-C `HasContract`, `ViaContract`, 3-state `Patch`, `Deferred`/`Once`/`Merge`, contract combinators, `encodePrettySortedJson`, and `escapeJsonForScriptTag` (re-exported by `haskavel-core`) | [Haskell frontends (Miso and WebAssembly)](/guide/haskell-frontends) |
| `Haskavel.Contract.Validation` | Pure non-monadic applicative `Validation`, `FieldErrors`, `validateAll`, `validatePatch`, and pure field validators shared across native and WASM targets | [Validation, smart constructors, and Patch](/guide/validation-and-patches) |

### `haskavel-core`

| Module | Responsibility | Learn more |
| --- | --- | --- |
| `Haskavel.Auth` | `Principal`, `anonymousPrincipal`, `isAuthenticated`, and role inspection helpers | [Authentication and sessions](/guide/authentication-and-sessions) |
| `Haskavel.Auth.Password` | Argon2id password hashing over `crypton`, `BoundedRunner` concurrency gating, optional `LegacyPasswordVerifier` migration hook, and timing-safe verification | [Authentication and sessions](/guide/authentication-and-sessions) |
| `Haskavel.Auth.Policy` | Type-level `Access` route combinator, `PolicyError`, and `RequireDeclaredAccess` compile-time checks | [Policies and browser security defaults](/guide/policies-and-security) |
| `Haskavel.Auth.Throttle` | Sliding-window SQL and in-memory login throttling with `Retry-After` enforcement | [Authentication and sessions](/guide/authentication-and-sessions) |
| `Haskavel.Auth.Tokens` | Redacted `OpaqueToken`, SHA-256 `TokenHash`, and constant-time verification helpers | [Authentication and sessions](/guide/authentication-and-sessions) |
| `Haskavel.Auth.Totp` | Pure-Haskell RFC 6238 TOTP (HMAC-SHA1/256/512), RFC 4648 Base32, `otpauth://` URIs, enrolments that record their algorithm (from 0.4.0.0), replay-safe verification, and single-use hashed recovery codes | [Authentication and sessions](/guide/authentication-and-sessions) |
| `Haskavel.Cache` | Typed JSON cache (`CacheKey`, `LocalProcessOnly` vs. `SharedPostgres`, `cacheRemember`, `rememberCached`, bounded STM eviction) | [Scheduling, cache, and rate limits](/guide/scheduling-cache-and-rate-limits) |
| `Haskavel.Config` | `EnvReader` validators, `.env` parsing, `CoreConfig`, `ConfigFingerprint`, redacted summaries | [Configuration and lifecycle](/guide/configuration-and-lifecycle) |
| `Haskavel.Config.Secret` | `Secret` and `DatabaseUrl` with hidden constructors, constant-time comparison, URL redaction, and orphan-free `HasContract` guards | [Environment variables](/reference/configuration) |
| `Haskavel.Contract` (re-exported) | Re-exported via `reexported-modules` from `haskavel-contract` so native code imports `Haskavel.Contract` unchanged | [Type-safe contracts](/concepts/type-safe-contracts) |
| `Haskavel.Contract.TypeScript` | Declaration normalization, `scalars.ts`, `patch.ts`, `types.ts`, `manifest.json`, drift checks, fixture verification | [Type-safe contracts](/concepts/type-safe-contracts) |
| `Haskavel.Core.App` | `AppEnv`, `AppM`, `WebM`, `RequestContext`, `AppHttpError`, hoisting into Servant, flash helpers | [AppM, WebM, and TxM](/concepts/appm-webm-txm) |
| `Haskavel.Core.Dev` | `DevHooks`, reload decisions, `withDevApp`, `runTinker`, `runTinkerTx` | [Reloads and module boundaries](/concepts/reload-and-module-boundaries) |
| `Haskavel.Core.Dev.BootStore` | The versioned `InnerShell` kept in `Foreign.Store` across GHCi reloads | [Reloads and module boundaries](/concepts/reload-and-module-boundaries) |
| `Haskavel.Core.Lifecycle` | `ResourceScope`, timeouts, body limits, `BoundedRunner`, graceful shutdown | [Configuration and lifecycle](/guide/configuration-and-lifecycle) |
| `Haskavel.Crypto.FieldAead` | HKDF-SHA256 purpose-scoped AES-256-GCM field encryption, `kid` keyring rotation, `needsReencrypt`, and `PersistField` `EncryptedField` wrapper | [Authentication and sessions](/guide/authentication-and-sessions) |
| `Haskavel.Data` | `transaction`, not-found helpers, cursor and offset pagination, `QueryScope`, batch loaders | [Data layer and PostgreSQL testing](/guide/data-and-testing) |
| `Haskavel.Data.Migrations` | Dual-dialect SQL migration discovery, application, status, and schema fingerprints | [Migrations and schema drift](/guide/migrations) |
| `Haskavel.Data.SchemaCheck` | Live PostgreSQL and SQLite catalog comparison against Persistent entity definitions | [Migrations and schema drift](/guide/migrations) |
| `Haskavel.Data.Sqlite` | SQLite URL handling, mandatory pragmas, WAL mode, busy timeouts, and pool initialization | [Database backends](/guide/database-backends) |
| `Haskavel.Data.Tx` | The opaque `TxM`, `runSql`, `withSavepoint`, `tryConstraint` | [AppM, WebM, and TxM](/concepts/appm-webm-txm) |
| `Haskavel.Data.Tx.Internal` | Test-only hooks; not re-exported by `Haskavel.Data` or `Haskavel.Prelude` | [Choose a testing strategy](/cookbook/testing-strategies) |
| `Haskavel.Extension` | `Extension`, `MountedWai`, `CliCommand`, `MigrationSource`, composition and acquisition | [Package a reusable extension](/cookbook/reusable-extension) |
| `Haskavel.Jobs` | Re-exports durable job definitions, transactional enqueueing, worker loops, and failed-job recovery | [Queues and background jobs](/guide/queues-and-jobs) |
| `Haskavel.Jobs.Store` | PostgreSQL 16 `FOR UPDATE SKIP LOCKED` job claiming, heartbeats, backoff retries, and poison-job queries | [Queues and background jobs](/guide/queues-and-jobs) |
| `Haskavel.Jobs.Types` | `JobId`, versioned `JobDefinition`, `JobRegistry`, `JobContext`, and `JobError` types | [Queues and background jobs](/guide/queues-and-jobs) |
| `Haskavel.Jobs.Worker` | Concurrent queue worker runtime with lease heartbeats, expired-lease takeover, and `SIGTERM` drain | [Queues and background jobs](/guide/queues-and-jobs) |
| `Haskavel.Mail` | `Mailable` rendering, CRLF header rejection, local capture sink, `/_dev/mail`, and post-commit handoff | [Typed mail and local capture](/guide/mail-and-capture) |
| `Haskavel.Observability` | Strict W3C `traceparent`, vendor-neutral `Tracer` and `MetricsSink`, `ErrorReferenceId` 500 redaction, and `/healthz` + `/readyz` probes | [Observability and health probes](/guide/observability-and-health) |
| `Haskavel.Prelude` | Optional safe prelude with common types and `AppM`, `WebM`, `TxM`, `Patch` | [Packages and extensions](/guide/packages-and-extensions) |
| `Haskavel.RateLimit` | Atomic fixed-window PostgreSQL and bounded in-memory HTTP/API rate-limit middleware emitting `429` + `X-RateLimit-*` | [Scheduling, cache, and rate limits](/guide/scheduling-cache-and-rate-limits) |
| `Haskavel.Routing` | Route inventory, `RouteMeta`, typed links, `MountedWai`, `routes.ts` rendering | [Routing and contracts](/guide/routing-and-contracts) |
| `Haskavel.Schedule` | 5-field POSIX `CronExpr`, PostgreSQL 16 advisory-lock distributed scheduler, overlap policies, and lease takeover | [Scheduling, cache, and rate limits](/guide/scheduling-cache-and-rate-limits) |
| `Haskavel.Services` | `Clock`, `Logger`, `Mailer`, `Storage`, `ObjectKey` and their default implementations | [AppM, WebM, and TxM](/concepts/appm-webm-txm) |
| `Haskavel.Storage.Image` | Decoder-free PNG, JPEG, and WebP dimension sniffing with decode-safety caps | [HTTP foundations and media](/guide/http-foundations) |
| `Haskavel.Storage.Upload` | Streaming multipart parsing, magic-byte MIME verification, filename sanitization, and `UploadPolicy` | [File uploads and local storage](/guide/uploads-and-storage) |
| `Haskavel.Validation` | Applicative `Validation`, `FieldErrors`, and constraint-to-field error mapping | [Validation, smart constructors, and Patch](/guide/validation-and-patches) |
| `Haskavel.Views` | `HtmlResponse`, `FlashBanner`, `FieldSpec`, Hamlet/HTMX helpers, and custom Servant `HTML` server instance | [Frontend, Inertia, and views](/guide/frontend-and-views) |
| `Haskavel.Views.Vite` | Vite 8 dev-server tags, production manifest loading, and safe `/build` static asset mounting | [Frontend, Inertia, and views](/guide/frontend-and-views) |
| `Haskavel.Web.AcceptLanguage` | Deterministic `Accept-Language` negotiation with exact, same-language, wildcard, and `q=0` handling | [HTTP foundations and media](/guide/http-foundations) |
| `Haskavel.Web.Security` | CIDR trusted-proxy resolution, CSRF/Origin middleware, default security headers, route body limits, and secret audits | [Policies and browser security defaults](/guide/policies-and-security) |
| `Haskavel.Web.Session` | Server-backed SQL and in-memory sessions, signed cookies, rotation, revocation, CSRF verification, and flash bags | [Authentication and sessions](/guide/authentication-and-sessions) |
| `Haskavel.Web.SignedUrl` | HKDF-style HMAC-SHA256 temporary URLs over method, path, query, and expiry with constant-time verification | [HTTP foundations and media](/guide/http-foundations) |
| `Haskavel.Web.Static` | Confined static file serving with ETag, `304`, cache rules, and RFC 9110 byte ranges | [HTTP foundations and media](/guide/http-foundations) |
| `Haskavel.Web.Webhook` | Timestamped HMAC-SHA256 webhook verification with constant-time comparison and a replay window | [HTTP foundations and media](/guide/http-foundations) |
| `Haskavel.Workflow` | Umbrella re-export for durable replayable workflows (`WorkflowM`, `stepTx`, `activity`, `patched`, timers, signals, compensations) | [Durable workflows](/guide/durable-workflows) |
| `Haskavel.Workflow.Types` | Non-`MonadIO` `WorkflowM` GADT, typed IDs, statuses, `WorkflowDefinition`, `WorkflowRegistry`, and dialect guards | [Durable workflows](/guide/durable-workflows) |
| `Haskavel.Workflow.Store` | Dual-dialect PostgreSQL 16 and SQLite 3 persistence for migration `0012`, row-level `FOR UPDATE SKIP LOCKED` fencing, and advisory-lock `1819436655` reaper | [Durable workflows](/guide/durable-workflows) |
| `Haskavel.Workflow.Engine` | Deterministic replay engine, bounded `workflow.resume` continuation passes, LIFO compensation runner, and `JobRegistry` adapter | [Durable workflows](/guide/durable-workflows) |

### `haskavel-inertia`

| Module | Responsibility |
| --- | --- |
| `Haskavel.Inertia` | `Page`, `page`, `PageWith`, `pageWith`, typed root-shell overrides (`withHead`, `withTitle`, `withLang`, `withBodyClass`, and prop/effect variants), `InertiaGet`, `InertiaGetLazy`, `BrowserForm` (`BrowserPost`, `BrowserPut`, `BrowserPatch`), `BrowserDelete`, `BrowserAction`, `redirectSeeOther`, `InertiaRuntime`, optional `InertiaShellRuntime` Servant context defaults, and `PageRegistry` |
| `Haskavel.Inertia.Protocol` | Inertia header names (`X-Inertia-Reset`, `X-Inertia-Except-Once-Props`), version conflict checks, partial reload filtering, script-tag JSON escaping, `PageMetadata` (`deferredProps`, `mergeProps`, `prependProps`, `deepMergeProps`, `matchPropsOn`, `onceProps`, `liveProps`), typed `HeadNode` / `RootShellContext` rendering with escaped title/meta/link/JSON-LD entries, and `renderInertiaDocument` / `renderInertiaDocumentWithContext` / `renderInertiaDocumentWithSsr` |
| `Haskavel.Inertia.Ssr` | Transport-free opt-in `SsrRenderer` hook, `SsrPage`, `SsrError`, 2 MiB `parseSsrPageBytes` validator, `isLoopbackSsrEndpoint`, `injectSsrIntoHtml`, and fail-open `SsrCircuitBreaker` |

### `haskavel-test`

| Module | Responsibility |
| --- | --- |
| `Haskavel.Test` | Re-exports everything below, including the fakes |
| `Haskavel.Test.Database` | Rollback-scoped and isolated PostgreSQL runners, `QueryCounter`, `assertMaxQueries`, `assertQueryCount` |
| `Haskavel.Test.Factory` | `Factory`, `mkFactory`, `withOverride`, `buildOne`, `buildMany`, `createOne`, `createMany`, `createInApp`, `createManyInApp` |
| `Haskavel.Test.Contract` | `assertContractRoundTrip`, `assertManualFixturesValid`, `assertGeneratedFilesFresh`, `emitTsFixtureCheckFile` |
| `Haskavel.Test.CompileFail` | `assertGhcCompileFails` and `assertTscCompileFails` |
| `Haskavel.Test.Inertia` | Inertia v3 response helpers, JSON envelope assertions, and flash/error assertions |
| `Haskavel.Test.Jobs` | Durable queue test helpers, `assertJobEnqueued`, and single-tick worker runners |
| `Haskavel.Test.Mail` | Scoped mail fake assertions (`withScopedMailFake`, `assertMailSentTo`, `assertNoMailSent`) |
| `Haskavel.Test.Observability` | Recording `Tracer`, `MetricsSink`, and correlated structured log assertions |
| `Haskavel.Test.Security` | CSRF token extraction, session cookie helpers, and security header assertions |
| `Haskavel.Test.Workflow` | Deterministic `FakeClock` workflow test drivers (`runWorkflowToIdle`, `advanceWorkflowClock`, `deliverWorkflowSignal`, `expireWorkflowLease`) and step/status assertions |
| `Haskavel.Test.Fakes` (internal, re-exported) | `FakeClock`, `CapturingLogger`, `CapturingMailer`, `InMemoryStorage`, `mkTestAppEnv`, `mkTestRequestContext` |

### `haskavel-cli`

| Module | Responsibility |
| --- | --- |
| `Haskavel.Cli.Command` | `CommandRegistry`, scopes, `dispatchCli`, `routeListCommand`, `contractGenerateCommand`, and re-exported command builders |
| `Haskavel.Cli.Dev` | The `haskavel dev` supervisor, file classification, reload headers, stale banner, status JSON |
| `Haskavel.Cli.Json` | `schemaVersion = 1`, canonical sorted-key JSON, the `CliJsonError` envelope |
| `Haskavel.Cli.Make` | Code generators for `make:controller`, `make:request`, `make:model`, and `make:job` |
| `Haskavel.Cli.Migrate` | `MigrateCliConfig`, `migrationCommands` (`migrate`, `migrate:status`, `migrate:check-drift`, `migrate:draft`), and filename helpers |
| `Haskavel.Cli.New` | `haskavel new` project scaffolder with SQLite/PostgreSQL profiles and `--framework-path` pinning |
| `Haskavel.Cli.Project` | Project discovery and two-phase delegation to the project CLI |
| `Haskavel.Cli.Queue` | `QueueCliConfig` and `queueCommands` (`queue:work`, `queue:failed`, `queue:retry`) |
| `Haskavel.Cli.Schedule` | `ScheduleCliConfig` and `scheduleCommands` (`schedule:list`, `schedule:run`, `schedule:work`, `cache:prune`) |
| `Haskavel.Cli.Skills` | Starter `.agents/skills/` validation (`skills:check`) and canonical skill templates |
| `Haskavel.Cli.Tinker` | The `haskavel tinker` REPL wrapper |
| `Haskavel.Cli.Workflow` | `WorkflowCliConfig` and `workflowCommands` (`workflow:list`, `workflow:inspect`, `workflow:signal`, `workflow:cancel`, `workflow:replay`) |

### `application` (the starter)

| Module | Responsibility |
| --- | --- |
| `Application` | Composition root: extensions, mounts, resource acquisition, Servant server, dev hooks |
| `Config` | `StarterConfig`, which adds `SUPPORT_EMAIL` and `POSTS_PER_PAGE` to `CoreConfig` |
| `Dev` | Re-exports the starter's dev hooks and tinker helpers |
| `Routes.Web`, `Routes.Api` | Route declarations, typed links, route inventories, the page registry |
| `Http.Controllers.Posts` | Inertia, HTML/HTMX, and JSON API post handlers backed by SQL (`Actions.Posts`) with in-memory test fallback |
| `Http.Requests.StorePost` | Request and response contracts, validation, TypeScript extra declarations |
| `Domain.Posts` | IDs, `PostTitle`, `PostStatus`, `publishPost`, and the `ExternalPermalink` manual contract |
| `Models.Accounts`, `Models.Publishing` | Persistent entities, scopes, pagination wrappers, batch loading |
| `Policies.Post` | `canPublishPost` over `Principal` roles |
| `Views.Posts` | Page component name constants |
| `Database.Seeders.Starter` | Idempotent seeders run in `TxM` |

### `haskavel-driver-s3` (drivers overlay only)

| Module | Responsibility | Learn more |
| --- | --- | --- |
| `Haskavel.Driver.S3` | Streaming `newS3Storage` (`storagePutStream`, `storageGetStream`), `S3Config` TLS and prefix guards, `s3Extension`, and `storage:s3-status` / `storage:s3-check` | [Production drivers (S3 and SMTP)](/guide/production-drivers) |

### `haskavel-driver-smtp` (drivers overlay only)

| Module | Responsibility | Learn more |
| --- | --- | --- |
| `Haskavel.Driver.Smtp` | STARTTLS/TLS `newSmtpMailer`, RFC 2046 `buildMimeMail`, `SmtpConfig` production guards, `smtpExtension`, and `mail:smtp-status` / `mail:smtp-check` | [Production drivers (S3 and SMTP)](/guide/production-drivers) |

### `haskavel-driver-redis` (drivers overlay only)

| Module | Responsibility | Learn more |
| --- | --- | --- |
| `Haskavel.Driver.Redis` | Umbrella re-export module for Redis/Valkey configuration, cache, session, rate-limit, Pub/Sub, and extension helpers | [Redis and Valkey 8/9 drivers](/guide/redis-valkey-drivers) |
| `Haskavel.Driver.Redis.Config` | Redacted `RedisUrl`, trailing-colon `RedisKeyPrefix`, strict `rediss://` TLS `ClientParams` + `REDIS_CA_FILE`, single-shard topology check, and `ResourceScope` pool lifecycle | [Redis and Valkey 8/9 drivers](/guide/redis-valkey-drivers) |
| `Haskavel.Driver.Redis.Cache` | `redisCacheStore` / `redisCacheStoreWithObs` (`SharedExternal "redis"`, `PSETEX`, `CacheInvalidTtl`, corrupt-JSON self-heal, outage miss degradation) | [Redis and Valkey 8/9 drivers](/guide/redis-valkey-drivers) |
| `Haskavel.Driver.Redis.Session` | `redisSessionStore` (Redis hash + `Clock` parity, `WATCH`/`MULTI`/`EXEC` CAS `saveFlash`, lossless Lua `popFlash`, atomic rotation, `ZSET` account index) | [Redis and Valkey 8/9 drivers](/guide/redis-valkey-drivers) |
| `Haskavel.Driver.Redis.RateLimit` | `redisRateLimiter` (atomic fixed-window Lua `INCR` + `PTTL < 0` `PEXPIRE` self-heal over hashed keys) | [Redis and Valkey 8/9 drivers](/guide/redis-valkey-drivers) |
| `Haskavel.Driver.Redis.PubSub` | Dedicated `RedisPubSubConn` outside the command pool with prefixed `PSUBSCRIBE <prefix>bc:*` and automatic reconnect backoff | [Redis and Valkey 8/9 drivers](/guide/redis-valkey-drivers) |
| `Haskavel.Driver.Redis.Extension` | `redisExtension`, bounded `checkRedisReadiness` probe for `readyzWaiAppWithProbes`, and `redis:status` / `redis:check` CLI commands | [Redis and Valkey 8/9 drivers](/guide/redis-valkey-drivers) |

### `haskavel-oauth` (drivers overlay only)

| Module | Responsibility | Learn more |
| --- | --- | --- |
| `Haskavel.OAuth` | Umbrella re-export module for OAuth2/OIDC configuration, PKCE, attempts, providers, routes, and extension | [OAuth2 and OIDC social login](/guide/oauth-social-login) |
| `Haskavel.OAuth.Config` | Redacted `OAuthConfig` and `OAuthProviderConfig`, `form_post` startup rejection, `APP_BASE_URL` `buildOAuthRedirectUri` | [OAuth2 and OIDC social login](/guide/oauth-social-login) |
| `Haskavel.OAuth.IdTokenPolicy` | Per-provider allowlist of ID token signature algorithms (from 0.4.0.0) | [Restrict the algorithms of a provider](/guide/oauth-social-login#restrict-the-algorithms-of-a-provider) |
| `Haskavel.OAuth.Jwks` | RFC 7517 JWK/JWKS parsing and a bounded process-local cache used for OIDC ID token signature verification | [OAuth2 and OIDC social login](/guide/oauth-social-login) |
| `Haskavel.OAuth.Pkce` | CSPRNG PKCE S256 verifier/challenge pairs, state/nonce minting, SHA-256 constant-time hashing, and AES-256-GCM verifier encryption | [OAuth2 and OIDC social login](/guide/oauth-social-login) |
| `Haskavel.OAuth.AttemptStore` | Single-use DB-backed `oauth_login_attempt` insert, atomic consume, and expiry pruning across PG16 and SQLite 3 | [OAuth2 and OIDC social login](/guide/oauth-social-login) |
| `Haskavel.OAuth.Provider` | Back-channel TLS code exchange, GitHub `/user/emails` primary/verified check, JWKS `RS256`/`ES256` signature verification (and from 0.4.0.0 `ES384` and opt-in `PS256` and ML-DSA), and OIDC Core Section 3.1.3.7 claim validation | [OAuth2 and OIDC social login](/guide/oauth-social-login) |
| `Haskavel.OAuth.Routes` | `oauthWaiApp` / `oauthWaiMount` (`mountSubApp`), pre-hijack defence, session/CSRF rotation, and CSRF-protected link/unlink flows | [OAuth2 and OIDC social login](/guide/oauth-social-login) |
| `Haskavel.OAuth.Extension` | `oauthExtension` config validation and redacted `oauth:status` CLI probe | [OAuth2 and OIDC social login](/guide/oauth-social-login) |

### `haskavel-miso` (WASM overlay only, `arch(wasm32)`)

| Module | Responsibility | Learn more |
| --- | --- | --- |
| `Haskavel.Miso` | Umbrella re-export module for client-only Miso/WASM hydration, CSRF fetch, and 3-state `Patch` helpers | [Haskell frontends (Miso and WebAssembly)](/guide/haskell-frontends) |
| `Haskavel.Miso.Hydrate` | Browser-side `hydratePropsFromScript`, `readCsrfMetaToken`, `decodeHydrationJson`, and XSS-safe `renderHydrationScriptTag` | [Haskell frontends (Miso and WebAssembly)](/guide/haskell-frontends) |
| `Haskavel.Miso.Client` | CSRF-aware `requestContract`, `getContract`, `postContract`, and `patchContract` with HTTP `422` to `FieldErrors` decoding | [Haskell frontends (Miso and WebAssembly)](/guide/haskell-frontends) |
| `Haskavel.Miso.Patch` | Three-state `PatchDraft` helpers (`mkPatchDraft`, `editPatchDraft`, `clearPatchDraft`, `toPatchValue`) mirroring `usePatchForm` | [Haskell frontends (Miso and WebAssembly)](/guide/haskell-frontends) |

## Dependency directions

```text
haskavel-core  ◄──  haskavel-inertia  ◄──  haskavel-test
       ▲                     ▲                       ▲
       │                     │                       │ (test-suite only)
       ├──────────  haskavel-cli                   │
       │                     ▲                       │
       │                     │                       │
       └──────────────  application  ────────────────┘
                             ▲
        ┌────────────────────┼────────────────────┐
        │ (+with-s3)         │ (+with-smtp)       │ (+with-redis)
haskavel-driver-s3   haskavel-driver-smtp   haskavel-driver-redis
──► haskavel-core,   ──► haskavel-core,     ──► haskavel-core,
    minio-hs             smtp-mail,             hedis
                         mime-mail
```

No framework package depends on `application`, and no package in the default plan depends on `haskavel-driver-s3`, `haskavel-driver-smtp`, `haskavel-driver-redis`, or `haskavel-oauth`.

## License and plan audit policy

Every package declares `license: MIT` and ships a `LICENSE` file. Transitive dependencies are audited from the resolved Cabal plan, not from declared bounds:

```sh
python3 scripts/audit-plan.py --plan dist-newstyle/cache/plan.json
```

The audit fails when the default plan contains:

- a package whose name starts with a cloud or hosted-service SDK prefix (`amazonka`, `aws`, `minio-hs`, `gogol`, `azure-`, `hedis`, `sendgrid`, `mailgun`, `postmark`, `smtp-mail`, or `mime-mail`),
- any `haskavel-driver-*` package,
- a license outside the permissive allowlist (MIT, the BSD variants, ISC, Apache-2.0, 0BSD, Zlib, BSL-1.0, Unlicense, CC0-1.0, and public domain), or any GPL, LGPL, AGPL, or all-rights-reserved license.

`--allow-cloud` admits cloud SDKs and driver packages, and `--allow-mpl` admits MPL-2.0. Both flags exist for the drivers overlay only. `--json-out FILE` writes a structured report.

The verified baseline recorded a default plan of 210 packages (177 configured, 33 boot) with zero cloud SDK hits, zero driver hits, and zero license failures. A separate parity check keeps shared versions identical between the two freeze files:

```sh
python3 scripts/audit-plan.py --check-freeze-parity cabal.project.freeze cabal.project.drivers.freeze
```

## Related pages

- [Architecture and package layers](/concepts/architecture) explains why the packages are split this way.
- [Packages and extensions](/guide/packages-and-extensions) covers the build, test, and audit commands.
