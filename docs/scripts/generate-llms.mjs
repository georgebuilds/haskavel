import { existsSync, readdirSync, readFileSync, writeFileSync } from 'node:fs'
import { dirname, join, resolve } from 'node:path'
import { fileURLToPath } from 'node:url'

const SCRIPTS_DIR = dirname(fileURLToPath(import.meta.url))
const DOCS_DIR = resolve(SCRIPTS_DIR, '..')
const REPO_ROOT = resolve(DOCS_DIR, '..')

const SECTIONS = [
  {
    title: 'Quickstart',
    pages: [
      {
        rel: 'guide/getting-started.md',
        title: 'Getting started',
        description:
          'Install the pinned toolchain, install haskavel-cli-0.3.0.2 from Hackage to scaffold, migrate, and submit your first SQLite post, or consume the published 0.3.0.2 Hackage libraries directly.',
      },
    ],
  },
  {
    title: 'Tutorial',
    pages: [
      {
        rel: 'tutorial/index.md',
        title: 'Team Publishing Tutorial overview',
        description:
          'Architecture map, prerequisites, and seven-chapter roadmap for building a complete multi-user publishing app.',
      },
      {
        rel: 'tutorial/01-setup-and-migrations.md',
        title: 'Chapter 1: Setup and migrations',
        description:
          'Scaffold with haskavel new, apply SQL migrations 0001 through 0004 (PostgreSQL and SQLite companions), seed starter data, and run dev and tinker.',
      },
      {
        rel: 'tutorial/02-accounts-and-auth.md',
        title: 'Chapter 2: Accounts and session auth',
        description:
          'Apply migration 0005, hash passwords with Argon2id via crypton, back sessions with postgresSessionStore, rotate tokens, and enforce sliding-window login throttling.',
      },
      {
        rel: 'tutorial/03-validation-and-patch.md',
        title: 'Chapter 3: Validation, smart types, and Patch',
        description:
          'Apply migration 0006, accumulate errors with Haskavel.Validation, build opaque PostTitle and PostSlug smart constructors, map unique constraints with tryConstraint, and handle 3-state Patch and version 409 conflicts.',
      },
      {
        rel: 'tutorial/04-policies-and-security.md',
        title: 'Chapter 4: Policies and browser security',
        description:
          'Enforce type-level Access route combinators, pure Policies.Post functions, Actions.Posts rechecks, CSRF 419, TRUSTED_PROXY_CIDRS, secure cookies, and Secret redaction.',
      },
      {
        rel: 'tutorial/05-uploads-and-storage.md',
        title: 'Chapter 5: File uploads and local storage',
        description:
          'Apply migration 0007, stream magic-byte verified multipart uploads via UploadPolicy, serve authorized downloads, clean up outside TxM, and test with InMemoryStorage.',
      },
      {
        rel: 'tutorial/06-typed-mail-and-capture.md',
        title: 'Chapter 6: Typed mail and dev capture',
        description:
          'Author pure Mailable records with Hamlet HTML and plain-text templates, inspect storage/mail-capture and /_dev/mail, hand off mail via enqueueMailTx or sendMailAfterCommit, and assert with Haskavel.Test.Mail.',
      },
      {
        rel: 'tutorial/07-testing-and-verification.md',
        title: 'Chapter 7: Testing and verification',
        description:
          'Run unit, SQLite, rollback PostgreSQL, and isolated PostgreSQL suites alongside assertMaxQueries N+1 budgets, vue-tsc, contract:generate --check, migrate:check-drift, and skills:check.',
      },
      {
        rel: 'tutorial/react-variant.md',
        title: 'React 19 tutorial variant',
        description:
          'Follow the seven-chapter Team Publishing Tutorial with React 19, @inertiajs/react, usePatchForm, and tsc --noEmit via haskavel new --frontend react.',
      },
    ],
  },
  {
    title: 'Core Concepts',
    pages: [
      {
        rel: 'concepts/index.md',
        title: 'Core concepts overview',
        description:
          'Recommended reading order for the architectural invariants enforced by GHC across the framework.',
      },
      {
        rel: 'concepts/monads-and-transactions.md',
        title: 'AppM, WebM, and TxM',
        description:
          'Concrete ReaderT monads over explicit AppEnv capability records, LIFO ResourceScope cleanup, and why TxM omits MonadIO and nested transactions.',
      },
      {
        rel: 'concepts/routing-and-contracts.md',
        title: 'Routing, PageRegistry, and ViaContract',
        description:
          'Cycle-free Servant NamedRoutes, MountedWai prefix mounting, compile-time Inertia PageRegistry checks, and single-source HasContract JSON and TypeScript codecs.',
      },
      {
        rel: 'concepts/models-and-queries.md',
        title: 'Cohesive models and Esqueleto scopes',
        description:
          'Bounded-context Persistent entity modules, composable QueryScope filters, explicit batch loaders preventing N+1 queries, and SQL-first migrations with drift checks.',
      },
      {
        rel: 'concepts/frontend-paths.md',
        title: 'Inertia v3 and Hamlet/HTMX parity',
        description:
          'Shared domain actions, validation bags, CSRF guards, and flash messages across Vue 3 + Inertia v3 and Hamlet + HTMX, supervised by haskavel dev.',
      },
      {
        rel: 'concepts/packages-and-drivers.md',
        title: 'Packages and optional driver isolation',
        description:
          'Five-package MIT workspace free of cloud SDKs, optional cabal.project.drivers overlay, Haskavel.Extension wiring, and automated plan audits.',
      },
      {
        rel: 'concepts/architecture.md',
        title: 'Architecture and package layers',
        description:
          'Request path, six-package workspace layout, strict downward import layers inside haskavel-core, and shared GHC language defaults.',
      },
      {
        rel: 'concepts/appm-webm-txm.md',
        title: 'Deep dive: AppM, WebM, and TxM',
        description:
          'Detailed walkthrough of AppEnv, RequestContext, AppHttpError, compile-fail transaction fixtures, and commit-outcome handling.',
      },
      {
        rel: 'concepts/type-safe-contracts.md',
        title: 'Deep dive: Type-safe contracts',
        description:
          'Field combinators, 3-state Patch, Int64 decimal strings, branded IDs, tagged unions, deterministic generation, and golden-fixture manual overrides.',
      },
      {
        rel: 'concepts/reload-and-module-boundaries.md',
        title: 'Reloads and module boundaries',
        description:
          'How Foreign.Store, BootStore, CompatibleSwap, and DrainedRebuild keep supervised GHCi reloads fast and leak-free.',
      },
      {
        rel: 'concepts/laravel-to-haskell.md',
        title: 'Laravel to Haskavel field guide',
        description:
          'Prose comparison of Laravel PHP idioms and Haskavel types, records, Maybe, Either, sum types, and smart constructors.',
      },
    ],
  },
  {
    title: 'Guides',
    pages: [
      {
        rel: 'guide/database-backends.md',
        title: 'Database backends (SQLite and PostgreSQL)',
        description:
          'Zero-Docker SQLite default with mandatory pragmas, companion migrations, production safety guards, and upgrading to PostgreSQL 16.',
      },
      {
        rel: 'guide/packages-and-extensions.md',
        title: 'Packages and extensions',
        description:
          'Building the default workspace, enabling optional driver overlays, composing Haskavel.Extension values, and auditing plans.',
      },
      {
        rel: 'guide/configuration-and-lifecycle.md',
        title: 'Configuration and lifecycle',
        description:
          'Applicative EnvReader startup validation, redacted Secret and DatabaseUrl values, ResourceScope cleanups, timeouts, body limits, and graceful SIGTERM drain.',
      },
      {
        rel: 'guide/routing-and-contracts.md',
        title: 'Routing and contracts reference',
        description:
          'Declaring NamedRoutes, typed Haskell links, PageRegistry, MountedWai sub-apps, route:list, and contract:generate.',
      },
      {
        rel: 'guide/validation-and-patches.md',
        title: 'Validation, smart constructors, and Patch',
        description:
          'Applicative Haskavel.Validation, opaque domain newtypes, PostgreSQL and SQLite constraint mapping, 3-state Patch, and optimistic version locking.',
      },
      {
        rel: 'guide/data-and-testing.md',
        title: 'Data layer and PostgreSQL testing',
        description:
          'TxM transactions, savepoints, signed cursor and offset pagination, QueryScope, batch loaders, rollback and isolated test fixtures, and factories.',
      },
      {
        rel: 'guide/migrations.md',
        title: 'Migrations and schema drift',
        description:
          'SQL-first numbered migrations, SHA-256 history, advisory locks, non-transactional concurrent indexes, migrate:draft, and migrate:check-drift.',
      },
      {
        rel: 'guide/authentication-and-sessions.md',
        title: 'Authentication and sessions',
        description:
          'Argon2id hashing over crypton, server-backed SQL sessions, privilege-change rotation, single-use tokens, and sliding-window login throttling.',
      },
      {
        rel: 'guide/policies-and-security.md',
        title: 'Policies and browser security defaults',
        description:
          'Type-level route Access levels, pure Policies.* modules, Actions.* rechecks, CIDR trusted proxies, CSRF, security headers, body limits, and secret audits.',
      },
      {
        rel: 'guide/uploads-and-storage.md',
        title: 'File uploads and local storage',
        description:
          'Streaming Storage capability, atomic .part staging, magic-byte sniffing, authorized downloads, compensating deletes outside TxM, and InMemoryStorage fakes.',
      },
      {
        rel: 'guide/mail-and-capture.md',
        title: 'Typed mail and local capture',
        description:
          'Mailable rendering over Hamlet HTML and plain-text templates, CRLF header rejection, storage/mail-capture, /_dev/mail preview, and post-commit handoff.',
      },
      {
        rel: 'guide/queues-and-jobs.md',
        title: 'Queues and background jobs',
        description:
          'Typed versioned JobDefinition contracts, atomic TxM enqueueJobTx with idempotency deduplication, PostgreSQL 16 SKIP LOCKED workers with heartbeat leases and SIGTERM drain, queue:work/queue:failed/queue:retry CLI, and Haskavel.Test.Jobs.',
      },
      {
        rel: 'guide/durable-workflows.md',
        title: 'Durable workflows',
        description:
          'Deterministic replayable WorkflowM (without MonadIO) over migration 0012, stepTx vs. activity semantics, row-level FOR UPDATE SKIP LOCKED lease fencing and advisory-lock 1819436655 reaper, non-seq patched/deprecatePatch evolution, bounded workflow.resume passes, sleepUntil timers, FIFO signals, LIFO compensations, workflow:* CLI commands, and Haskavel.Test.Workflow.',
      },
      {
        rel: 'guide/scheduling-cache-and-rate-limits.md',
        title: 'Scheduling, cache, and rate limits',
        description:
          'Overlap-safe 5-field POSIX cron scheduling over PostgreSQL 16 advisory locks (1819436653/1819436654), typed Haskavel.Cache with Clock TTLs and LocalProcessOnly vs. SharedPostgres guards, shared atomic Haskavel.RateLimit HTTP middleware, and schedule:*/cache:prune CLI commands.',
      },
      {
        rel: 'guide/production-drivers.md',
        title: 'Production drivers (S3 and SMTP)',
        description:
          'Opt-in MIT streaming S3/MinIO storage (haskavel-driver-s3) and STARTTLS/TLS SMTP mail delivery (haskavel-driver-smtp) isolated in cabal.project.drivers, with fail-fast runtime guards, audit-plan.py parity, and storage:s3-*/mail:smtp-* CLI probes.',
      },
      {
        rel: 'guide/post-quantum-tls.md',
        title: 'Post-quantum TLS',
        description:
          'with the pinned driver versions, the S3, SMTP, Redis and OAuth packages can use X25519MLKEM768 when the server supports it.',
      },
      {
        rel: 'guide/redis-valkey-drivers.md',
        title: 'Redis and Valkey 8/9 drivers',
        description:
          'Opt-in MIT Redis and Valkey 8/9 driver (haskavel-driver-redis) isolated in cabal.project.drivers (+with-redis) for shared cache, hash-backed sessions with CAS saveFlash and ZSET account index, atomic Lua fixed-window rate limits, rediss:// TLS validation, outage policies, readyzWaiAppWithProbes, dedicated Pub/Sub, and redis:status/redis:check CLI probes.',
      },
      {
        rel: 'guide/realtime-and-notifications.md',
        title: 'Realtime SSE channels and notifications',
        description:
          'Stream-safe multiplexed SSE public and private channels aligned with Inertia 3.11 liveProps, fail-closed async AppM authorization, private session revocation, PostgreSQL 16 LISTEN/NOTIFY reconnect and Valkey Pub/Sub adapter, plus atomic TxM multi-channel notifications in migration 0010.',
      },
      {
        rel: 'guide/oauth-social-login.md',
        title: 'OAuth2 and OIDC social login',
        description:
          'Optional MIT PKCE OAuth2 and OIDC package (haskavel-oauth) isolated in cabal.project.drivers (+with-oauth) with migration 0011 single-use DB attempts, AES-256-GCM verifier encryption, pre-registration account-hijack defence, GitHub /user/emails verification, OIDC Core Section 3.1.3.7 trust, CSRF-protected link/unlink, and routes.ts flavour parity.',
      },
      {
        rel: 'guide/observability-and-health.md',
        title: 'Observability and health probes',
        description:
          'Correlated 7-field JSON logging across HTTP and background workers, strict W3C traceparent parsing, vendor-neutral Tracer and MetricsSink hooks, redacted HTTP 500 ErrorReferenceId responses, /healthz and /readyz probes with shutdown bypass, and Haskavel.Test.Observability.',
      },
      {
        rel: 'guide/deployment-and-operations.md',
        title: 'Deployment and operations',
        description:
          'Multi-stage non-root deploy/Dockerfile (default and optional drivers variants), entrypoint.sh PID-1 role dispatch, PostgreSQL 16 Compose topology, GHCRTS tuning, SHUTDOWN_READINESS_GRACE_MS zero-downtime rollouts, automated chaos drills, and RSS/GC profiling.',
      },
      {
        rel: 'guide/operator-diagnostics.md',
        title: 'Operator diagnostics',
        description:
          'Production incident triage runbook covering schema drift recovery, quarantined job tracing and replay, production HTTP 500 error-reference correlation with secret redaction, /healthz vs. /readyz DB outage and SIGTERM drain probes, and shared PostgreSQL 429 burst diagnosis.',
      },
      {
        rel: 'guide/frontend-and-views.md',
        title: 'Frontend, Inertia, and views',
        description:
          'Inertia v3 protocol, Vite 8 dev and manifest asset loading, Vue 3 starter pages, and Hamlet + HTMX companion views.',
      },
      {
        rel: 'guide/react-inertia.md',
        title: 'React 19 and Inertia v3',
        description:
          'Scaffold and build a React 19 and TypeScript Inertia v3 application with haskavel new --frontend react, shared contracts, usePatchForm, and Vite 8 React Refresh.',
      },
      {
        rel: 'guide/haskell-frontends.md',
        title: 'Haskell frontends (Miso and WebAssembly)',
        description:
          'Pure zero-C MIT packages/haskavel-contract shared across native GHC and WebAssembly, opt-in client-only packages/haskavel-miso (arch(wasm32)) under pinned cabal.project.wasm, examples/miso-notes/, and measured empirical frontend comparison rubric.',
      },
      {
        rel: 'guide/cli-and-dev-workflow.md',
        title: 'CLI and dev workflow',
        description:
          'Using haskavel new, dev, tinker, make:* generators, route:list, contract:generate, migrate*, and skills:check.',
      },
      {
        rel: 'guide/upgrading.md',
        title: 'Upgrading and dependency pins',
        description:
          'Step-by-step playbook for upgrading Haskavel releases, bumping Hackage index-state while preserving 195/195 freeze parity, verifying migrations and schema drift, and regenerating TypeScript contracts.',
      },
      {
        rel: 'guide/public-distribution.md',
        title: 'Public distribution and packaging',
        description:
          'Eight published 0.3.0.2 Hackage packages (including haskavel-cli-0.3.0.2), tested native and WASM consumer entry points, GitHub source release archives, S3 source-pin and vendor/smtp-mail-0.3.0.0 overlay boundaries, and release verification.',
      },
      {
        rel: 'guide/stage-0-walkthrough.md',
        title: 'Stage 0 spike walkthrough (archived)',
        description:
          'Historical walkthrough for running the archived architectural spike under spike/stage-0/ to reproduce initial architecture measurements.',
        excludeFromFull: true,
      },
    ],
  },
  {
    title: 'Cookbook',
    pages: [
      {
        rel: 'cookbook/typed-endpoint.md',
        title: 'Add a typed API endpoint',
        description:
          'End-to-end recipe adding a Servant route, HasContract DTO, controller handler, and generated TypeScript contract.',
      },
      {
        rel: 'cookbook/n-plus-one-free-queries.md',
        title: 'N+1-free list queries',
        description:
          'Combine QueryScope, pagination, explicit batchLoadEntitiesByKey projections, and assertMaxQueries ceilings.',
      },
      {
        rel: 'cookbook/reusable-extension.md',
        title: 'Package a reusable extension',
        description:
          'Bundle config validators, scoped resources, MountedWai routes, CLI commands, and SQL migrations in a Haskavel.Extension.',
      },
      {
        rel: 'cookbook/testing-strategies.md',
        title: 'Choose a testing strategy',
        description:
          'Decide between pure unit tests, in-memory fakes, SQLite tests, rollback PostgreSQL tests, and isolated PostgreSQL tests.',
      },
    ],
  },
  {
    title: 'Reference',
    pages: [
      {
        rel: 'reference/laravel-to-haskell.md',
        title: 'Laravel to Haskavel glossary',
        description:
          'Side-by-side mapping of all 13 core Laravel primitives onto exact Haskavel modules, types, CLI commands, and intentional differences.',
      },
      {
        rel: 'reference/glossary.md',
        title: 'A-to-Z framework glossary',
        description:
          'Definitions and cross-links for core framework types, monads, CLI concepts, reload states, and test fixtures.',
      },
      {
        rel: 'reference/packages.md',
        title: 'Package map',
        description:
          'Workspace Cabal packages, versions, licenses, exposed modules, and plan audit policy.',
      },
      {
        rel: 'reference/inertia-matrix.md',
        title: 'Inertia v3 feature matrix',
        description:
          'Honest Supported, Experimental, and Unavailable Inertia v3 protocol coverage table mapped 1:1 to twenty-one client-independent JSON conformance fixtures (IC-01 through IC-21) executed by Haskavel.InertiaConformanceSpec.',
      },
      {
        rel: 'reference/compatibility.md',
        title: 'Compatibility and PVP policy',
        description:
          'Tested GHC, Cabal, HLS, Fourmolu, PostgreSQL, SQLite, Node, Vite, and OS support matrix, strict Haskell PVP guarantees enforced by check-pvp.py, vendored smtp-mail distribution policy, and release-tag workflows.',
      },
      {
        rel: 'reference/configuration.md',
        title: 'Environment variables',
        description:
          'Complete reference of core and starter environment keys, defaults, validation rules, and production safety checks.',
      },
      {
        rel: 'reference/cli.md',
        title: 'haskavel CLI',
        description:
          'Command syntax, JSON output schemas, exit codes, and two-phase project delegation.',
      },
      {
        rel: 'reference/error-handling.md',
        title: 'Errors and status codes',
        description:
          'Mapping from AppHttpError, validation failures, CSRF errors, and database constraint errors to HTTP responses.',
      },
      {
        rel: 'reference/troubleshooting.md',
        title: 'Troubleshooting',
        description:
          'Fixes for native libpq and pkg-config setup, GHCup pins, Fourmolu formatting, database connections, and port conflicts.',
      },
      {
        rel: 'reference/stage-0-benchmarks.md',
        title: 'Stage 0 benchmarks (archived)',
        description:
          'Recorded macOS and Linux cold/warm build footprints, reload latencies, and memory bounds from the archived architectural spike.',
        excludeFromFull: true,
      },
      {
        rel: 'reference/beta-readiness.md',
        title: 'Beta readiness (v0.1)',
        description:
          'Public Beta v0.1 validation summary covering two external haskavel new pilot applications (SQLite + Inertia/Vue 3 and PostgreSQL 16 + Hamlet/HTMX + container), the timed 30-minute authenticated CRUD onboarding benchmark with friction log, and five automated operator failure-diagnosis drills.',
      },
      {
        rel: 'reference/roadmap.md',
        title: 'Roadmap and status',
        description:
          'Historical Public Beta v0.1 milestones and the demand-led roadmap.',
        excludeFromFull: true,
      },
    ],
  },
]

function extractOrThrow(content, pattern, label) {
  const match = content.match(pattern)?.[1]
  if (!match) {
    throw new Error(`generate-llms: expected ${label} in repository toolchain files`)
  }
  return match
}

function readWorkspaceContext() {
  const cabalText = readFileSync(join(REPO_ROOT, 'cabal.project'), 'utf8').replace(/\r\n/g, '\n')
  const driversPath = join(REPO_ROOT, 'cabal.project.drivers')
  const driversText = existsSync(driversPath)
    ? readFileSync(driversPath, 'utf8').replace(/\r\n/g, '\n')
    : ''
  const freezeText = readFileSync(join(REPO_ROOT, 'cabal.project.freeze'), 'utf8').replace(
    /\r\n/g,
    '\n',
  )
  const driversFreezeText = readFileSync(
    join(REPO_ROOT, 'cabal.project.drivers.freeze'),
    'utf8',
  ).replace(/\r\n/g, '\n')
  const ciText = readFileSync(join(REPO_ROOT, '.github/workflows/ci.yml'), 'utf8').replace(
    /\r\n/g,
    '\n',
  )
  const starterLock = JSON.parse(
    readFileSync(join(REPO_ROOT, 'starter/package-lock.json'), 'utf8'),
  )
  const pvpManifest = JSON.parse(
    readFileSync(join(DOCS_DIR, 'reference/pvp-manifest.json'), 'utf8'),
  )
  const coreCabalText = readFileSync(
    join(REPO_ROOT, 'packages/haskavel-core/haskavel-core.cabal'),
    'utf8',
  ).replace(/\r\n/g, '\n')

  const compiler = extractOrThrow(cabalText, /^with-compiler:[ \t]*(\S+)/m, 'with-compiler')
  const indexState = extractOrThrow(cabalText, /^index-state:[ \t]*(\S+)/m, 'index-state')
  const cabalVersion = extractOrThrow(
    ciText,
    /cabal-version:[ \t]*["']?([^"'\s]+)["']?/m,
    'cabal-version',
  )
  const postgres = extractOrThrow(ciText, /^\s*postgres:\s*\[([^\]]+)\]/m, 'PostgreSQL matrix')
  const nodeVersion = extractOrThrow(
    ciText,
    /node-version:[ \t]*["']?([^"'\s]+)["']?/m,
    'node-version',
  )
  const fourmoluVersion = extractOrThrow(
    ciText,
    /fourmolu\/releases\/download\/v([\d.]+)\//,
    'fourmolu version',
  )
  const freezeConstraintCount = (freezeText.match(/any\.[\w-]+ ==/g) ?? []).length
  const driversFreezeCount = (driversFreezeText.match(/any\.[\w-]+ ==/g) ?? []).length
  const persistentSqlite = extractOrThrow(
    freezeText,
    /any\.persistent-sqlite ==([0-9.]+)/,
    'persistent-sqlite pin',
  )
  const releaseVersion = extractOrThrow(
    coreCabalText,
    /^version:[ \t]*(\S+)/m,
    'haskavel-core version',
  )
  const hls = pvpManifest?.toolchain?.hls
  if (!hls) {
    throw new Error('generate-llms: expected toolchain.hls in docs/reference/pvp-manifest.json')
  }
  const lockVer = (key) => {
    const v = starterLock?.packages?.[key]?.version
    if (!v) throw new Error(`generate-llms: expected ${key} in starter/package-lock.json`)
    return v
  }
  const vite = lockVer('node_modules/vite')
  const vue = lockVer('node_modules/vue')
  const inertiaVue3 = lockVer('node_modules/@inertiajs/vue3')
  const typescript = lockVer('node_modules/typescript')
  const vueTsc = lockVer('node_modules/vue-tsc')

  const parsePackageDirs = (src) => {
    const block = src.match(/^packages:[ \t]*\n((?:[ \t]+\S+[ \t]*\n)+)/m)?.[1] ?? ''
    return block
      .split('\n')
      .map((line) => line.trim())
      .filter(Boolean)
  }

  const defaultDirs = parsePackageDirs(cabalText)
  const driverDirs = parsePackageDirs(driversText).filter((d) => !d.startsWith('vendor/'))
  const wasmText = readFileSync(join(REPO_ROOT, 'cabal.project.wasm'), 'utf8').replace(/\r\n/g, '\n')
  const wasmDirs = parsePackageDirs(wasmText).filter((dir) => dir.startsWith('packages/'))
  const allDirs = [...new Set([...defaultDirs, ...driverDirs, ...wasmDirs])]

  const field = (src, name) => src.match(new RegExp(`^${name}:[ \\t]*(.+)$`, 'm'))?.[1]?.trim()
  const exposedModules = (src) => {
    const block = src.match(/^[ \t]+exposed-modules:[ \t]*\n((?:[ \t]+[A-Z][\w.]*[ \t]*\n)+)/m)?.[1]
    return block
      ? block
          .split('\n')
          .map((l) => l.trim())
          .filter(Boolean)
      : []
  }
  const stanzaNames = (src, kind) =>
    [...src.matchAll(new RegExp(`^${kind}[ \\t]+(\\S+)`, 'gm'))].map((m) => m[1])

  const packages = allDirs.map((dir) => {
    const cabalName = readdirSync(join(REPO_ROOT, dir)).find((e) => e.endsWith('.cabal'))
    const src = readFileSync(join(REPO_ROOT, dir, cabalName), 'utf8').replace(/\r\n/g, '\n')
    return {
      name: field(src, 'name') ?? dir,
      path: dir,
      version: extractOrThrow(src, /^version:[ \t]*(\S+)/m, cabalName),
      license: field(src, 'license') ?? 'MIT',
      synopsis: field(src, 'synopsis') ?? '',
      plan: defaultDirs.includes(dir) ? 'Default' : driverDirs.includes(dir) ? 'Drivers overlay' : 'WASM overlay',
      modules: exposedModules(src),
      executables: stanzaNames(src, 'executable'),
      testSuites: stanzaNames(src, 'test-suite'),
    }
  })

  return {
    ghc: compiler.replace(/^ghc-/, ''),
    compiler,
    indexState,
    cabalVersion,
    hls,
    postgres,
    sqlite: '3',
    persistentSqlite,
    nodeVersion,
    fourmoluVersion,
    freezeConstraintCount,
    driversFreezeCount,
    vite,
    viteMajor: vite.split('.')[0],
    vue,
    inertiaVue3,
    typescript,
    vueTsc,
    recommendedVersion: JSON.parse(readFileSync(join(DOCS_DIR, 'versions.json'), 'utf8')).recommendedVersion,
    releaseVersion,
    releaseTag: `v${releaseVersion}`,
    packages,
  }
}

function relToCanonicalUrl(rel, siteUrl) {
  const htmlPath = rel.replace(/(^|\/)index\.md$/, '$1').replace(/\.md$/, '.html')
  return new URL(htmlPath, siteUrl).href
}

function renderPackagesTableMarkdown(ctx) {
  const rows = ctx.packages.map((pkg) => {
    const parts = []
    if (pkg.modules.length > 0) parts.push('library')
    for (const exe of pkg.executables) parts.push(`\`exe:${exe}\``)
    for (const suite of pkg.testSuites) parts.push(`\`test:${suite}\``)
    return `| \`${pkg.name}\` | \`${pkg.path}\` | \`${pkg.version}\` | ${pkg.license} | ${
      pkg.plan
    } | ${parts.join(', ')} |`
  })

  const moduleSections = ctx.packages
    .map((pkg) => {
      const items = pkg.modules.map((m) => `- \`${m}\``).join('\n')
      return `### \`${pkg.name}\`\n\n${pkg.synopsis}\n\n${items}`
    })
    .join('\n\n')

  return [
    '| Package | Path | Version | License | Plan | Components |',
    '| --- | --- | --- | --- | --- | --- |',
    ...rows,
    '',
    `The default plan pins \`${ctx.compiler}\` at Hackage index state \`${ctx.indexState}\`, and \`cabal.project.freeze\` holds **${ctx.freezeConstraintCount}** exact version constraints.`,
    '',
    '## Exposed modules by package',
    '',
    moduleSections,
  ].join('\n')
}

function sanitizeInternalPlanningLabels(text) {
  return text
    .replace(/\s*\(selected by Gate \d+\)/gi, '')
    .replace(/\bselected by Stage 0 Gate \d+\b/gi, 'selected by the template benchmark')
    .replace(/\bStage 0 Gate \d+\b/gi, 'initial architecture benchmark')
    .replace(/\bGate \d+\b/gi, 'initial architecture benchmark')
    .replace(/\bRoadmap:\s*Square\s+[\d.]+[a-z]?\b/gi, 'Shipped')
    .replace(/\bsupervision of the Vite child process is planned for Square\s+[\d.]+[a-z]?\b/gi, 'Vite dev server origin supervised by `haskavel dev`')
    .replace(/\bSquare\s+`?[\d.]+[a-z]?`?\s+measured\b/gi, 'Workspace benchmarks measured')
    .replace(/\bThe\s+Square\s+`?[\d.]+[a-z]?`?\s+evidence\b/gi, 'Workspace verification')
    .replace(/\bThe template and model measurements for the shipped runner are scheduled with Square\s+[\d.]+[a-z]?\./gi, '')
    .replace(/\b(?:in|for|with|from|under)\s+Square\s+`?[\d.]+[a-z]?`?\b/gi, 'in the current release')
    .replace(/\bSquares?\s+`?[\d.]+[a-z]?`?(?:\s*(?:through|to|-)\s*`?[\d.]+[a-z]?`?)?/gi, 'current release milestones')
    .replace(/\bBatch\s+`?\d+`?/gi, 'release milestone')
    .replace(/\u2014|\u2015/g, ', ')
}

function cleanMarkdownForLlmsFull(rel, raw, ctx, siteUrl) {
  let content = raw.replace(/\r\n/g, '\n')

  // Strip YAML frontmatter
  content = content.replace(/^---\n[\s\S]*?\n---\n+/, '')

  // Strip Vue <script setup> blocks
  content = content.replace(/<script\b[^>]*>[\s\S]*?<\/script>\n*/g, '')

  // Replace dynamic Vue table/list in reference/packages.md with clean Markdown
  if (rel === 'reference/packages.md') {
    content = content.replace(
      /<table>[\s\S]*?<\/div>\n*/m,
      `${renderPackagesTableMarkdown(ctx)}\n\n`,
    )
  }

  // Interpolate build-time toolchain placeholders
  const replacements = new Map([
    ['{{ pins.ghc }}', ctx.ghc],
    ['{{ pins.cabal }}', ctx.cabalVersion],
    ['{{ pins.hls }}', ctx.hls],
    ['{{ pins.fourmolu }}', ctx.fourmoluVersion],
    ['{{ pins.indexState }}', ctx.indexState],
    ['{{ pins.defaultFreezeCount }}', String(ctx.freezeConstraintCount)],
    ['{{ pins.driversFreezeCount }}', String(ctx.driversFreezeCount)],
    ['{{ pins.postgres }}', ctx.postgres],
    ['{{ pins.sqlite }}', ctx.sqlite],
    ['{{ pins.persistentSqlite }}', ctx.persistentSqlite],
    ['{{ pins.node }}', ctx.nodeVersion],
    ['{{ pins.vite }}', ctx.vite],
    ['{{ pins.viteMajor }}', ctx.viteMajor],
    ['{{ pins.vue }}', ctx.vue],
    ['{{ pins.inertiaVue3 }}', ctx.inertiaVue3],
    ['{{ pins.typescript }}', ctx.typescript],
    ['{{ pins.vueTsc }}', ctx.vueTsc],
    ['{{ versions.recommendedVersion }}', ctx.recommendedVersion],
    ['{{ pins.releaseVersion }}', ctx.releaseVersion],
    ['{{ pins.releaseTag }}', ctx.releaseTag],
    ['{{ workspace.indexState }}', ctx.indexState],
    ['{{ workspace.fourmoluVersion }}', ctx.fourmoluVersion],
    ['{{ data.compiler }}', ctx.compiler],
    ['{{ data.cabalVersion }}', ctx.cabalVersion],
    ['{{ data.indexState }}', ctx.indexState],
    ['{{ data.fourmoluVersion }}', ctx.fourmoluVersion],
    ['{{ data.nodeVersion }}', ctx.nodeVersion],
    ['{{ data.freezeConstraintCount }}', String(ctx.freezeConstraintCount)],
  ])
  for (const [token, value] of replacements) {
    content = content.replaceAll(token, value)
  }

  // Replace simple inline HTML code/strong/kbd wrappers used in Markdown prose
  content = content
    .replace(/<code>([^<]+)<\/code>/g, '`$1`')
    .replace(/<strong>([^<]+)<\/strong>/g, '**$1**')
    .replace(/<kbd>([^<]+)<\/kbd>/g, '`$1`')

  // Rewrite root-relative Markdown links (/guide/...) to canonical full URLs
  content = content.replace(/\]\(\/([^)#\s]+)(#[^)\s]*)?\)/g, (_m, pathPart, hashPart = '') => {
    const normalized = pathPart.endsWith('/')
      ? pathPart
      : pathPart.endsWith('.html')
        ? pathPart
        : `${pathPart}.html`
    return `](${new URL(normalized, siteUrl).href}${hashPart})`
  })

  // Sanitize any remaining internal planning labels from older pages
  content = sanitizeInternalPlanningLabels(content)

  return content.trim()
}

export function generateLlmsFiles({ outDir, siteUrl }) {
  const ctx = readWorkspaceContext()
  const llmsFullUrl = new URL('llms-full.txt', siteUrl).href

  const indexLines = [
    '# Haskavel',
    '',
    `> An MIT-licensed, Laravel-inspired full-stack web framework for Haskell. Build the CLI from the v${ctx.recommendedVersion} GitHub source archives, or install from Hackage. Eight 0.3.0.2 packages are published on Hackage: haskavel-contract-0.3.0.2, haskavel-core-0.3.0.2, haskavel-inertia-0.3.0.2, haskavel-test-0.3.0.2, haskavel-cli-0.3.0.2, haskavel-driver-redis-0.3.0.2, haskavel-oauth-0.3.0.2, and WebAssembly haskavel-miso-0.3.0.2. Install haskavel-cli-0.3.0.2 from Hackage and run haskavel new against the public v0.3.0.2 tag; haskavel-driver-s3 is held on a pinned upstream minio-hs Git commit and haskavel-driver-smtp is a repository overlay with patched vendor/smtp-mail-0.3.0.0/. Pinned toolchain: GHC ${ctx.ghc}, Cabal ${ctx.cabalVersion}, PostgreSQL ${ctx.postgres}, and Node ${ctx.nodeVersion}. Haskavel is an independent open-source project and is not affiliated with or endorsed by Laravel.`,
    '',
    `For the complete concatenated documentation in reading order, read [llms-full.txt](${llmsFullUrl}).`,
    '',
  ]

  const fullParts = [
    '# Haskavel Documentation (Full)',
    '',
    `> Haskavel ${ctx.releaseTag} workspace documentation (GHC ${ctx.ghc}, Cabal ${ctx.cabalVersion}, PostgreSQL ${ctx.postgres}, Node ${ctx.nodeVersion}, MIT License). An MIT-licensed, Laravel-inspired full-stack web framework for Haskell.`,
    `> Canonical index: ${new URL('llms.txt', siteUrl).href}`,
    '',
  ]

  for (const section of SECTIONS) {
    indexLines.push(`## ${section.title}`)
    indexLines.push('')
    for (const page of section.pages) {
      const canonicalUrl = relToCanonicalUrl(page.rel, siteUrl)
      indexLines.push(`- [${page.title}](${canonicalUrl}): ${page.description}`)

      if (!page.excludeFromFull) {
        const mdPath = join(DOCS_DIR, page.rel)
        const raw = readFileSync(mdPath, 'utf8')
        const cleaned = cleanMarkdownForLlmsFull(page.rel, raw, ctx, siteUrl)
        fullParts.push('---')
        fullParts.push('')
        fullParts.push(`Source: ${canonicalUrl}`)
        fullParts.push('')
        fullParts.push(cleaned)
        fullParts.push('')
      }
    }
    if (section.title === 'Reference') {
      const apiIndexUrl = new URL('api/index.html', siteUrl).href
      indexLines.push(
        `- [Unified Haddock API Reference](${apiIndexUrl}): Cross-linked Haddock module documentation, type signatures, hyperlinked sources, and QuickJump index across all eight MIT framework packages (haskavel-core, haskavel-inertia, haskavel-test, haskavel-cli, haskavel-driver-s3, haskavel-driver-smtp, haskavel-driver-redis, and haskavel-oauth).`,
      )
    }
    indexLines.push('')
  }

  writeFileSync(join(outDir, 'llms.txt'), `${indexLines.join('\n').trimEnd()}\n`, 'utf8')
  writeFileSync(join(outDir, 'llms-full.txt'), `${fullParts.join('\n').trimEnd()}\n`, 'utf8')
}

if (process.argv[1] && resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  const base = '/haskavel/'
  const siteUrl = new URL(base, process.env.DOCS_ORIGIN ?? 'https://georgebuilds.github.io')
  const outDir = resolve(DOCS_DIR, '.vitepress/dist')
  generateLlmsFiles({ outDir, siteUrl })
  console.log(`Generated llms.txt and llms-full.txt in ${outDir}`)
}
