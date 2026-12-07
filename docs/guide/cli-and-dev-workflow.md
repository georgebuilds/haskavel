---
description: Use the haskavel CLI to scaffold projects, run dual GHCi and Vite 6 supervision, generate modules, evaluate expressions in tinker, and verify starter skills.
---

# CLI and dev workflow

`exe:haskavel` (packaged in `packages/haskavel-cli`) provides the complete daily command-line surface without depending on `starter/` or requiring external file-watching binaries such as `ghcid`, `entr`, or `watchexec`.

## Shipped commands

Run `cabal run -v0 exe:haskavel -- list` (or `haskavel list --json`) from the repository root or from inside `starter/`:

| Command | Scope | Description |
| --- | --- | --- |
| `haskavel new <dir> [OPTIONS]` | Workspace | Scaffolds a complete MIT-licensed full-stack project with Haskell, Vue 3 + Vite 6, Hamlet views, SQL migrations, tests, and `.agents/skills/`, or a clean skeleton with `--minimal`. |
| `haskavel dev [OPTIONS]` | Workspace | Supervises the GHCi reload server and Vite 6 HMR together behind one persistent outer HTTP gate. |
| `haskavel tinker [OPTIONS]` | Workspace | Opens an interactive `cabal repl` session over the project library or evaluates a single expression with `--eval`. |
| `haskavel make:controller <Name> [--resource] [--html]` | Workspace | Generates a typed `WebM`/`AppM` controller under `app/Http/Controllers/`. |
| `haskavel make:request <Name>` | Workspace | Generates a `HasContract`/`ViaContract` request DTO (with `Patch Text`) under `app/Http/Requests/`. |
| `haskavel make:model <Name> [--group <Group>] [--migration]` | Workspace | Generates a cohesive Persistent model group (or a non-destructive `.draft.hs` snippet for an existing group) and optional SQL migration. |
| `haskavel make:job <Name>` | Workspace | Generates a versioned ID-based background job module under `app/Jobs/`. |
| `haskavel skills:check [--root DIR] [--json]` | Workspace | Validates `.agents/skills/*/SKILL.md` against real paths, exposed Cabal modules, live CLI commands, and forbidden-token rules. |
| `haskavel list [--json]` | Workspace + Project | Lists available workspace, project, and extension commands with `schemaVersion: 1` canonical JSON output. |
| `haskavel version [--json]` | Workspace | Prints the `haskavel` CLI version. |
| `haskavel route:list [--json]` | Project | Prints declared Servant routes and mounted WAI sub-applications. |
| `haskavel contract:generate [--check] [--json] [--out DIR]` | Project | Generates TypeScript contracts and route helpers or checks for drift (exit code `3`). |
| `haskavel migrate`, `migrate:status`, `migrate:check-drift`, `migrate:draft` | Project | Applies SQL migrations, inspects history, checks live schema drift (exit code `4`), and drafts review SQL. |
| `haskavel queue:work`, `queue:failed`, `queue:retry` | Project | Processes durable PostgreSQL 16 background jobs with leases and `SIGTERM` drain, lists quarantined failures, and re-queues failed jobs. |
| `haskavel schedule:list`, `schedule:run`, `schedule:work` | Project | Lists registered cron tasks, executes due tasks once (or `--local` in dev/test), and runs the continuous PostgreSQL 16 advisory-lock scheduler loop. |
| `haskavel cache:prune` | Project | Prunes expired entries from the active cache store. |
| `haskavel storage:s3-status`, `storage:s3-check` | Extension | Inspects redacted S3 configuration and probes bucket reachability when compiled with `cabal.project.drivers`. |
| `haskavel mail:smtp-status`, `mail:smtp-check` | Extension | Inspects redacted SMTP configuration and probes EHLO/TLS/NOOP connectivity when compiled with `cabal.project.drivers`. |

All workspace commands accept `--project <dir>` (or `HASKAVEL_PROJECT_DIR`) to target a specific application directory explicitly.

## Project scaffolding (`haskavel new`)

`haskavel new` emits a deterministic UTF-8 LF-only application layout mirroring `starter/` without cloning remote templates or requiring network access:

```sh
# Scaffold a standalone project pinned to the release source-repository-package
cabal run -v0 exe:haskavel -- new ./my-blog --json

# Scaffold a local workspace project pinned to this checkout and its freeze constraints
cabal run -v0 exe:haskavel -- new /tmp/smoke-blog --framework-path "$PWD" --json

# Scaffold a clean skeleton without the demo blog
cabal run -v0 exe:haskavel -- new ./my-app --minimal
```

`haskavel new` validates the Cabal package name (`^[a-z][a-z0-9-]{1,62}$`, rejecting `--`, trailing hyphens, uppercase characters, underscores, and reserved package names) and refuses to overwrite existing regular files or non-empty directories without `--force`, exiting with code `2` before writing any files.

`--minimal` is orthogonal to `--db` and `--frontend`. The clean skeleton keeps the welcome route, `/api/status`, `/healthz` and `/readyz` probes, auth and session wiring, one baseline migration, the Vite + Inertia shell, and the six `.agents/skills/` guides, while omitting the demo `Posts` and `Attachments` modules, pages, and the twelve demo migrations. The `--json` manifest reports `"profile": "full"` or `"profile": "minimal"` alongside the existing fields.

## Dual GHCi + Vite 6 supervisor (`haskavel dev`)

`haskavel dev` pairs the reusable `Haskavel.Core.Dev` and `Haskavel.Core.Dev.BootStore` runtime in `packages/haskavel-core` with an outer Warp HTTP gate, an `fsnotify` watcher, a piped GHCi supervisor, and a Vite 6 child process (`npm run dev`), each running in its own POSIX process group.

```sh
export DATABASE_URL="postgresql://postgres:postgres@127.0.0.1:5432/haskavel_test"
cabal run -v0 exe:haskavel -- dev --port 3000 --vite-url http://127.0.0.1:5173
```

### Supported flags

| Flag | Default | Purpose |
| --- | --- | --- |
| `--host <addr>` | `127.0.0.1` | Outer HTTP gate bind address. |
| `--port <port>` | `PORT` or `3000` | Outer HTTP gate TCP port. |
| `--vite-url <url>` | `VITE_DEV_SERVER_URL` or `http://127.0.0.1:5173` | Vite 6 HMR origin passed to both Vite and the Haskell server. |
| `--on-error <pause\|serve-stale>` | `DEV_ON_COMPILE_ERROR` or `pause` | Controls HTTP behavior when a reload fails to compile. |
| `--no-vite` | `false` | Skips Vite child supervision and runs the GHCi reload supervisor alone. |
| `--drain-timeout-ms <ms>` | `5000` | In-flight request drain budget during rebuilds and shutdown. |
| `--project <dir>` | Auto-discovered | Explicit project directory override. |

When Vite is enabled, `haskavel dev` streams Vite stdout and stderr prefixed with `[vite] ` to parent `stderr`, polls TCP readiness on the configured Vite host and port for up to `15 s`, and sets `viteReady: true` in `GET /__dev/reload-status`. If Vite exits non-zero (for example, when port `5173` is already occupied under `strictPort: true`) or fails to bind within `15 s`, the supervisor logs the exact failure to `stderr`, shuts down the GHCi process group cleanly, and exits with code `1`.

When `--no-vite` is passed or the project directory does not contain `package.json` and `vite.config.ts`, `haskavel dev` logs a `[dev]` notice on `stderr`, sets `viteReady: false`, and runs the GHCi reload loop alone.

### File classification and reload modes

- **`app/**/*.hs`**: triggers `:reload` followed by `Dev.devReloadJson`. Compatible controller or domain edits swap the inner `IORef Wai.Application` while keeping the PostgreSQL connection pool alive (`poolRevision` does not change). Changes to Persistent `EntityDef` declarations flip the schema fingerprint and trigger a `DrainedRebuild` that drains in-flight requests, releases the prior `ResourceScope`, rebuilds the pool, and increments `poolRevision`.
- **`resources/views/**/*.hamlet`**: triggers `:reload` by default so GHC recompiles only the affected `Views.*` module. When `DEV_RUNTIME_TEMPLATES=1` is set in `Development`, Hamlet edits advance generation directly without recompiling Haskell modules (`0` modules recompiled). Startup in `Production` rejects `DEV_RUNTIME_TEMPLATES=1` with `UnsafeProductionDefault`.
- **`.env`**: invokes `Dev.devReloadJson` without recompiling Haskell modules. When `ConfigFingerprint` changes (for example, changing `DB_POOL_MAX`), the runtime performs a `DrainedRebuild` and increments `poolRevision`.
- **`*.cabal` or `BootStore` recompilation**: shuts down the child GHCi session cleanly (`Dev.devShutdown` and `:quit`) and starts a fresh GHCi child so `Foreign.Store` layouts do not drift.
- **`resources/js/**`, `resources/css/**`, `dist-newstyle/**`, `.git/**`, and editor swap files (`.swp`, `~`, `.tmp`, `.bak`)**: ignored by the GHCi watcher; Vite 6 handles frontend HMR directly.

### Inspection endpoints and `X-Haskavel-Reload` headers

The outer HTTP gate stays bound across reloads and exposes two diagnostic endpoints:

- `GET /__dev/reload-status`: returns canonical JSON containing `status`, `generation`, `poolRevision`, `lastReloadMode`, `viteReady`, `recompiledModules`, `lastDurationMs`, `lastDiagnostic`, `ghciPid`, `ghcLiveBytes`, `activeScopedWorkers`, and `inFlightRequests`.
- `POST /__dev/gc`: triggers a major GC inside GHCi and returns the post-GC `ghcLiveBytes`.

Every proxied or error response carries an explicit `X-Haskavel-Reload` header:

| State | HTTP status | `X-Haskavel-Reload` header |
| --- | --- | --- |
| Serving current code | Handler status (e.g. `200`) | `serving-current; gen=N; mode=compatible\|rebuilt` |
| Compile error (`pause`, default) | `503` | `failed-paused; last-good-gen=N` |
| Compile error (`serve-stale`, opt-in) | Handler status (e.g. `200`) | `failed-serving-stale; stale-gen=N` |
| In-flight reload | `503` after drain wait | `reloading; last-good-gen=N` or `draining-rebuilding; last-good-gen=N` |
| Booting or shutting down | `503` | `booting; last-good-gen=0` or `shutting-down` |

### Compile-error policies (`pause` vs `serve-stale`)

- **`pause` (default)**: refuses to serve stale code silently. Requests receive HTTP `503` with an HTML or JSON diagnostic (when `Accept: application/json` or `X-Inertia: true` is present) reporting the exact `file:line:col` location and GHC error message. Saving a valid fix automatically recovers to `serving-current` without rebuilding the PostgreSQL pool.
- **`serve-stale` (opt-in via `--on-error serve-stale` or `DEV_ON_COMPILE_ERROR=serve-stale`)**: continues proxying requests to the last good generation, attaches `X-Haskavel-Reload: failed-serving-stale; stale-gen=N`, and injects a `#haskavel-stale-banner` warning bar into `text/html` responses so stale code is never hidden.

### Clean signal teardown

Sending `SIGINT` (<kbd>Ctrl</kbd>+<kbd>C</kbd>) or `SIGTERM` marks the gate `ShuttingDown`, drains in-flight requests, terminates the Vite POSIX process group, calls `Dev.devShutdown` and `:quit` inside GHCi with process-group fallback cleanup, and exits with code `0`. Zero orphan `ghc` processes, zero orphan `node`/`vite` processes, and zero residual PostgreSQL sessions remain.

## Code generators (`make:*`)

All four generators validate PascalCase Haskell identifiers (`^[A-Z][A-Za-z0-9_']*$`), refuse to overwrite existing files without `--force` (exiting with code `2`), emit Fourmolu-clean and `-Werror`-clean Haskell, and print exact `.cabal`, route, and application registration snippets (or structured JSON on `--json`):

```sh
cabal run -v0 exe:haskavel -- make:controller Comments --resource --html
cabal run -v0 exe:haskavel -- make:request StoreComment
cabal run -v0 exe:haskavel -- make:model Comment --group Publishing --migration
cabal run -v0 exe:haskavel -- make:job SendCommentDigest
```

When `make:model --group <Group>` targets an existing cohesive model module such as `app/Models/Publishing.hs`, the generator writes a non-destructive `app/Models/<Group>.<Name>.draft.hs` review snippet instead of overwriting hand-edited model code. With `--migration`, it shares `Haskavel.Cli.Migrate.nextMigrationFilename` to create a sequential or timestamped draft SQL file.

## Interactive and scripted REPL (`haskavel tinker`)

`haskavel tinker` runs `cabal repl` over the discovered project library (`lib:application` in `starter/`). Pure expressions do not open database connections or require PostgreSQL to be running.

```sh
# Start an interactive REPL session
cabal run -v0 exe:haskavel -- tinker

# Evaluate a pure domain expression offline (PostgreSQL stopped or unreachable)
DATABASE_URL="postgresql://postgres:postgres@127.0.0.1:1/unreachable" \
  cabal run -v0 exe:haskavel -- tinker --eval 'Domain.Posts.mkPostTitle "Shipping Stage 1"'

# Run a bracket-scoped PostgreSQL query that releases all connections on exit
DATABASE_URL="postgresql://postgres:postgres@127.0.0.1:5432/haskavel_test" \
  cabal run -v0 exe:haskavel -- tinker --eval 'Dev.runTinkerTx (pure (42 :: Int))'
```

Inside `starter/app/Dev.hs` (re-exported by `Application`), three bracket-scoped helpers wrap `Haskavel.Core.Lifecycle.withResourceScope` with a two-connection development pool:

- `Dev.withDevApp :: (AppEnv -> IO a) -> IO a`
- `Dev.runTinker :: AppM a -> IO a`
- `Dev.runTinkerTx :: TxM a -> IO a`

Because cleanup runs inside `withResourceScope`, normal returns, synchronous exceptions, and asynchronous cancellations (`Async.cancel`) all close every pooled connection and leave zero residual rows in `pg_stat_activity`.

## Starter `.agents/skills/` and `skills:check`

Both `starter/.agents/skills/` and every project created by `haskavel new` include six concise skill guides (`appm-and-txm`, `models-and-queries`, `routes-and-pages`, `contracts-and-ts`, `migrations-and-schema`, and `testing-and-cli`). Verify them mechanically in local workflows and CI:

```sh
cabal run -v0 exe:haskavel -- skills:check --json
```

`skills:check` validates frontmatter, line limits (`<= 160` lines), relative file paths, exposed Haskell modules, live `haskavel` subcommands, and zero stale or forbidden tokens, exiting `0` when `findingCount` is `0` and `1` otherwise.
