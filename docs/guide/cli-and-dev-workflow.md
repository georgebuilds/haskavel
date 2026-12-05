---
description: Use the laravel-hs CLI to list commands, run the supervised GHCi reload server, handle compile errors, and evaluate expressions in tinker.
---

# CLI and dev workflow

`exe:laravel-hs` (packaged in `packages/laravel-hs-cli`) provides the daily command-line surface for Stage 1 workspaces without depending on `starter/` or requiring external file-watching binaries such as `ghcid`, `entr`, or `watchexec`.

## Shipped commands

Run `cabal run exe:laravel-hs -- list` (or `laravel-hs list --json`) from the repository root or from inside `starter/`:

| Command | Scope | Description |
| --- | --- | --- |
| `laravel-hs list [--json]` | Workspace + Project | Lists available workspace, project, and extension commands with `schemaVersion: 1` canonical JSON output. |
| `laravel-hs version [--json]` | Workspace | Prints the `laravel-hs` CLI version. |
| `laravel-hs dev [OPTIONS]` | Workspace | Runs the supervised GHCi reload server behind a persistent outer HTTP gate. |
| `laravel-hs tinker [OPTIONS]` | Workspace | Opens an interactive `cabal repl` session over the project library or evaluates a single expression with `--eval`. |
| `laravel-hs route:list [--json]` | Project | Prints declared Servant routes and mounted WAI sub-applications. |
| `laravel-hs contract:generate [--check] [--out DIR]` | Project | Generates TypeScript contracts and route helpers or checks for drift (exit code `3`). |

All workspace commands accept `--project <dir>` (or `LARAVEL_HS_PROJECT_DIR`) to target a specific application directory explicitly.

## Supervised GHCi reload server (`laravel-hs dev`)

`laravel-hs dev` pairs the reusable `Laravel.Core.Dev` and `Laravel.Core.Dev.BootStore` runtime in `packages/laravel-hs-core` with an outer Warp HTTP gate, an `fsnotify` watcher, and a piped GHCi supervisor in its own POSIX process group.

```sh
export DATABASE_URL="postgresql://postgres:postgres@127.0.0.1:5432/laravel_hs_test"
cabal run exe:laravel-hs -- dev --no-vite --port 3000
```

### Supported flags

| Flag | Default | Purpose |
| --- | --- | --- |
| `--host <addr>` | `127.0.0.1` | Outer HTTP gate bind address. |
| `--port <port>` | `PORT` or `3000` | Outer HTTP gate TCP port. |
| `--vite-url <url>` | `VITE_DEV_SERVER_URL` or `http://127.0.0.1:5173` | Target Vite HMR origin (full Vite child supervision arrives in Square 1.7b). |
| `--on-error <pause\|serve-stale>` | `DEV_ON_COMPILE_ERROR` or `pause` | Controls HTTP behavior when a reload fails to compile. |
| `--no-vite` | `false` | Skips Vite child supervision and runs the GHCi reload supervisor alone. |
| `--drain-timeout-ms <ms>` | `5000` | In-flight request drain budget during rebuilds and shutdown. |
| `--project <dir>` | Auto-discovered | Explicit project directory override. |

When `--no-vite` is passed or the project directory does not contain `package.json` and `vite.config.ts`, `laravel-hs dev` logs a `[dev]` notice on `stderr`, sets `viteReady: false` in `/__dev/reload-status`, and runs the GHCi reload loop cleanly.

### File classification and reload modes

- **`app/**/*.hs`**: triggers `:reload` followed by `Dev.devReloadJson`. Compatible controller or domain edits swap the inner `IORef Wai.Application` while keeping the PostgreSQL connection pool alive (`poolRevision` does not change). Changes to Persistent `EntityDef` declarations flip the schema fingerprint and trigger a `DrainedRebuild` that drains in-flight requests, releases the prior `ResourceScope`, rebuilds the pool, and increments `poolRevision`.
- **`resources/views/**/*.hamlet`**: triggers `:reload` by default. When `DEV_RUNTIME_TEMPLATES=1` is set in `Development`, Hamlet edits advance generation directly without recompiling Haskell modules.
- **`.env`**: invokes `Dev.devReloadJson` without recompiling Haskell modules. When `ConfigFingerprint` changes (for example, changing `DB_POOL_MAX`), the runtime performs a `DrainedRebuild` and increments `poolRevision`.
- **`*.cabal` or `BootStore` recompilation**: shuts down the child GHCi session cleanly (`Dev.devShutdown` and `:quit`) and starts a fresh GHCi child so `Foreign.Store` layouts do not drift.
- **`resources/js/**`, `resources/css/**`, `dist-newstyle/**`, `.git/**`, and editor swap files (`.swp`, `~`, `.tmp`, `.bak`)**: ignored by the GHCi watcher.

### Inspection endpoints and `X-Laravel-Hs-Reload` headers

The outer HTTP gate stays bound across reloads and exposes two diagnostic endpoints:

- `GET /__dev/reload-status`: returns canonical JSON containing `status`, `generation`, `poolRevision`, `lastReloadMode`, `viteReady`, `recompiledModules`, `lastDurationMs`, `lastDiagnostic`, `ghciPid`, `ghcLiveBytes`, `activeScopedWorkers`, and `inFlightRequests`.
- `POST /__dev/gc`: triggers a major GC inside GHCi and returns the post-GC `ghcLiveBytes`.

Every proxied or error response carries an explicit `X-Laravel-Hs-Reload` header:

| State | HTTP status | `X-Laravel-Hs-Reload` header |
| --- | --- | --- |
| Serving current code | Handler status (e.g. `200`) | `serving-current; gen=N; mode=compatible\|rebuilt` |
| Compile error (`pause`, default) | `503` | `failed-paused; last-good-gen=N` |
| Compile error (`serve-stale`, opt-in) | Handler status (e.g. `200`) | `failed-serving-stale; stale-gen=N` |
| In-flight reload | `503` after drain wait | `reloading; last-good-gen=N` or `draining-rebuilding; last-good-gen=N` |
| Booting or shutting down | `503` | `booting; last-good-gen=0` or `shutting-down` |

### Compile-error policies (`pause` vs `serve-stale`)

- **`pause` (default)**: refuses to serve stale code silently. Requests receive HTTP `503` with an HTML or JSON diagnostic (when `Accept: application/json` or `X-Inertia: true` is present) reporting the exact `file:line:col` location and GHC error message. Saving a valid fix automatically recovers to `serving-current` without rebuilding the PostgreSQL pool.
- **`serve-stale` (opt-in via `--on-error serve-stale` or `DEV_ON_COMPILE_ERROR=serve-stale`)**: continues proxying requests to the last good generation, attaches `X-Laravel-Hs-Reload: failed-serving-stale; stale-gen=N`, and injects a `#laravel-hs-stale-banner` warning bar into `text/html` responses so stale code is never hidden.

### Clean signal teardown

Sending `SIGINT` (<kbd>Ctrl</kbd>+<kbd>C</kbd>) or `SIGTERM` marks the gate `ShuttingDown`, drains in-flight requests, calls `Dev.devShutdown` and `:quit` inside GHCi, terminates the child POSIX process group if needed, and exits with code `0`, leaving zero orphan `ghc` processes and zero residual PostgreSQL sessions.

## Interactive and scripted REPL (`laravel-hs tinker`)

`laravel-hs tinker` runs `cabal repl` over the discovered project library (`lib:application` in `starter/`). Pure expressions do not open database connections or require PostgreSQL to be running.

```sh
# Start an interactive REPL session
cabal run exe:laravel-hs -- tinker

# Evaluate a pure domain expression offline (PostgreSQL stopped or unreachable)
DATABASE_URL="postgresql://postgres:postgres@127.0.0.1:1/unreachable" \
  cabal run exe:laravel-hs -- tinker --eval 'Domain.Posts.mkPostTitle "Shipping Stage 1"'

# Run a bracket-scoped PostgreSQL query that releases all connections on exit
DATABASE_URL="postgresql://postgres:postgres@127.0.0.1:5432/laravel_hs_test" \
  cabal run exe:laravel-hs -- tinker --eval 'Dev.runTinkerTx (pure (42 :: Int))'
```

Inside `starter/app/Dev.hs` (re-exported by `Application`), three bracket-scoped helpers wrap `Laravel.Core.Lifecycle.withResourceScope` with a two-connection development pool:

- `Dev.withDevApp :: (AppEnv -> IO a) -> IO a`
- `Dev.runTinker :: AppM a -> IO a`
- `Dev.runTinkerTx :: TxM a -> IO a`

Because cleanup runs inside `withResourceScope`, normal returns, synchronous exceptions, and asynchronous cancellations (`Async.cancel`) all close every pooled connection and leave zero residual rows in `pg_stat_activity`.
