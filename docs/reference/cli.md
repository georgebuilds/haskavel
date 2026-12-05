---
description: Complete reference for the laravel-hs command-line tool, including every shipped command and flag, project discovery and delegation, schemaVersion 1 JSON output, stdout and stderr separation, and exit codes 0 through 4.
---

# laravel-hs CLI

`laravel-hs` is the Artisan-style command-line tool for Laravel Haskell. It is built from `packages/laravel-hs-cli` as `exe:laravel-hs` and reports its version as `laravel-hs 0.1.0.0`. Until a packaged binary exists, run it through Cabal from the repository:

```sh
cabal run -v0 exe:laravel-hs -- <command> [arguments]
```

The `-v0` flag silences Cabal's own build messages, which matters when you pipe `--json` output into another tool.

## Commands

| Command | Scope | Status | Summary |
| --- | --- | --- | --- |
| `list [--json]` | workspace | Shipped | List workspace, project, and extension commands |
| `version [--json]` | workspace | Shipped | Print the CLI version |
| `dev [OPTIONS]` | workspace | Shipped (`--no-vite`) | Run the supervised GHCi reload server |
| `tinker [OPTIONS]` | workspace | Shipped | Open `cabal repl` over the project library, or evaluate one expression |
| `route:list [--json]` | project | Shipped | Print declared Servant routes and mounted WAI applications |
| `contract:generate [--check] [--out DIR]` | project | Shipped | Generate TypeScript contracts and route helpers, or check for drift |
| Extension commands, such as `storage:s3-status` | extension | Shipped | Any `CliCommand` an enabled extension registers |
| `new`, `make:*`, `skills:check` | | Planned (Square 1.7b) | Scaffolding, generators, and guidance checks |
| `migrate`, `migrate:status`, `migrate:check-drift`, `migrate:draft` | project | Shipped | Apply SQL migrations, inspect history, check schema drift, and draft SQL (see [Migrations and schema drift](/guide/migrations)) |

Running `laravel-hs` with no arguments, or with `-h` or `--help`, is the same as `laravel-hs list`.

**Workspace** commands are implemented inside `laravel-hs` itself. **Project** and **extension** commands are implemented by your application's own CLI executable, and `laravel-hs` delegates to it.

## Global options

| Option | Purpose |
| --- | --- |
| `--project DIR` or `--project=DIR` | Start project discovery from `DIR`. Accepted anywhere on the command line |
| `LARAVEL_HS_PROJECT_DIR` | Environment fallback for `--project` |

## Project discovery and delegation

`laravel-hs` does not link against your application. It finds the project on disk and runs the project's own CLI:

1. **Pick a start directory**: `--project`, then `LARAVEL_HS_PROJECT_DIR`, then the current directory.
2. **Walk upward.** In each directory, inspect the first `*.cabal` file, sorted by name. If the directory does not hold a usable manifest but contains both `cabal.project` and `starter/application.cabal`, use the starter as the project. This is what makes commands work from the repository root.
3. **Read the manifest.** The library target becomes `lib:<package>`. The CLI executable is `starter-cli` if declared, otherwise `<package>-cli`, otherwise the first executable whose name ends in `-cli`. A manifest without one fails with `MissingCliExecutable`.
4. **Delegate in two phases**, so build noise never corrupts machine-readable output:
   - `cabal build -v0 <cli target>` runs with **both** its `stdout` and `stderr` redirected to the parent's `stderr`.
   - `cabal list-bin -v0 <cli target>` resolves the executable path, and `laravel-hs` runs that binary directly in the project directory with the remaining arguments.
5. **Forward the exit code** of the project command unchanged.

In the starter, `starter/cmd/CliMain.hs` builds the project's registry: `routeListCommand`, `contractGenerateCommand` with the starter's routes, page registry, extra declarations, and manual contracts, and every extension command through `registerExtensionCommands`.

## Output conventions

| Mode | `stdout` | `stderr` |
| --- | --- | --- |
| Human (default) | Tables and results | Warnings, diagnostics, and delegated build output |
| `--json` | Exactly one UTF-8 JSON document followed by a single LF | Everything else |

JSON documents are encoded canonically by `Laravel.Cli.Json`: object keys are sorted lexicographically at every level, and every document includes `"schemaVersion": 1`. Structured errors use one envelope:

```json
{"details":{"command":"nonexistent-cmd","message":"Unknown command: nonexistent-cmd","projectDiscovery":"..."},"error":"UnknownCommand","schemaVersion":1}
```

| `error` value | When |
| --- | --- |
| `UnknownCommand` | The command is not a workspace command and no project could be discovered |
| `InvalidUsage` | Unsupported arguments for `list`, `version`, `dev`, or `tinker` |

## Exit codes

| Code | Meaning |
| --- | --- |
| `0` | Success |
| `1` | Runtime failure, project discovery failure, build failure before delegation, or an invalid flag for a project command |
| `2` | Unknown command, invalid usage, configuration validation failure, or a contract validation or fixture error |
| `3` | Forwarded from project commands, for example contract drift from `contract:generate --check` |
| `4` | Forwarded from project commands, for example live schema drift |

Delegated commands pass their exit code through verbatim, so scripts can rely on these values no matter which layer produced them.

## `list`

```sh
laravel-hs list
laravel-hs list --json
```

The human form prints the CLI version, the detected project package, and a table of commands. The JSON form merges workspace and project entries (workspace entries win on name clashes) and sorts them by name:

```json
{
  "commands": [
    {"name": "contract:generate", "scope": "project", "summary": "..."},
    {"name": "dev", "scope": "workspace", "summary": "Run supervised GHCi reload server and Vite 6 HMR"},
    {"name": "list", "scope": "workspace", "summary": "List available workspace, project, and extension commands"},
    {"name": "route:list", "scope": "project", "summary": "..."},
    {"name": "tinker", "scope": "workspace", "summary": "Start cabal repl over the project library with scoped DB helpers"},
    {"name": "version", "scope": "workspace", "summary": "Print the laravel-hs CLI version"}
  ],
  "projectDetected": true,
  "projectPackage": "application",
  "schemaVersion": 1
}
```

The actual output is compact on one line. It is formatted here for readability. If the project CLI cannot be built or its output cannot be parsed, `list` still succeeds with the workspace commands and prints a warning to `stderr` in human mode.

## `version`

```sh
laravel-hs version          # laravel-hs 0.1.0.0
laravel-hs version --json   # {"schemaVersion":1,"version":"laravel-hs 0.1.0.0"}
```

## `route:list`

```sh
laravel-hs route:list
laravel-hs route:list --json
```

The table has the columns `METHOD`, `URI`, `NAME`, `SURFACE`, and `CONTRACT`. Surfaces are:

| Surface | Meaning | Contract column |
| --- | --- | --- |
| `inertia:page` | An `InertiaGet` route | `Component -> PropsType` |
| `web:redirect` | A `BrowserForm` or `BrowserDelete` route that answers with `303` | `RequestType -> 303` |
| `api:json` | A JSON route with `ViaContract` types | `RequestType -> ResponseType` or `-> ResponseType` |
| `wai:mount` | A `MountedWai` sub-application | Empty |

The JSON form writes `{"routes": [...], "schemaVersion": 1}` to `stdout` with sorted keys and nothing on `stderr`. Each route object has these fields:

| Field | Example |
| --- | --- |
| `method` | `"GET"` |
| `uri` | `"/posts/:post/edit"` |
| `name` | `"posts.edit"` |
| `surface` | `"inertia:page"` |
| `params` | `[{"haskellType": "PostId", "name": "post", "tsType": "PostId"}]` |
| `queryParams` | `[{"haskellType": "Text", "kind": "optional", "name": "search", "tsType": "string"}]` |
| `inertiaComponent` | `"Posts/Edit"` or `null` |
| `requestContract` | `"UpdatePostInput"` or `null` |
| `responseContract` | `"PostEditProps"` or `null` |

Query parameter kinds are `optional`, `required`, `multi`, and `flag`. Neither form needs a database.

## `contract:generate`

```sh
laravel-hs contract:generate                   # write files
laravel-hs contract:generate --check           # compare only; write nothing
laravel-hs contract:generate --out some/dir    # override the output directory
```

| Mode | Exit codes | `stdout` | `stderr` |
| --- | --- | --- | --- |
| Generate | `0` success, `2` validation or fixture error, `1` bad flag | Empty | The list of written files, or the error |
| `--check` | `0` up to date, `2` validation or fixture error, `3` drift, `1` bad flag | Empty | The result, or the list of missing and out-of-date files |

The starter's default output directory is `starter/resources/js/generated/`, containing `scalars.ts`, `types.ts`, `routes.ts`, and `manifest.json`. Run `--check` in CI after every Haskell change that touches routes or contracts.

## `dev`

```sh
laravel-hs dev [--host ADDR] [--port PORT] [--vite-url URL] [--on-error pause|serve-stale]
               [--no-vite] [--drain-timeout-ms MS] [--project DIR]
```

| Flag | Default | Purpose |
| --- | --- | --- |
| `--host ADDR` | `127.0.0.1` | Outer HTTP gate bind address |
| `--port PORT` | `PORT` or `3000` | Outer HTTP gate port |
| `--vite-url URL` | `VITE_DEV_SERVER_URL` or `http://127.0.0.1:5173` | Vite origin (child supervision planned for Square 1.7b) |
| `--on-error POLICY` | `DEV_ON_COMPILE_ERROR` or `pause` | Behavior while the last reload has a compile error |
| `--no-vite` | off | Run only the GHCi reload supervisor |
| `--drain-timeout-ms MS` | `5000` | In-flight request drain budget during rebuilds and shutdown |
| `-h`, `--help` | | Print usage |

Without `--no-vite`, a project that lacks `package.json` and `vite.config.ts` logs a `[dev]` notice on `stderr` and runs without Vite. See [CLI and dev workflow](/guide/cli-and-dev-workflow) for the reload rules and diagnostic endpoints.

## `tinker`

```sh
laravel-hs tinker [--target COMPONENT] [--eval EXPR] [--project DIR]
```

| Flag | Default | Purpose |
| --- | --- | --- |
| `--target COMPONENT` | `lib:<package>` | Cabal component to load |
| `--eval EXPR` | interactive | Evaluate one expression, print the result to `stdout`, and exit |
| `-h`, `--help` | | Print usage |

Pure expressions do not need PostgreSQL. `Dev.runTinker :: AppM a -> IO a` and `Dev.runTinkerTx :: TxM a -> IO a` run database work against a scoped pool that is always closed before the expression returns.

## Related pages

- [CLI and dev workflow](/guide/cli-and-dev-workflow) is the narrative guide to `dev` and `tinker`.
- [Package a reusable extension](/cookbook/reusable-extension) shows how to add commands.
- [Routing and contracts](/guide/routing-and-contracts) explains what `route:list` and `contract:generate` read.
- [Migrations and schema drift](/guide/migrations) covers every `migrate*` command, flag, JSON output shape, and recovery workflow.
