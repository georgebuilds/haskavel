---
description: Complete reference for the haskavel command-line tool, including every shipped command and flag, project discovery and delegation, schemaVersion 1 JSON output, stdout and stderr separation, and exit codes 0 through 4.
---

# haskavel CLI

`haskavel` is the Artisan-style command-line tool for Haskavel. It is built from `packages/haskavel-cli` as `exe:haskavel` and reports its version as `haskavel 0.4.0.0`. Run it through Cabal from the repository, or install the CLI through the [public distribution channels](/guide/public-distribution):

```sh
cabal run -v0 exe:haskavel -- <command> [arguments]
```

The `-v0` flag silences Cabal's own build messages, which matters when you pipe `--json` output into another tool.

## Commands

| Command | Scope | Status | Summary |
| --- | --- | --- | --- |
| `new <dir> [OPTIONS]` | workspace | Shipped | Scaffold a new Haskavel full-stack project |
| `dev [OPTIONS]` | workspace | Shipped | Run supervised GHCi reload server and Vite 8 HMR |
| `tinker [OPTIONS]` | workspace | Shipped | Open `cabal repl` over the project library, or evaluate one expression |
| `make:controller <Name> [--resource] [--html]` | workspace | Shipped | Generate a typed controller module under `app/Http/Controllers/` |
| `make:request <Name>` | workspace | Shipped | Generate a `ViaContract` request DTO and validation stub under `app/Http/Requests/` |
| `make:model <Name> [--group G] [--migration]` | workspace | Shipped | Generate a cohesive Persistent model (or non-destructive group draft) and optional migration |
| `make:job <Name>` | workspace | Shipped | Generate a versioned background job module under `app/Jobs/` |
| `skills:check [--root DIR] [--json]` | workspace | Shipped | Validate `.agents/skills/*/SKILL.md` against real files, modules, and CLI commands |
| `list [--json]` | workspace | Shipped | List workspace, project, and extension commands |
| `version [--json]` | workspace | Shipped | Print the CLI version |
| `route:list [--json]` | project | Shipped | Print declared Servant routes and mounted WAI applications |
| `contract:generate [--check] [--json] [--out DIR]` | project | Shipped | Generate TypeScript contracts and route helpers, or check for drift |
| `migrate`, `migrate:status`, `migrate:check-drift`, `migrate:draft` | project | Shipped | Apply SQL migrations, inspect history, check schema drift, and draft SQL (see [Migrations and schema drift](/guide/migrations)) |
| `queue:work [OPTIONS]` | project | Shipped | Process durable PostgreSQL 16 background jobs with leases, heartbeats, and `SIGTERM` drain |
| `queue:failed [--queue NAME] [--limit N] [--json]` | project | Shipped | List quarantined failed background jobs with structured `last_error` diagnostics |
| `queue:retry <job-id> \| --all [--json]` | project | Shipped | Re-queue one failed job by ID or all failed jobs with reset attempt counts |
| `schedule:list [--json]` | project | Shipped | List registered recurring scheduled tasks, cron expressions, and overlap policies |
| `schedule:run [--local] [--json]` | project | Shipped | Evaluate due scheduled tasks once using PostgreSQL 16 advisory locks (or `--local` in dev/test) |
| `schedule:work [--tick-seconds N] [--json]` | project | Shipped | Run the continuous PostgreSQL 16 distributed scheduler loop with graceful `SIGTERM` drain |
| `cache:prune [--json]` | project | Shipped | Prune expired entries from the active cache store |
| `storage:s3-status [--json]`, `storage:s3-check [--json]` | extension | Shipped | Inspect redacted S3 config and probe bucket reachability (when built with `cabal.project.drivers`) |
| `mail:smtp-status [--json]`, `mail:smtp-check [--json]` | extension | Shipped | Inspect redacted SMTP config and probe EHLO/TLS/NOOP connectivity (when built with `cabal.project.drivers`) |

Running `haskavel` with no arguments, or with `-h` or `--help`, is the same as `haskavel list`.

**Workspace** commands are implemented inside `haskavel` itself. **Project** and **extension** commands are implemented by your application's own CLI executable, and `haskavel` delegates to it.

## Global options

| Option | Purpose |
| --- | --- |
| `--project DIR` or `--project=DIR` | Start project discovery from `DIR`. Accepted anywhere on the command line |
| `HASKAVEL_PROJECT_DIR` | Environment fallback for `--project` |

## Project discovery and delegation

`haskavel` does not link against your application. It finds the project on disk and runs the project's own CLI:

1. **Pick a start directory**: `--project`, then `HASKAVEL_PROJECT_DIR`, then the current directory.
2. **Walk upward.** In each directory, inspect the first `*.cabal` file, sorted by name. If the directory does not hold a usable manifest but contains both `cabal.project` and `starter/application.cabal`, use the starter as the project. This is what makes commands work from the repository root.
3. **Read the manifest.** The library target becomes `lib:<package>`. The CLI executable is `starter-cli` if declared, otherwise `<package>-cli`, otherwise the first executable whose name ends in `-cli`. A manifest without one fails with `MissingCliExecutable`.
4. **Delegate in two phases**, so build noise never corrupts machine-readable output:
   - `cabal build -v0 <cli target>` runs with **both** its `stdout` and `stderr` redirected to the parent's `stderr`.
   - `cabal list-bin -v0 <cli target>` resolves the executable path, and `haskavel` runs that binary directly in the project directory with the remaining arguments.
5. **Forward the exit code** of the project command unchanged.

In the starter, `starter/cmd/CliMain.hs` builds the project's registry: `routeListCommand`, `contractGenerateCommand` with the starter's routes, page registry, extra declarations, and manual contracts, and every extension command through `registerExtensionCommands`.

## Output conventions

| Mode | `stdout` | `stderr` |
| --- | --- | --- |
| Human (default) | Tables and results | Warnings, diagnostics, and delegated build output |
| `--json` | Exactly one UTF-8 JSON document followed by a single LF | Everything else |

JSON documents are encoded canonically by `Haskavel.Cli.Json`: object keys are sorted lexicographically at every level, and every document includes `"schemaVersion": 1`. Structured errors use one envelope:

```json
{"details":{"command":"nonexistent-cmd","message":"Unknown command: nonexistent-cmd","projectDiscovery":"..."},"error":"UnknownCommand","schemaVersion":1}
```

| `error` value | When |
| --- | --- |
| `UnknownCommand` | The command is not a workspace command and no project could be discovered |
| `InvalidUsage` | Unsupported or missing CLI flags |
| `InvalidIdentifier` | Invalid Cabal package name or Haskell identifier in `new` or `make:*` |
| `TargetAlreadyExists` | Target file or non-empty directory already exists without `--force` |
| `InvalidFrameworkPath` | `--framework-path` is missing required framework packages |
| `ProjectNotFound` | Project discovery failed for a project-scoped workspace command |

## Exit codes

| Code | Meaning |
| --- | --- |
| `0` | Success |
| `1` | Runtime failure, project discovery failure, build failure before delegation, Vite crash in `dev`, failed `skills:check`, or an invalid flag for a project command |
| `2` | Unknown command, invalid usage, invalid identifier, existing target without `--force`, configuration validation failure, or a contract validation or fixture error |
| `3` | Forwarded from project commands, for example contract drift from `contract:generate --check` |
| `4` | Forwarded from project commands, for example live schema drift |

Delegated commands pass their exit code through verbatim, so scripts can rely on these values no matter which layer produced them.

## `list`

```sh
haskavel list
haskavel list --json
```

The human form prints the CLI version, the detected project package, and a table of commands. The JSON form merges workspace and project entries (workspace entries win on name clashes) and sorts them by name:

```json
{
  "commands": [
    {"name": "contract:generate", "scope": "project", "summary": "..."},
    {"name": "dev", "scope": "workspace", "summary": "Run supervised GHCi reload server and Vite 8 HMR"},
    {"name": "list", "scope": "workspace", "summary": "List available workspace, project, and extension commands"},
    {"name": "route:list", "scope": "project", "summary": "..."},
    {"name": "tinker", "scope": "workspace", "summary": "Start cabal repl over the project library with scoped DB helpers"},
    {"name": "version", "scope": "workspace", "summary": "Print the haskavel CLI version"}
  ],
  "projectDetected": true,
  "projectPackage": "application",
  "schemaVersion": 1
}
```

The actual output is compact on one line. It is formatted here for readability. If the project CLI cannot be built or its output cannot be parsed, `list` still succeeds with the workspace commands and prints a warning to `stderr` in human mode.

## `version`

```sh
haskavel version          # haskavel 0.4.0.0
haskavel version --json   # {"schemaVersion":1,"version":"haskavel 0.4.0.0"}
```

## `route:list`

```sh
haskavel route:list
haskavel route:list --json
```

The table has the columns `METHOD`, `URI`, `NAME`, `SURFACE`, `ACCESS`, and `CONTRACT`. Surfaces are:

| Surface | Meaning | Contract column |
| --- | --- | --- |
| `inertia:page` | An `InertiaGet` route | `Component -> PropsType` |
| `web:redirect` | A `BrowserForm` or `BrowserDelete` route that answers with `303` | `RequestType -> 303` |
| `web:multipart` | A streaming multipart upload route | `Multipart -> 303` or `Multipart -> HtmlResponse` |
| `web:download` | An authorized streaming download route | `-> Stream` |
| `html:page` | A server-rendered Hamlet/HTMX `GET` route | `-> HtmlResponse` |
| `html:form` | A server-rendered Hamlet/HTMX `POST` route | `-> HtmlResponse` |
| `api:json` | A JSON route with `ViaContract` types | `RequestType -> ResponseType` or `-> ResponseType` |
| `wai:mount` | A `MountedWai` sub-application | Empty |

The JSON form writes `{"routes": [...], "schemaVersion": 1}` to `stdout` with sorted keys and nothing on `stderr`. Each route object has these fields:

| Field | Example |
| --- | --- |
| `method` | `"GET"` |
| `uri` | `"/posts/:post/edit"` |
| `name` | `"posts.edit"` |
| `surface` | `"inertia:page"` |
| `access` | `"verified"` |
| `params` | `[{"haskellType": "PostId", "name": "post", "tsType": "PostId"}]` |
| `queryParams` | `[{"haskellType": "Text", "kind": "optional", "name": "search", "tsType": "string"}]` |
| `inertiaComponent` | `"Posts/Edit"` or `null` |
| `requestContract` | `"UpdatePostInput"` or `null` |
| `responseContract` | `"PostEditProps"` or `null` |

Query parameter kinds are `optional`, `required`, `multi`, and `flag`. Neither form needs a database.

## `contract:generate`

```sh
haskavel contract:generate                       # write files
haskavel contract:generate --check               # compare only; write nothing
haskavel contract:generate --check --json        # emit schemaVersion: 1 drift report
haskavel contract:generate --out some/dir        # override the output directory
```

| Mode | Exit codes | `stdout` | `stderr` |
| --- | --- | --- | --- |
| Generate (human) | `0` success, `2` validation or fixture error, `1` bad flag | Empty | The list of written files, or the error |
| `--check` (human) | `0` up to date, `2` validation or fixture error, `3` drift, `1` bad flag | Empty | The result, or the list of missing and out-of-date files |
| `--json` | Same exit codes (`0`, `1`, `2`, `3`) | Single canonical `schemaVersion: 1` JSON object (`checkOnly`, `driftedFiles`, `files`, `upToDate`) or error envelope | Empty |

The starter's default output directory is `starter/resources/js/generated/`, containing `scalars.ts`, `patch.ts`, `types.ts`, `routes.ts`, and `manifest.json`. Run `--check` in CI after every Haskell change that touches routes or contracts.

## `new`

```sh
haskavel new <target-dir> [--name PKG] [--db sqlite|postgres] [--frontend vue|react] [--minimal] [--framework-path REPO] [--force] [--json]
```

Validates the Cabal package name (`^[a-z][a-z0-9-]{1,62}$`) and target directory safety (exiting `2` on invalid names, invalid `--db` or `--frontend` presets, or existing non-empty directories without `--force`), writes the full starter layout configured for SQLite (default) or PostgreSQL (`--db postgres`) with Vue 3 (default) or React 19 (`--frontend react`) plus `.agents/skills/`, and emits `{"createdCount", "createdFiles", "database", "frontend", "packageName", "profile", "schemaVersion": 1, "targetDir"}` when `--json` is passed.

The full 0.4.0.0 scaffold protects its demo post editor with HTTP Basic authentication in development. Use the username `editor` and the private `DEMO_EDITOR_PASSWORD` generated in `.env`. Keep the server on loopback. Missing credentials and production mode disable demo writes. The minimal scaffold omits these routes.

`--minimal` is orthogonal to `--db` and `--frontend`. It emits a clean application skeleton with a welcome route, `/api/status`, `/healthz` and `/readyz` probes, auth and session wiring, one baseline migration, the Vite + Inertia shell, and the six `.agents/skills/` guides, without the demo blog `Posts` and `Attachments` modules, pages, or the twelve demo migrations. `profile` is `"full"` when the flag is absent and `"minimal"` when it is present.

## `make:controller`, `make:request`, `make:model`, `make:job`

```sh
haskavel make:controller <Name> [--resource] [--html] [--force] [--json]
haskavel make:request <Name> [--force] [--json]
haskavel make:model <Name> [--group <Group>] [--migration] [--timestamp] [--force] [--json]
haskavel make:job <Name> [--force] [--json]
```

Every generator validates `<Name>` and `<Group>` against `^[A-Z][A-Za-z0-9_']*$`, refuses to overwrite existing files without `--force` (exit `2`), writes Fourmolu-clean and `-Werror`-clean Haskell, and returns exact registration snippets. When `make:model --group <Group>` targets an existing `app/Models/<Group>.hs`, it writes a non-destructive `app/Models/<Group>.<Name>.draft.hs` snippet instead.

## `skills:check`

```sh
haskavel skills:check [--root DIR] [--json]
```

Validates all six starter `.agents/skills/*/SKILL.md` guides (frontmatter, `<= 160` line limit, real project paths, exposed Cabal and framework modules, live CLI commands, and zero forbidden tokens). Exits `0` when `findingCount` is `0` and `1` when findings are reported.

## `queue:work`, `queue:failed`, `queue:retry`

```sh
haskavel queue:work [--queue CSV] [--concurrency N] [--once] [--poll-ms N]
                      [--lease-seconds N] [--drain-seconds N] [--json]
haskavel queue:failed [--queue NAME] [--limit N] [--json]
haskavel queue:retry <job-id> | --all [--json]
```

All three commands operate against PostgreSQL 16 and fail closed on SQLite with JSON error `"PostgresOnlyOperationInSqlite"` and exit code `1`.

| Command | Canonical `--json` stdout (`schemaVersion: 1`) | Exit codes |
| --- | --- | --- |
| `queue:work` | `{"drainedCleanly":true,"failed":0,"processed":3,"queues":["default","mail"],"reclaimedExpired":0,"retried":0,"schemaVersion":1,"succeeded":3,"workerId":"..."}` | `0` clean exit/drain, `1` DB or SQLite-unsupported error, `2` invalid flags or config error |
| `queue:failed` | `{"failedJobs":[{"attempts":5,"correlationId":...,"failedAt":...,"id":"42","jobType":"mail.send","lastError":{...},"maxAttempts":5,"payloadVersion":1,"queue":"mail"}],"schemaVersion":1}` | `0` ok, `1` DB or SQLite-unsupported error, `2` invalid flags or config error |
| `queue:retry` | `{"jobIds":["42"],"retriedCount":1,"schemaVersion":1}` | `0` retried, `1` job not found in `failed` state (`JobNotFound`) or DB/SQLite error, `2` invalid flags or config error |

See [Queues and background jobs](/guide/queues-and-jobs) for authoring jobs, schema evolution, lease heartbeats, and crash recovery.

## `schedule:list`, `schedule:run`, `schedule:work`, `cache:prune`

```sh
haskavel schedule:list [--json]
haskavel schedule:run [--local] [--json]
haskavel schedule:work [--tick-seconds N] [--json]
haskavel cache:prune [--json]
```

Distributed scheduling (`schedule:work` and `schedule:run` without `--local`) requires PostgreSQL 16 advisory locks (`1819436653` and `1819436654`) and fails closed on SQLite with JSON error `"ScheduleSqliteDistributedUnsupported"` and exit code `1`. `schedule:run --local` works in `development` and `test` only and fails in `production` with `"ScheduleLocalForbiddenInProduction"` and exit code `2`.

| Command | Canonical `--json` stdout (`schemaVersion: 1`) | Exit codes |
| --- | --- | --- |
| `schedule:list` | `{"schemaVersion":1,"tasks":[{"cron":"*/15 * * * *","description":"...","leaseSeconds":60,"name":"maintenance.prune-expired-sessions","overlapPolicy":"skip_if_running"}]}` | `0` ok, `2` invalid flags |
| `schedule:run` | `{"acquiredLeadership":true,"evaluatedAt":"2026-12-05T09:00:00Z","mode":"distributed_postgres","outcomes":[...],"schemaVersion":1}` | `0` ok, `1` DB or SQLite distributed-lock error, `2` invalid flags, config error, or `--local` in production |
| `schedule:work` | `{"drainedCleanly":true,"mode":"distributed_postgres","schemaVersion":1,"tasksExecuted":4,"ticksCompleted":12}` | `0` clean `SIGTERM`/`SIGINT` drain, `1` DB or SQLite distributed-lock error, `2` invalid flags or config error |
| `cache:prune` | `{"backendScope":"shared_postgres","prunedEntries":17,"schemaVersion":1}` | `0` ok, `1` DB error, `2` invalid flags or config error |

See [Scheduling, cache, and rate limits](/guide/scheduling-cache-and-rate-limits) for cron syntax, overlap policies, cache helpers, and shared HTTP rate-limit middleware.

## `storage:s3-status`, `storage:s3-check`, `mail:smtp-status`, `mail:smtp-check`

Registered automatically by `s3Extension` and `smtpExtension` when the application is compiled with `cabal.project.drivers` (`+with-s3 +with-smtp`):

```sh
haskavel storage:s3-status [--json]
haskavel storage:s3-check [--json]
haskavel mail:smtp-status [--json]
haskavel mail:smtp-check [--json]
```

| Command | Canonical `--json` stdout (`schemaVersion: 1`) | Exit codes |
| --- | --- | --- |
| `storage:s3-status` | `{"bucket":"...","driverVersion":"haskavel-driver-s3/0.4.0.0","endpoint":"...","keyPrefix":...,"pathStyle":true,"region":"...","schemaVersion":1,"useSsl":false}` | `0` valid config, `2` invalid flags or `S3_*` config |
| `storage:s3-check` | `{"bucket":"...","bucketExists":true,"endpoint":"...","ok":true,"region":"...","schemaVersion":1,"useSsl":false}` | `0` reachable and bucket exists, `1` unreachable/auth/missing bucket, `2` invalid flags or config |
| `mail:smtp-status` | `{"defaultFrom":"...","driverVersion":"haskavel-driver-smtp/0.4.0.0","hasAuth":false,"heloDomain":"...","host":"...","port":587,"schemaVersion":1,"timeoutSeconds":15,"tlsMode":"starttls"}` | `0` valid config, `2` invalid flags or `SMTP_*` config |
| `mail:smtp-check` | `{"authenticated":false,"heloDomain":"...","host":"...","ok":true,"port":587,"schemaVersion":1,"tlsMode":"starttls"}` | `0` EHLO + TLS/auth + NOOP 250 ok, `1` unreachable/TLS/auth/protocol error, `2` invalid flags or config |

See [Production drivers (S3 and SMTP)](/guide/production-drivers) for setup and local MinIO/Mailpit drills.

## `dev`

```sh
haskavel dev [--host ADDR] [--port PORT] [--vite-url URL] [--on-error pause|serve-stale]
               [--no-vite] [--drain-timeout-ms MS] [--project DIR]
```

| Flag | Default | Purpose |
| --- | --- | --- |
| `--host ADDR` | `127.0.0.1` | Outer HTTP gate bind address |
| `--port PORT` | `PORT` or `3000` | Outer HTTP gate port |
| `--vite-url URL` | `VITE_DEV_SERVER_URL` or `http://127.0.0.1:5173` | Vite 8 HMR origin supervised in its own POSIX process group |
| `--on-error POLICY` | `DEV_ON_COMPILE_ERROR` or `pause` | Behavior while the last reload has a compile error |
| `--no-vite` | off | Run only the GHCi reload supervisor |
| `--drain-timeout-ms MS` | `5000` | In-flight request drain budget during rebuilds and shutdown |
| `-h`, `--help` | | Print usage |

Without `--no-vite`, a project that lacks `package.json` and `vite.config.ts` logs a `[dev]` notice on `stderr` and runs without Vite. See [CLI and dev workflow](/guide/cli-and-dev-workflow) for the reload rules and diagnostic endpoints.

## `tinker`

```sh
haskavel tinker [--target COMPONENT] [--eval EXPR] [--project DIR]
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
- [Queues and background jobs](/guide/queues-and-jobs) covers job authoring, worker leases, poison recovery, and `Haskavel.Test.Jobs`.
- [Scheduling, cache, and rate limits](/guide/scheduling-cache-and-rate-limits) covers cron scheduling, advisory locks, typed caching, and shared rate limits.
