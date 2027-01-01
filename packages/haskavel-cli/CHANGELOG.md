# Revision history for haskavel-cli

## 0.4.0.0 -- YYYY-MM-DD

- Generate applications that use the `v0.4.0.0` tag, the `0.4` package bounds, and the Hackage index state `2026-12-22T11:11:33Z`. The commands do not change.
- Accept `Haskavel.OAuth.IdTokenPolicy` as a framework module when agent skills are validated.

## 0.3.0.2 -- 2026-12-27

- Scaffold Vue and React with Vite 8, initialize React Refresh from the entry module, and fix generated SQLite Posts filtering.

## 0.3.0.1 -- 2026-12-12

- Make tinker tests independent of the reference app and run framework module inventory parity in repository CI.

* Protect full-scaffold demo mutations and editor form routes (including trailing-slash form URLs) with a private per-project editor credential in development and disable them in production.
* The generated Posts page now describes the available actions on both SQLite and PostgreSQL.

## 0.3.0.0 -- 2026-12-11

* Added the `--minimal` scaffold profile and the `profile` field in scaffold JSON output.
* Rendered the new `RunStarted` scheduler status as `started` in `schedule:list` output.

## 0.2.1.0 -- 2026-12-07

* Rethrew `SomeAsyncException` in `debounceLoop` and CLI command guards (`Migrate`, `Queue`, `Schedule`), drained `stdout` and `stderr` concurrently in `runProjectCliCaptureJsonWith`, stripped `Expect` and streamed SSE responses with reload/shutdown teardown in `haskavel dev`, reused existing migrations on `make:model --migration --force`, wired `mailerFromConfig` and `devMailPreviewMount` in scaffolded apps, updated scaffold templates (`PostStatus`, Vite `base`, `createSSRApp`, `usePatchForm`, `scalars.ts`, `tag: v0.2.1.0`), and added `workflow:*` commands to `defaultProjectCommandNames`.

## 0.2.0.0 -- 2026-12-06

* Added `Haskavel.Cli.Workflow` (`workflowCommands`: `workflow:list`, `workflow:inspect`, `workflow:signal`, `workflow:cancel`, and audited `workflow:replay --from-step N --confirm`) and embedded migration `0012_create_workflows.sql` (PG16 + SQLite) into `haskavel new` templates.
* Added `FrontendPreset` (`FrontendVue` | `FrontendReact`) and `--frontend vue|react` support to `haskavel new` (`NewOptions`, `NewProjectResult`), embedding a React 19 + `@inertiajs/react ^3.11.0` + Vite 6 starter with `usePatchForm` and `ViteDev` React Refresh preamble while preserving byte-identical default Vue 3 output.

## 0.1.0.0 -- 2026-12-06

* Initial public-beta release of `haskavel-cli` (11 exposed modules under `Haskavel.Cli.*` plus the `haskavel` executable).
* Provides `haskavel new` project scaffolding (SQLite default and PostgreSQL 16 profile), dual GHCi + Vite 6 `haskavel dev` supervision, `haskavel tinker`, `make:*` code generators, `route:list`, `contract:generate`, `migrate*`, `queue:*`, `schedule:*`, `cache:prune`, and `skills:check`.
* See the repository root changelog for the full cross-package release summary: https://github.com/georgebuilds/haskavel/blob/main/CHANGELOG.md
