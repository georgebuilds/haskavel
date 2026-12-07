# Revision history for haskavel-cli

## 0.2.0.0 -- 2026-12-06

* Added `Haskavel.Cli.Workflow` (`workflowCommands`: `workflow:list`, `workflow:inspect`, `workflow:signal`, `workflow:cancel`, and audited `workflow:replay --from-step N --confirm`) and embedded migration `0012_create_workflows.sql` (PG16 + SQLite) into `haskavel new` templates.
* Added `FrontendPreset` (`FrontendVue` | `FrontendReact`) and `--frontend vue|react` support to `haskavel new` (`NewOptions`, `NewProjectResult`), embedding a React 19 + `@inertiajs/react ^3.11.0` + Vite 6 starter with `usePatchForm` and `ViteDev` React Refresh preamble while preserving byte-identical default Vue 3 output.

## 0.1.0.0 -- 2026-12-06

* Initial public-beta release of `haskavel-cli` (11 exposed modules under `Haskavel.Cli.*` plus the `haskavel` executable).
* Provides `haskavel new` project scaffolding (SQLite default and PostgreSQL 16 profile), dual GHCi + Vite 6 `haskavel dev` supervision, `haskavel tinker`, `make:*` code generators, `route:list`, `contract:generate`, `migrate*`, `queue:*`, `schedule:*`, `cache:prune`, and `skills:check`.
* See the repository root changelog for the full cross-package release summary: https://github.com/georgebuilds/haskavel/blob/main/CHANGELOG.md
