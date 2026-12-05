---
description: How laravel-hs dev keeps a stable HTTP port and a live PostgreSQL pool across GHCi reloads, when it swaps code in place versus draining and rebuilding, and how to group modules so reloads stay well under a second.
---

# Reloads and module boundaries

Laravel developers expect to save a file and refresh the browser. Haskell developers expect a compile step. `laravel-hs dev` closes that gap by keeping the compiler warm inside a supervised GHCi session and swapping the application in place. This page explains the mechanism, the two kinds of reload, and the module layout decisions that keep reloads fast.

## The moving parts

```text
 Browser ──► Outer HTTP gate (Warp, port 3000, stays bound for the whole session)
               │   X-Laravel-Hs-Reload header, /__dev/reload-status, /__dev/gc
               │   pause or serve-stale policy when the last reload failed
               ▼
             Inner Warp listener (ephemeral loopback port, lives inside GHCi)
               │
               ▼
             IORef Wai.Application  ◄── swapped on every compatible reload
               │
             InnerShell in Foreign.Store slot 0
               generation, poolRevision, in-flight count, status,
               configFingerprint, schemaFingerprint, dbPool, releaseResources,
               scopedWorkers, currentWaiApp, innerPort
```

Three processes cooperate:

1. **The supervisor** (`Laravel.Cli.Dev` inside `exe:laravel-hs`) owns the outer HTTP gate, an `fsnotify` watcher, and a piped `cabal repl` child in its own POSIX process group.
2. **The GHCi child** loads the project library, for example `lib:application`, and runs commands the supervisor sends it, such as `:reload` followed by `Dev.devReloadJson`.
3. **The inner application** runs on a loopback Warp listener started by `Laravel.Core.Dev` inside GHCi. The outer gate proxies to it.

## Why `Foreign.Store`

GHCi's `:reload` discards every value defined in interpreted modules. A database pool held in an ordinary variable would be lost, and with it every open connection. `Foreign.Store` keeps a value in a numbered slot that survives `:reload`, because the slot lives in the GHC runtime rather than in the reloaded code.

`Laravel.Core.Dev.BootStore` stores an `InnerShell` record in slot `0`, tagged with `bootStoreLayoutVersion`. Two safety rules follow:

- If the record's layout ever changes, reading it with the new code would be undefined behavior. So whenever GHCi reports that `BootStore` itself recompiled, or a `.cabal` file changes, the supervisor shuts the child down cleanly (`Dev.devShutdown`, then `:quit`) and starts a fresh GHCi session.
- `BootStore` is a leaf module that does not import any other framework module. Ordinary edits elsewhere in the framework or application never touch it, so they never force a restart.

## Compatible swaps and drained rebuilds

After each successful `:reload`, `Dev.devReloadJson` decides how much to replace. It compares two fingerprints with the values stored in the `InnerShell`:

| Fingerprint | Computed from | Changes when |
| --- | --- | --- |
| `ConfigFingerprint` | SHA-256 over resource-affecting `CoreConfig` fields | `.env` or environment edits change the database URL, session secret, pool settings, server limits, base URL, mode, or asset version |
| Schema fingerprint | The exported Persistent `EntityDef` list (`devEntityDefs`) and applied migration history | A model field, table, or migration changes |

| Reload mode | When | What happens | `poolRevision` |
| --- | --- | --- | --- |
| `CompatibleSwap` | Both fingerprints unchanged | Build a new `Wai.Application` from the existing `AppEnv` and write it into the `IORef`. In-flight requests finish on the old code. | Unchanged |
| `DrainedRebuild` | Either fingerprint changed | Mark the gate as rebuilding, wait for in-flight requests up to the drain budget, release the old `ResourceScope` (closing the pool), acquire fresh resources, build a new `AppEnv` and application | Incremented |
| `InitialBoot` | First load | Acquire resources and start the inner listener | Set to `1` |

The distinction matters because rebuilding a pool is slow and disruptive, while swapping a function pointer is not. In the Stage 0 measurements the compatible swap itself took `0.3 ms`, and the model edit that forced a rebuild spent `19.6 ms` in the swap phase.

::: tip Watch poolRevision
`GET /__dev/reload-status` reports `generation` (incremented on every successful reload) and `poolRevision` (incremented only on rebuilds). If `poolRevision` climbs on edits you expected to be compatible, something in the edit changed configuration or schema.
:::

## Honest failure reporting

A reload loop that silently keeps serving old code is worse than no reload loop, because you end up debugging behavior you already changed. The gate therefore always says what it is serving, through the `X-Laravel-Hs-Reload` header and the status endpoint:

| Gate state | Header value |
| --- | --- |
| Serving the latest code | `serving-current; gen=N; mode=compatible` or `mode=rebuilt` |
| Last reload failed, `pause` policy (default) | `failed-paused; last-good-gen=N` with HTTP `503` and a `file:line:col` diagnostic |
| Last reload failed, `serve-stale` policy | `failed-serving-stale; stale-gen=N` plus a red `#laravel-hs-stale-banner` injected into HTML responses |
| Reload or rebuild in progress | `reloading; last-good-gen=N` or `draining-rebuilding; last-good-gen=N` |
| Starting or stopping | `booting; last-good-gen=0` or `shutting-down` |

Saving a fix returns the gate to `serving-current` without restarting GHCi and without touching the pool.

## Keeping reloads fast: cohesive module groups

GHCi recompiles a changed module and everything that imports it. The single biggest factor in reload latency is therefore the import graph, not the compiler. Stage 0 measured three representative edits with GHC's `-v1` output to see exactly which modules recompiled:

| Edit | Median edit-to-response | Modules recompiled | Mode |
| --- | --- | --- | --- |
| Controller (`Http/Controllers/Posts.hs`) | 342.6 ms | 1 | compatible |
| Compiled Hamlet template (`edit.hamlet`) | 366.8 ms | 1 (`Views.Posts`) | compatible |
| Runtime Hamlet template (`DEV_RUNTIME_TEMPLATES=1`) | 88.2 ms | 0 | compatible |
| Model (`Models/Publishing.hs`) | 464.7 ms | 4 | rebuilt |

Those numbers depend on a few layout rules that the starter follows:

1. **Route modules do not import controllers.** `Routes.Web` and `Routes.Api` import only types. Controllers import the routes (for typed links), not the other way around. A controller edit therefore never recompiles a route module, and a route edit recompiles only what uses those routes.
2. **`Application` is the only composition root.** Because one module wires everything, most modules have few dependents.
3. **Persistent models are grouped cohesively, not one giant module.** Persistent's Template Haskell regenerates code for every entity in a `share` block. `Models.Accounts` and `Models.Publishing` are separate modules, and `Models.Publishing` references `AccountRecord` through `mkPersistWith` with the account `EntityDef`, so editing a post field does not recompile accounts. In the Stage 0 model edit, `Models.Accounts` and both route modules stayed untouched.
4. **Pure domain modules sit low in the graph.** `Domain.Posts` does not import Persistent, Servant, or the framework runtime, so it rarely changes because of something else.

::: info Locked Stage 1 budgets
Stage 0 converted its measurements into budgets with the formula `min(ceiling, max(floor, roundUpTo50(1.35 × measured max)))`. The resulting Stage 1 budgets are `600 ms` for a controller edit, `600 ms` for a compiled template edit, and `1500 ms` for a cohesive model edit. Square 1.7a measured the shipped `laravel-hs dev` controller reload at `406.15 ms`, inside its budget. The template and model measurements for the shipped runner are scheduled with Square 1.7b.
:::

## Bounded memory over long sessions

Hot reloading can leak: old code, old closures, and old threads can stay reachable. Stage 0 ran twenty consecutive reload cycles and measured the GHCi process after each:

| Measure | Result | Gate |
| --- | --- | --- |
| Open file descriptors, cycle 3 to 20 | `+0` | `<= 4` |
| Live heap after GC, cycle 5 to 20 | `-0.76%` | `< 20%` |
| Resident memory, cycle 5 to 20 | `+36.52 MiB` | `< 80 MiB` |
| PostgreSQL connections during the run | `1` | `<= 4` (pool maximum) |
| Connections and orphan `ghc` processes after `SIGINT` | `0` and `0` | `0` |

Background threads are tracked as `scopedWorkers` in the `InnerShell` and cancelled during rebuilds, so a worker started by old code cannot keep running against a new schema. `POST /__dev/gc` forces a major collection and returns `ghcLiveBytes` when you want to check memory yourself.

## Clean shutdown

<kbd>Ctrl</kbd>+<kbd>C</kbd> or `SIGTERM` moves the gate to `shutting-down`, drains in-flight requests, runs `Dev.devShutdown` and `:quit` inside GHCi, terminates the child process group if it does not exit, and exits `0`. The Square 1.7a evidence recorded zero orphan `ghc` processes and zero residual PostgreSQL sessions after both signals.

## Related pages

- [CLI and dev workflow](/guide/cli-and-dev-workflow) lists every `dev` flag, the file classification rules, and the status endpoint fields.
- [Stage 0 benchmarks](/reference/stage-0-benchmarks) contains the full measurement tables.
- [Architecture and package layers](/concepts/architecture) explains why `BootStore` is a layer 0 leaf.
