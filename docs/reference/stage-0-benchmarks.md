---
description: Measured Stage 0 architecture gate evidence from spike/stage-0 and Stage 1 reload checks, including cold and warm build footprints on macOS and Linux, controller/Hamlet/model reload latencies, 20-reload leak bounds, and Gate 1 through Gate 6 qualification decisions.
---

# Stage 0 benchmarks

Before extracting any reusable package in Stage 1, Laravel Haskell settled its six core architectural decisions through experiments in `spike/stage-0/`. Every number on this page comes from the recorded Stage 0 evidence (Squares `0.1` through `0.6`) and the Stage 1 `laravel-hs dev` reload measurements recorded in Square `1.7a`.

::: info Reproducing the measurements
The preserved Stage 0 project under `spike/stage-0/` stays pinned to its original freeze files so these measurements remain reproducible. See [Stage 0 spike walkthrough](/guide/stage-0-walkthrough) to run the spike locally.
:::

## Reference environments

Measurements were collected on native hardware under normal background workloads, using the same pinned Haskell toolchain on both platforms.

| Field | macOS arm64 | Linux x86_64 |
| --- | --- | --- |
| Machine and CPU | Apple M4, 10 cores (`Mac16,1`) | Intel N150, 4 cores (Cronus) |
| OS and kernel | macOS 27.0.1 (`Darwin 27.0.0`) | Pop!_OS 24.04 LTS (`Linux 7.1.5`) |
| System RAM | 24 GiB | 11 GiB |
| Cabal `-j` concurrency | `-j8` | `-j3` |
| GHC / Cabal / HLS | `9.10.3` / `3.16.1.0` / `2.14.0.0` | `9.10.3` / `3.16.1.0` / `2.14.0.0` |
| Hackage `index-state` | `2026-12-04T01:29:38Z` | `2026-12-04T01:29:38Z` |
| Native libraries (`libpq` / `zlib` / `openssl`) | `19.0` / `1.4` / `3.5.10` | `16.15` / `1.3` / `3.0.13` |
| PostgreSQL server (Gates 2, 4, 6) | PostgreSQL `16.16` (`postgres:16-alpine`) | Not used in Gate 5 build run |

Reported peak RSS values in the build footprint table measure the peak resident set size of a single child process.

## Gate 1 through Gate 6 rollup

All six Stage 0 gates passed before Stage 1 work began.

| Gate | Square | Verdict | Qualification summary and locked decision |
| --- | --- | --- | --- |
| Gate 1 | 0.3 | PASS | Servant `NamedRoutes` + Inertia v3 adapter + `ViaContract` single-source JSON and TypeScript codecs (`423` LoC browser glue against a `600` LoC hard gate). |
| Gate 2 | 0.4 | PASS | Opaque single-connection `TxM` (`132` LoC) paired with an owned PostgreSQL job queue (`202` LoC against a `280` LoC budget) after disqualifying `odd-jobs-0.2.2` and `postgresql-simple-queue-1.0.1`. |
| Gate 3 | 0.5 | PASS | Hamlet (`shakespeare`) and `blaze-html` retained for server forms, the Inertia v3 root shell, and HTML/plain-text mail, scoring `4.10` against `3.70` for `ihp-hsx-1.5.0`, without importing Yesod. |
| Gate 4 | 0.2 | PASS | Supervised GHCi reload runner behind a persistent outer HTTP gate, versioned `Foreign.Store` `InnerShell`, fingerprinted rebuilds, and cohesive model modules. |
| Gate 5 | 0.1 | PASS | Reproducible pinned plans on macOS arm64 and Linux x86_64, permissive MIT-compatible default plan without cloud SDKs, and an isolated S3 overlay (`minio-hs-1.7.0`). |
| Gate 6 | 0.6 | PASS | Owned SQL migration runner over `postgresql-simple`, `postgresql-libpq`, and `crypton` with SHA-256 history, polling advisory locks, and live catalog drift validation against Persistent. |

## Cold and warm build footprints (Gate 5)

Each build scenario ran in an isolated Cabal store on both reference machines. Neither project required an `allow-newer` stanza.

| Scenario | Platform | Configured pkgs | Boot pkgs | Wall time (s) | Peak child RSS (MiB) |
| --- | --- | ---: | ---: | ---: | ---: |
| (a) Cold minimum starter (`cabal.project`) | macOS arm64 | 173 | 33 | 572.69 | 945.8 |
| (b) Warm null rebuild (`cabal.project`) | macOS arm64 | 173 | 33 | 0.21 | 118.0 |
| (c) Warm single-module edit (`Posts.hs`) | macOS arm64 | 173 | 33 | 4.56 | 912.9 |
| (d) Cold starter + S3 (`cabal.project.s3`) | macOS arm64 | 201 | 35 | 620.70 | 1,045.5 |
| (e) Warm single-module edit (`S3.hs`) | macOS arm64 | 201 | 35 | 5.23 | 1,065.2 |
| (a) Cold minimum starter (`cabal.project`) | Linux x86_64 | 172 | 33 | 4,678.00 | 736.5 |
| (b) Warm null rebuild (`cabal.project`) | Linux x86_64 | 172 | 33 | 2.46 | 83.3 |
| (c) Warm single-module edit (`Posts.hs`) | Linux x86_64 | 172 | 33 | 65.32 | 503.6 |
| (d) Cold starter + S3 (`cabal.project.s3`) | Linux x86_64 | 201 | 35 | 5,391.00 | 742.8 |
| (e) Warm single-module edit (`S3.hs`) | Linux x86_64 | 201 | 35 | 83.30 | 594.0 |

### Cloud SDK isolation delta

Isolating optional drivers into `cabal.project.drivers` keeps heavy SDK dependencies out of every default build:

- **macOS S3 delta (`d - a`):** `+30` packages (`+28` configured, `+2` boot), `+48.01 s` cold build wall time, and `+99.7 MiB` peak child RSS.
- **Linux S3 delta (`d - a`):** `+31` packages (`+29` configured, `+2` boot), `+713.00 s` cold build wall time, and `+6.3 MiB` peak child RSS.
- **Client selection:** `minio-hs-1.7.0` (`Apache-2.0`) compiled cleanly on both platforms. `amazonka-s3` did not solve under the pinned index because of `base-4.20.2.0` bounds. The optional S3 plan also pulls four archived upstream dependencies (`connection-0.3.1`, `cryptonite-0.30`, `cryptonite-conduit-0.2.2`, `memory-0.18.0`), none of which appear in the default freeze file.
- **Plan audit counts:** Stage 0 default plans audited clean at `206` packages on macOS and `205` packages on Linux (`cloud_sdk_hits: []`, `license_failures: []`). In Stage 1 (Square `1.7a`), the multi-package default plan audited clean at `210` packages (`177` configured, `33` boot) with `192` shared constraints verified identical across `cabal.project.freeze`, `cabal.project.drivers.freeze`, and `spike/stage-0/cabal.project.freeze`.

## Reload latencies and blast radius (Gate 4 and Stage 1)

Stage 0 measured five consecutive edit iterations per case inside `spike-dev` on macOS arm64, using GHC `-v1` to record exact module recompilation reasons.

| Case | p50 detect (ms) | p50 GHC (ms) | p50 swap (ms) | p50 HTTP (ms) | p50 edit-to-response (ms) | Max edit-to-response (ms) | Reload mode | Recompiled modules |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | --- | ---: |
| Edit A: Controller (`Posts.hs`) | 82.0 | 248.2 | 0.3 | 5.1 | **342.6** | 428.2 | `compatible` | 1 |
| Edit B1: Compiled Hamlet (`edit.hamlet`) | 95.6 | 266.7 | 0.4 | 3.5 | **366.8** | 393.1 | `compatible` | 1 |
| Edit B2: Runtime template (`DEV_RUNTIME_TEMPLATES=1`) | 80.9 | 0.0 | 0.0 | 6.7 | **88.2** | 90.5 | `compatible` | 0 |
| Edit C: Cohesive model (`Models/Publishing.hs`) | 80.0 | 348.4 | 19.6 | 3.4 | **464.7** | 466.5 | `rebuilt` | 4 |

### Recompilation isolation

GHC `-v1` confirmed the exact blast radius of each edit:

- **Edit A (Controller):** recompiled only `Http.Controllers.Posts` (1 module).
- **Edit B1 (Hamlet template):** recompiled only `Views.Posts` (1 module). `Http.Controllers.Posts` did not recompile.
- **Edit C (Cohesive model):** recompiled `Models.Publishing`, `Policies.Post`, `Http.Controllers.Posts`, and `Application` (4 modules). `Models.Accounts`, `Routes.Web`, and `Routes.Api` did not recompile.

### Locked Stage 1 reload budgets and Square `1.7a` verification

Stage 0 derived Stage 1 latency budgets with the formula `min(hardCeiling, max(targetFloor, roundUpTo50(1.35 * measuredMax)))`:

| Case | Stage 0 measured p50 / max | Locked Stage 1 budget | Stage 1 (`1.7a`) observed result |
| --- | --- | ---: | --- |
| Edit A: Controller (`Http/Controllers/Posts.hs`) | `342.6 ms` / `428.2 ms` | `600 ms` | `406.15 ms` (edit) / `390.55 ms` (revert), `1` module recompiled (`PASS`) |
| Edit B1: Compiled Hamlet (`*.hamlet`) | `366.8 ms` / `393.1 ms` | `600 ms` | Scheduled for Square `1.7b` after Square `1.6` Hamlet views land |
| Edit C: Cohesive model (`Models/Publishing.hs`) | `464.7 ms` / `466.5 ms` | `1,500 ms` | Scheduled for Square `1.7b` full three-edit suite |

In Square `1.7a`, editing `starter/.env` (`DB_POOL_MAX=6`) triggered a `DrainedRebuild` (`poolRevision` incremented `1 -> 2`) in `80.3 ms`, and `laravel-hs dev --no-vite` booted GHCi to `ServingCurrent` in `7,793.8 ms`.

## Twenty-reload leak audit (Gate 4 and Gate 6 rerun)

To verify that long GHCi reload sessions do not leak descriptors, connections, threads, or live heap, Stage 0 ran twenty consecutive reload cycles against PostgreSQL (`poolMaxConnections = 4`) and forced major GCs for heap accounting.

| Checkpoint or delta | RSS | Live heap | Open FDs | PG conns | Pool rev | Gate requirement |
| --- | ---: | ---: | ---: | ---: | ---: | --- |
| Cycle 1 | `334,928 KiB` | `161,235,504 B` | 226 | 1 | 1 | Baseline |
| Cycle 3 | `335,120 KiB` | `160,109,792 B` | 226 | 1 | 1 | FD baseline |
| Cycle 5 (post-GC) | `501,696 KiB` | `152,602,632 B` | 226 | 1 | 1 | Heap and RSS baseline |
| Cycle 20 (post-GC) | `539,088 KiB` | `151,446,464 B` | 226 | 1 | 1 | Final cycle |
| **Cycle 3 -> 20 Open FD delta** | | | **`+0`** | | | `<= 4` (`PASS`) |
| **Cycle 5 -> 20 Live heap delta** | | **`-0.76%`** | | | | `< 20%` (`PASS`) |
| **Cycle 5 -> 20 RSS delta** | **`+36.52 MiB`** | | | | | `< 80 MiB` (`PASS`) |
| **Post-`SIGINT` / `SIGTERM` cleanup** | | | | **`0`** | | `0` PG conns, `0` orphan `ghc` (`PASS`) |

After Square `0.6` added live migration history checks to the schema fingerprint, the 20-reload rerun again held `1` PostgreSQL connection, added `+0` file descriptors, grew RSS by `+72.00 MiB` (inside the `80 MiB` budget), and left `0` PostgreSQL connections and `0` orphan `ghc` processes after `SIGINT`. Square `1.7a` verified the same zero-orphan, zero-connection teardown for `laravel-hs dev --no-vite` under both `SIGINT` and `SIGTERM`.

## Gate qualification decisions

### Gate 1: Servant, Inertia v3, and `ViaContract` (Square 0.3)

Gate 1 tested whether Servant `NamedRoutes` can serve Inertia v3 pages, CSRF-protected browser forms, and typed JSON APIs from one contract layer without exceeding a `600` LoC browser-glue ceiling.

- **Glue line count:** `423` non-blank, non-comment Haskell lines across `Inertia.hs` (`159` LoC), `Session.hs` (`127` LoC), and `RouteInventory.hs` (`137` LoC), plus `490` LoC for `Contract.hs` and `TypeScript.hs` with zero Template Haskell.
- **Inertia v3 protocol (`P-01` through `P-09`):** Initial HTML document with `<script type="application/json" data-page="app">`, `</script><!--` escaping, `X-Inertia: true` JSON envelope, `409 Conflict` with `X-Inertia-Location` on version mismatch, partial reloads preserving `errors` and `flash`, `303 See Other` validation redirects with scoped `X-Inertia-Error-Bag`, `Patch` (`Keep` / `Clear` / `Set`) handling, constant-time `419 Page Expired` CSRF checks, and stateless JSON API `422` responses all passed.
- **Refactor proof across four surfaces:** Adding a required `Capture "team" TeamSlug` parameter to `posts.edit` immediately broke (1) the Servant server record in `Application.hs`, (2) typed Haskell link callers in `Posts.hs` and `Views/Posts.hs`, (3) Vue templates under `vue-tsc --noEmit` (`TS2345`), and (4) `route-list --json`, while `vite build` alone exited `0` because Vite only transpiles.

### Gate 2: Single-connection `TxM` and durable queue (Square 0.4)

Gate 2 proved atomic business writes plus job enqueue on one checked-out connection (`TX-01` through `TX-08`) and qualified Hackage queue libraries on GHC `9.10.3` and `aeson-2.2.5.1`.

| Candidate | Version | Compiles on pinned GHC? | Added packages | Accepts `TxM` `PG.Connection`? | Outcome |
| --- | --- | --- | ---: | --- | --- |
| `odd-jobs` | `0.2.2` | No (`Data.Aeson.Internal` removed in `aeson-2.2.5.1`; `KeyMap` vs `HashMap`) | `+15` | Yes | Disqualified |
| `postgresql-simple-queue` | `1.0.1` | Yes | `+2` | Partial (own `DB` monad; mutates `search_path`) | Disqualified (lacks backoff, leases, heartbeats, quarantine, `last_error`, `idempotency_key`) |
| Custom PostgreSQL queue (Option C) | Local | Yes (`-Wall` clean) | `0` | Yes (`withTxPgConn`) | **Selected** (`202` LoC `<= 280` cap; passes `Q-01..Q-06`) |

All six queue reliability probes passed against PostgreSQL `16.16`:

- `Q-01`: Same `pg_backend_pid()` on `maxConnections = 1` pool; rollback leaves `0` rows.
- `Q-02`: 8 concurrent workers claiming 40 jobs via `FOR UPDATE SKIP LOCKED` produced `40` completions and `0` duplicates.
- `Q-03a` / `Q-03b`: Heartbeats extended leases during a `1.5 s` job without premature takeover; after `kill -9` on a live `spike-worker`, a second worker reclaimed and completed the job in `2,076 ms` (`attempts = 2`).
- `Q-04`: Exponential backoff (`~0.2 s`, `~0.4 s`) followed by poison quarantine (`status = 'failed'`, `last_error` JSONB) on attempt `3`.
- `Q-05` / `Q-06`: `v1 -> v2` payload upgrade decoded cleanly with post-commit mail rendering; `SIGTERM` drained an in-flight `400 ms` job in `426 ms` while leaving queued jobs untouched.

### Gate 3: Template engine scorecard (Square 0.5)

Gate 3 qualified `ihp-hsx-1.5.0` in an isolated overlay (`cabal.project.hsx`) and scored it head-to-head against Hamlet (`shakespeare` + `blaze-html`) across three surfaces (protected edit form with HTMX partial mode, Inertia v3 root shell, and HTML/plain-text mail) plus six XSS vectors (`XSS-01` through `XSS-06`).

| Dimension | Weight | Hamlet score (1 to 5) | `ihp-hsx-1.5.0` score (1 to 5) | Key measured evidence |
| --- | ---: | ---: | ---: | --- |
| Pasted HTML authoring friction (17-line snippet) | 20% | `3.0` | `4.5` | `ihp-hsx` touched `2/17` lines (`14` edits) vs Hamlet `15/17` (`161` edits) and Blaze `17/17` (`738` edits); default `[hsx|...|]` rejected SVG `focusable="false"`. |
| Layout, partial, and HTMX composition | 20% | `4.0` | `3.5` | Hamlet supports external layouts and inline `$maybe`; `ihp-hsx` disallows nested `[hsx|...|]` delimiters inside `{...}`. |
| Compiler and syntax diagnostics (`D1`, `D2`) | 20% | `3.5` | `4.5` | Both give clear `PostId`/`UserId` and `HasField` errors; `ihp-hsx` catches mismatched closing tags, while Hamlet silently accepts 3-space misindentation. |
| Dependency footprint and cold-build delta | 15% | `5.0` | `3.0` | Hamlet adds `0` packages (`0.0 s`); `ihp-hsx` adds `1` transitive package (`lucid2` in plan) and `+12.43 s` (`+2.17%`) isolated compile delta. |
| Reload latency and blast radius | 15% | `5.0` | `3.0` | Hamlet Edit B1 `p50 = 357.2 ms` (`ghc = 253.8 ms`, plus optional `Text.Hamlet.Runtime`); `ihp-hsx` `ghc = 481.7 ms` (estimated `e2r = 534.2 ms`, roughly `1.9x` slower). |
| Three-surface reuse and escaping | 10% | `5.0` | `3.0` | Hamlet renders all three surfaces natively (`hamletFile` + `textFile`); `ihp-hsx` disables `{...}` inside `<script>` (requiring a `blaze-html` workaround for Inertia v3) and does not provide plain-text mail templates. |
| **Weighted total** | **100%** | **`4.10`** | **`3.70`** | **Hamlet retained** (`+0.40` weighted lead; `0` Yesod symbols imported). |

### Gate 6: Owned SQL migration runner and schema-sync cost (Square 0.6)

Gate 6 evaluated four Hackage migration candidates against the pinned toolchain before selecting an owned runner over the already-frozen `postgresql-simple`, `postgresql-libpq`, and `crypton` packages.

| Candidate | Added packages | Build and behavior summary | Decision |
| --- | ---: | --- | --- |
| `postgresql-migration-0.2.1.8` (`BSD-3-Clause`) | 1 | Built and audited clean, but uses MD5 checksums, fails SQLSTATE `25001` in `TransactionPerStep` on concurrent indexes, and lacks advisory locking and JSON status. | Not selected |
| `drifter-postgresql-0.2.1` (`MIT`) | 3 | Built and audited clean, but lacks SQL checksums, deployment locking, and machine-readable status. | Not selected |
| `hasql-migration-0.3.1` (`BSD-3-Clause`) | 22 | Failed to compile against solved `hasql-2.1.0.0`, uses MD5, and would add a second database driver. | Not selected |
| `ihp-schema-compiler-1.5.0` (`MIT`) | 128 | Pulled the IHP framework and MinIO (rejected by starter audit) and failed to compile in `smtp-mail-0.3.0.0`. | Not selected |
| Owned runner (`Laravel.Data.Migrations`) | 0 | Uses SHA-256 checksums, non-blocking `pg_try_advisory_lock` polling (avoiding snapshot deadlocks during `CREATE INDEX CONCURRENTLY`), dirty recovery SQL, and live catalog drift checks. | **Selected** |

Synchronizing a two-column schema change (`0003_add_post_subtitle_and_editor_fk.sql`) into `Models.Publishing` touched `1` Haskell file (`3` lines inserted, `1` removed), rebuilt the CLI executable in `6.348 s`, and completed edit-plus-build-plus-drift-check in `6.881 s` without recompiling `Models.Accounts`, `Domain.Posts`, `Routes.*`, `Views.Posts`, or `Mail.PostPublished`.

## Related pages

- [Stage 0 spike walkthrough](/guide/stage-0-walkthrough) shows how to run `spike/stage-0/` locally.
- [Reloads and module boundaries](/concepts/reload-and-module-boundaries) explains how module structure keeps reloads inside the locked budgets.
- [Migrations and schema drift](/guide/migrations) documents the Stage 1 migration runner extracted from Gate 6.
- [Roadmap and status](/reference/roadmap) tracks how Stage 0 decisions carry into Stages 1 through 5.
