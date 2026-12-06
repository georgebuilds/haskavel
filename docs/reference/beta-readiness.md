---
description: Public Beta v0.1 validation report for Haskavel covering two isolated external pilot applications, the timed 30-minute CRUD onboarding benchmark (OB-TIME), and five injected operator failure-diagnosis drills (OD-01 through OD-05).
---

# Public Beta v0.1 readiness report

Haskavel `0.1.0.0` graduates from Pre-1.0 Alpha to **Public Beta (`v0.1`)** after validating the framework outside its monorepo `starter/` workspace across two independent pilot applications, a timed clean-room onboarding benchmark, and five automated operator failure-diagnosis drills.

Every check below is reproducible from a clean checkout using `scripts/verify-pilots.sh` and `scripts/operator-diagnosis-drill.sh` on the pinned toolchain documented in [Compatibility and PVP policy](/reference/compatibility) (`ghc 9.10.3`, `cabal-install 3.16.1.0`, `fourmolu 0.17.0.0`, Node `22`, and PostgreSQL `16`). See [Upgrading and dependency pins](/guide/upgrading) and [Public distribution and packaging](/guide/public-distribution) for version policy and packaging guarantees.

## Validation summary

| Validation surface | Runner | Result | Headline measurement |
| --- | --- | --- | --- |
| **Pilot A (`pilot-issue-tracker`)** | `scripts/verify-pilots.sh --only pilot-a` | **Passed** | `101.73s` total (`87.10s` `-Werror` build, `1.82s` Hspec, `11` SQLite migrations, `0` drift findings, `0` `starter/` refs across `85` files, Vue 3 `vue-tsc` + `vite build`, `6` clean skills) |
| **Pilot B (`pilot-ops-desk`)** | `scripts/verify-pilots.sh --only pilot-b` | **Passed** | `260.18s` total (`10` PostgreSQL 16 migrations, `0` drift findings, `0` `starter/` refs across `82` files, Hamlet/HTMX + scheduler/cache/rate-limits/queue + non-root `10001:10001` container with `33.8 ms` `SIGTERM` drain) |
| **Onboarding benchmark (`OB-TIME`)** | `scripts/verify-pilots.sh --benchmark-onboarding` | **Passed** | **`123.23s` (`2m 03s`)** end-to-end vs. `1800s` (`30m`) target budget (`warm-cabal-store`, Linux `x86_64`, 4 vCPU) |
| **Operator diagnosis drills (`OD-01..OD-05`)** | `scripts/operator-diagnosis-drill.sh` | **Passed (`5 / 5`)** | All five injected production faults diagnosed and recovered strictly via shipped CLI, `/healthz` + `/readyz`, and 7-field JSON logs (`13.32s` total drill time) |

## External pilot applications

Both pilots are scaffolded strictly inside fresh temporary directories outside the repository's root `cabal.project` via `haskavel new --framework-path "$REPO_ROOT"`. Automated isolation scanning confirms neither pilot imports, copies from, or depends on `starter/`.

### Pilot A: `pilot-issue-tracker` (SQLite + Inertia v3 + Vue 3)

Scaffolded with `haskavel new "$TMP/pilot-issue-tracker" --db sqlite --framework-path "$REPO_ROOT" --json` and extended through real `haskavel make:model`, `make:controller`, `make:request`, and `make:job` invocations before wiring the issue-tracker domain layer.

| Check | Measured result |
| --- | --- |
| Generators exercised | `make:model Issue --migration`, `make:controller Issues --resource`, `make:request StoreIssue`, `make:job NotifyIssueAssigned` |
| Isolation scan | `85` source files scanned, `0` references to `starter/` |
| Dual-dialect SQLite migrations | `11` applied (`0001..0009` plus `0010_create_issues.sql` and `0011_create_issue_attachments.sql`), `0` pending, `migrate:check-drift --json` exited `0` with `0` findings |
| Auth, policies, validation, and Patch | Guest `401` on `/issues`, Argon2id register + login session rotation, cross-user `403` edit denial, applicative multi-field error accumulation across both Inertia PRG (`303` + `props.errors`) and JSON `422` bags, 3-state `Patch` (`Keep`, `Clear`, `Set`) on nullable `due_date`, and stale `ExpectedVersion` returning HTTP `409 Conflict` |
| Streaming uploads and queued mail | Spoofed PNG rejected `422`, valid PNG uploaded and downloaded `200`, cross-user download IDOR denied `403`, `IssueAssignedMail` enqueued in `TxM`, relayed into `Haskavel.Test.Mail` and `fileCaptureMailer`, and verified via `GET /_dev/mail` (`200`) |
| Formatting, build, contracts, frontend, skills | `fourmolu --mode check` (`28` files), `cabal build` (`-Werror`, `87.10s`), `cabal test` (`1.82s`), `contract:generate --check --json` (`upToDate: true`), `npm run typecheck` (`2.77s`), `npm run build` (`2.56s`), `skills:check --json` (`6` skills, `0` findings) |

### Pilot B: `pilot-ops-desk` (PostgreSQL 16 + Hamlet/HTMX + Operations + Container)

Scaffolded with `haskavel new "$TMP/pilot-ops-desk" --db postgres --framework-path "$REPO_ROOT" --json` and extended via `make:model Incident --migration`, `make:controller Incidents --resource --html`, and `make:job EscalateIncident`.

| Check | Measured result |
| --- | --- |
| Isolation scan | `82` source files scanned, `0` references to `starter/` |
| PostgreSQL 16 migrations and drift | `10` applied (`0001..0009` plus `0010_create_incidents.sql`), `0` pending, `migrate:check-drift --json` exited `0` with `0` findings |
| Hamlet + HTMX CRUD and security | Guest `401`, missing-CSRF `419` with security headers (`X-Content-Type-Options`, `X-Frame-Options`, `Referrer-Policy`), HTMX create and resolve partial HTML swaps with verified XSS escaping (`&lt;script&gt;`) |
| Scheduler, cache, rate limits, and worker | `schedule:list --json` (`1` task), `schedule:run --json` (`acquiredLeadership: true`), `SharedPostgres` cache put/get + `cache:prune --json` (`backendScope: "shared_postgres"`), shared PostgreSQL `429` + `Retry-After` while `/healthz` and `/readyz` stay `200`, and `queue:work --once --json` (`succeeded: 1`, `failed: 0`, correlated `requestId` + `jobId` JSON log verified) |
| Formatting, build, and Hspec | `fourmolu --mode check` (`26` files), `cabal build` (`-Werror`, `85.42s`), `cabal test` (`1.89s`) |
| Multi-stage non-root container smoke | Built outside `starter/` from only the four core MIT packages + Pilot B (`161.96s` cached-deps build); verified `uid=10001(app) gid=10001(app)`, `0` missing `ldd` shared libraries, build tools (`ghc`/`cabal`/`node`/`npm`/`gcc`) absent, container `migrate --json` (`10` applied), live `/healthz` + `/readyz` `200`, and `SIGTERM` flipping `/readyz` to `503 draining` (`database: "skipped"`) in **`33.8 ms`** while `/healthz` stayed `200` and the container exited `0` |

## 30-minute onboarding benchmark (`OB-TIME`)

The clean-room benchmark (`scripts/verify-pilots.sh --benchmark-onboarding`) starts from `haskavel new --db sqlite --framework-path "$REPO_ROOT" --json` and builds an authenticated `Note` CRUD slice (migration, Persistent model, typed contracts, Inertia/Vue 3 page, controller, Hspec feature test, and live HTTP smoke) on a Linux `x86_64` (4 vCPU) machine with a warm Cabal store (`~/.cabal/store`).

| Phase | Description | Measured duration |
| --- | --- | ---: |
| `OB-01` | Clean scaffold (`haskavel new --db sqlite`) | `0.03s` |
| `OB-02` | Initial local CLI build, SQLite `migrate`, and `migrate:check-drift` | `71.07s` |
| `OB-03` | `make:model` / `make:controller` / `make:request` and wiring authenticated CRUD | `18.25s` |
| `OB-04` | `contract:generate --check --json`, `vue-tsc`, and `vite build` | `10.11s` |
| `OB-05` | Full `-Werror` build, `fourmolu --mode check`, `cabal test`, and live `/healthz` + `/readyz` smoke | `23.77s` |
| **Total** | **End-to-end clean scaffold to tested authenticated CRUD** | **`123.23s` (`2m 03s` / `1800s` budget)** |

### Friction log and dispositions

| ID | Discovery context | Observed friction | Disposition |
| --- | --- | --- | --- |
| `FR-01` | `OB-03` (`benchmark_onboarding.py`) | `make:*` generators print explicit registration snippets instead of automatically mutating `.cabal`, `Routes.Web`, and `Application.hs` (~15s manual step). | Logged as a post-`v0.1` ergonomics follow-up; keeping explicit wiring preserves compile-time clarity today. |
| `FR-02` | `OB-03` (`benchmark_onboarding.py`) | New tables targeting SQLite require a companion file under `database/migrations/sqlite/` alongside `database/migrations/` (~10s manual step). | Documented in [Database backends](/guide/database-backends); optional `--sqlite` companion scaffolding tracked as a post-`v0.1` follow-up. |
| `FR-03` | Pilot B container `SIGTERM` smoke (`pilot_ops_desk.py`) | `haskavel new`'s embedded `app/Config.hs` and `cmd/Main.hs` templates called `installShutdownHandlers` without reading `SHUTDOWN_READINESS_GRACE_MS`, causing a freshly scaffolded web container to exit on `SIGTERM` before load balancers observed `503 draining`. | **Fixed before Public Beta `v0.1`** in `packages/haskavel-cli/src/Haskavel/Cli/New/Templates.hs` (added `decodeShutdownReadinessGraceMs` and `installShutdownHandlersWithDrainGrace`); verified by Pilot B's `33.8 ms` `SIGTERM` drain test. |

## Operator failure-diagnosis drills (`OD-01` through `OD-05`)

All five incident-response drills run via `scripts/operator-diagnosis-drill.sh` against PostgreSQL 16 and prove that an on-call operator can diagnose and recover from injected faults using only shipped CLI commands, `/healthz` + `/readyz`, and 7-field JSON logs. See [Operator diagnostics](/guide/operator-diagnostics) for the runnable triage playbook.

| Scenario | Injected fault | Measured diagnosis and recovery proof | Duration |
| --- | --- | --- | ---: |
| `OD-01` | Pending migrations (`0007..0009`) and drifted schema | `migrate:status --json` reported `pendingBefore: 3`; `migrate:check-drift --json` exited `4` with `1` finding; `migrate --json` applied `3` migrations; post-recovery `pendingAfter: 0`, `driftFindingsAfter: 0` | `0.56s` |
| `OD-02` | Poisoned queued job correlated with HTTP request | Matched `X-Request-Id` (`1aac2657ebc280ed38ac0d8cd3a9f699`) and `traceId` (`3e23ca867914ece1214ac8776164b9f2`) to worker `stderr` `job.failed` (`jobId: "1"`); `queue:failed --json` listed the quarantined job; `queue:retry` (`retriedCount: 1`) + `queue:work --once --json` replayed cleanly (`replayedSucceeded: 1`, `remainingFailedJobs: 0`) | `2.27s` |
| `OD-03` | Unhandled `Production` `500` exception | HTTP `500` returned `X-Error-Reference: err_d9cc79aeb474632b` and `X-Request-Id` (`f8f95c47dd83e16050fd85795a8ccf83`), matched 1:1 to `http.request.unhandled_exception` (`LogError`) with `leakedSecretsCount: 0` | `2.21s` |
| `OD-04` | Database outage and `SIGTERM` shutdown drain | During proxy outage, `/healthz` stayed `200` while `/readyz` returned `503 not_ready` (`database: "unreachable"`); after reconnect, `/readyz` recovered to `200 ready`; on `SIGTERM`, `/readyz` flipped to `503 draining` (`database: "skipped"`) in **`26.9 ms`** while `/healthz` stayed `200` and the process exited `0` | `2.27s` |
| `OD-05` | API rate-limit burst (`429`) and recovery | Burst statuses `[200, 200, 200, 429, 429]` with `Retry-After: 3` and `X-RateLimit-*` headers; `/healthz` and `/readyz` stayed `200` during burst; `route:list` (`53` routes) and `schedule:list` (`4` tasks) exited `0`; rate-limit JSON log verified; traffic resumed `200` after window reset | `6.01s` |

## Reproducing via `verify-pilots.sh` and `operator-diagnosis-drill.sh`

```bash
# 1. External pilots (Pilot A SQLite + Inertia/Vue 3, Pilot B PG16 + Hamlet/HTMX + container) and OB-TIME
bash scripts/verify-pilots.sh --pg-admin-url "postgresql://postgres:postgres@127.0.0.1:5432/haskavel_test"

# 2. Five injected operator failure-diagnosis drills (OD-01..OD-05)
bash scripts/operator-diagnosis-drill.sh --pg-admin-url "postgresql://postgres:postgres@127.0.0.1:5432/haskavel_test"

# 3. Release readiness, PVP bounds, and release plan checks
python3 scripts/check-pvp.py
python3 scripts/check-release-plan.py --cli-bin "$(cabal list-bin -v0 exe:haskavel)"
python3 scripts/verify-release-readiness.py
```

## Related pages

- [Operator diagnostics](/guide/operator-diagnostics) documents the step-by-step on-call triage commands behind `OD-01` through `OD-05`.
- [Compatibility and PVP policy](/reference/compatibility) lists the pinned toolchain baseline and PVP compatibility guarantees.
- [Inertia v3 feature matrix](/reference/inertia-matrix) maps every supported, experimental, and unavailable Inertia v3 feature to conformance fixtures.
- [Public distribution and packaging](/guide/public-distribution) describes the six-package MIT distribution and optional driver overlay.
