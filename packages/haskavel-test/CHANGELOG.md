# Revision history for haskavel-test

## 0.4.0.0 -- YYYY-MM-DD

- Raise the `crypton` lower bound to `2.3.6`. The public API does not change.

## 0.3.0.2 -- 2026-12-27

- Align with the Haskavel patch release and verify the package on GHC 9.12.5.

## 0.3.0.1 -- 2026-12-12

* Aligned the package version with Haskavel 0.3.0.1.

## 0.3.0.0 -- 2026-12-11

* Aligned with the Haskavel `0.3.0.0` release.

## 0.2.1.0 -- 2026-12-07

* Clamped negative `advanceFakeClock` deltas at `Integer` before `Word64` conversion to prevent monotonic clock underflow.
* Aligned with the `0.2.1.0` lockstep release train.

## 0.2.0.0 -- 2026-12-06

* Aligned with the `0.2.0.0` lockstep release train.
* Added `Haskavel.Test.Workflow` (`runWorkflowToIdle`, `advanceWorkflowClock`, `deliverWorkflowSignal`, `expireWorkflowLease`, `assertWorkflowStatus`, `assertWorkflowStepCount`, `assertWorkflowStepStatus`).
* Added `Haskavel.Test.Broadcast` (`CapturingBroadcastBroker` and broadcast assertions) and `Haskavel.Test.Notifications` (`CapturingNotificationSpy` and notification channel assertions).

## 0.1.0.0 -- 2026-12-06

* Initial public-beta release of `haskavel-test` (10 exposed modules under `Haskavel.Test.*`).
* Provides in-process WAI, Inertia, security, mail, queue, observability, and contract test helpers, controllable `Clock` and capturing fakes, compile-fail test runners, rollback/isolated PostgreSQL and SQLite test harnesses, `assertMaxQueries` N+1 ceilings, and fixture factories.
* See the repository root changelog for the full cross-package release summary: https://github.com/georgebuilds/haskavel/blob/main/CHANGELOG.md
