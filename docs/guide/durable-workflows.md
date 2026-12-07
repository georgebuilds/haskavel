---
description: Durable replayable workflows over TxM, job_queue, row-level lease fencing, non-MonadIO WorkflowM determinism, patched evolution, durable timers and signals, LIFO compensations, workflow CLI commands, and deterministic test helpers.
---

# Durable workflows

Haskavel provides a PostgreSQL-native durable workflow runtime (`Haskavel.Workflow`) with a single-worker SQLite 3 `--local` mode for local development and fast tests. Workflows execute as deterministic replayable programs inside `WorkflowM`, persist their execution history in migration `0012_create_workflows.sql`, and schedule continuations through the existing `job_queue` table via `workflow.resume` jobs (`payloadVersion: 1`).

## Schema and dialect matrix

Migration `0012_create_workflows.sql` (with its SQLite 3 companion under `starter/database/migrations/sqlite/0012_create_workflows.sql`) creates four framework-owned tables tracked by `Haskavel.Data.SchemaCheck`:

- `workflow_execution`: durable execution metadata, idempotency key `(workflow_name, idempotency_key)`, current `WorkflowStatus`, lease owner/expiry, monotonic `fencing_token` and `wake_seq`, correlation/trace identifiers, and `wake_at` timer index.
- `workflow_step_log`: ordered step history keyed by `(workflow_id, step_seq)` storing `step_key`, `schema_version`, `kind` (`StepTx`, `Activity`, `Primitive`, `CompensationReg`), `status` (`Completed`, `Compensated`, `Failed`), and JSON output.
- `workflow_patch_marker`: non-sequence patch markers keyed by `(workflow_id, patch_id)` for evolving in-flight workflow definitions safely.
- `workflow_signal`: durable external signals with `(workflow_id, idempotency_key)` deduplication and a partial unread index (`consumed_at IS NULL`) for FIFO consumption.

| Backend | Concurrency mode | Locking & fencing |
| --- | --- | --- |
| PostgreSQL 16 | Multi-worker (`wfWorkerConcurrency >= 1`) | Per-workflow row-level `FOR UPDATE SKIP LOCKED`, monotonic `fencing_token`, and global stale-lease reaper under advisory lock class `1819436655` |
| SQLite 3 | Single-worker `--local` only (`wfLocalSqliteMode = True`, `wfWorkerConcurrency = 1`) | Atomic conditional `UPDATE` lease claiming and monotonic `fencing_token` |

Attempting to start, execute, or reap workflows on SQLite 3 without explicit single-worker local mode (`wfLocalSqliteMode = True` and `wfWorkerConcurrency = 1`) fails fast with `WorkflowMultiWorkerSqliteUnsupported`.

## The non-`MonadIO` `WorkflowM` monad

`WorkflowM` intentionally omits a `Control.Monad.IO.Class.MonadIO` instance so GHC rejects arbitrary `liftIO` calls inside workflow definitions at compile time. All non-deterministic or effectful operations flow through explicit replay-safe primitives:

| Primitive | Delivery semantics | Purpose |
| --- | --- | --- |
| `stepTx` | Effectively once (atomic with `workflow_step_log` inside one fenced SQL transaction) | Database mutations in `TxM` |
| `activity` | At-least-once with deterministic idempotency key `wf:<workflow_id>:<step_seq>` | External HTTP/API or mail/storage side effects in `AppM` |
| `workflowNow` | Memoized on first execution | Deterministic wall-clock `UTCTime` |
| `workflowUuid` | Memoized on first execution | Deterministic UUID v4 `Text` |
| `workflowRandom` | Memoized on first execution | Deterministic `Word64` entropy |
| `sleepUntil` | Durable timer (`WaitingTimer` + delayed `workflow.resume`) | Long-running pauses without holding worker slots |
| `waitForSignal` | Durable FIFO signal consumption (`WaitingSignal`) | Pausing until an external actor delivers a named signal |
| `withCompensation` | Persisted LIFO saga registration | Recording undo handlers (`wf:<id>:comp:<step_seq>`) that survive worker crashes |

On replay, the engine verifies that each replayed `step_seq` matches its persisted `StepKey`, `SchemaVersion`, and `StepKind`. Any mismatch transitions the workflow to `WfDeterminismFailed` and emits a correlated `LogError` (`workflow.determinism_failed`).

## Defining and registering workflows

Register workflows in a `WorkflowRegistry` and attach the `workflow.resume` handler to your application's `JobRegistry`:

```haskell
import Data.Aeson (Value, object, toJSON, (.=))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Haskavel.Jobs (JobRegistry, emptyJobRegistry)
import Haskavel.Workflow (
  SignalName (..),
  StepKey (..),
  WorkflowDefinition (..),
  WorkflowEngineConfig,
  WorkflowRegistry,
  activity,
  defaultWorkflowEngineConfig,
  emptyWorkflowRegistry,
  registerWorkflow,
  registerWorkflowResumeJob,
  stepTx,
  waitForSignal,
  withCompensation,
 )

fulfillOrderWorkflow :: WorkflowDefinition
fulfillOrderWorkflow =
  WorkflowDefinition
    { wfDefName = "orders.fulfill"
    , wfDefVersion = 1
    , wfDefCompensations =
        Map.fromList
          [ ("inventory.release", releaseInventoryComp)
          ]
    , wfDefRun = \inputVal -> do
        reservation <-
          withCompensation
            (StepKey "comp.inventory")
            "inventory.release"
            inputVal
            (activity (StepKey "inventory.reserve") 1 (\idemKey -> reserveInventory idemKey inputVal))
        approval <- waitForSignal (SignalName "warehouse.approved")
        _ <- stepTx (StepKey "order.mark_shipped") 1 (markOrderShippedTx reservation approval)
        pure (object ["reservation" .= reservation, "approval" .= approval])
    }
```

Wire the continuation job into your worker queue registry with `registerWorkflowResumeJob engineCfg workflowReg jobReg`.

## Bounded continuation passes and row-level fencing

Each worker pass executes at most `wfMaxStepsPerPass` new steps and enforces a pass budget `wfPassBudgetSeconds` strictly smaller than `wfJobTimeoutSeconds` (`validateWorkflowDialect` rejects invalid budgets). When a pass hits either bound, the worker releases its lease cleanly and atomically enqueues the next `workflow.resume` job (`wf:<id>:wake:<n>`) into `job_queue`.

During execution on PostgreSQL 16:

1. Claiming a workflow locks only its own row in `workflow_execution` via `FOR UPDATE SKIP LOCKED`, so unrelated workflows run concurrently without contention.
2. Each claim and lease reap increments `fencing_token`.
3. Every `stepTx`, step-log insert, patch marker, signal consumption, and status transition verifies the worker's `fencing_token` inside SQL. If a paused worker wakes up after lease expiry, its write fails with `WorkflowFencingLost` and rolls back atomically.
4. A single global reaper (`reapExpiredWorkflowLeases`) guarded by transaction-scoped PostgreSQL advisory lock `pg_try_advisory_xact_lock(1819436655, 1)` reclaims expired `Running` and `Compensating` leases and wakes due `WaitingTimer` rows. Advisory lock class `1819436655` is dedicated exclusively to workflow reaping and never collides with migrations (`1819436652`) or scheduler ticks (`1819436653`, `1819436654`).

## Safe in-flight evolution with `patched` and `deprecatePatch`

Because `workflow_patch_marker` is stored outside `workflow_step_log`, calling `patched "my-patch-id"` never consumes or shifts `step_seq`:

- Existing in-flight workflows with recorded history beyond the current sequence see `patched` return `False` and continue replaying the legacy branch at identical `step_seq` positions.
- Fresh executions (or executions that have reached the frontier) record `my-patch-id` in `workflow_patch_marker` and take the new branch (`True`).
- Once all pre-patch executions have completed, replace `patched "my-patch-id"` with `deprecatePatch "my-patch-id"`, and remove the call completely after all runs recorded with that marker have finished.

## Durable signals and LIFO compensations

Deliver external events via `signalWorkflow cfg wfId (SignalName "approve") idemKey payload`:

- Signals are deduplicated by `(workflow_id, idempotency_key)`.
- Payloads larger than `wfMaxSignalBytes` (default 64 KiB) are rejected with `WorkflowSignalTooLarge`.
- Delivering a signal to a terminal workflow (`Completed`, `Failed`, `CompensationFailed`, `Cancelled`, `DeterminismFailed`) is rejected with `WorkflowTerminalState`.
- If the workflow is currently `WaitingSignal`, `signalWorkflow` atomically resets it to `Pending` and enqueues `workflow.resume`.

When a workflow fails via `failWorkflow` or an unhandled step error, the engine transitions the execution to `WfCompensating` and runs all uncompensated `StepKindCompensationReg` records in reverse (`LIFO`) order using deterministic idempotency keys `wf:<id>:comp:<step_seq>`. Completed undo entries are marked `StepLogCompensated`. If a worker crashes mid-compensation, the reaper preserves `WfCompensating` so the next worker resumes remaining compensations without re-running forward steps. Exhausting `compMaxRetries` transitions the workflow to `WfCompensationFailed` and logs `workflow.compensation_failed`.

## Operator CLI (`workflow:*`)

Mount `workflowCommands` from `Haskavel.Cli.Workflow` in your application's CLI alongside `queueCommands` and `scheduleCommands`:

- `workflow:list [--status STATUS] [--name NAME] [--limit N] [--json]`
- `workflow:inspect <workflow-id> [--json]`
- `workflow:signal <workflow-id> <signal-name> --key <idempotency-key> [--payload JSON] [--json]`
- `workflow:cancel <workflow-id> [--reason TEXT] [--json]`
- `workflow:replay <workflow-id> [--from-step N --confirm] [--json]`

Truncating step history with `workflow:replay --from-step N` requires an explicit `--confirm` flag (exiting with status `2` if omitted) and writes an audited `LogWarn` entry (`workflow.cli.replay_from_step`). All `--json` responses emit canonical sorted-key JSON with `"schemaVersion": 1`.

## Deterministic testing (`Haskavel.Test.Workflow`)

`Haskavel.Test.Workflow` (re-exported by `Haskavel.Test`) drives workflows with `FakeClock` and zero wall-clock sleeps:

- `runWorkflowToIdle`: drives bounded `workflow.resume` passes until waiting, terminal, or `maxPasses`.
- `advanceWorkflowClock`: advances `FakeClock`, runs `reapExpiredWorkflowLeases`, and drives due timers to idle.
- `deliverWorkflowSignal`: persists an idempotent signal and drives the waiting workflow to idle.
- `expireWorkflowLease`: advances `FakeClock` past `wfLeaseSeconds` and runs the expired-lease reaper.
- `assertWorkflowStatus`, `assertWorkflowStepCount`, and `assertWorkflowStepStatus`: Hspec assertions over persisted execution state and step logs.
