---
description: Author versioned background jobs in Haskavel.Jobs, enqueue atomically inside TxM with idempotency deduplication, run PostgreSQL 16 SKIP LOCKED workers with heartbeat leases and SIGTERM drain, inspect and retry poison jobs, and test with Haskavel.Test.Jobs.
---

# Queues and background jobs

`haskavel-core` includes a durable, crash-recoverable PostgreSQL 16 background job queue and worker supervisor in `Haskavel.Jobs` without requiring an external broker such as Redis or RabbitMQ.

## Architecture and dialect boundaries

Background job persistence lives in the `job_queue` table introduced in migration `0002_create_job_queue.sql` and extended by additive migration `0008_add_job_queue_correlation_and_lease_idx.sql` (`correlation_id`, `timeout_seconds`, and `idx_job_queue_expired_leases`).

- **Atomic enqueueing (`enqueueJobTx`) works on both PostgreSQL 16 and SQLite 3.** You can write domain records and enqueue background jobs inside the same single-connection `TxM` transaction in zero-Docker local development and Hspec tests. If `TxM` returns `Left` or throws, both the domain write and the job row roll back together.
- **Multi-worker claiming, heartbeats, reclaim sweeps, and `queue:work` require PostgreSQL.** CI covers versions 16 and 19. Running worker operations against SQLite fails closed with `PostgresOnlyOperationInSqlite` (CLI exit code `1`), and setting `QUEUE_WORKERS_ENABLED=true` on SQLite fails configuration decoding with `UnsafeProductionDefault`.

## Authoring a versioned job (`make:job`)

Scaffold a new job module under `app/Jobs/` with the CLI:

```sh
haskavel make:job SendCommentDigest
```

Every job carries typed, versioned JSON payloads containing entity IDs and immutable parameters rather than serialized Persistent rows or credentials. A `JobDefinition a` declares:

```haskell
data JobDefinition a = JobDefinition
  { jobTypeName           :: !Text
  , jobPayloadVersion     :: !Int
  , jobDefaultQueue       :: !Text
  , jobDefaultMaxAttempts :: !Int
  , jobDefaultTimeout     :: !NominalDiffTime
  , jobEncodePayload      :: !(a -> Value)
  , jobDecodePayload      :: !(Int -> Value -> Either JobError a)
  , jobHandler            :: !(JobContext -> a -> AppM ())
  }
```

### Schema evolution (`v1` to `v2`)

`jobDecodePayload` receives the integer `payload_version` column alongside the decoded JSON `Value`. During a rolling deploy, upcast older payload versions cleanly and return `JobUnsupportedPayloadVersion` for unrecognized versions:

```haskell
decodeNotifyPostPublished :: Int -> Value -> Either JobError NotifyPostPublishedPayload
decodeNotifyPostPublished 1 val = ... -- upcast v1, defaulting notifyChannel = "email"
decodeNotifyPostPublished 2 val = ... -- parse v2 fields
decodeNotifyPostPublished unsupported _ =
  Left (JobUnsupportedPayloadVersion notifyPostPublishedJobType unsupported [1, 2])
```

Decode errors, unsupported payload versions, unregistered job types, and `JobPermanentError` values classify as non-retryable via `isRetryableJobError` and quarantine permanently to `status = 'failed'` on the first attempt without burning retry budgets.

### Rechecking live database state

See `starter/app/Jobs/NotifyPostPublished.hs` for the reference pattern:

1. Carry only `PostId`, `recipientAccountId`, and `notifyChannel` in the payload.
2. Open a short `TxM` read transaction inside `AppM` to reload the post and recipient account.
3. If the post was deleted or reverted to `Draft` after enqueue, log a structured skip event and return `()` cleanly without sending stale mail.
4. Otherwise enqueue a `mail.send` v1 job with a deterministic `idempotency_key` and propagate `ctx.jobCtxCorrelationId`.

## Atomic enqueueing and deduplication

Call `enqueueJobTx` inside `TxM` alongside your domain write:

```haskell snippet=hs-10-job-enqueue
enqueueRes <-
  transaction $ do
    postId <- insertPostTx input
    enqueueJobTx
      notifyPostPublishedJob
      defaultEnqueueOptions
        { enqIdempotencyKey = Just ("notify-post:" <> T.pack (show postId))
        , enqCorrelationId = Just reqCtx.requestId
        , enqTimeoutSeconds = Just 60
        }
      (NotifyPostPublishedPayload postId recipientId "email")
```

- **Atomic commit and rollback**: `TxM` omits `MonadIO`, so handlers cannot perform mail or network I/O before commit.
- **Idempotency deduplication**: Supplying `enqIdempotencyKey` inserts with `ON CONFLICT (idempotency_key) WHERE idempotency_key IS NOT NULL DO NOTHING` and returns the existing `JobId` on duplicates.
- **Delayed jobs**: Set either `enqDelay` or `enqRunAt` (mutually exclusive) to defer execution into the future.

## Built-in `mail.send` consumer

`registerMailSendJob` registers `mailSendJobDefinition` (`queue_name = 'mail'`, `job_type = 'mail.send'`, `payload_version = 1`), decoding `MailSendJobV1` payloads via `Haskavel.Mail.decodeMailSendJob` and dispatching `AppEnv.mailer.sendMail` strictly outside `TxM`. It works identically with `fileCaptureMailer`, `logCaptureMailer`, `CapturingMailer`, and optional production mail drivers.

Register your jobs in `starter/app/Application.hs` via `starterJobRegistry`:

```haskell snippet=hs-06-job-definition
starterJobRegistry :: JobRegistry
starterJobRegistry =
  case registerMailSendJob emptyJobRegistry >>= registerJob notifyPostPublishedJob of
    Left err -> error ("Invalid starter job registry: " <> show err)
    Right reg -> reg
```

## Running workers, leases, and crash recovery

Run the worker supervisor against PostgreSQL 16:

```sh
haskavel queue:work --queue default,mail --concurrency 4
```

Or drain all currently due jobs once and exit:

```sh
haskavel queue:work --once --json
```

How reliability works under the hood:

1. **Short-checkout `FOR UPDATE SKIP LOCKED` claims**: `claimNextJobPg` checks out a pool connection only for the sub-millisecond `WITH candidate ... FOR UPDATE SKIP LOCKED UPDATE ... RETURNING` statement, increments `attempts`, stamps `locked_by = workerId` and `lease_expires_at = now() + lease`, and returns the connection to the pool before running the handler.
2. **Fenced background lease heartbeats**: While a handler runs, a background heartbeat calls `renewJobLeasePg` every `QUEUE_HEARTBEAT_SECONDS` (`WHERE id = ? AND status = 'locked' AND locked_by = ?`). If another worker already reclaimed the job after a pause or partition, renewal returns `False`, the worker logs `job.lease_lost`, and cancels the stale handler immediately.
3. **Per-job deadlines**: Every handler runs inside `raceWithDeadline` bounded by `timeout_seconds` (`JobTimedOut` retries with exponential backoff up to `max_attempts`).
4. **Crash takeover and reclaim sweeps**: If a worker process is killed mid-job (`SIGKILL` or OOM), its lease stops renewing. Once `lease_expires_at <= now()`, surviving workers automatically reclaim rows with `attempts < max_attempts` or quarantine rows with `attempts >= max_attempts` to `failed` (`lease_expired_exhausted`) via `reclaimExpiredLeasesPg`.
5. **Bounded exponential backoff**: Transient failures transition to `status = 'retry'` with `computeBackoffDelay` scaling exponentially between `QUEUE_BACKOFF_BASE_SECONDS` and `QUEUE_BACKOFF_MAX_SECONDS` with symmetric CSPRNG jitter.
6. **Graceful `SIGTERM` / `SIGINT` drain**: On signal arrival, `ShutdownHandle` halts new claims immediately, waits up to `QUEUE_DRAIN_TIMEOUT_SECONDS` for active jobs to finish, cancels heartbeat threads cleanly, and exits `0` with `"drainedCleanly": true`.

## Inspecting and retrying poison jobs

Jobs that exhaust `max_attempts` or hit a permanent/decode error are quarantined in `status = 'failed'` with structured `last_error` JSONB diagnostics (`kind`, `message`, `attempt`, `maxAttempts`, `workerId`, `failedAt`).

```sh
# List failed jobs (human table or canonical schemaVersion: 1 JSON)
haskavel queue:failed --queue default --limit 50 --json

# Re-queue one failed job (resets status = 'queued', attempts = 0, run_at = now())
haskavel queue:retry 42 --json

# Re-queue all failed jobs
haskavel queue:retry --all --json
```

## Testing with `Haskavel.Test.Jobs`

`Haskavel.Test` re-exports `Haskavel.Test.Jobs`, which provides dual-dialect job assertions and PostgreSQL lease-expiry helpers:

- `fetchJobEnvelope`, `countJobsByStatus`: Inspect stored rows and `last_error` payloads.
- `assertJobEnqueued`, `assertJobCount`, `assertJobStatus`, `assertFailedJobCount`, `assertJobCorrelationId`: Expressive Hspec assertions.
- `expireJobLeaseForTest`: Backdates `lease_expires_at` on PostgreSQL 16 to test lease takeover and fencing deterministically.
- `runWorkerOnceForTest`: Drains due jobs in-process against a test `AppEnv` and `JobRegistry`.

## Related pages

- [Environment variables](/reference/configuration) documents all 11 `QUEUE_*` keys and validation bounds.
- [haskavel CLI](/reference/cli) documents `queue:work`, `queue:failed`, and `queue:retry` flags, JSON schemas, and exit codes.
- [Typed mail and local capture](/guide/mail-and-capture) covers `Mailable` rendering and transactional mail handoff.
- [Database backends (SQLite & PostgreSQL)](/guide/database-backends) explains the PostgreSQL 16 vs. SQLite 3 capability boundary.
