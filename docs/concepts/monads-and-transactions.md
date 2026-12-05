---
description: Understand Laravel Haskell's three concrete monads (AppM, WebM, and TxM), replaceable AppEnv capability records, LIFO ResourceScope management, and the compile-time rule keeping mail and storage I/O strictly outside transactions.
---

# AppM, WebM, and TxM

Laravel Haskell models application effects with three concrete monads instead of a polymorphic effect stack or a string-keyed service container:

- **Pure domain and policy functions**: Take validated values and return values (`Either` or `Validation`) with zero I/O.
- **`AppM`**: Concrete `ReaderT AppEnv IO` for application actions, JSON API handlers, background work, and `tinker` scripts.
- **`WebM`**: Concrete `ReaderT RequestContext AppM` for browser handlers that also need session state, CSRF tokens, client IP, and flash bags.
- **`TxM`**: Opaque single-connection database transaction monad executed from `AppM` via `transaction` or `transaction_`.

## Explicit capability records (`AppEnv`)

Rather than registering string keys in a runtime container or invoking global facades, startup builds one immutable `AppEnv` record holding typed capability interfaces:

- `Clock` (`nowUtc`, `monotonicNsec`): replaced by `FakeClock` in tests so expiry and throttling tests run deterministically.
- `Logger` (`minLogLevel`, `writeLog`): structured JSON logger in production, `CapturingLogger` in tests.
- `Mailer` (`sendMail`): `fileCaptureMailer` in development (`storage/mail-capture/`), `CapturingMailer` via `Laravel.Test.Mail` in tests.
- `Storage` (`storagePut`, `storagePutStream`, `storageGet`, `storageGetStream`, `storageDelete`, `storageExists`): `localDiskStorage` in the default workspace, `InMemoryStorage` with fault injection in tests.
- `SessionStore` (`postgresSessionStore` over SQL `Pool SqlBackend` or `newInMemorySessionStore` for unit tests), `PasswordHasher`, `LoginThrottle`, and `PrincipalLoader`.

If a capability is missing or has the wrong type, GHC rejects the program at compile time rather than failing on a live request.

## Deterministic startup and `ResourceScope`

Long-lived resources (database connection pools, bounded Argon2id runners, extension handles, and background tasks) are acquired once at startup inside a `ResourceScope` (`Laravel.Core.Lifecycle`) and released in strict reverse acquisition order (LIFO) on graceful `SIGTERM` shutdown, on `DrainedRebuild` in `laravel-hs dev`, or when `Dev.runTinker` exits. Request handlers borrow `AppEnv`; they do not open their own pools.

## Why `TxM` omits `MonadIO` and nested `transaction` calls

`Laravel.Data.Tx` exports `TxM` abstractly without `MonadIO`, `MonadUnliftIO`, or `MonadTrans`, and `transaction :: TxM (Either e a) -> AppM (Either e a)` returns `AppM` rather than `TxM`. Two high-severity bugs become compile errors:

1. **No nested pool checkouts**: Calling `transaction` inside `TxM` does not compile, preventing small-pool deadlocks and accidental independent commits. Use `withSavepoint` for partial rollback inside one transaction, and `tryConstraint` to translate PostgreSQL (`23505`, `23503`, `23514`, `23502`) and SQLite constraint errors into values.
2. **No external side effects before commit**: Sending mail, calling remote APIs, or writing uploaded files cannot be undone by `ROLLBACK`. Because `liftIO` does not compile inside `TxM`, mail must leave a transaction through one of two explicit seams:
   - `enqueueMailTx` / `enqueueMailableTx`: atomically writes a `mail.send` row to `job_queue` on the same connection so rollback erases the intent too, then `relayQueuedMailOnce` delivers strictly outside `TxM`.
   - `sendMailAfterCommit` / `runTxWithPostCommitMail`: commits first, returns the connection to the pool, and dispatches mail only on `Right`.
   - Likewise, file uploads stream to `Storage` outside `TxM` and run compensating `storageDelete` outside `TxM` if the metadata insert fails.

## Deep-dive guides

- [Deep dive: AppM, WebM, and TxM](/concepts/appm-webm-txm) inspects the exact record definitions, compile-fail fixtures, and commit-outcome semantics.
- [Configuration and lifecycle](/guide/configuration-and-lifecycle) documents `EnvReader`, `ResourceScope`, `BoundedRunner`, timeouts, and graceful shutdown.
- [Data layer and PostgreSQL testing](/guide/data-and-testing) covers `TxM`, savepoints, `tryConstraint`, and database test runners.
