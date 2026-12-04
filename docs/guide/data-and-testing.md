---
description: Single-connection TxM transactions, Persistent and Esqueleto query helpers, batch loaders, PostgreSQL test fixtures, N+1 query assertions, factories, and idempotent seeders.
---

# Data layer and PostgreSQL testing

Laravel Haskell models are immutable Haskell records rather than active objects. Reading a field on a record does not perform database I/O. Every multi-step write composes inside the opaque single-connection `TxM` monad, while list queries, pagination, scopes, and relationship loading build directly on Persistent and Esqueleto without introducing a custom wrapper query language.

## Single-connection transactions (`TxM`)

`Laravel.Data.Tx` (re-exported through `Laravel.Data`) defines `TxM`, an opaque transaction monad backed by one checked-out PostgreSQL connection from `AppEnv.dbPool`.

- `TxM` does not provide `MonadIO`, `MonadUnliftIO`, or `MonadTrans`, so arbitrary I/O and nested pool checkouts fail at compile time.
- `transaction :: TxM (Either e a) -> AppM (Either e a)` commits on `Right`, rolls back on `Left` or any exception, and throws `MissingDatabasePool` when `AppEnv.dbPool` is `Nothing`.
- `transaction_ :: TxM a -> AppM a` runs an infallible `TxM` block inside `AppM`.
- `runSql` runs Persistent and Esqueleto statements on the checked-out `SqlBackend`, while `runSqlStrictList` forces the result list spine and elements before returning so rows stay readable after the transaction and pool close.
- `withTxPgConn` exposes the underlying `postgresql-simple` `Connection` on the same backend process ID when you need raw PostgreSQL statements.
- When cancellation (`SomeAsyncException`) interrupts `COMMIT`, the pool slot is destroyed and the async exception propagates unmodified rather than being hidden inside `TxCommitOutcomeUnknown`.
- Test-only hooks such as `runTxPoolWithCommit`, `runRollbackTxOnBackend`, and `unsafeLiftTxSyncIO` live in `Laravel.Data.Tx.Internal` and are not re-exported by `Laravel.Data.Tx`, `Laravel.Data`, or `Laravel.Prelude`.

### Savepoints and constraint handling

PostgreSQL marks an entire transaction aborted (SQLSTATE `25P02`) after an uncaught statement error. Use `withSavepoint` and `tryConstraint` to recover cleanly without poisoning the outer transaction:

- `withSavepoint label inner` validates `label` against `[A-Za-z_][A-Za-z0-9_]{0,39}`, assigns a monotonic per-transaction identifier (`sp_1_label`), rolls back to the savepoint on `Left` or synchronous exceptions, and releases the savepoint on `Right`.
- `tryConstraint` wraps a write inside a savepoint and maps PostgreSQL constraint SQLSTATE codes into `DbConstraintError`:
  - `23505` -> `UniqueConstraintViolation`
  - `23503` -> `ForeignKeyViolation`
  - `23514` -> `CheckConstraintViolation`
  - `23502` -> `NotNullViolation`
- `constraintToConflict` translates a `DbConstraintError` into `AppHttpError.ConflictError` for HTTP `409` responses.

## Not-found helpers, pagination, and scopes

`Laravel.Data` provides direct helpers over Persistent and Esqueleto:

- **Not-found mapping:** `requireFound`, `getOrNotFound`, and `getValOrNotFound` return `Either AppHttpError a` (`Left (NotFoundError ...)` inside `TxM`), while `requireFoundOrThrow` throws `NotFoundError` inside `AppM` so `hoistAppMToHandler` responds with Servant HTTP `404` JSON.
- **Signed keyset cursor pagination:** `deriveCursorSigningKey` derives an HMAC-SHA256 signing key from `CoreConfig.sessionSecret` with domain prefix `"laravel-hs:cursor:v1:"`. `paginateCursor` verifies tokens in constant time, rejects tampered tokens with `Left InvalidCursorSignature`, applies a deterministic `(sortColumn, id)` tie-breaker, clamps `cursorLimit` into `[1, max 1 cursorMaxLimit]`, and fetches `limit + 1` rows in a single SQL query without a separate `COUNT(*)`.
- **Bounded offset pagination:** `paginateOffset` clamps `offsetPage >= 1` and `offsetPerPage` into `[1, max 1 offsetMaxPerPage]`, executing the filtered count and paged rows inside one `TxM` snapshot.
- **Composable Esqueleto scopes:** `QueryScope r` wraps `SqlExpr (Entity r) -> SqlExpr (Value Bool)`. Combine reusable filters with `matchAll`, `andScope`, `orScope`, `notScope`, `optionalScope`, and `whereScopes` inside raw Esqueleto queries or pagination helpers.

## Explicit batch relationship loading

To prevent hidden N+1 queries, relationships are loaded explicitly into projection records rather than lazy model getters. `Laravel.Data` exports:

- `batchLoadEntitiesByKey` and `batchLoadByKey`: deduplicate keys via `Set`, short-circuit empty inputs with `0` SQL queries, and issue one `WHERE id IN (...)` query for non-empty batches.
- `batchLoadHasMany`: loads child entities grouped by foreign key in one query, short-circuiting empty inputs with `0` queries.

In the starter application (`starter/app/Models/Publishing.hs`), `PostWithAuthor` carries the post, its required author (`Entity AccountRecord`), and its optional editor (`Maybe (Entity AccountRecord)`). `loadAuthorsForPosts` batches every referenced author and editor ID into one lookup query so loading 5 posts or 50 posts stays constant (`O(1)`).

## Isolated PostgreSQL test fixtures and N+1 checks

`Laravel.Test.Database` (re-exported by `Laravel.Test`) separates single-connection rollback tests from multi-connection isolated schemas at the Haskell type level:

| Mode | Entry points | Isolation and connection policy |
|---|---|---|
| Rollback-scoped | `withMigratedSchema`, `runRollbackTxTest`, `withRollbackTxTest` | Runs each test inside one `TxM` transaction on a pre-migrated schema and rolls back unconditionally. `RollbackTestEnv` does not expose `Pool SqlBackend` or `AppEnv`, so tests cannot commit or check out a second connection. |
| Multi-connection (migrated) | `withIsolatedDbTest`, `withIsolatedTestDb`, `withAdminConn` | Creates a unique PostgreSQL schema (`IsolatedSchema "test_s1_"`) or database (`IsolatedDatabase "test_s1_db_"`), runs `applyMigrations`, builds a query-counted `Pool SqlBackend` and `AppEnv`, and drops the schema or database in `bracket`. |
| Multi-connection (empty) | `withEmptyTestSchema` | Creates an empty isolated schema without applying migrations or opening a transaction, suited for migration runner and live catalog drift suites. |

Every test pool instruments `persistent-postgresql` `"SQL"` log events into a `QueryCounter` (excluding transaction control statements such as `BEGIN`, `COMMIT`, `ROLLBACK`, and `SAVEPOINT`). Wrap an action in `assertMaxQueries counter maxAllowed` or `assertQueryCount counter expected` to fail Hspec with a numbered dump of every executed SQL statement when a regression introduces extra queries.

## Typed factories and idempotent seeders

- **Factories (`Laravel.Test.Factory`):** Define pure deterministic generators with `mkFactory :: (Word64 -> a) -> Factory a`, customize fields with `withOverride`, construct pure values with `buildOne` / `buildMany`, and insert rows in `TxM` (`createOne`, `createMany`) or `AppM` (`createInApp`, `createManyInApp` backed by a `FactorySeq`). Starter factories live in `starter/test/Factories/Publishing.hs`.
- **Seeders (`Database.Seeders.Starter`):** Live under `starter/database/seeders/` and compile as part of `lib:application` so `cabal repl`, CLI commands, and tests share the same compiled seeder code. `seedStarterData` and `runStarterSeeders` run inside `TxM` and check natural keys before inserting so repeated runs skip existing records without duplicate-key errors.

## Running the PostgreSQL test suite

Ensure PostgreSQL 16 is running and reachable via `TEST_DATABASE_URL` (or `DATABASE_URL`). If neither variable is set, `defaultTestDbConfig` falls back to `postgresql://postgres:postgres@127.0.0.1:5432/laravel_hs_test`.

```sh
export TEST_DATABASE_URL="postgresql://postgres:postgres@127.0.0.1:5432/laravel_hs_test"
cabal test all --test-show-details=direct
```

To run only the non-PostgreSQL unit, contract, and compile-fail checks when PostgreSQL is stopped:

```sh
cabal test all --test-show-details=direct --test-option='--skip=Postgres'
```
