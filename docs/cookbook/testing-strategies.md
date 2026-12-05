---
description: Pick the right kind of test for each layer, from pure domain checks and in-memory capability fakes to rollback-scoped TxM tests, isolated PostgreSQL schemas, N+1 assertions, contract properties, and compile-fail fixtures.
---

# Choose a testing strategy

Laravel Haskell gives you several kinds of test, each with a different cost and a different guarantee. The rule of thumb is simple: **test at the lowest layer that can observe the behavior**. Pure functions need no setup. Capabilities can be faked in memory. Only code that genuinely talks to PostgreSQL needs PostgreSQL.

## Decision table

| What you are testing | Use | Needs PostgreSQL | Typical speed |
| --- | --- | --- | --- |
| A domain rule (`mkPostTitle`, `publishPost`, `validateUpdatePost`) | Plain Hspec expectations | No | Microseconds |
| A wire format | `assertContractRoundTrip` with QuickCheck | No | Milliseconds |
| An `AppM` service that uses the clock, logger, mailer, or storage | `mkTestAppEnv` fakes | No | Milliseconds |
| A handler's HTTP behavior | `hspec-wai` against `mkStarterWaiApp` | No, for the in-memory starter routes | Milliseconds |
| A single-connection query or write | `withMigratedSchema` and `runRollbackTxTest` | Yes | Tens of milliseconds |
| Code that commits, or uses more than one connection | `withIsolatedDbTest` or `withIsolatedTestDb` | Yes | Hundreds of milliseconds |
| Migration runners and schema drift | `withEmptyTestSchema` | Yes | Varies |
| The number of SQL statements | `assertMaxQueries` and `assertQueryCount` | Yes | Same as the runner |
| A type-level guarantee | `assertGhcCompileFails` and `assertTscCompileFails` | No | Seconds |

All of these live in `laravel-hs-test`, re-exported from `Laravel.Test`.

## Pure domain tests

Domain modules do not import the framework runtime, so their tests are ordinary function calls. This one comes from the starter's test suite:

```haskell
it "validates PostTitle and publishes drafts" $ do
  let pubAt = UTCTime (fromGregorian 2026 12 4) (secondsToDiffTime 3600)
      reviewer = UserId 7
  case mkPostTitle "Hello Laravel Haskell" of
    Left err -> expectationFailure ("Unexpected title error: " <> show err)
    Right title -> do
      let draft = DomainPost {postId = PostId 1, authorId = UserId 42, title = title,
                              subtitle = Nothing, body = "Published body copy", status = Draft}
      fmap (.status) (publishPost reviewer pubAt draft) `shouldBe` Right (Published pubAt reviewer)
```

Push as much logic as you can into functions like these. They are also what `laravel-hs tinker` evaluates instantly.

## Contract round-trip properties

For every type with a `HasContract` instance, assert that encoding then decoding returns the original value. `Properties.ContractPropertySpec` generates boundary values such as `9007199254740993` and all three `Patch` states:

```haskell
it "round-trips PostDto including branded IDs, nullable fields, dates, timestamps, and Int64 boundaries" $
  property $ forAll genPostDto assertContractRoundTrip
```

Two related helpers protect the generated TypeScript: `assertManualFixturesValid` checks every manual override against its golden JSON file, and `assertGeneratedFilesFresh` fails when the files on disk differ from what the generator would write.

## In-memory capability fakes

`mkTestAppEnv :: IO (AppEnv, TestHandles)` builds an `AppEnv` with `dbPool = Nothing` and four deterministic fakes. The clock starts at `2026-12-04T00:00:00Z` and only moves when you move it:

| Handle | Control functions |
| --- | --- |
| `fakeClock` | `advanceFakeClock`, `setFakeClockTime` |
| `capturingLogger` | `readCapturedLogs`, `clearCapturedLogs` |
| `capturingMailer` | `readCapturedMail`, `clearCapturedMail` |
| `inMemoryStorage` | `readStoredObjects` |

```haskell
it "stamps log entries with the fake clock" $ do
  (env, handles) <- mkTestAppEnv
  runAppM env $ do
    e <- ask
    liftIO (advanceFakeClock handles.fakeClock 90)
    liftIO (logWithClock e.clock e.logger LogInfo (Just "req-1") "post.created" Map.empty)
  logs <- readCapturedLogs handles.capturingLogger
  map (.logMessage) logs `shouldBe` ["post.created"]
```

For `WebM` code, `mkTestRequestContext env` builds a `RequestContext` from a default WAI request, and `runWebM env ctx action` runs the handler. Flash messages written by the handler can be read back from the session store.

::: info Calling transaction without a pool
`mkTestAppEnv` does not include a database pool. Calling `transaction` on it throws `MissingDatabasePool`, which the starter tests on purpose. Use one of the PostgreSQL runners below for database code.
:::

## HTTP tests against the real application

`hspec-wai` exercises the complete WAI stack, including middleware, routing, contracts, and error mapping, without opening a socket:

```haskell
with (mkTestAppEnv >>= mkStarterWaiApp . fst) $ describe "Starter HTTP smoke" $ do
  it "serves GET /healthz with 200 OK" $
    get "/healthz" `shouldRespondWith` 200
  it "serves GET /api/health with 200 OK" $
    get "/api/health" `shouldRespondWith` "{\"status\":\"ok\"}"
```

`Feature.InertiaProtocolSpec` uses the same approach to cover initial HTML, `X-Inertia` JSON responses, `409` version conflicts, partial reloads, `303` redirects with flash data, and `419` CSRF failures.

## Rollback-scoped `TxM` tests

When all the work happens on one connection, the cheapest PostgreSQL test runs inside a transaction that always rolls back. `withMigratedSchema` creates a fresh schema, applies the migrations once, and opens a single-connection pool. Each `runRollbackTxTest` call then runs a `TxM` action and rolls it back:

```haskell
it "isolates rollback tests with zero leakage" $ do
  cfg <- defaultTestDbConfig
  withMigratedSchema cfg $ \migrated -> do
    countFirst <- runRollbackTxTest migrated $ \_ -> do
      _ <- createOne 1 (accountFactory baseTime)
      rows <- runSqlStrictList (selectList [] [] :: SqlPersistT IO [Entity AccountRecord])
      pure (length rows)
    countFirst `shouldBe` 1

    countSecond <- runRollbackTxTest migrated $ \_ -> do
      rows <- runSqlStrictList (selectList [] [] :: SqlPersistT IO [Entity AccountRecord])
      pure (length rows)
    countSecond `shouldBe` 0
```

This is the first half of `D1.4-08` in `starter/test/Feature/DataLayerSpec.hs`.

`withRollbackTxTest cfg action` combines both steps for a one-off test.

The environment passed to the action, `RollbackTestEnv`, deliberately contains only the schema name, the query counter, and fake handles. It does **not** contain a pool or an `AppEnv`. Code that tries to call `transaction` or check out another connection inside a rollback test fails to compile, and `RollbackPoolFail.hs` keeps that guarantee under test. That matters because a second connection would not see the uncommitted rows, and the test would pass or fail for the wrong reason.

## Isolated schema and database tests

Use an isolated runner when the code under test commits, runs `transaction` itself, uses several connections, or exercises a real `AppM` service:

```haskell
it "loads authors for 50 posts in at most two queries" $
  withIsolatedTestDb 2 $ \tenv -> do
    _ <- runAppM tenv.appEnv . transaction_ $ do
      authors <- createMany 1 50 (accountFactory baseTime)
      traverse (\(i, Entity a _) -> createOne (fromIntegral i) (draftPostFactory a baseTime))
               (zip [1 :: Int ..] authors)
    loaded <-
      assertMaxQueries tenv.queryCounter 2 . runAppM tenv.appEnv . transaction_ $ do
        posts <- runSqlStrictList (selectList [] [] :: SqlPersistT IO [Entity PostRecord])
        loadAuthorsForPosts posts
    fmap length loaded `shouldBe` Right 50
```

`withIsolatedDbTest cfg` creates a uniquely named schema (or, with `IsolatedDatabase`, a whole database), applies migrations, builds a query-counted pool and an `AppEnv` with test fakes, runs the body, and drops everything in a `bracket`. `withIsolatedTestDb n` is the shorthand used above: default configuration with a pool of `n` connections. The body receives a `TestDbEnv` with these fields:

| Field | Purpose |
| --- | --- |
| `appEnv` | A complete `AppEnv` whose pool points at the isolated schema |
| `dbPool` | The same pool, for direct use |
| `queryCounter` | Records every non-transaction-control statement |
| `testHandles` | Fake clock, logger, mailer, and storage |
| `schemaName`, `scopedUrl`, `adminUrl`, `migrationCfg` | For tests that need raw access or run migrations themselves |

`withAdminConn tenv` opens a raw `postgresql-simple` connection to the scoped URL when you need to inspect catalog tables.

### Defaults

`defaultTestDbConfig` reads `TEST_DATABASE_URL`, then `DATABASE_URL`, then falls back to `postgresql://postgres:postgres@127.0.0.1:5432/laravel_hs_test`. It uses `IsolatedSchema "test_s1_"`, a pool of `4` connections, a migration lock timeout of `30000` ms, and the migrations in `database/migrations` (or `starter/database/migrations` when run from the repository root).

## Empty schemas for migration tests

`withEmptyTestSchema cfg body` creates an isolated schema without applying migrations or opening a transaction, and passes the body a `MigrationConfig` and the scoped `DatabaseUrl`. It exists for migration runner and schema drift suites that need to start from nothing.

## Compile-fail fixtures

Some guarantees are only meaningful if the wrong code fails to compile. `Laravel.Test.CompileFail` runs GHC or the TypeScript checkers on a fixture and asserts both that compilation fails and that the error mentions the expected names:

```haskell
it "TX-CFb: rejects LiftIoInTxFail.hs (liftIO inside TxM)" $ do
  dir <- resolveStarterDir
  assertGhcCompileFails
    GhcFixtureSpec
      { ghcFixturePath = dir </> "test" </> "Fixtures" </> "CompileFail" </> "LiftIoInTxFail.hs"
      , ghcExtraArgs = txCompileFailPkgArgs
      , ghcExpectedSubstrings = ["MonadIO", "TxM"]
      }
```

`assertTscCompileFails` does the same for `.ts` files with `tsc` (`RunTsc`) and for `.vue` files with `vue-tsc` (`RunVueTsc`). Keep fixtures outside the normal TypeScript include paths, as the starter does with `test/Fixtures/CompileFail/**`, so they never break the regular type check.

The sibling fixtures expect `["AppM", "TxM"]` for `NestedTxFail.hs` and `["RollbackTestEnv", "TxM"]` for `RollbackPoolFail.hs`. See `starter/test/Feature/TransactionSpec.hs` and `Feature/CompileFailSpec.hs` for the complete fixture specifications, including the package arguments they pass to GHC.

## Organizing suites for CI

Name every database-backed `describe` block with a `Postgres` prefix, as the starter does (`describe "Postgres: Feature.DataLayerSpec ..."`). Hspec's `--skip` option then separates the two worlds:

```sh
# Developer laptop or CI job without a database
cabal test all --test-show-details=direct --test-option='--skip=Postgres'

# Full suite against PostgreSQL 16
export TEST_DATABASE_URL="postgresql://postgres:postgres@127.0.0.1:5432/laravel_hs_test"
cabal test all --test-show-details=direct
```

The repository's CI follows the same split: the macOS and Linux build jobs run the non-PostgreSQL suites, and a separate `postgres-integration` job runs the core and starter suites against a `postgres:16` service container.

## Related pages

- [Data layer and PostgreSQL testing](/guide/data-and-testing) documents the fixtures, factories, and seeders.
- [N+1-free list queries](/cookbook/n-plus-one-free-queries) shows `assertMaxQueries` in a full recipe.
- [AppM, WebM, and TxM](/concepts/appm-webm-txm) explains why the rollback runner hides the pool.
