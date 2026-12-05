---
description: Why Laravel Haskell uses three concrete monads instead of a deep transformer stack, how capability records replace a service container, and which single-connection TxM invariants the compiler enforces.
---

# AppM, WebM, and TxM

Almost every function you write in a Laravel Haskell application runs in one of three monads, or in none at all. Pure domain rules take values and return values. Application services run in `AppM`. HTTP handlers that need sessions run in `WebM`. Database work that must be atomic runs in `TxM`. This page explains what each one can do, what each one deliberately cannot do, and why.

```text
            ┌──────────────────────────────────────────────┐
  WebM  ──► │ RequestContext: request id, session, CSRF,   │
            │ deadline, principal, client IP, Inertia flag │
            └──────────────────────────┬───────────────────┘
                                       │ liftApp
            ┌──────────────────────────▼───────────────────┐
  AppM  ──► │ AppEnv: config, pool, clock, logger, mailer, │
            │ storage, sessions, shutdown, asset version   │
            └──────────────────────────┬───────────────────┘
                                       │ transaction
            ┌──────────────────────────▼───────────────────┐
  TxM   ──► │ One checked-out connection inside BEGIN and  │
            │ COMMIT or ROLLBACK, with savepoint counter   │
            └──────────────────────────────────────────────┘
```

## Concrete monads instead of a transformer stack

Haskell offers many ways to structure effects: `mtl` type classes, free monads, effect libraries, or a plain `ReaderT` over `IO`. Laravel Haskell picks the last one and gives it a name:

```haskell
-- packages/laravel-hs-core/src/Laravel/Core/App.hs
newtype AppM a = AppM {unAppM :: ReaderT AppEnv IO a}
  deriving newtype (Functor, Applicative, Monad, MonadIO, MonadReader AppEnv, MonadUnliftIO)

newtype WebM a = WebM {unWebM :: ReaderT RequestContext AppM a}
  deriving newtype (Functor, Applicative, Monad, MonadIO, MonadReader RequestContext)
```

The reasons are practical:

- **Signatures stay readable.** `apiShow :: PostStore -> PostId -> WebM (ViaContract PostDto)` tells a newcomer everything. There is no constraint list to decode.
- **Error messages stay short.** GHC reports a mismatch between two named types instead of an unsolved constraint deep in a polymorphic stack.
- **It integrates with everything.** Any library that works in `IO` works in `AppM` through `liftIO`, and `MonadUnliftIO` lets `AppM` cooperate with `bracket`, `async`, and resource pools.
- **It is replaceable at the boundary.** Handlers meet Servant through `hoistAppMToHandler` and `hoistWebMToHandler`. A team that prefers an effect library can run it inside `IO` at that seam.

## `AppEnv`: an explicit capability record

Laravel resolves services from a container by name. Laravel Haskell passes one immutable record:

```haskell
data AppEnv = AppEnv
  { config :: !CoreConfig
  , dbPool :: !(Maybe (Pool SqlBackend))
  , clock :: !Clock
  , logger :: !Logger
  , mailer :: !Mailer
  , storage :: !Storage
  , sessionStore :: !SessionStore
  , passwordHasher :: !PasswordHasher
  , loginThrottle :: !LoginThrottle
  , principalLoader :: !PrincipalLoader
  , shutdown :: !ShutdownHandle
  , assetVersion :: !Text
  }
```

Each capability is a small record of functions defined in `Laravel.Services`:

| Capability | Fields | Default constructor | Test replacement |
| --- | --- | --- | --- |
| `Clock` | `nowUtc`, `monotonicNsec` | `systemClock` | `FakeClock` via `fakeClockCapability` |
| `Logger` | `minLogLevel`, `writeLog` | `stderrJsonLogger`, `noopLogger` | `CapturingLogger` via `capturingLoggerCapability` |
| `Mailer` | `sendMail` | `logCaptureMailer` | `CapturingMailer` via `capturingMailerCapability` |
| `Storage` | `storagePut`, `storageGet`, `storagePutStream`, `storageGetStream`, `storageDelete`, `storageExists` | `localDiskStorage` | `InMemoryStorage` via `inMemoryStorageCapability` |

Because a capability is a value, swapping an implementation is an ordinary record update. There is no global registry to mutate, no string key to misspell, and no `unsafePerformIO`. `mkTestAppEnv` from `laravel-hs-test` builds an `AppEnv` whose clock, logger, mailer, and storage are deterministic fakes, and returns `TestHandles` so the test can advance the clock or read captured mail.

::: info Startup owns resources, requests borrow them
`acquireCoreResources` opens the PostgreSQL pool, session store, and shutdown handle inside a `ResourceScope` and returns `AppResources`. The application then builds `AppEnv` from those resources. Requests never acquire long-lived resources themselves. When the process stops, or when the dev loop rebuilds after a configuration change, the scope releases everything in reverse order. See [Configuration and lifecycle](/guide/configuration-and-lifecycle).
:::

## `WebM`: request context for browser handlers

`WebM` adds a `RequestContext` on top of `AppM`. `mkRequestContext` builds it once per request:

| Field | Source |
| --- | --- |
| `requestId` | The incoming `X-Request-Id` header, or 16 random bytes in hex |
| `sessionHandle`, `csrfToken` | `resolveOrInitSession`, which verifies the signed `lh_session` cookie or mints a new session |
| `requestDeadline` | Current time plus `HTTP_REQUEST_TIMEOUT_SECONDS` |
| `principal` | Authenticated `Principal` loaded from `postgresSessionStore` via `principalLoader`, or `Nothing` for guests |
| `clientIp` | The socket address, or the first `X-Forwarded-For` entry when `TRUST_PROXY_HEADERS=true` |
| `isInertiaRequest`, `isHtmxRequest` | `X-Inertia: true` and `HX-Request: true` headers |

Browser routes and session-authenticated JSON API routes (`Routes.Web` and `Routes.Api`) run in `WebM` because they need the session for authentication, flash messages, validation error bags, and CSRF. Stateless handlers that do not inspect `RequestContext` can run directly in `AppM`. The starter's `update` handler shows the typical `WebM` shape:

```haskell
update :: PostStore -> PostId -> UpdatePostInput -> WebM BrowserAction
update postStore pid rawInput = do
  principal <- requireVerifiedBrowser webLinks.auth.loginPage webLinks.auth.verifyNotice
  let oldInputMap = updateInputToOldInput rawInput
  case validateUpdatePost rawInput of
    VFailure fe -> do
      flashFieldErrors fe
      flashOldInput oldInputMap
      redirectSeeOther (webLinks.posts.edit pid)
    VSuccess vp -> do
      res <- liftApp (savePostPatchService postStore principal pid vp)
      case res of
        Right _ -> do
          flashSuccess "Post changes saved."
          redirectSeeOther (webLinks.posts.edit pid)
        Left (ActionFieldErrors fe) -> do
          flashFieldErrors fe
          flashOldInput oldInputMap
          redirectSeeOther (webLinks.posts.edit pid)
        Left (ActionStaleVersion curVer) -> do
          flashError (staleVersionBannerText curVer)
          flashErrors (Map.singleton "version" (staleVersionFieldErrorText curVer))
          flashOldInput oldInputMap
          redirectSeeOther (webLinks.posts.edit pid)
        Left otherErr ->
          liftIO (throwIO (actionErrorToAppHttpError otherErr))
```

`liftApp :: AppM a -> WebM a` runs an application service from a handler. The reverse direction does not exist, so application services cannot reach into request state by accident.

## Errors cross the boundary as `AppHttpError`

Handlers signal expected HTTP failures by throwing an `AppHttpError`: `NotFoundError`, `ValidationError`, `UnauthorizedError`, `ForbiddenError`, `ConflictError`, `RequestTimeoutError`, or `PayloadTooLargeError`. The hoisting functions catch **only** synchronous `AppHttpError` values and translate them into JSON responses. Asynchronous exceptions such as a timeout cancellation always propagate. The full mapping is in [Errors and status codes](/reference/error-handling).

Inside `TxM`, prefer returning `Left` over throwing, because `transaction` rolls back on `Left` and the caller decides how to report it.

## `TxM`: one connection, one transaction

A shared pool is not the same thing as a shared transaction. If two queries each check out their own connection, they run in different transactions even inside one request. `TxM` makes the correct behavior the only behavior that compiles:

```haskell
-- packages/laravel-hs-core/src/Laravel/Data/Tx/Internal.hs
data TxEnv = TxEnv
  { sqlBackend :: !SqlBackend
  , backendHandle :: !TxBackendHandle
  , savepointSeq :: !(IORef Word)
  }

-- Intentionally does not provide MonadIO, MonadUnliftIO, or MonadTrans.
newtype TxM a = TxM {unTxM :: ReaderT TxEnv IO a}
  deriving newtype (Functor, Applicative, Monad)
```

The public module `Laravel.Data.Tx` exports `TxM` abstractly, without its constructor. The only ways in are the functions that module and `Laravel.Data` provide:

| Function | Type | Purpose |
| --- | --- | --- |
| `transaction` | `TxM (Either e a) -> AppM (Either e a)` | Check out one connection, `BEGIN`, commit on `Right`, roll back on `Left` or any exception |
| `transaction_` | `TxM a -> AppM a` | The same runner for blocks that do not return `Either` |
| `runSql` | `SqlPersistT IO a -> TxM a` | Run Persistent or Esqueleto on the borrowed `SqlBackend` |
| `runSqlStrictList` | `SqlPersistT IO [a] -> TxM [a]` | Same, but forces every row before returning |
| `withTxPgConn` | `(PG.Connection -> IO a) -> TxM a` | Raw `postgresql-simple` access on the same backend process |
| `withSavepoint` | `Text -> TxM (Either e a) -> TxM (Either e a)` | Partial rollback without aborting the outer transaction |
| `tryConstraint` | `TxM a -> TxM (Either DbConstraintError a)` | Map unique, foreign key, check, and not-null violations to values |

### What does not compile

The starter's test suite keeps 15 Haskell negative fixtures (plus 3 TypeScript/Vue negative fixtures) under `starter/test/Fixtures/CompileFail/` and asserts that GHC and `tsc`/`vue-tsc` reject each one. Three core `TxM` fixtures illustrate the boundary:

```haskell
-- NestedTxFail.hs: a transaction cannot start inside a transaction
badNested :: TxM (Either Text ())
badNested = transaction (pure (Right ()))      -- transaction returns AppM, not TxM

-- LiftIoInTxFail.hs: arbitrary IO cannot run inside a transaction
badLiftIo :: TxM ()
badLiftIo = liftIO (putStrLn "escape")         -- there is no MonadIO TxM instance

-- RollbackPoolFail.hs: a rollback-scoped test cannot reach the pool
badRollbackPool schema =
  runRollbackTxTest schema $ \(renv :: RollbackTestEnv) ->
    runAppM renv.appEnv (transaction (pure (Right ())))   -- RollbackTestEnv has no appEnv
```

Each rule closes a real failure mode:

- **No nested runners.** A nested `transaction` would check out a second connection. On a small pool that can deadlock, and even when it succeeds the inner work commits independently of the outer work. Use `withSavepoint` when you need a nested unit of rollback.
- **No `MonadIO`.** Sending an email or uploading a file inside a transaction cannot be undone by `ROLLBACK`. Keeping `IO` out forces those effects to happen after commit, or to be recorded as durable intent (a job row) inside the transaction.
- **No pool in rollback tests.** A test that wraps everything in one rolled-back transaction is only valid if every query shares that transaction. `RollbackTestEnv` does not expose a pool or an `AppEnv`, so a test cannot open a second connection that would see different data.

### Laziness and connection lifetime

Haskell evaluates lazily, and a lazy list of rows that escapes a closed transaction can try to read from a connection that has been returned to the pool. `runSql` evaluates the result to weak head normal form before returning, and `runSqlStrictList` forces the list spine and every element. Use `runSqlStrictList` for any list you return out of `transaction`.

### Commit outcomes and cancellation

`transaction` commits only on `Right`. If a synchronous error interrupts `COMMIT`, the runner destroys the pool slot and raises `TxCommitOutcomeUnknown`, because the database may or may not have committed. If an asynchronous exception such as a request timeout arrives during `COMMIT`, the runner destroys the slot and re-throws the original exception unchanged. In both cases, recover through durable state and idempotency keys rather than blindly retrying.

## Putting it together

The example below is illustrative rather than code from the repository. It combines a pure domain rule from `Domain.Posts` with two query functions from `Models.Publishing` inside one transaction:

```haskell
data PublishFailure = PostMissing | CannotPublish PublishError

publish :: UserId -> PostId -> AppM (Either PublishFailure DomainPost)
publish reviewer pid = do
  clk <- asks (.clock)
  now <- liftIO clk.nowUtc            -- read the clock before the transaction
  transaction $ do
    mPost <- runSql (loadDomainPost pid)
    case mPost of
      Nothing -> pure (Left PostMissing)
      Just post ->
        case publishPost reviewer now post of   -- pure rule, testable in GHCi
          Left err -> pure (Left (CannotPublish err))
          Right published -> do
            runSql (persistPublishedState published)
            pure (Right published)
```

If `publishPost` refuses, the function returns `Left` and `transaction` rolls back. If `persistPublishedState` throws, the transaction rolls back and the exception propagates. If it succeeds, both the read and the write happened on the same connection inside one transaction.

## Related pages

- [Data layer and PostgreSQL testing](/guide/data-and-testing) covers savepoints, constraint mapping, pagination, and batch loading.
- [Choose a testing strategy](/cookbook/testing-strategies) shows when to use fakes, rollback tests, or isolated schemas.
- [Laravel to Haskell](/concepts/laravel-to-haskell) maps the container, facades, and `DB::transaction` onto these types.
