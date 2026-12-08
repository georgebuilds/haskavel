---
description: A practical translation guide for Laravel, PHP, and TypeScript developers, mapping the service container, facades, Eloquent, form requests, Artisan, Tinker, transactions, and RefreshDatabase onto their Haskavel equivalents.
---

# Laravel to Haskavel

Haskavel keeps Laravel's vocabulary wherever the idea carries over, and changes the mechanism wherever Haskell's type system can do the job better. This page is a field guide for developers who know Laravel and want to find their footing quickly.

::: tip Companion reference table
Looking for a compact 13-row mapping of every core Laravel primitive onto exact modules, types, and CLI commands? See the [Laravel to Haskavel glossary](/reference/laravel-to-haskell). This page adds short PHP-to-Haskell explanations and Haskell syntax tips.
:::

## The big shift: explicit wiring

In Laravel, a class asks for a dependency in its constructor and the container finds it at runtime. Facades go further and let any code call `Mail::send(...)` without declaring anything. That is convenient, and it means you discover a missing binding when the code runs.

In Haskavel, the function's type says what it can do. A function in `AppM` can reach the capabilities in `AppEnv`. A pure function cannot reach any of them. A `TxM` block can reach exactly one database connection and nothing else. If a binding is missing, the program does not compile.

| You write in Laravel | You write in Haskavel |
| --- | --- |
| `public function __construct(private Mailer $mailer)` | Read `env.mailer` from `AppEnv` inside `AppM` |
| `Mail::to($user)->send(...)` | `liftIO (env.mailer.sendMail message)` with an explicit `MailMessage` |
| `now()` | `liftIO env.clock.nowUtc`, which tests replace with a `FakeClock` |
| `Log::info('...')` | `liftIO (logInfo env.logger (Just requestId) "...")` |
| `Storage::put($path, $bytes)` | Validate the path with `mkObjectKey`, then call `env.storage.storagePut key bytes` |
| `app()->bind(Foo::class, ...)` | Put a value in a record field when you build `AppEnv` |

## Core concepts

| Laravel | Haskavel | Status |
| --- | --- | --- |
| Service container | `AppEnv`, an immutable record built once at startup | Shipped |
| Facades | Explicit capability fields: `clock`, `logger`, `mailer`, `storage` | Shipped |
| Service providers | `Haskavel.Extension` values composed with `composeExtensions` | Shipped |
| `config/*.php` and `env()` | `EnvReader` validators in `Haskavel.Config`, decoded into `CoreConfig` | Shipped |
| `.env` | Same file and syntax, parsed by `parseDotEnv` | Shipped |
| `APP_KEY` | `SESSION_SECRET`, wrapped in a redacted `Secret ByteString` | Shipped |
| Exception handler | `AppHttpError` mapped to JSON responses by `hoistAppMToHandler` | Shipped |
| Middleware | WAI middleware such as `withRequestTimeout` and `withMaxRequestBody` | Shipped |
| Graceful shutdown (Octane) | `runServerWithGracefulShutdown` with `SIGTERM` draining | Shipped |

## HTTP

| Laravel | Haskavel | Status |
| --- | --- | --- |
| `routes/web.php` | `Routes.Web`, a Servant `NamedRoutes` record | Shipped |
| `routes/api.php` | `Routes.Api`, a Servant `NamedRoutes` record | Shipped |
| `route('posts.edit', $post)` | `webLinks.posts.edit pid`, checked by the compiler | Shipped |
| Ziggy (`route()` in JavaScript) | Generated `routes.posts.edit({ post })` in `routes.ts` | Shipped |
| `php artisan route:list` | `haskavel route:list [--json]` | Shipped |
| Controllers | Plain functions in `Http.Controllers.*` returning `WebM` or `AppM` values | Shipped |
| Form requests | A `HasContract` request type plus a pure validation function | Shipped |
| `$request->validate()` | `validateUpdatePost :: UpdatePostInput -> Validation FieldErrors ValidatedPostPatch` | Shipped |
| API resources | A response DTO with a `HasContract` instance, such as `PostDto` | Shipped |
| `redirect()->back()->withErrors($e)` | `flashErrors errs` then `redirectSeeOther url` | Shipped |
| `session()->flash('success', ...)` | `flashSuccess "..."` | Shipped |
| CSRF middleware | Signed `haskavel_session` plus `XSRF-TOKEN`, `419` on mismatch | Shipped |
| `Inertia::render('Posts/Edit', $props)` | `pure (page props)` in a handler typed `WebM (Page "Posts/Edit" PostEditProps)` | Shipped (server adapter) |
| Mounting another app (`Route::mount`) | `mountWai ["internal", "ping"] "label" app` | Shipped |
| `URL::temporarySignedRoute(...)` / `Storage::temporaryUrl(...)` | `Haskavel.Web.SignedUrl` (`signSignedUrl`, `temporarySignedUrl`, `verifySignedUrlRequest`) | Shipped |
| `Storage::disk('public')->url(...)` and static middleware | `Haskavel.Web.Static` with ETag, `304`, cache rules, and byte ranges | Shipped |
| `$request->getPreferredLanguage(...)` | `Haskavel.Web.AcceptLanguage.negotiateAcceptLanguage` | Shipped |
| `$request->validate` plus webhook signature middleware | `Haskavel.Web.Webhook.verifyWebhookSignature` (timestamped HMAC-SHA256, replay window) | Shipped |
| `Image::make($file)->width()` | `Haskavel.Storage.Image.sniffImageDimensions` (PNG/JPEG/WebP, no codec) | Shipped |
| Blade | `Haskavel.Views`, Hamlet (`resources/views/**/*.hamlet`) + `blaze-html` + HTMX | Shipped |
| Gates and policies | `Access` route combinator, `Policies.Post`, `Policies.Attachment`, `Actions.Posts` | Shipped |
| Authentication (Breeze, Fortify) | `Haskavel.Auth.*`, `postgresSessionStore`, `0005_create_auth_sessions_and_tokens.sql` | Shipped |

### Validation without exceptions

Laravel's `validate()` throws a `ValidationException` that the framework turns into a redirect or a `422`. Haskavel separates the two steps. The contract decodes the shape. A pure function checks the rules and returns every error at once:

```haskell
validateUpdatePost :: UpdatePostInput -> Validation FieldErrors ValidatedPostPatch
```

The browser handler turns `VFailure fieldErrors` into a flash error bag (`flashFieldErrors`) and a `303` redirect. The API handler turns it into `FieldValidationError fieldErrors`, which becomes a `422` JSON response. Both share the same validation function, and you can test it in GHCi without a request.

## Data

| Laravel | Haskavel | Status |
| --- | --- | --- |
| Eloquent models | Persistent entity records in `Models.*`, plus pure domain types in `Domain.*` | Shipped |
| Query builder | Esqueleto, used directly | Shipped |
| Local scopes (`scopePublished`) | `QueryScope PostRecord` values such as `publishedPostsScope` | Shipped |
| `with('author')` eager loading | `batchLoadEntitiesByKey` and `batchLoadHasMany` into projection records | Shipped |
| Lazy relationship properties | Not supported on purpose: reading a field never runs a query | By design |
| `findOrFail` | `getOrNotFound` in `TxM`, `requireFoundOrThrow` in `AppM` | Shipped |
| `paginate()` | `paginateOffset` | Shipped |
| `cursorPaginate()` | `paginateCursor` with HMAC-signed tokens | Shipped |
| `DB::transaction(fn () => ...)` | `transaction :: TxM (Either e a) -> AppM (Either e a)` | Shipped |
| Nested `DB::transaction` (savepoints) | `withSavepoint "label" inner` | Shipped |
| `QueryException` on unique violation | `tryConstraint` returning `UniqueConstraintViolation` | Shipped |
| Migrations | Numbered SQL files in `database/migrations/` with `haskavel migrate` and `migrate:check-drift` | Shipped ([Migrations and schema drift](/guide/migrations)) |
| Seeders | `Database.Seeders.Starter.seedStarterData` in `TxM`, idempotent by natural key | Shipped |
| Model factories | `Factory a` from `haskavel-test` with `mkFactory` and `withOverride` | Shipped |
| Casts | Contract combinators such as `isoDateContract` and `int64DecimalContract` | Shipped |

### Why models are plain records

An Eloquent model is an active object: `$post->author` can run a query, and `$post->save()` writes. That convenience hides N+1 queries and makes it hard to tell which code touches the database.

Haskavel splits the idea in two:

- A **Persistent entity** (`PostRecord`) mirrors a table row. It is generated from a schema block and used inside `TxM`.
- A **domain type** (`DomainPost`) carries validated values like an opaque `PostTitle` and a `PostStatus` sum type. Domain rules such as `publishPost` operate on it without any database access.

Relationships are loaded explicitly into projection records such as `PostWithAuthor`, in a bounded number of queries. The [N+1-free queries recipe](/cookbook/n-plus-one-free-queries) shows how.

## Tooling

| Laravel | Haskavel | Status |
| --- | --- | --- |
| `php artisan` | `haskavel` (`exe:haskavel` from `haskavel-cli`) | Shipped |
| `php artisan list` | `haskavel list [--json]` | Shipped |
| `php artisan tinker` | `haskavel tinker [--eval EXPR]` with `Dev.runTinker` and `Dev.runTinkerTx` | Shipped |
| `php artisan serve` with Vite | `haskavel dev`, supervising GHCi and Vite 6 (`--no-vite` optional) | Shipped |
| Custom Artisan commands | `CliCommand` values in `Extension.extCommands` | Shipped |
| `php artisan make:*` | `haskavel make:controller`, `make:request`, `make:model`, `make:job` | Shipped |
| `laravel new` | `haskavel new` (defaults to zero-Docker `--db sqlite`, or `--db postgres`) | Shipped |
| Composer | Cabal with a pinned compiler, index state, and freeze file | Shipped |
| Laravel Pint | Fourmolu `0.17.0.0` with the repository's `fourmolu.yaml` | Shipped |
| Laravel Sail | A local PostgreSQL 16 container | Documented |

## Testing

| Laravel | Haskavel | Status |
| --- | --- | --- |
| PHPUnit or Pest | Hspec with QuickCheck properties | Shipped |
| `RefreshDatabase` (transaction mode) | `withRollbackTxTest` and `runRollbackTxTest` | Shipped |
| `RefreshDatabase` (migrate mode), parallel testing | `withIsolatedDbTest` with a unique schema or database per test | Shipped |
| `Mail::fake()`, `Storage::fake()` | `mkTestAppEnv` with `CapturingMailer` and `InMemoryStorage` | Shipped |
| `$this->travel(5)->minutes()` | `advanceFakeClock handles.fakeClock 300` | Shipped |
| `DB::enableQueryLog()` assertions | `assertMaxQueries` and `assertQueryCount` | Shipped |
| HTTP tests (`$this->get(...)`) | `hspec-wai` against the real WAI application | Shipped |
| Static analysis (Larastan) | GHC with `-Wall -Werror` and compile-fail fixtures | Shipped |

The important difference is that the rollback runner and the isolated runner are separate types. A rollback test cannot accidentally open a second connection, because its environment does not contain a pool. See [Choose a testing strategy](/cookbook/testing-strategies).

## Haskell concepts you will meet first

You do not need advanced Haskell to work in the starter. These are the ideas that appear on almost every page:

| Concept | Where you see it | Laravel intuition |
| --- | --- | --- |
| Records with dot access | `env.config.server.port` | Object properties |
| `Maybe a` | `subtitle :: Maybe Text` | A nullable value that the compiler forces you to check |
| `Either e a` | `mkPostTitle :: Text -> Either TitleError PostTitle` | A return value that is either an error or a result, instead of throwing |
| Sum types | `data PostStatus = Draft \| Scheduled UTCTime \| Published UTCTime UserId` | An enum whose cases can carry data |
| Newtypes | `newtype PostId = PostId Int64` | A value object that cannot be confused with other integers |
| `do` notation | Handlers and transactions | Sequential statements, with effects tracked by the type |
| Smart constructors | `mkPostTitle` is the only way to build a `PostTitle` | A constructor with validation that cannot be bypassed |

## Related pages

- [Laravel to Haskavel glossary](/reference/laravel-to-haskell) maps all 13 core Laravel primitives side by side.
- [Getting started](/guide/getting-started) installs the toolchain and runs the starter.
- [AppM, WebM, and TxM](/concepts/monads-and-transactions) explains the three monads concisely.
- [A-to-Z framework glossary](/reference/glossary) defines framework terms such as `InnerShell`, `poolRevision`, and `PageRegistry`.
