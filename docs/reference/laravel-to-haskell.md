---
description: Side-by-side Laravel to Haskavel glossary mapping all 13 core Laravel concepts onto exact Haskavel modules, types, CLI commands, and intentional architectural differences.
---

# Laravel to Haskavel glossary

**Familiar responsibilities, explicit Haskell guarantees.** Haskavel preserves the application structure and workflow conventions that make Laravel productive (routes, controllers, form requests, policies, migrations, Inertia, local mail capture, Artisan, and Tinker) while replacing runtime magic and hidden side effects with types that GHC checks before your code runs.

Use this side-by-side reference to locate the exact module, type, and CLI equivalent for all 13 core Laravel primitives. For an A-to-Z index of internal framework terms (such as `BootStore`, `ConfigFingerprint`, and `InnerShell`), see the [A-to-Z framework glossary](/reference/glossary).

## Side-by-side mapping (13 core Laravel concepts)

| # | Laravel concept | Haskavel equivalent (modules, types, CLI) | Intentional architectural difference |
| --- | --- | --- | --- |
| 1 | **Eloquent ORM & Lazy Relations** | `Models.Accounts`, `Models.Publishing`, `Models.Attachments`, `Haskavel.Data` (`QueryScope`, `paginateCursor`, `batchLoadEntitiesByKey`, `batchLoadHasMany`) over Persistent & Esqueleto | Models are immutable records rather than active objects; reading a field does not trigger SQL, and relations load explicitly into projections (such as `PostWithAuthor`) to prevent hidden N+1 queries. |
| 2 | **Service Container & Facades** | `Haskavel.Core.App` (`AppEnv`, `AppM`, `WebM`), `Haskavel.Services`, `Haskavel.Extension`, `starter/app/Application.hs` | Does not use a string-keyed runtime container or global facades; capabilities (`Clock`, `Logger`, `Mailer`, `Storage`, `SessionStore`) are explicit typed record fields wired once at startup inside `ResourceScope` and swapped directly in `Haskavel.Test`. |
| 3 | **Artisan CLI** | `exe:haskavel` (`new`, `dev`, `tinker`, `make:*`, `route:list`, `contract:generate`, `migrate*`, `skills:check`) | Project commands delegate via two-phase compiled execution (`exe:starter-cli`) with strict `schemaVersion: 1` sorted JSON on `stdout` and deterministic exit codes `0` through `4`. |
| 4 | **Form Requests & Validator** | `Haskavel.Validation`, `Haskavel.Contract` (`ViaContract`, `Patch`), `app/Http/Requests/*`, opaque domain smart constructors (`PostTitle`, `PostSlug`, `EmailAddress`) | Decodes wire DTOs, validates applicatively in one pass without short-circuiting (`Validation` intentionally omits `Monad`), and produces opaque domain newtypes so downstream actions cannot accept unvalidated strings; unique constraints map via `tryConstraint` instead of racy preflight queries. |
| 5 | **Gates & Policies** | `Haskavel.Auth.Policy` (`Access` route combinator, `RequireDeclaredAccess`), `Policies.Post` (`Principal -> DomainPost -> Either PolicyError ()`), `Policies.Attachment`, `Actions.Posts` | Every route declares its access rule explicitly in the route type, policies are pure functions without hidden DB lookups, and actions recheck critical permissions so jobs and console callers cannot bypass authorization. |
| 6 | **Blade Templates** | `Haskavel.Views`, `resources/views/**/*.hamlet` (Hamlet + `blaze-html`, optional HTMX fragments) | Compile-time type-checked HTML templates with automatic escaping and typed route interpolation, using Shakespeare directly without adopting the Yesod web framework. |
| 7 | **Inertia & Ziggy Routes** | `Haskavel.Inertia` (`InertiaGet`, `Page`, `PageRegistry`), `Haskavel.Contract.TypeScript`, `haskavel contract:generate`, `resources/js/generated/{scalars,patch,types,routes}.ts` | Both JSON codecs and TypeScript types/route helpers derive from the same `HasContract` declaration and are checked statically with `vue-tsc --noEmit` under `exactOptionalPropertyTypes: true`. |
| 8 | **Authentication & Sessions** | `Haskavel.Auth.Password` (Argon2id via `crypton`), `Haskavel.Auth.Tokens`, `Haskavel.Auth.Throttle`, `Haskavel.Web.Session`, `postgresSessionStore`, `0005_create_auth_sessions_and_tokens.sql` | Uses vetted cryptographic primitives without rolling custom crypto, backs sessions in SQL (PostgreSQL or SQLite), rotates session and CSRF tokens on privilege changes, and wraps secrets (`Secret`, `PasswordHash`, `OpaqueToken`) in redacted types rejected by `ToJSON` and `HasContract` at compile time. |
| 9 | **Mailables & Mailpit** | `Haskavel.Mail`, `Mail.{Layout,Welcome,VerifyEmail,ResetPassword,PostPublished}`, `storage/mail-capture/`, `/_dev/mail`, `Haskavel.Test.Mail` | Mail delivery cannot run inside `TxM`; transactions hand off mail via `enqueueMailTx` or `sendMailAfterCommit` strictly after commit so rolled-back writes do not leak emails, and `/_dev/mail` renders HTML inside a sandboxed `iframe` strictly in `Development`. |
| 10 | **Storage Disks & Flysystem** | `Haskavel.Services` (`Storage`, `storagePutStream`, `storageGetStream`, `localDiskStorage`), `Haskavel.Storage.Upload`, `UploadPolicy`, `InMemoryStorage`, optional `haskavel-driver-s3` | Core starter ships streaming local disk storage with atomic `.part` renames, magic-byte MIME verification, and an in-memory fake with fault injection; S3 SDK dependencies remain isolated in `cabal.project.drivers` so the default build stays lightweight and MIT-clean. |
| 11 | **Queues & Jobs** | `Haskavel.Jobs`, `0002_create_job_queue.sql`, `enqueueMailTx`, `haskavel make:job` (durable multi-worker `queue:work` leases and crash recovery arrive in Stage 3) | Job inserts share the same single-connection `TxM` transaction as business writes so rolled-back mutations never enqueue orphaned jobs, and payloads carry versioned envelopes (`payload_version`) and entity IDs rather than serialized model objects. |
| 12 | **Migrations & Schema Builder** | `Haskavel.Data.Migrations`, `Haskavel.Data.SchemaCheck`, `database/migrations/0001..0007` (and `database/migrations/sqlite/0001..0007`), `haskavel migrate*` | SQL-first numbered migrations with SHA-256 checksums, advisory deployment locks, explicit `-- migrate:no-transaction` opt-out for PostgreSQL `CREATE INDEX CONCURRENTLY`, and live catalog drift checks (`migrate:check-drift`) instead of destructive auto-migration. |
| 13 | **Tinker & RefreshDatabase** | `haskavel tinker` (`Dev.runTinker`, `Dev.runTinkerTx`), `Haskavel.Test.Database` (`withRollbackTxTest`, `withIsolatedDbTest`, `withSqliteTestDb`, `assertMaxQueries`) | Pure domain functions evaluate offline without a database; rollback single-connection tests (`RollbackTestEnv`, omitting `Pool SqlBackend`) and multi-connection isolated schema tests (`TestDbEnv`) are separated at the Haskell type level. |

## Key differences to keep in mind

### Eloquent ORM versus immutable Persistent records

In Laravel, an Eloquent model acts as both a database gateway and an active object. In Haskavel, Eloquent's responsibilities split cleanly into Persistent table records (`Models.Accounts`, `Models.Publishing`, `Models.Attachments`), pure domain types (`Domain.Posts`, `Domain.Accounts`), composable `QueryScope` filters, and explicit batch loaders (`batchLoadEntitiesByKey`, `batchLoadHasMany`). Reading a field on a record never fires a hidden SQL query.

## Where to go next

- Want prose examples comparing Laravel PHP snippets against Haskell equivalents? Read the [Laravel to Haskavel field guide](/concepts/laravel-to-haskell).
- Ready to build with all 13 concepts in order? Start the [Team Publishing Tutorial](/tutorial/).
- Looking up a specific framework type like `InnerShell` or `SchemaFingerprint`? Browse the [A-to-Z framework glossary](/reference/glossary).
