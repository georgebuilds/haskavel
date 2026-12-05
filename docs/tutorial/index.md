---
description: Build a complete authenticated team publishing application in Laravel Haskell across seven ordered chapters covering migrations 0001 through 0007, accounts and sessions, validation and 3-state Patch updates, policies and browser security, streaming uploads, typed mail capture, and full-stack verification.
---

# Team Publishing Tutorial

This seven-chapter hands-on tutorial walks through building and verifying a complete multi-user team publishing application in Laravel Haskell. Every chapter uses the exact Haskell modules, Servant routes, Vue 3 and Hamlet templates, CLI commands, and dual-dialect SQL migrations (`0001` through `0007`) shipped in the repository.

## What you will build

By the end of Chapter 7, you will have exercised every layer of a production-shaped web application:

- **Dual database support**: Start with zero-Docker SQLite (`database/database.sqlite`) or PostgreSQL 16 (`--db postgres`), with numbered SQL migrations (`0001..0007`), SHA-256 history tracking, and live schema drift checks.
- **Accounts and server-backed sessions**: Registration, login, logout, Argon2id password hashing over `crypton`, database sessions via `postgresSessionStore`, privilege-change session rotation, single-use email verification and password reset tokens, and sliding-window login throttling.
- **Applicative validation and 3-state `Patch`**: Single-pass `Laravel.Validation` error bags, opaque smart constructors (`PostTitle`, `PostSlug`, `EmailAddress`), race-free `tryConstraint` database error mapping, 3-state `Patch` (`Keep | Clear | Set`) from Vue 3 and HTML forms to SQL, and optimistic concurrency `version` conflict protection (`409`).
- **Policies and browser security defaults**: Type-level `Access` route declarations, pure resource policies (`Policies.Post`, `Policies.Attachment`), action-layer rechecks (`Actions.Posts`), CSRF protection (`419`), CIDR-validated trusted proxies, secure cookie flags, per-route body caps, and compile-time `Secret` redaction.
- **Streaming file uploads and local storage**: Magic-byte verified multipart uploads (`Laravel.Storage.Upload`, `UploadPolicy`), atomic local disk staging with incremental SHA-256 digests, authorized streaming downloads, compensating cleanup outside `TxM`, and `InMemoryStorage` fakes.
- **Typed mail and local capture**: Compile-time checked Hamlet HTML and plain-text `Mailable` templates (`Mail.Welcome`, `Mail.VerifyEmail`, `Mail.ResetPassword`, `Mail.PostPublished`), CRLF header-injection rejection, local capture in `storage/mail-capture/`, dev preview at `/_dev/mail`, and post-commit delivery outside `TxM`.
- **Full-stack verification**: Pure unit tests, rollback-scoped and isolated PostgreSQL tests, SQLite integration tests, N+1 query ceiling assertions, `vue-tsc` template type-checking, contract drift checks, and schema drift checks.

## Architecture map

```text
Browser (Inertia v3 + Vue 3 at /posts, or Hamlet + HTMX at /html/posts)
  │
  ▼
WAI Security & Lifecycle (CIDR proxies, CSRF 419, security headers, route body limits, timeouts)
  │
  ▼
Routes.Web & Routes.Api (Servant NamedRoutes + compile-time Access levels + PageRegistry)
  │
  ▼
Controllers (WebM / AppM) ──► Validation (Laravel.Validation -> opaque Domain.* types)
  │
  ▼
Actions.* (Policy rechecks via Policies.Post / Policies.Attachment)
  │
  ├──► TxM (Single connection: Models.Accounts, Models.Publishing, Models.Attachments, job_queue)
  │
  └──► Post-commit effects outside TxM (Storage streaming, sendMailAfterCommit / enqueueMailTx)
```

## Prerequisites

Complete [Getting started](/guide/getting-started) so you have the pinned toolchain (`GHC 9.10.3`, `Cabal 3.16.1.0`, `Node 22`, native `libpq`/`zlib`/`openssl@3` headers, and optional `PostgreSQL 16`) installed and `cabal build all --ghc-options="-Werror"` succeeding from the repository root.

::: tip Fresh scaffold versus reference `starter/`
`laravel-hs new` scaffolds a clean starting project with migrations `0001..0005` so you can build out features cleanly. The repository's `starter/` directory contains the full completed team publishing application with migrations `0001..0007`, accounts, validation, policies, attachments, and typed mail already wired. Chapter 1 walks through scaffolding a fresh project, and Chapters 2 through 7 let you inspect and exercise the complete reference implementation directly in `starter/` (or copy each layer into your scaffolded app).
:::

## Chapter progression

| Chapter | Focus | Migrations & key modules |
| --- | --- | --- |
| [Chapter 1: Setup and migrations](/tutorial/01-setup-and-migrations) | Project scaffold, dual SQLite/PostgreSQL setup, initial schema, seeders, `dev`, and `tinker` | `0001..0004`, `Database.Seeders.Starter`, `laravel-hs new`, `migrate`, `dev`, `tinker`, `route:list` |
| [Chapter 2: Accounts and session auth](/tutorial/02-accounts-and-auth) | Registration, Argon2id login, server-backed sessions, rotation, verification, resets, and throttling | `0005`, `Laravel.Auth.Password`, `Laravel.Auth.Tokens`, `Laravel.Auth.Throttle`, `postgresSessionStore`, `Domain.Accounts` |
| [Chapter 3: Validation, smart types, and Patch](/tutorial/03-validation-and-patch) | Applicative validation, opaque smart constructors, `tryConstraint`, 3-state `Patch`, and optimistic locking | `0006`, `Laravel.Validation`, `PostTitle`, `PostSlug`, `tryConstraint`, `Patch`, `updatePostWithVersion` |
| [Chapter 4: Policies and browser security](/tutorial/04-policies-and-security) | Route `Access` combinators, pure policies, action rechecks, CSRF `419`, proxy CIDRs, and `Secret` redaction | `Laravel.Auth.Policy`, `Policies.Post`, `Actions.Posts`, `Laravel.Web.Security`, `TRUSTED_PROXY_CIDRS` |
| [Chapter 5: File uploads and local storage](/tutorial/05-uploads-and-storage) | Streaming multipart uploads, magic-byte validation, authorized downloads, compensating cleanup, and fakes | `0007`, `Laravel.Storage.Upload`, `UploadPolicy`, `Models.Attachments`, `Actions.Attachments`, `InMemoryStorage` |
| [Chapter 6: Typed mail and dev capture](/tutorial/06-typed-mail-and-capture) | Hamlet HTML + plain-text `Mailable` emails, `storage/mail-capture/`, `/_dev/mail`, and post-commit handoff | `Laravel.Mail`, `Mail.*`, `enqueueMailTx`, `sendMailAfterCommit`, `Laravel.Test.Mail` |
| [Chapter 7: Testing and verification](/tutorial/07-testing-and-verification) | Unit, rollback PG, isolated PG, SQLite, N+1 ceilings, `vue-tsc`, contract checks, and drift checks | `withRollbackTxTest`, `withIsolatedDbTest`, `assertMaxQueries`, `contract:generate --check`, `skills:check` |

Ready to begin? Start with [Chapter 1: Setup and migrations](/tutorial/01-setup-and-migrations).
