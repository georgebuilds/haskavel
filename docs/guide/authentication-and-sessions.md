---
description: Authenticate users with Argon2id password hashing over crypton, SHA-256 single-use tokens, server-backed PostgreSQL sessions, rotation and revocation, sliding-window login throttling, and unified Inertia/Vue 3 and Hamlet/HTMX auth flows.
---

# Authentication and sessions

Haskavel ships an MIT-licensed account and session authentication foundation in `haskavel-core`, `haskavel-inertia`, and `starter/`. It builds directly on frozen `crypton == 1.1.5`, `ram == 0.22.1`, `cookie == 0.5.1`, and `base64-bytestring == 1.2.1.0`, so it does not add any new external Hackage dependencies to `cabal.project.freeze` or `cabal.project.drivers.freeze`.

## Core security invariants

1. **Credentials and bearer tokens do not leak at rest, in logs, or in JSON.** `PasswordHash` and `OpaqueToken` hide their constructors, print `<REDACTED:PasswordHash>` and `<REDACTED:OpaqueToken>` in `Show`, fail compilation under `ToJSON` and `HasContract` with custom `TypeError` diagnostics, and do not enter flashed `oldInput`.
2. **Sessions live on the server.** PostgreSQL stores only SHA-256 hex digests of session IDs, email verification tokens, and password reset tokens inside `auth_session` and `auth_token`.
3. **Privilege changes rotate session state atomically.** Registration, login, email verification, and password reset rotate both `haskavel_session` and `XSRF-TOKEN` cookies in PostgreSQL and emit the refreshed `Set-Cookie` headers on the outgoing `303 See Other` response.
4. **Mail handoff happens strictly after commit.** Verification, password reset, and welcome messages are constructed via typed records under `starter/app/Mail/` and delivered through `sendMailAfterCommit` only after `TxM` commits.

## Argon2id password hashing (`Haskavel.Auth.Password`)

`Haskavel.Auth.Password` pins `Argon2id` (`Version13`) explicitly rather than calling `Crypto.KDF.Argon2.defaultOptions` (which selects `Argon2i`):

- **Production baseline**: `m = 19456` KiB (19 MiB), `t = 2` iterations, `p = 1` lane, 16-byte OS CSPRNG salt, 32-byte tag, serialized in standard unpadded PHC format (`$argon2id$v=19$m=19456,t=2,p=1$<salt>$<tag>`).
- **Concurrency gating**: Every hash and verify operation runs inside a dedicated `BoundedRunner` sized by `AUTH_HASH_CONCURRENCY` (default `2`) so concurrent login bursts do not saturate GHC capabilities or exhaust memory.
- **Timing defense**: `verifyPasswordOrDummy` executes a pre-computed dummy Argon2id verification whenever an email is absent or an account stores an empty pre-2.1 hash, and returns the exact same neutral message (`"These credentials do not match our records."`) as a wrong password.
- **Transparent upgrades**: `checkNeedsRehash` detects hashes created with older parameters so successful logins rehash passwords transparently.
- **Production enforcement**: Setting `AUTH_ARGON2_MEMORY_KIB < 19456` or `AUTH_ARGON2_ITERATIONS < 2` when `APP_ENV=production` fails startup with `UnsafeProductionDefault`.

Verify the compile-time redaction guards locally:

```sh
cabal exec -- ghc -fno-code -package haskavel-core -package aeson -package bytestring packages/haskavel-core/test/CompileFail/PasswordHashToJsonFail.hs
cabal exec -- ghc -fno-code -package haskavel-core -package bytestring packages/haskavel-core/test/CompileFail/PasswordHashContractFail.hs
cabal exec -- ghc -fno-code -package haskavel-core -package aeson -package bytestring packages/haskavel-core/test/CompileFail/OpaqueTokenToJsonFail.hs
```

## Server-backed PostgreSQL sessions (`Haskavel.Web.Session`)

`SessionStore` is a capability record with two implementations:

- `postgresSessionStore`: Backed by the `auth_session` table created by migration `0005_create_auth_sessions_and_tokens.sql`. Sessions survive container restarts and authenticate cleanly across multiple application instances sharing the same PostgreSQL database.
- `newInMemorySessionStore`: STM-backed store for fast unit tests without PostgreSQL. Setting `SESSION_DRIVER=memory` when `APP_ENV=production` fails startup with `UnsafeProductionDefault`.

### Cookie attributes, expiry, rotation, and revocation

- **Signed cookies**: `haskavel_session` carries an HMAC-SHA256 signature verified in constant time with `Path=/; HttpOnly; SameSite=Lax`, `Max-Age` matched to `SESSION_ABSOLUTE_HOURS`, and `Secure` enabled in `Production`. `XSRF-TOKEN` carries the live CSRF token with `SameSite=Lax` so Inertia's client echoes it via `X-XSRF-TOKEN`.
- **Idle and absolute expiry**: `loadSession` rejects rows where `revoked_at IS NOT NULL`, `expires_at <= now`, or `last_activity_at <= now - idleTimeout`. Active requests refresh `last_activity_at` at most once per `touchInterval` (default `60s`), while `expires_at` remains a hard upper bound from session creation.
- **Logout and global reset revocation**: `POST /logout` marks `auth_session.revoked_at = now` and clears cookies with `Max-Age=0`. `POST /reset-password` updates `account_record.password_hash`, marks the reset token consumed, and revokes every active `auth_session` row for that `account_id` inside one atomic `TxM` transaction.

## Sliding-window login throttling (`Haskavel.Auth.Throttle`)

Login attempts are tracked in the shared PostgreSQL `login_attempt` table using two SHA-256 hashed buckets (so raw email addresses are not persisted in `login_attempt`):

- **Per email and client IP**: Default `5` failures per `900` seconds (`AUTH_LOGIN_MAX_ATTEMPTS` and `AUTH_LOGIN_WINDOW_SECONDS`).
- **Per client IP across all emails**: Default `25` failures per `900` seconds (`AUTH_LOGIN_IP_MAX_ATTEMPTS`).

Client IP resolution relies on `RequestContext.clientIp`, which honors `X-Forwarded-For` only when `TRUST_PROXY_HEADERS=true`. Exceeding either ceiling returns HTTP `429 Too Many Requests` with a `Retry-After` header on `/api/auth/login` and a neutral throttled validation error on browser forms. A successful login clears the email+IP failure streak.

## Route guards and browser versus API behavior

| Access level | Browser behavior (Inertia and `/html/*`) | JSON API behavior (`/api/*`) |
| --- | --- | --- |
| `GuestOnlyAccess` (`/login`, `/register`, `/forgot-password`, `/reset-password/:token`) | Authenticated users redirect `303 See Other` to `/posts` (or `/html/posts`). | Not applicable. |
| `AuthenticatedAccess` (`/posts`, `/html/posts`, `/verify-email`, `/logout`, `/api/auth/me`, `/api/posts/:id`) | Unauthenticated requests store a sanitized relative `intendedUrl` (rejecting `//evil.test`, `https://evil.test`, backslashes, and control characters) and redirect `303 See Other` to `/login` (or `/html/login`). | Unauthenticated requests return HTTP `401 Unauthorized` JSON (`{"error":"Authentication required."}`) and do not emit a redirect. |
| `VerifiedAccess` (`/posts/create`, `POST /posts`, `/posts/:id/edit`, `PUT /posts/:id`, `DELETE /posts/:id`, `POST /posts/:id/attachments`, `DELETE /posts/:id/attachments/:attachment`, `/html/posts/create`, `/html/posts/:id/edit`, and their HTML mutation counterparts) | Signed-in users with `email_verified_at IS NULL` redirect `303 See Other` to `/verify-email` (or `/html/verify-email`). | Handled at controller/policy boundary. |

## Schema migration `0005` and starter flows

Migration `starter/database/migrations/0005_create_auth_sessions_and_tokens.sql` adds `password_hash`, `email_verified_at`, and `updated_at` to `account_record` and creates `auth_session`, `auth_token`, and `login_attempt`. All three framework tables are listed in `Haskavel.Data.SchemaCheck.frameworkOwnedTables`, so `migrate:check-drift --json` reports `0` drift findings after applying `0001..0005`.

Both frontend surfaces share the exact same domain validators (`Domain.Accounts`), request DTOs (`Http.Requests.Auth`), `TxM` persistence helpers (`Models.Accounts`), and post-commit mail seam (`Mail.VerifyEmail`, `Mail.ResetPassword`, `Mail.Welcome`):

- **Inertia / Vue 3**: `starter/resources/js/pages/Auth/{Login,Register,ForgotPassword,ResetPassword,VerifyEmail}.vue` using generated `routes.auth.*` helpers and typed props from `starter/resources/js/generated/types.ts`.
- **Server HTML / HTMX**: Pure view models in `starter/app/Views/Auth.hs` (which does not import `Models.*`, `Database.Persist`, `Haskavel.Data.Tx`, or `Yesod`) paired with `starter/resources/views/auth/*.hamlet` under `/html/login`, `/html/register`, `/html/forgot-password`, `/html/reset-password/:token`, and `/html/verify-email`.
