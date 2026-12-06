---
description: Add account registration, Argon2id password hashing over crypton, server-backed SQL sessions via postgresSessionStore, session rotation, email verification, password resets, and sliding-window login throttling.
---

# Chapter 2: Accounts and session auth

## Goal and prerequisites

In this chapter you will walk through the authentication and session subsystem shipped in `haskavel-core`, `haskavel-inertia`, and `starter/`: migration `0005`, Argon2id password hashing via `crypton`, server-backed database sessions, privilege-change session rotation, single-use verification and reset tokens, sliding-window login throttling, and the behavioral boundary between browser redirects and API `401` responses.

Complete [Chapter 1: Setup and migrations](/tutorial/01-setup-and-migrations) first. The commands in Chapters 2 through 6 run against the repository's reference `starter/` workspace (using either zero-Docker SQLite or PostgreSQL 16).

## Files touched

- `starter/database/migrations/0005_create_auth_sessions_and_tokens.sql` (and `starter/database/migrations/sqlite/0005_create_auth_sessions_and_tokens.sql`)
- `packages/haskavel-core/src/Haskavel/Auth/Password.hs` (`Haskavel.Auth.Password`)
- `packages/haskavel-core/src/Haskavel/Auth/Tokens.hs` (`Haskavel.Auth.Tokens`)
- `packages/haskavel-core/src/Haskavel/Auth/Throttle.hs` (`Haskavel.Auth.Throttle`)
- `packages/haskavel-core/src/Haskavel/Web/Session.hs` (`postgresSessionStore`, `newInMemorySessionStore`)
- `starter/app/Domain/Accounts.hs`, `starter/app/Models/Accounts.hs`, `starter/app/Http/Requests/Auth.hs`, and `starter/app/Http/Controllers/Auth.hs`
- `starter/resources/js/pages/Auth/{Login,Register,ForgotPassword,ResetPassword,VerifyEmail}.vue` and `starter/resources/views/auth/*.hamlet`

## Step-by-step implementation

### 1. Apply migration `0005` for sessions, tokens, and login attempts

Migration `0005_create_auth_sessions_and_tokens.sql` (and its SQLite companion) extends `account_record` with `password_hash`, `email_verified_at`, and `updated_at`, and creates three framework-owned tables:

- `auth_session`: stores SHA-256 hex digests of session IDs alongside `account_id`, `csrf_token`, `flash_json`, `last_activity_at`, `expires_at`, and `revoked_at`.
- `auth_token`: stores SHA-256 hex digests of single-use email verification and password reset tokens with `purpose`, `expires_at`, and `consumed_at`.
- `login_attempt`: stores hashed rate-limit buckets so raw email addresses are not persisted in throttle records.

Apply migrations and confirm `migrate:check-drift` recognizes the framework-owned auth tables with zero findings:

```sh
export DB_CONNECTION=sqlite
export DB_DATABASE="$PWD/starter/database/database.sqlite"
cabal run -v0 exe:haskavel -- migrate
cabal run -v0 exe:haskavel -- migrate:check-drift --json
```

### 2. Hash passwords with Argon2id via `Haskavel.Auth.Password`

`Haskavel.Auth.Password` builds directly on frozen `crypton` without introducing custom cryptography:

- Uses **Argon2id** (`Version13`) explicitly with production baseline parameters (`m = 19456` KiB, `t = 2`, `p = 1`, 16-byte OS CSPRNG salt, 32-byte tag) encoded in standard unpadded PHC format.
- Runs every hash and verify call through a `BoundedRunner` sized by `AUTH_HASH_CONCURRENCY` (default `2`) to prevent login bursts from exhausting memory or GHC capabilities.
- Uses `verifyPasswordOrDummy` when an email address does not exist so timing matches a real verification and the response returns the same neutral error (`"These credentials do not match our records."`).
- Keeps `PasswordHash` and `OpaqueToken` opaque with redacted `Show` instances and compile-time `ToJSON`/`HasContract` `TypeError` guards so credentials cannot leak into logs or Inertia props.

### 3. Back sessions in SQL with `postgresSessionStore`

`Haskavel.Web.Session` provides `postgresSessionStore`, which executes parameterized SQL queries over the application's `Pool SqlBackend` (supporting both PostgreSQL 16 and SQLite 3):

- Cookies carry an HMAC-SHA256 signature verified in constant time (`haskavel_session` with `HttpOnly; SameSite=Lax; Path=/`, paired with `XSRF-TOKEN`).
- `loadSession` rejects revoked, idle-expired, or absolute-expired rows.
- Every privilege change (registration, login, email verification, and password reset) rotates both the session ID and the CSRF token atomically and sends updated `Set-Cookie` headers.
- `POST /logout` sets `revoked_at = now` on the active session and clears cookies (`Max-Age=0`).
- `POST /reset-password` updates `password_hash`, consumes the reset token, and revokes every active `auth_session` row for that account in one atomic `TxM` transaction.

### 4. Enforce sliding-window login throttling (`Haskavel.Auth.Throttle`)

`Haskavel.Auth.Throttle` enforces two sliding-window ceilings over `login_attempt`:

- Per email and client IP: `5` failed attempts per `900` seconds (`AUTH_LOGIN_MAX_ATTEMPTS`, `AUTH_LOGIN_WINDOW_SECONDS`).
- Per client IP across all emails: `25` failed attempts per `900` seconds (`AUTH_LOGIN_IP_MAX_ATTEMPTS`).

Exceeding either ceiling returns HTTP `429 Too Many Requests` with a `Retry-After` header on `/api/auth/login` and a neutral throttled validation error on `/login` and `/html/login`. A successful login clears the email+IP failure streak.

### 5. Compare browser redirects versus JSON API `401`

Both Inertia (`/login`, `/register`, `/verify-email`, `/forgot-password`, `/reset-password/:token`) and Hamlet (`/html/login`, `/html/register`, etc.) share `Domain.Accounts`, `Http.Requests.Auth`, and `Models.Accounts`:

- Unauthenticated browser requests to `/posts` store a sanitized relative `intendedUrl` and redirect `303 See Other` to `/login` (or `/html/login`).
- Unauthenticated API requests to `/api/auth/me` or `/api/posts/:id` return HTTP `401 Unauthorized` JSON (`{"error":"Authentication required."}`) without emitting a redirect.
- Authenticated users whose `email_verified_at` is `NULL` are redirected to `/verify-email` when visiting `VerifiedAccess` routes such as `/posts/create`.

## Observable checkpoint

Start the starter application (via `cabal run exe:application` or `haskavel dev`) and verify each behavior:

1. **API returns `401` while browser redirects `303`**:
   ```sh
   curl -i http://127.0.0.1:3000/api/auth/me
   # Expect: HTTP/1.1 401 Unauthorized -> {"error":"Authentication required."}

   curl -i http://127.0.0.1:3000/posts
   # Expect: HTTP/1.1 303 See Other -> Location: /login
   ```
2. **Registration and login rotate the session cookie**:
   - Visit `http://127.0.0.1:3000/register` (or `/html/register`), register a new account, and confirm the `haskavel_session` cookie value changes after registration and again after logout + login.
   - Check `http://127.0.0.1:3000/_dev/mail` to inspect the captured verification link and complete email verification.
3. **Auth and throttling test suites pass**:
   ```sh
   cabal test haskavel-core-test --test-show-details=direct --test-option='--match=Auth'
   cabal test application-test --test-show-details=direct --test-option='--skip=Postgres' --test-option='--match=Auth'
   ```

## Next chapter and related core concept

- **Next**: [Chapter 3: Validation, smart types, and Patch](/tutorial/03-validation-and-patch)
- **Related core concept**: [AppM, WebM, and TxM](/concepts/monads-and-transactions) and [Authentication and sessions](/guide/authentication-and-sessions)
