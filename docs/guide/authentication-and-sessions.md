---
description: Authenticate users with Argon2id password hashing over crypton, optional legacy password migration hooks, RFC 6238 TOTP 2FA with single-use recovery codes, purpose-scoped AES-256-GCM field encryption, SHA-256 single-use tokens, server-backed PostgreSQL sessions, rotation and revocation, sliding-window login throttling, and unified Inertia/Vue 3 and Hamlet/HTMX auth flows.
---

# Authentication and sessions

Haskavel ships an MIT-licensed account and session authentication foundation in `haskavel-core`, `haskavel-inertia`, and `starter/`. It builds directly on frozen `crypton == 2.3.6`, `ram == 0.22.1`, `cookie == 0.5.1`, and `base64-bytestring == 1.2.1.0`, so it does not add any new external Hackage dependencies to `cabal.project.freeze` or `cabal.project.drivers.freeze`.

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
- **Transparent upgrades and legacy migration hook**: `checkNeedsRehash` detects hashes created with older Argon2id parameters or non-PHC legacy formats so successful logins rehash passwords transparently. Use `newPasswordHasherWithLegacy` with a `LegacyPasswordVerifier` (and `mkLegacyPasswordHash` when seeding migrated hashes) to verify legacy formats such as bcrypt or PBKDF2 inside the same `BoundedRunner`. Valid Argon2id PHC hashes always verify via Argon2id without calling the legacy hook, empty hashes never invoke the hook, and failed legacy checks still execute the dummy Argon2id check inside `verifyPasswordOrDummy` to preserve response-time equalization.
- **Production enforcement**: Setting `AUTH_ARGON2_MEMORY_KIB < 19456` or `AUTH_ARGON2_ITERATIONS < 2` when `APP_ENV=production` fails startup with `UnsafeProductionDefault`.

Verify the compile-time redaction guards locally:

```sh
cabal exec -- ghc -fno-code -package haskavel-core -package aeson -package bytestring packages/haskavel-core/test/CompileFail/PasswordHashToJsonFail.hs
cabal exec -- ghc -fno-code -package haskavel-core -package bytestring packages/haskavel-core/test/CompileFail/PasswordHashContractFail.hs
cabal exec -- ghc -fno-code -package haskavel-core -package aeson -package bytestring packages/haskavel-core/test/CompileFail/OpaqueTokenToJsonFail.hs
cabal exec -- ghc -fno-code -package haskavel-core -package aeson -package bytestring packages/haskavel-core/test/CompileFail/EncryptedFieldToJsonFail.hs
cabal exec -- ghc -fno-code -package haskavel-core -package bytestring packages/haskavel-core/test/CompileFail/EncryptedFieldContractFail.hs
cabal exec -- ghc -fno-code -package haskavel-core -package aeson -package bytestring packages/haskavel-core/test/CompileFail/TotpSecretToJsonFail.hs
cabal exec -- ghc -fno-code -package haskavel-core -package bytestring packages/haskavel-core/test/CompileFail/TotpSecretContractFail.hs
```

## RFC 6238 TOTP 2FA and recovery codes (`Haskavel.Auth.Totp`)

`Haskavel.Auth.Totp` provides pure-Haskell time-based one-time passwords (RFC 6238 / RFC 4226) and single-use recovery codes built on frozen `crypton` and `Haskavel.Auth.Tokens` with zero additional Cabal dependencies:

- **Algorithms and parameters**: Supports `TotpSha1`, `TotpSha256`, and `TotpSha512` with 6 to 8 digits, configurable step periods (`defaultTotpConfig` uses HMAC-SHA1, 6 digits, 30-second period, and `skewSteps = 1`), and validated `TotpSecret` keys (minimum 16 bytes, 20-byte CSPRNG default via `generateTotpSecret`).
- **Recorded enrolments**: From 0.4.0.0, `TotpEnrolment` stores the algorithm, digits, and period together with the secret. See [Record the algorithm of each enrolment](#record-the-algorithm-of-each-enrolment).
- **RFC 4648 Base32 and enrollment URIs**: `totpSecretToBase32` / `totpSecretFromBase32` (backed by `encodeBase32NoPad` and canonical `decodeBase32`) encode shared secrets cleanly for authenticator apps, while `buildOtpAuthUri` builds percent-encoded `otpauth://totp/<issuer>:<account>?...` enrollment URIs while rejecting `:` and control characters in issuer names.
- **Constant-time verification and replay prevention**: `verifyTotpAt` evaluates every candidate step in `[currentStep - skewSteps .. currentStep + skewSteps]` without short-circuiting using constant-time byte comparison. Passing the account's previously accepted `Maybe TotpTimeStep` rejects exact and backwards clock-skew replays (`TotpCodeReplayed`), and successful calls return the matched `TotpTimeStep` for atomic persistence. From 0.4.0.0, a code that is the same in several steps of the window gives the latest of them, so the stored step also covers the others.
- **Single-use hashed recovery codes**: `generateRecoveryCodes` mints 80-bit CSPRNG codes formatted as `XXXX-XXXX-XXXX-XXXX` paired with domain-separated SHA-256 `TokenHash` digests. `consumeRecoveryCode` scans all remaining stored hashes in constant time without short-circuiting and returns `Just (matchedHash, remainingHashes)` so callers can remove the consumed code atomically.
- **Redaction and compile-time guards**: `TotpSecret` and `RecoveryCode` hide their constructors, print `<REDACTED:TotpSecret>` and `<REDACTED:RecoveryCode>` in `Show`, and fail compilation under `ToJSON` and `HasContract`.

### Record the algorithm of each enrolment

From 0.4.0.0, `TotpEnrolment` keeps a secret together with the algorithm, digits, and period that the user's authenticator app uses. Store the result of `totpEnrolmentToText` instead of the secret alone, in the same encrypted column. It has the form `v1:SHA1:6:30:<Base32 secret>`.

`totpEnrolmentFromText` also reads a Base32 secret alone, as SHA-1 with 6 digits and 30 seconds (`legacyTotpConfig`). You do not need a migration if your application stored Base32 text and verified it with `defaultTotpConfig`. If it used other settings, read [Secrets with other settings](#secrets-with-other-settings) first. If it stored the raw bytes of the secret, read [Secrets stored as raw bytes](#secrets-stored-as-raw-bytes). Otherwise those users cannot sign in. Code that stores only the secret and calls `verifyTotpAt` continues to work.

```haskell snippet=hs-12-totp-sign-in
signInWithTotp ::
  FieldAeadKeyring ->
  FieldAeadPurpose ->
  FieldAeadAad ->
  EncryptedField ->
  Maybe TotpTimeStep ->
  UTCTime ->
  Text ->
  Either Text TotpTimeStep
signInWithTotp keyring purpose aad sealed lastStep now code = do
  stored <- first renderFieldAeadError (decryptFieldText keyring purpose aad sealed)
  enrolment <- first renderTotpEnrolmentError (totpEnrolmentFromText stored)
  first renderTotpError $
    verifyTotpEnrolmentAt defaultTotpConfig.skewSteps enrolment now lastStep code
```

- [Store the returned step](#store-the-accepted-step) before you sign the user in.
- Errors of `totpEnrolmentFromText` do not contain any part of the stored value, so they are safe to log.
- The skew is not stored, because it is a choice of the server and not a property of the app. If your application used another value, pass that value.

#### Store the accepted step

Save the step with one atomic update. A user who has not used a code yet has no stored step, so the update must accept `NULL` as well as a smaller step:

```sql
UPDATE totp_enrolment
SET last_step = :used_step
WHERE id = :enrolment_id
  AND (last_step IS NULL OR last_step < :used_step);
```

- Sign the user in only if this changed exactly one row. If it changed no row, another request used this code or a later one, or the enrolment was replaced. Refuse the sign-in.
- `:enrolment_id` is the row whose secret you checked. Give each enrolment a new ID, so that a code for an old secret cannot change the step of a new one.
- All steps up to the stored one are refused after that, also a code for an earlier step that was not used. The same digits can be valid again in a later step that was not in the window you checked, because each step has its own code.

#### Deploy the reader before the writer

Code that reads the column with `totpSecretFromBase32` cannot read the new form. Use this order:

1. Deploy `totpEnrolmentFromText`, or your own reader from the next section, to every server.
2. Store new enrolments with `totpEnrolmentToText` only after that.
3. Keep the new reader in every release that you can roll back to. After the first new enrolment is stored, a release without it locks out the users with a new enrolment. To roll back, stop only the writing of the new form, and continue to read it. Also stop new enrolments with settings that the old form cannot express. For example, if the old form means SHA-1, do not offer SHA-256 until you write the new form again.

#### Secrets with other settings

A stored secret alone does not show which settings it belongs to, and `totpEnrolmentFromText` cannot detect that you used others. Keep the settings for these rows. This example is for an application that used SHA-256 and 8 digits:

```haskell snippet=hs-13-totp-other-settings
readEnrolment :: Text -> Either Text TotpEnrolment
readEnrolment stored
  | ":" `T.isInfixOf` stored =
      first renderTotpEnrolmentError (totpEnrolmentFromText stored)
  | otherwise =
      first renderTotpError $
        totpSecretFromBase32 stored >>= mkTotpEnrolment earlierSettings
  where
    earlierSettings = defaultTotpConfig {algorithm = TotpSha256, digits = 8}
```

The `:` is a safe sign here, because Base32 text cannot contain it. It does not work for raw bytes.

You can also write `totpEnrolmentToText` of the result back to each earlier row, encrypted as before, after every server has the new reader. Do not write the last accepted step, and change a row only if it still has the value that you read, so that you do not overwrite a [replacement at the same time](#secrets-stored-as-raw-bytes). When every row has the new form, `totpEnrolmentFromText` alone is sufficient.

#### Secrets stored as raw bytes

If you encrypted the raw bytes from `exposeTotpSecretBytes`, do not look at the decrypted bytes to find the format. A random secret can start with the same bytes as `v1:`, and that user could then not sign in. Record the format of each row outside the secret:

1. Add a column for the format. Its default must say that the row has raw bytes, so that it is correct for the existing rows and for rows that the old release still writes.
2. Deploy a reader that uses only this column to choose. For raw bytes, use `decryptFieldBytes`, `mkTotpSecret`, and `mkTotpEnrolment` with the settings that your application used. For the new form, use `decryptFieldText` and `totpEnrolmentFromText`.
3. After every server has that reader, store new enrolments in the new form, and set the column in the same statement.

The default of the column protects only rows that are inserted. A writer that replaces the secret in an existing row must also set the column in the same statement, and this includes a writer that still stores raw bytes. Otherwise a raw secret in a row that is marked as the new form cannot be read, and the user cannot sign in. Change such a writer before you store the first enrolment in the new form, also in the releases that you can roll back to.

If you then convert the earlier rows while users can change their enrolments, a user can replace the secret after the converter has read it. The converter would then write the old secret back. Change the secret and the format in one statement, and only if the row still has the values that were read:

```sql
UPDATE totp_enrolment
SET secret_ciphertext = :new_ciphertext, secret_format = 'v1'
WHERE id = :enrolment_id
  AND secret_ciphertext = :ciphertext_that_was_read
  AND secret_format = 'raw';
```

Use the names of your own table. If the statement does not change a row, read the row again. A row version that every writer increases is also sufficient as the condition. The alternative is to stop all enrolment changes during the conversion. Keep the same secret bytes, the original algorithm, digits, and period, and do not write the last accepted step, because a sign-in can change it at the same time.

Without a format column, you can only convert all rows while sign-in and enrolment are stopped, before the first row is written in the new form.

#### Offer SHA-256

SHA-1 is the default, and it is the right choice for most applications. The known collision attacks on SHA-1 do not affect HMAC-SHA-1, and some authenticator apps ignore the algorithm in the QR code. Such an app shows normal codes that always fail if the server expects SHA-256.

If you need SHA-256, offer it, and let the first code show what the app does. `confirmTotpEnrolmentAt` checks that code with the offered algorithm and with SHA-1, and returns the enrolment to store:

```haskell snippet=hs-14-totp-offer-sha256
offerSha256 :: Text -> IO (Either TotpError (TotpEnrolment, Text))
offerSha256 email = do
  generated <- generateTotpSecretBytes 32
  pure $ do
    secret <- generated
    offer <- mkTotpEnrolment defaultTotpConfig {algorithm = TotpSha256} secret
    uri <- buildOtpAuthUri (totpEnrolmentConfig offer) "Acme" email secret
    Right (offer, uri)

confirmOffer :: TotpEnrolment -> UTCTime -> Text -> Either TotpError (Text, TotpTimeStep)
confirmOffer offer now code = do
  (confirmed, usedStep) <-
    confirmTotpEnrolmentAt defaultTotpConfig.skewSteps offer now code
  Right (totpEnrolmentToText confirmed, usedStep)
```

- Limit the attempts for each user, and count them on the server. With one skew step, `confirmTotpEnrolmentAt` accepts up to six different codes, compared with up to three for one algorithm. Count the attempts for sign-in codes too.
- Store the enrolment that it returns, and not the one you offered. It records SHA-1 when the app ignored SHA-256. An app that also ignores the digits or the period is not detected, so keep the defaults for those.
- Use up the pending offer and save the enrolment with its step in one transaction, as shown below. The stored step then refuses the confirmation code for sign-in, for all matching steps of the window that was checked.
- Do not turn on two-factor authentication before the confirmation succeeds. Until then, keep the offer on the server and encrypted, because it contains the secret.
- In rare cases a code is correct for both algorithms. It is refused as `TotpInvalidCode`, and the user needs to enter a later code.
- The secret has 32 bytes here, because RFC 6238 recommends a secret as long as the hash. The default of 20 bytes fits SHA-1.

This transaction saves a confirmed enrolment. `user_id` is unique in `totp_enrolment`:

```sql
BEGIN;
DELETE FROM totp_offer
WHERE id = :offer_id AND user_id = :user_id;
-- Continue only if this deleted exactly one row. Otherwise roll back.
INSERT INTO totp_enrolment (id, user_id, secret, last_step)
VALUES (:enrolment_id, :user_id, :encrypted_enrolment, :used_step);
COMMIT;
```

If two requests confirm the same offer, only the first one deletes it. The second must not write anything, because a sign-in can already have stored a later step, and an overwrite would move the step back. To replace an existing enrolment, delete it in the same transaction, after the offer.

## Purpose-scoped field encryption (`Haskavel.Crypto.FieldAead`)

`Haskavel.Crypto.FieldAead` seals sensitive database columns (such as `TotpSecret` seeds or OAuth PKCE code verifiers) using HKDF-SHA256 derived AES-256-GCM keys and zero-downtime keyring rotation:

- **HKDF purpose isolation and canonical AAD**: Each `(FieldAeadKeyId, FieldAeadPurpose)` pair derives a distinct 256-bit AES key via RFC 5869 HKDF-SHA256, and every ciphertext authenticates the envelope version (`v1`), `kid`, purpose, and caller-supplied `FieldAeadAad` (such as table, column, and row ID) with a fresh 12-byte CSPRNG IV and 16-byte GCM tag.
- **Keyring rotation**: `mkFieldAeadKeyring` holds one active master key (>= 32 bytes) for new writes and zero or more previous keys for historical decryptions. `needsReencrypt` detects rows sealed under a retired key, and `reencryptField` / `reencryptFieldIfNeeded` verify and re-seal them under the active key.
- **Persistent column wrapper with secret guards**: `EncryptedField` implements `PersistField` and `PersistFieldSql` (`SqlString`), stores the dot-delimited `v1.<kid>.<b64url-iv>.<b64url-ct>.<b64url-tag>` envelope, redacts `Show` (`<REDACTED:EncryptedField>`), and forbids `ToJSON` and `HasContract` at compile time alongside `FieldAeadKeyEntry` and `FieldAeadKeyring`.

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
