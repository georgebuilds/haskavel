---
description: Author typed Mailable records with Hamlet HTML and Shakespeare plain-text templates, capture outgoing messages in storage/mail-capture and /_dev/mail, hand off mail strictly outside TxM via enqueueMailTx and sendMailAfterCommit, and assert delivery with Haskavel.Test.Mail.
---

# Chapter 6: Typed mail and dev capture

## Goal and prerequisites

In this chapter you will inspect typed `Mailable` records (`Mail.Welcome`, `Mail.VerifyEmail`, `Mail.ResetPassword`, `Mail.PostPublished`), compile-time escaped Hamlet HTML and Shakespeare plain-text templates, CRLF header-injection guards, atomic local capture under `storage/mail-capture/`, the dev-only sandboxed preview at `/_dev/mail`, transactional handoff strictly outside `TxM` (`enqueueMailTx` and `sendMailAfterCommit`), and scoped test assertions with `Haskavel.Test.Mail`.

Complete [Chapter 5: File uploads and local storage](/tutorial/05-uploads-and-storage) before continuing.

## Files touched

- `packages/haskavel-core/src/Haskavel/Mail.hs` (`Mailable`, `MailAddress`, `mkMailAddress`, `validateMailMessage`, `fileCaptureMailer`, `devMailPreviewMount`, `enqueueMailTx`, `enqueueMailableTx`, `relayQueuedMailOnce`, `sendMailAfterCommit`, `runTxWithPostCommitMail`)
- `packages/haskavel-test/src/Haskavel/Test/Mail.hs` (`withScopedMailFake`, `assertNoMailSent`, `assertMailCount`, `assertMailSentTo`, `assertMailSubject`, `assertMailHtmlContains`, `assertMailTextContains`)
- `starter/app/Mail/{Layout,Welcome,VerifyEmail,ResetPassword,PostPublished}.hs`
- `starter/resources/mail/{layout,welcome,verify-email,reset-password,post-published}.{hamlet,txt}`

## Step-by-step implementation

### 1. Author pure `Mailable` records with Hamlet HTML and plain-text templates

Every transactional email is a pure Haskell record implementing `Haskavel.Mail.Mailable`:

```haskell
class Mailable a where
  renderMailable :: MailRenderContext -> a -> MailMessage
```

`MailRenderContext` provides `appName`, `appBaseUrl`, `defaultFromAddress`, `defaultFromName`, and `buildAbsoluteUrl` from `CoreConfig`, so templates never hard-code `localhost`. The starter ships five pure mail modules under `starter/app/Mail/` paired with ten templates under `starter/resources/mail/`:

- `Mail.Layout`: shared branded HTML shell (`layout.hamlet`), plain-text footer (`layout.txt`), and typed `MailRoute` URLs backed by Servant `webLinks`.
- `Mail.Welcome` (`WelcomeMail`): registration welcome email with idempotency key `auth.welcome:<accountId>`.
- `Mail.VerifyEmail` (`VerifyEmailMail`): single-use verification link with ISO-8601 expiry (`auth.verify-email:<tokenId>`).
- `Mail.ResetPassword` (`ResetPasswordMail`): password reset link and security notice (`auth.reset-password:<requestId>`).
- `Mail.PostPublished` (`PostPublishedMail`): team publishing alert with optional subtitle and edit link.

All `Mail.*` modules stay pure (zero imports of `Models.*`, `Database.Persist`, `Haskavel.Data.Tx`, or `Yesod`). Hamlet's `#{...}` interpolation escapes HTML automatically, and `Haskavel.Mail` rejects `\r`, `\n`, `\0`, and ASCII control characters in addresses, display names, subjects, and idempotency keys via `HeaderInjectionDetected`.

### 2. Capture mail locally and inspect `/_dev/mail`

In `Development`, `MAIL_DRIVER` defaults to `capture`, wiring `fileCaptureMailer`:

- Writes `<captureId>.html`, `<captureId>.txt`, and `<captureId>.json` atomically inside `storage/mail-capture/` via same-directory temporary files and renames, publishing `.json` last so readers never observe partial captures.
- Logs structured metadata only (`mail.captured`) and redacts sensitive URL query parameters (`token`, `signature`, `code`, `secret`, `reset`, `verify`).
- Mounts `devMailPreviewMount` at `/_dev/mail` strictly in `Development` (returning `404` in `Test` and `Production`), rendering HTML inside `<iframe sandbox="">` with `Content-Security-Policy: sandbox; default-src 'none'; ...` alongside the escaped plain-text body.

Setting `MAIL_DRIVER=capture` or keeping placeholder `noreply@example.test` in `APP_ENV=production` fails startup with `UnsafeProductionDefault`.

### 3. Hand off mail strictly outside `TxM`

Because `TxM` omits `MonadIO`, calling `env.mailer.sendMail` inside a database transaction fails GHC compilation (verified by `SendMailInTxFail.hs`). Choose between two sanctioned handoff helpers:

1. **Durable queue handoff (`enqueueMailTx` / `enqueueMailableTx`)**: Inserts a validated `mail.send` (`payload_version = 1`) job row into `job_queue` (`queue_name = 'mail'`) on the active `TxM` connection (supporting both PostgreSQL 16 and SQLite 3), deduplicating repeated `idempotency_key` inserts. If the transaction rolls back, the queued email rolls back atomically. `relayQueuedMailOnce` claims a row, sends via `env.mailer.sendMail` outside `TxM`, and records completion or retry state.
2. **Post-commit immediate dispatch (`sendMailAfterCommit` / `runTxWithPostCommitMail`)**: Executes the `TxM` block first, sends zero mail if the transaction returns `Left` or throws, and dispatches the returned `MailMessage` values only after commit releases the database connection.

### 4. Assert mail delivery cleanly with `Haskavel.Test.Mail`

In tests, `withScopedMailFake` clears the in-memory `CapturingMailer` before and after each example without writing to `storage/mail-capture/`. Combine `assertNoMailSent`, `assertMailCount`, `assertMailSentTo`, `assertMailSubject`, `assertMailHtmlContains`, `assertMailHtmlNotContains`, `assertMailTextContains`, and `assertMailIdempotencyKey` to verify both HTML escaping and plain-text parity.

## Observable checkpoint

Confirm local capture, `/_dev/mail`, rollback safety, and test assertions:

1. **Trigger a transactional email in development**:
   - Register a new account or publish a draft post while `APP_ENV=development` and `MAIL_DRIVER=capture`.
   - Confirm `.html`, `.txt`, and `.json` files appear under `storage/mail-capture/`.
   - Open `http://127.0.0.1:3000/_dev/mail`, click the captured message, and inspect both the sandboxed HTML iframe and the plain-text body.
2. **Verify compile-time `TxM` boundary and mail test suites**:
   ```sh
   cabal test haskavel-core-test --test-show-details=direct --test-option='--match=Mail'
   cabal test application-test --test-show-details=direct --test-option='--skip=Postgres' --test-option='--match=Mail'
   ```

## Next chapter and related core concept

- **Next**: [Chapter 7: Testing and verification](/tutorial/07-testing-and-verification)
- **Related core concept**: [AppM, WebM, and TxM](/concepts/monads-and-transactions) and [Typed mail and local capture](/guide/mail-and-capture)
