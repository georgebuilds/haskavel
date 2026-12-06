---
description: Author typed Mailable emails with Hamlet HTML and Shakespeare plain-text templates, enforce CRLF header-injection rejection, inspect emails locally via storage/mail-capture and /_dev/mail, assert delivery in Haskavel.Test.Mail, and hand off mail safely outside TxM.
---

# Typed mail and local capture

`haskavel-core` provides a typed email authoring, validation, local capture, and transactional handoff capability in `Haskavel.Mail` over the frozen `shakespeare` and `blaze-html` rendering stack. It does not import `Yesod`, does not add SMTP or cloud mail SDK packages to default builds, and does not add any new SQL migrations.

## Authoring typed `Mailable` records

Define a pure record for each transactional email and implement `Haskavel.Mail.Mailable`:

```haskell
class Mailable a where
  renderMailable :: MailRenderContext -> a -> MailMessage
```

A minimal `Mailable` instance validates recipient addresses with `mkMailAddress` and hands the rendered email off atomically inside `TxM` via `enqueueMailableTx`:

```haskell snippet=hs-05-mailable-queue
data WelcomeEmail = WelcomeEmail
  { recipient :: !MailAddress
  , memberName :: !Text
  }

instance Mailable WelcomeEmail where
  renderMailable ctx mail =
    MailMessage
      { mailTo = [unMailAddress mail.recipient]
      , mailFrom = Just (unMailAddress ctx.defaultFromAddress)
      , mailSubject = "Welcome to " <> ctx.appName
      , mailHtmlBody = "<p>Welcome, " <> LBS.fromStrict (TE.encodeUtf8 mail.memberName) <> ".</p>"
      , mailTextBody = "Welcome, " <> mail.memberName <> "."
      , mailIdempotencyKey = Just ("welcome:" <> unMailAddress mail.recipient)
      }

queueWelcomeEmail :: MailRenderContext -> Text -> Text -> TxM (Either MailError JobId)
queueWelcomeEmail ctx rawEmail name =
  case mkMailAddress rawEmail of
    Left err -> pure (Left err)
    Right addr -> enqueueMailableTx ctx (WelcomeEmail addr name)
```

`MailRenderContext` is built from `CoreConfig` via `mkMailRenderContext` and supplies `appName`, `appBaseUrl`, `defaultFromAddress`, `defaultFromName`, and `buildAbsoluteUrl`. Templates never hard-code `localhost` or raw origins; every URL resolves against `APP_BASE_URL` through a typed route ADT backed by Servant `webLinks`.

The reference starter ships five pure mail modules under `starter/app/Mail/` and ten templates under `starter/resources/mail/`:

| Module & type | Templates | Purpose & idempotency key |
| --- | --- | --- |
| `Mail.Layout` (`MailRoute`) | `layout.hamlet`, `layout.txt` | Shared branded HTML shell, plain-text footer, and Servant `webLinks` route paths |
| `Mail.Welcome` (`WelcomeMail`) | `welcome.hamlet`, `welcome.txt` | Account registration welcome email (`auth.welcome:<accountId>`) |
| `Mail.VerifyEmail` (`VerifyEmailMail`) | `verify-email.hamlet`, `verify-email.txt` | Single-use email verification link with ISO-8601 expiry (`auth.verify-email:<tokenId>`) |
| `Mail.ResetPassword` (`ResetPasswordMail`) | `reset-password.hamlet`, `reset-password.txt` | Single-use password reset link with security notice (`auth.reset-password:<requestId>`) |
| `Mail.PostPublished` (`PostPublishedMail`) | `post-published.hamlet`, `post-published.txt` | Team publishing notification with optional subtitle and edit link |

Modules under `starter/app/Mail/` stay strictly pure: they do not import `Models.*`, `Database.Persist`, `Database.Esqueleto`, `Haskavel.Data.Tx`, or `Yesod`. Every `#{...}` interpolation in Hamlet templates auto-escapes HTML (`<script>`, quotes, and attribute breakouts), and query parameters passed through `mailUrlRenderer` are RFC 3986 percent-encoded and attribute-escaped in `href` attributes while plain-text bodies remain readable.

## Header-injection rejection and address validation

`Haskavel.Mail` fails closed at both construction and dispatch boundaries instead of silently stripping control characters:

- **`mkMailAddress :: Text -> Either MailError MailAddress`**: Rejects `\r`, `\n`, `\0`, and ASCII control characters with `HeaderInjectionDetected`, then checks non-blank `local@domain.tld` structure (local part `1..64` chars, total length `<= 254`, no whitespace or angle brackets).
- **`validateMailHeader :: Text -> Text -> Either MailError Text`**: Rejects CR/LF, NUL, and control characters in `From`, `To`, `Subject`, `FromName`, and `Idempotency-Key`.
- **`formatNamedAddress :: Text -> MailAddress -> Either MailError Text`**: Validates the display name, escapes backslashes and quotes, and formats `"Display Name" <addr@domain>`.
- **`validateMailMessage :: MailMessage -> Either MailError MailMessage`**: Validates all recipients, optional `mailFrom`, non-blank `mailSubject`, optional `mailIdempotencyKey`, and non-empty HTML and plain-text bodies before local capture, queue insertion, or dispatch.

## Local capture sink (`storage/mail-capture/`) and `/_dev/mail`

In `Development`, `MAIL_DRIVER` defaults to `capture`, wiring `fileCaptureMailer` via `mailerFromConfig`:

1. Validates the outgoing `MailMessage` first; invalid or injected headers throw `MailError` without writing any file or log entry.
2. Generates a deterministic, chronologically sorted capture ID `<YYYYMMDDTHHMMSSZ>-<6-digit-seq>-<8-hex-sha256>` using `Clock` and an atomic sequence counter.
3. Writes `.html`, `.txt`, and `.json` files atomically inside `MAIL_CAPTURE_DIR` (default `storage/mail-capture/`, gitignored in `starter/.gitignore`) via same-directory temp files and renames, publishing the `.json` metadata file last so readers never observe partial captures.
4. Logs structured `mail.captured` metadata only (`captureId`, `to`, `from`, `subject`, `idempotencyKey`, `htmlBytes`, `textBytes`, `captureDir`) without logging HTML or plain-text bodies, and redacts sensitive URL query parameters (`token`, `signature`, `sig`, `code`, `secret`, `key`, `reset`, `verify`) via `redactSensitiveQueryParams`.

When `APP_ENV=development`, `starter/app/Application.hs` mounts `devMailPreviewMount` at `/_dev/mail`:

| Route | Behavior in `Development` | Security invariant |
| --- | --- | --- |
| `GET /_dev/mail` | Lists captured emails newest-first with auto-escaped metadata and links | Never mounted in `Test` or `Production` (`404`) |
| `GET /_dev/mail/:captureId` | Split preview with `<iframe src="/_dev/mail/:captureId/html" sandbox="">` and escaped plain-text `<pre>` | Strict `[A-Za-z0-9_-]` ID check and canonical root containment; traversal probes return `404` |
| `GET /_dev/mail/:captureId/html` | Raw captured HTML bytes | Sets `Content-Security-Policy: sandbox; default-src 'none'; style-src 'unsafe-inline'; img-src data: https:;`, `X-Content-Type-Options: nosniff`, and `X-Frame-Options: SAMEORIGIN` |
| `GET /_dev/mail/:captureId/text` | Raw captured plain-text body | Sets `X-Content-Type-Options: nosniff` |
| `GET /_dev/mail/:captureId/json` | Canonical capture metadata JSON | Validated `captureId` only |

As defense in depth, `devMailPreviewApp` itself unconditionally returns `404 Not Found` without touching disk for any mode other than `Development`.

## Transactional mail handoff outside `TxM`

`TxM` intentionally does not implement `MonadIO`, so calling `env.mailer.sendMail` inside a database transaction fails compilation. Choose between two sanctioned handoff patterns depending on crash durability needs:

1. **Durable queue handoff (`enqueueMailTx` / `enqueueMailableTx`)**: Inserts a validated `mail.send` (`payload_version = 1`) envelope into the existing `job_queue` table (`queue_name = 'mail'`) on the active `TxM` connection (supporting both PostgreSQL 16 and SQLite 3). If the transaction returns `Left` or throws, both the domain write and the queued email roll back atomically. Repeat enqueues with the same `idempotency_key` deduplicate cleanly via `idx_job_queue_idempotency_key` and return the existing `JobId`. `relayQueuedMailOnce` claims one queued row in a short transaction, decodes and delivers via `env.mailer.sendMail` strictly outside `TxM`, and records `completed` or `retry` with `last_error` in a short completion transaction.
2. **Post-commit immediate dispatch (`sendMailAfterCommit` / `runTxWithPostCommitMail`)**: Runs the `TxM` action via `Haskavel.Data.transaction`, returns `Left` or rethrows with zero emails sent on rollback, and validates and dispatches the returned messages via `env.mailer` strictly after the transaction commits and returns its pool connection.

## Testing with `Haskavel.Test.Mail`

`Haskavel.Test` re-exports `Haskavel.Test.Mail`, which wraps `CapturingMailer` in scoped, in-memory assertions without touching `storage/mail-capture/`:

- `withScopedMailFake`: Clears captured messages before entering and after exiting the scoped test block.
- `assertNoMailSent` and `assertMailCount`: Verify total message counts with clear recipient/subject diagnostics.
- `assertMailSentTo` and `assertCapturedMailMatches`: Locate and return a matching `MailMessage` for follow-up assertions.
- `assertMailFrom`, `assertMailSubject`, `assertMailSubjectContains`, `assertMailHtmlContains`, `assertMailHtmlNotContains`, `assertMailTextContains`, `assertMailTextNotContains`, and `assertMailIdempotencyKey`: Inspect headers, rendered HTML escaping, plain-text companions, and deduplication keys.

## Configuration

| Environment key | `Development` default | `Test` default | `Production` rule |
| --- | --- | --- | --- |
| `MAIL_DRIVER` | `capture` | `log` | Defaults to `log`; setting `capture` fails startup with `UnsafeProductionDefault` (exit `2`). |
| `MAIL_FROM_ADDRESS` | `noreply@example.test` | `noreply@example.test` | Required non-placeholder address; omitting or setting `noreply@example.test` fails with `UnsafeProductionDefault`. Rejects CRLF/NUL in all modes. |
| `MAIL_FROM_NAME` | Falls back to `APP_NAME` | Falls back to `APP_NAME` | Falls back to `APP_NAME`; rejects blank text and CRLF/NUL characters. |
| `MAIL_CAPTURE_DIR` | `storage/mail-capture` | `storage/mail-capture` | Validated against NUL bytes and `..` traversal segments; unused unless `MAIL_DRIVER=capture`. |

## Related pages

- [Configuration and lifecycle](/guide/configuration-and-lifecycle) covers applicative `CoreConfig` validation and startup safety.
- [Authentication and sessions](/guide/authentication-and-sessions) shows how registration, email verification, and password reset dispatch starter mailables after commit.
- [Environment variables](/reference/configuration) lists every core and starter configuration variable.
