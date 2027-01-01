# Revision history for haskavel-driver-smtp

## 0.4.0.0 -- YYYY-MM-DD

- Align with the 0.4 series. The public API does not change.

## 0.3.0.2 -- 2026-12-27

- Align with the Haskavel patch release and verify the package on GHC 9.12.5.

## 0.3.0.1 -- 2026-12-12

* Aligned the package version with Haskavel 0.3.0.1.

## 0.3.0.0 -- 2026-12-11

* Aligned with the Haskavel `0.3.0.0` release.

## 0.2.1.0 -- 2026-12-07

* Scrubbed sensitive query parameters and bounded SMTP diagnostic error text; paired with vendored `smtp-mail` `DATA`/`AUTH` payload redaction and non-blocking close on error.
* Updated `smtpDriverVersion` to `haskavel-driver-smtp/0.2.1.0` on the `0.2.1.0` lockstep release train.

## 0.2.0.0 -- 2026-12-06

* Aligned with the `0.2.0.0` lockstep release train and updated `smtpDriverVersion` to `haskavel-driver-smtp/0.2.0.0`.

## 0.1.0.0 -- 2026-12-06

* Initial public-beta release of `haskavel-driver-smtp` (1 exposed module: `Haskavel.Driver.Smtp`).
* Provides an opt-in STARTTLS/TLS SMTP `Mailer` driver over `mime-mail` and the vendored BSD-3-Clause `vendor/smtp-mail-0.3.0.0/` package in `cabal.project.drivers`, with RFC 2046 multipart encoding, CRLF/NUL header rejection, deadline cancellation, redacted error reporting, conditional `smtpExtension`, and `mail:smtp-status` / `mail:smtp-check` CLI commands.
* See the repository root changelog for the full cross-package release summary: https://github.com/georgebuilds/haskavel/blob/main/CHANGELOG.md
