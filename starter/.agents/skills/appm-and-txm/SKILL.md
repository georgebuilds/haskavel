---
name: appm-and-txm
description: Use when writing handlers, services, transactions, or startup lifecycle code in AppM, WebM, and TxM.
---

# AppM, WebM, and TxM

## Capabilities and monads
- Read environment capabilities (`clock`, `logger`, `mailer`, `storage`, `config`) from `AppEnv` via `AppM` in `Haskavel.Core.App`.
- Use `WebM` for browser routes requiring `RequestContext` (`sessionHandle`, `csrfToken`, `principal`, `isInertiaRequest`, `isHtmxRequest`).
- Raise typed `AppHttpError` values (`NotFoundError`, `ValidationError`, `ForbiddenError`) rather than throwing raw strings.
- Register long-lived runtime handles and background workers in `ResourceScope` (`Haskavel.Core.Lifecycle`) inside `app/Application.hs` and `app/Config.hs`.

## Transactions (`Haskavel.Data.Tx`)
- Run database queries and writes inside `transaction` / `transaction_` from `Haskavel.Data` (or `runTxPool` when supplying an explicit pool).
- `TxM` does not implement `MonadIO` and cannot nest another `transaction`; keep HTTP calls, email sends, and file writes outside `TxM` and execute them strictly after commit.
- Keep capability wiring in `Haskavel.Services` and `app/Application.hs` so tests can substitute fake clocks, loggers, and mailers.

## Verification
- Run `cabal test all` and `haskavel dev --no-vite` to verify runtime wiring and lifecycle safety.
