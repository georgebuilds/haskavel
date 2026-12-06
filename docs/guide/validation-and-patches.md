---
description: Validate raw HTTP inputs applicatively into opaque domain smart constructors, map PostgreSQL and SQLite constraint errors safely, handle 3-state Patch updates across Haskell, TypeScript, Vue 3, Server HTML, and SQL, and prevent lost updates with atomic optimistic concurrency.
---

# Validation, smart constructors, and Patch updates

Haskavel separates wire decoding from domain invariants: controllers decode raw HTTP inputs into DTOs at the boundary, validate them applicatively into opaque domain values, enforce uniqueness atomically in the database, and guard concurrent updates with optimistic version locking.

## Applicative validation with `Haskavel.Validation`

`Haskavel.Validation` lives in Layer 1 of `haskavel-core` (importing only `base`, `containers`, `text`, `time`, `Haskavel.Contract`, and `Haskavel.Data.Tx`) with zero `.hs-boot` files and zero external validation dependencies.

Unlike `Either`, `Validation e a` intentionally omits a `Monad` instance so callers cannot accidentally short-circuit independent field checks with `do`-notation. Combining validators with `<$>` and `<*>` accumulates every failure in a single pass using `Semigroup FieldErrors`:

```haskell snippet=hs-03-validation-smart
validateUpdatePost :: UpdatePostInput -> Validation FieldErrors ValidatedPostPatch
validateUpdatePost inp =
  ValidatedPostPatch
    <$> fromEitherField "slug" formatSlugError (mkPostSlug inp.slug)
    <*> fromEitherField "title" formatTitleError (mkPostTitle inp.title)
    <*> validatePatch
      "subtitle"
      (fromEitherField "subtitle" formatSubtitleError . mkPostSubtitle)
      inp.subtitle
    <*> VSuccess inp.embargoDate
    <*> VSuccess inp.status
    <*> fromEitherField "wordBudget" formatWordBudgetError (mkWordBudget inp.wordBudget)
    <*> fromEitherField "expectedVersion" formatVersionError (mkExpectedVersion inp.expectedVersion)
    <*> VSuccess inp.body
```

Key primitives in `Haskavel.Validation`:

- **`FieldErrors`**: preserves insertion order per field key without duplicates. `firstFieldErrors :: FieldErrors -> Map Text Text` projects one message per field for browser flash bags (`flashFieldErrors`), while `allFieldErrors :: FieldErrors -> Map Text [Text]` projects the full error lists for API responses.
- **Standard validators**: `field`, `requireNonBlank`, `minLength`, `maxLength`, `matchesPattern`, `validSlug`, `validEmail`, `positiveInt64`, `inBounds`, `validatePatch`, and `validateAll` (accumulates multiple failing rules on the same field).
- **Dependent checks**: use explicit `andThen :: Validation e a -> (a -> Validation e b) -> Validation e b` only after a prerequisite value parses cleanly.
- **API 422 wire shape (`AppHttpError.FieldValidationError`)**: returns HTTP `422 Unprocessable Entity` JSON containing `"error"`, flat `"errors"` (`firstFieldErrors`), and multi-error `"fieldErrors"` (`allFieldErrors`), without setting cookies.

## Opaque domain smart constructors

Domain modules (`Domain.Posts` and `Domain.Accounts`) hide the raw value constructors of validated newtypes in their module export lists:

| Opaque type | Module | Invariant and normalization |
| --- | --- | --- |
| `PostTitle` | `Domain.Posts` | Trimmed, non-blank, length `1..140`, rejects ASCII control characters |
| `PostSlug` | `Domain.Posts` | Trimmed, lowercased ASCII `[a-z0-9-]`, length `3..120`, no leading/trailing `-`, no `--` |
| `PostSubtitle` | `Domain.Posts` | Trimmed, non-blank, length `1..240`, rejects ASCII control characters |
| `WordBudget` | `Domain.Posts` | `Int64` in inclusive range `[1, 100000]` |
| `ExpectedVersion` | `Domain.Posts` | `Int64 >= 1` matching `CHECK (version >= 1)` |
| `EmailAddress` | `Domain.Accounts` | Trimmed, lowercased, single `@`, local part `1..64`, valid dotted domain labels, length `<= 254`, no spaces or control characters |

Attempts to forge raw values outside `Domain.Posts` or `Domain.Accounts` fail GHC compilation, enforced by `starter/test/Fixtures/CompileFail/ForgeOpaqueDomainFail.hs`.

## Race-free PostgreSQL and SQLite constraint mapping

Preflight `SELECT` uniqueness checks race under concurrent writes. Instead, execute mutations inside `TxM` wrapped in `tryConstraint`, and translate `DbConstraintError` deterministically with `extractConstraintName` and `mapConstraintToFieldErrors`:

- **PostgreSQL 16**: extracts constraint and column names from SQLSTATE `23505` (`unique constraint "..."` or `Key (...)` detail), `23503` (`foreign key constraint "..."`), `23514` (`check constraint "..."`), and `23502` (`null value in column "..."`).
- **SQLite 3**: extracts `<table>.<col>` targets from `UNIQUE constraint failed:` and `NOT NULL constraint failed:`, plus `CHECK constraint failed:` details classified by `Haskavel.Data.Tx.classifySqliteError`.
- **Safe fallback**: `mapConstraintToFieldErrors` returns `Nothing` for unregistered constraints so raw SQL text and index names never leak to end users.

`Domain.Posts` exports `postSlugUniqueRule` / `postSlugUniqueRules` (`uq_post_record_slug` and `post_record.slug` -> `"slug"`), and `Domain.Accounts` exports `accountEmailUniqueRule` / `accountEmailUniqueRules` (`account_record_email_key` and `account_record.email` -> `"email"`).

## End-to-end 3-state `Patch a` updates

Partial updates distinguish three states across every layer:

| State | Haskell (`Patch a`) | JSON (`patchField`) | TypeScript & Vue (`patch.ts` / `usePatchForm`) | Server HTML (`edit.hamlet`) | SQL (`updatePostWithVersion` / `applyPatchUpdate`) |
| --- | --- | --- | --- | --- | --- |
| **Untouched** | `Keep` | Key omitted | `{ tag: "keep" }`; key omitted (no `undefined`) | `clear_*` unchecked and submitted value equals `_initial_*` | Column omitted from SQL `SET` |
| **Explicit clear** | `Clear` | `null` | `{ tag: "clear" }`; emits explicit `null` | `clear_*=1` checked (takes precedence) | Sets column to `NULL` |
| **Updated value** | `Set v` | `"New value"` | `{ tag: "set", value }`; emits `"New value"` | `clear_*` unchecked and value differs from `_initial_*` | Validates through `validatePatch` and writes `v` |

Running `cabal run -v0 exe:starter-cli -- contract:generate` emits deterministic `starter/resources/js/generated/patch.ts` alongside `scalars.ts`, `types.ts`, `routes.ts`, and `manifest.json`. The Vue 3 composable `starter/resources/js/composables/usePatchForm.ts` builds wire-accurate `UpdatePostInput` payloads under TypeScript's `exactOptionalPropertyTypes: true` and resynchronizes baselines via `resetFromServer`.

On Server HTML forms, `Http.Requests.StorePost.decodeHtmlPatchText` and `decodeHtmlPatchDay` pair hidden `_initial_subtitle` / `_initial_embargo_date` baselines with `clear_subtitle` / `clear_embargo_date` checkboxes.

## Atomic optimistic concurrency (migration `0006`)

Migration `0006_add_post_slug_and_version.sql` (with its 1-to-1 SQLite companion under `starter/database/migrations/sqlite/0006_add_post_slug_and_version.sql`) adds `slug` (backfilled deterministically to `'post-' || id` before `NOT NULL` and `uq_post_record_slug`) and `version` (`DEFAULT 1 CHECK (version >= 1)`).

`Models.Publishing.updatePostWithVersion` executes a single atomic statement on both PostgreSQL 16 and SQLite 3:

```sql
UPDATE post_record
SET slug = ?, title = ?, ..., version = version + 1
WHERE id = ? AND version = ?
```

When 0 rows match, `updatePostWithVersion` checks `SELECT version FROM post_record WHERE id = ?` on the same `TxM` connection to distinguish a missing row (`PostPersistNotFound`) from a concurrent edit (`PostPersistStaleVersion currentVer`):

- **JSON API (`PATCH /api/posts/:post`)**: returns `200 OK` with incremented `version`, `409 Conflict` with `{ "error", "code": "stale_version", "currentVersion": "<n>" }` on stale version, `422` on validation or duplicate slug, and `404` on missing rows.
- **Inertia (`PUT /posts/:post`)**: flashes `flash.error`, `errors.version`, and secret-stripped `oldInput` on `303 See Other`, while `Edit.vue` surfaces a conflict banner and lets the author call `resetFromServer`.
- **Server HTML / HTMX (`POST /html/posts/:post`)**: flashes `flash.error`, `errors.version`, and `oldInput` on `303` for plain HTML, or returns an HTTP `409` bare form fragment with the conflict alert and refreshed `expected_version` for HTMX.

## Secret-stripping hygiene

Every browser validation failure routes draft maps through `flashOldInput` -> `Haskavel.Web.Session.putFlashOldInput` -> `stripSecretInputKeys`, stripping keys containing `password`, `secret`, `token`, `csrf`, `cvv`, `cvc`, `card_number`, `credit_card`, `api_key`, `authorization`, and `_method` before session storage. Public DTO contracts never embed `Secret` or `PasswordHash`, reinforced statically by `ToJSON (Secret a)` compile-time `TypeError`.
