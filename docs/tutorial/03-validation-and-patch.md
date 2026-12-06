---
description: Accumulate field errors with Haskavel.Validation, construct opaque PostTitle and PostSlug smart types, map unique constraints with tryConstraint, send 3-state Patch updates across Haskell, TypeScript, Vue 3, and SQL, and handle optimistic version conflicts.
---

# Chapter 3: Validation, smart types, and Patch

## Goal and prerequisites

In this chapter you will apply migration `0006` (adding `slug` and optimistic concurrency `version` to `post_record`), validate request DTOs in one applicative pass with `Haskavel.Validation`, construct opaque domain smart types (`PostTitle`, `PostSlug`, `EmailAddress`), map database unique violations via `tryConstraint`, trace 3-state `Patch` (`Keep | Clear | Set`) from Vue 3 and Hamlet forms down to SQL `UPDATE`, and verify stale `version` HTTP `409` handling.

Complete [Chapter 2: Accounts and session auth](/tutorial/02-accounts-and-auth) before continuing.

## Files touched

- `starter/database/migrations/0006_add_post_slug_and_version.sql` (and `starter/database/migrations/sqlite/0006_add_post_slug_and_version.sql`)
- `packages/haskavel-core/src/Haskavel/Validation.hs` (`Haskavel.Validation`)
- `starter/app/Domain/Posts.hs` (`PostTitle`, `PostSlug`, `PostSubtitle`, `WordBudget`, `ExpectedVersion`, `postSlugUniqueRules`)
- `starter/app/Domain/Accounts.hs` (`EmailAddress`, `accountEmailUniqueRules`)
- `starter/app/Http/Requests/StorePost.hs` (`UpdatePostInput`, `validateUpdatePost`, `decodeHtmlPatchText`, `decodeHtmlPatchDay`)
- `starter/app/Models/Publishing.hs` (`updatePostWithVersion`)
- `starter/resources/js/generated/patch.ts`, `starter/resources/js/composables/usePatchForm.ts`, and `starter/resources/js/pages/Posts/Edit.vue`
- `starter/resources/views/posts/edit.hamlet`

## Step-by-step implementation

### 1. Apply migration `0006` for `slug` and optimistic `version`

Migration `0006_add_post_slug_and_version.sql` (and its SQLite companion) adds:

- `slug TEXT NOT NULL` backfilled deterministically to `'post-' || id` before adding the unique constraint `uq_post_record_slug`.
- `version BIGINT NOT NULL DEFAULT 1 CHECK (version >= 1)` for atomic optimistic concurrency locking.

Verify `migrate:status --json` shows `0006` applied and `migrate:check-drift --json` exits `0`.

### 2. Accumulate every field error with `Haskavel.Validation`

`Validation e a` in `Haskavel.Validation` intentionally omits a `Monad` instance so validators composed with `<$>` and `<*>` cannot short-circuit on the first error. Look at `validateUpdatePost` in `starter/app/Http/Requests/StorePost.hs`:

```haskell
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

If `slug`, `title`, and `wordBudget` are all invalid in one submit, `FieldErrors` returns every failure together:

- Browser handlers flash `firstFieldErrors` (one message per field) plus secret-stripped `oldInput` and redirect `303 See Other`.
- JSON API handlers throw `FieldValidationError`, returning HTTP `422 Unprocessable Entity` with both flat `"errors"` and multi-message `"fieldErrors"`.

### 3. Enforce domain invariants with opaque smart constructors (`PostTitle`, `PostSlug`)

`Domain.Posts` exports `PostTitle`, `PostSlug`, `PostSubtitle`, `WordBudget`, and `ExpectedVersion` without exporting their raw value constructors. Downstream actions and persistence helpers only accept validated values, so unvalidated `Text` or `Int64` inputs fail compilation. The compile-fail fixture `starter/test/Fixtures/CompileFail/ForgeOpaqueDomainFail.hs` proves GHC rejects forging raw values outside `Domain.Posts` and `Domain.Accounts`.

### 4. Map unique-constraint conflicts cleanly with `tryConstraint`

Preflight `SELECT` uniqueness checks race under concurrent requests. Instead, `Models.Publishing.updatePostWithVersion` executes the write inside `TxM` wrapped in `tryConstraint` and maps `DbConstraintError` using `postSlugUniqueRules` (`uq_post_record_slug` on PostgreSQL SQLSTATE `23505` and `post_record.slug` on SQLite):

- Duplicate slugs become a mapped `slug` validation error (HTTP `422` on API, flash error bag on browser) instead of an unhandled HTTP `500`.
- Unregistered constraints never echo raw SQL or internal index names to end users.

### 5. Trace 3-state `Patch` (`Keep | Clear | Set`) end to end

`Patch a` distinguishes three partial-update intentions across every layer:

| State | Haskell | Wire JSON (`ViaContract`) | Vue 3 (`usePatchForm.ts`) | Server HTML (`edit.hamlet`) | SQL (`updatePostWithVersion`) |
| --- | --- | --- | --- | --- | --- |
| Keep existing value | `Keep` | Key omitted | `{ tag: "keep" }` (omits key) | `clear_*` unchecked, equals `_initial_*` | Column omitted from `SET` |
| Clear to `NULL` | `Clear` | Explicit `null` | `{ tag: "clear" }` (emits `null`) | `clear_*=1` checkbox checked | Sets column to `NULL` |
| Set new value | `Set v` | JSON value | `{ tag: "set", value }` | `clear_*` unchecked, value changed | Validates and writes `v` |

### 6. Guard concurrent edits with atomic `version` checks

`Models.Publishing.updatePostWithVersion` runs a single atomic update:

```sql
UPDATE post_record
SET slug = ?, title = ?, ..., version = version + 1
WHERE id = ? AND version = ?
```

When zero rows match, a follow-up lookup on the same `TxM` connection distinguishes a missing post (`404`) from a stale `version` (`409 Conflict` with `"code": "stale_version"` and `"currentVersion"` on `PATCH /api/posts/:post`, or a conflict alert banner on Inertia and HTMX forms).

## Observable checkpoint

Verify every validation, `Patch`, and optimistic concurrency rule:

1. **Applicative accumulation and duplicate slug mapping**:
   - Submit an invalid `PATCH /api/posts/:post` with blank `title`, invalid `slug` (`"--bad"`), and out-of-range `wordBudget` (`"0"`). Confirm HTTP `422` returns errors for `title`, `slug`, and `wordBudget` in one response.
   - Submit a `slug` that already belongs to another post and confirm a mapped `"slug"` field error returns instead of HTTP `500`.
2. **3-state `Patch` and stale `version` `409`**:
   - Send a `PATCH` omitting `subtitle` and confirm the existing subtitle stays unchanged.
   - Send `"subtitle": null` and confirm the database column becomes `NULL`.
   - Re-submit the same `expectedVersion` after a successful update and confirm HTTP `409 Conflict` with `"code": "stale_version"`.
3. **Generated TypeScript contracts and Vue templates stay in sync**:
   ```sh
   cabal run -v0 exe:haskavel -- contract:generate --check --json
   npm --prefix starter run typecheck
   cabal test application-test --test-show-details=direct --test-option='--skip=Postgres' --test-option='--match=Validation'
   ```

## Next chapter and related core concept

- **Next**: [Chapter 4: Policies and browser security](/tutorial/04-policies-and-security)
- **Related core concept**: [Routing, PageRegistry, and ViaContract](/concepts/routing-and-contracts) and [Validation, smart constructors, and Patch](/guide/validation-and-patches)
