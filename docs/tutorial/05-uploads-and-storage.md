---
description: Stream multipart post attachments through Haskavel.Storage.Upload and UploadPolicy, persist metadata with migration 0007, wire Vue 3 and Hamlet upload forms, serve authorized streaming downloads, and test with InMemoryStorage.
---

# Chapter 5: File uploads and local storage

## Goal and prerequisites

In this chapter you will apply migration `0007` (`post_attachment`), stream multipart uploads through `Haskavel.Storage.Upload` and `UploadPolicy` with magic-byte verification and atomic `.part` staging, wire both Vue 3 (`AttachmentPanel.vue`) and Hamlet (`attachments.hamlet`) upload forms, serve authorized streaming downloads with cross-post IDOR protection, keep storage I/O strictly outside `TxM` with compensating cleanup, and test uploads purely in memory using `InMemoryStorage`.

Complete [Chapter 4: Policies and browser security](/tutorial/04-policies-and-security) before continuing.

## Files touched

- `starter/database/migrations/0007_create_post_attachments.sql` (and `starter/database/migrations/sqlite/0007_create_post_attachments.sql`)
- `packages/haskavel-core/src/Haskavel/Services.hs` (`Storage`, `storagePutStream`, `storageGetStream`, `localDiskStorage`, `ObjectKey`)
- `packages/haskavel-core/src/Haskavel/Storage/Upload.hs` (`UploadPolicy`, `defaultAttachmentUploadPolicy`, `parseStreamingUpload`, `validateMimeAndMagic`, `generateObjectKey`, `contentDispositionAttachment`)
- `starter/app/Models/Attachments.hs`, `starter/app/Policies/Attachment.hs`, `starter/app/Actions/Attachments.hs`, `starter/app/Http/Requests/Attachment.hs`, and `starter/app/Http/Controllers/Attachments.hs`
- `starter/resources/js/components/AttachmentPanel.vue` and `starter/resources/views/partials/attachments.hamlet`

## Step-by-step implementation

### 1. Apply migration `0007` for `post_attachment`

Migration `0007_create_post_attachments.sql` (and its SQLite companion) creates `post_attachment` storing `post_id`, `uploader_id`, `object_key` (unique), `original_filename`, `content_type`, `byte_size`, `sha256_hex`, and `created_at`, cascading deletes when the parent post is removed. Confirm all seven migrations are applied and `migrate:check-drift --json` reports `0` findings.

### 2. Enforce streaming storage and `UploadPolicy` checks

`Haskavel.Storage.Upload` validates every upload before committing bytes to permanent storage:

- **Per-route envelope (`starterBodyLimitOverrides`)**: Only `POST /posts/:post/attachments` and `POST /html/posts/:post/attachments` permit `UPLOAD_MAX_REQUEST_BYTES` (`10 MiB`); all other endpoints remain capped at `HTTP_MAX_BODY_BYTES` (`1 MiB`).
- **Per-file policy (`UploadPolicy`)**: Caps each file at `UPLOAD_MAX_FILE_BYTES` (`5 MiB`), allows at most `1` file per request, and restricts uploads to `image/png`, `image/jpeg`, `image/webp`, `application/pdf`, and `text/plain`.
- **Magic-byte sniffing**: Reads a `512`-byte header window and checks leading magic bytes (`PNG`, `JPEG`, `WEBP`, `%PDF-`, or clean UTF-8 text without executable or HTML/SVG prefixes) rather than trusting the client's filename or `Content-Type` header alone.
- **Atomic staging and symlink containment**: `localDiskStorage` streams incoming chunks into `<STORAGE_LOCAL_ROOT>/.tmp/<32-hex>.part`, hashes incrementally with SHA-256, atomically renames on EOF, deletes `.part` immediately on limit overflow or cancellation, and verifies canonical root containment on every read or delete.
- **Opaque server-generated keys**: Keys have the form `attachments/<postId>/<32-hex>.<ext>` using the verified MIME extension. `ObjectKey` rejects `ToJSON` and `HasContract` at compile time so internal storage paths never appear in `AttachmentDto` or Inertia props.

### 3. Keep storage I/O strictly outside `TxM` with compensating cleanup

Because `TxM` omits `MonadIO`, `Actions.Attachments.attachFileToPost` splits database work and disk streaming cleanly:

1. Verifies `Policies.Attachment.canUploadAttachment` (`canEditPost`) inside `TxM` before streaming bytes to disk.
2. Streams bytes to `env.storage.storagePutStream` outside `TxM`.
3. Inserts the `post_attachment` row inside `TxM`.
4. If the database insert fails or rolls back, executes a compensating `env.storage.storageDelete` outside `TxM` so orphan files do not accumulate on disk.

Deletion (`Actions.Attachments.deleteAttachment`) reverses the sequence: delete the database row inside `TxM`, then delete the stored object outside `TxM`.

### 4. Wire Inertia/Vue and Hamlet upload forms plus authorized downloads

Both frontend paths share the exact same upload policy, CSRF enforcement, and download endpoint:

- **Inertia + Vue 3**: `AttachmentPanel.vue` submits via `useForm({ attachment: null })` with `forceFormData: true` to generated `routes.posts.attachmentsStore({ post })`, echoing `X-XSRF-TOKEN`.
- **Hamlet + HTMX**: `attachments.hamlet` renders `enctype="multipart/form-data"` with `<input type="hidden" name="_token" value=...>` first so `verifyBrowserCsrfMiddleware` peeks at most `64 KiB` to validate CSRF without buffering large uploads.
- **Authorized streaming download**: `GET /posts/:post/attachments/:attachment/download` calls `authorizeAttachmentDownload` (`Policies.Post.canDownloadAttachment` plus `findAttachmentForPost`, returning `404` on cross-post IDOR attempts) and streams `64 KiB` chunks with `Content-Disposition: attachment; ...` (RFC 5987), `X-Content-Type-Options: nosniff`, and `Cache-Control: private, no-store`.

### 5. Test storage and fault paths in memory with `InMemoryStorage`

`Haskavel.Test` provides `InMemoryStorage` with `readStoredObjects`, `readStorageOpCounts`, and one-shot fault injectors (`failNextStoragePut`, `failNextStorageGet`, `failNextStorageDelete`) so unit and integration tests verify spoofed MIME rejection, size ceilings, and compensating deletes without touching local disk.

## Observable checkpoint

Confirm every upload, security, and download invariant:

1. **Valid upload and authorized download work across both Vue and Hamlet**:
   - Sign in as `author@example.test`, open a post edit screen at `/posts/<id>/edit` and `/html/posts/<id>/edit`, upload a valid `.png` or `.txt` file, and download it via `GET /posts/<id>/attachments/<attachmentId>/download`.
   - Confirm the response carries `Content-Disposition: attachment; ...` and `X-Content-Type-Options: nosniff`, and confirm `AttachmentDto` does not expose `objectKey` or filesystem paths.
2. **Disallowed MIME types, spoofed headers, and oversized files fail cleanly without orphan files**:
   - Attempting to upload a renamed executable or file exceeding `UPLOAD_MAX_FILE_BYTES` returns a validation or `413` error and leaves zero files under `storage/app/.tmp/`.
3. **Storage and upload suites pass in memory**:
   ```sh
   cabal test haskavel-core-test --test-show-details=direct --test-option='--match=Upload'
   cabal test application-test --test-show-details=direct --test-option='--skip=Postgres' --test-option='--match=Attachment'
   ```

## Next chapter and related core concept

- **Next**: [Chapter 6: Typed mail and dev capture](/tutorial/06-typed-mail-and-capture)
- **Related core concept**: [Packages and optional driver isolation](/concepts/packages-and-drivers) and [File uploads and local storage](/guide/uploads-and-storage)
