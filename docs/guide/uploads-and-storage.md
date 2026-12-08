---
description: Streamed multipart file uploads, local disk storage with atomic temporary-file renames and SHA-256 digests, magic-byte MIME verification, authorized streaming downloads, compensating cleanup outside TxM, and InMemoryStorage fault injection.
---

# File uploads and local storage

Haskavel provides a streaming `Storage` capability in `Haskavel.Services` and a multipart upload pipeline in `Haskavel.Storage.Upload` using only the frozen core dependency set (`wai-extra`, `mime-types`, and `crypton`). Default builds do not pull cloud SDKs into the package graph; optional S3 support stays isolated in `packages/haskavel-driver-s3/` under `cabal.project.drivers`.

## Streaming `Storage` capability and local disk driver

`Haskavel.Services.Storage` pairs buffered helpers (`storagePut`, `storageGet`) with zero-buffering streaming operations (`storagePutStream`, `storageGetStream`):

```haskell
data StoredObjectMeta = StoredObjectMeta
  { storedObjectKey :: !ObjectKey
  , storedByteSize  :: !Int64
  , storedSha256Hex :: !Text
  }

data Storage = Storage
  { storagePut       :: ObjectKey -> ByteString -> IO (Either StorageError ())
  , storagePutStream :: ObjectKey -> Int64 -> IO ByteString -> IO (Either StorageError StoredObjectMeta)
  , storageGet       :: ObjectKey -> IO (Either StorageError ByteString)
  , storageGetStream :: forall a. ObjectKey -> (Wai.StreamingBody -> IO a) -> IO (Either StorageError a)
  , storageDelete    :: ObjectKey -> IO (Either StorageError ())
  , storageExists    :: ObjectKey -> IO (Either StorageError Bool)
  }
```

Use `runStorageGetStream` to invoke the polymorphic `storageGetStream` field cleanly under `NoFieldSelectors`.

`localDiskStorage rootDir` enforces four disk-safety invariants:

1. **Key hardening (`mkObjectKey`)**: Rejects empty keys, NUL bytes, ASCII control characters, keys longer than `512` characters, leading `/`, backslashes (`\`), empty/`.`/`..` path segments, and the reserved `.tmp` staging prefix.
2. **Atomic staging and incremental SHA-256**: `storagePutStream` writes incoming chunks to `<rootDir>/.tmp/<32-hex-csprng>.part` inside the same filesystem as `rootDir`, hashing each chunk incrementally with SHA-256 and tracking strict byte counts. On EOF, it flushes, closes, and atomically renames the file to its final path. On byte-limit overflow (`StorageLimitExceeded`), IO error, or asynchronous cancellation, `onException` closes and deletes the `.part` file immediately so partial files do not survive.
3. **Symlink containment**: `storageGet`, `storageGetStream`, `storageDelete`, and `storageExists` canonicalize `rootDir` and verify that the resolved target stays strictly inside the canonical root directory, blocking escaping symlinks before opening any file descriptor.
4. **Chunked downloads**: `storageGetStream` checks existence before invoking the consumer (returning `Left (ObjectNotFound key)` before HTTP headers commit) and streams `64 KiB` chunks through `Wai.StreamingBody` inside `withBinaryFile`, ensuring file descriptors close even when clients disconnect mid-stream.

## Multipart upload pipeline (`Haskavel.Storage.Upload`)

`parseStreamingUpload` reads multipart bodies through `Network.Wai.Parse.parseRequestBodyEx` with a custom streaming `BackEnd`:

- **Default policy (`defaultAttachmentUploadPolicy`)**: Caps each file at `5 MiB` (`UPLOAD_MAX_FILE_BYTES`), caps the route request envelope at `10 MiB` (`UPLOAD_MAX_REQUEST_BYTES`), allows at most `1` file per request (`maxFilesPerRequest = 1`), and restricts uploads to `image/png`, `image/jpeg`, `image/webp`, `application/pdf`, and `text/plain`.
- **Magic-byte sniffing (`sniffMimeFromHeader`, `validateMimeAndMagic`)**: Before opening any staging file, the pipeline reads a `512`-byte header window and checks the declared MIME type (falling back to `Network.Mime.defaultMimeLookup` when browsers send `application/octet-stream`) against both the allowlist and leading magic bytes:
  - `image/png`: `89 50 4E 47 0D 0A 1A 0A` (`.png`)
  - `image/jpeg`: `FF D8 FF` (`.jpg`)
  - `image/webp`: `RIFF....WEBP` (`.webp`)
  - `application/pdf`: `%PDF-` (`.pdf`)
  - `text/plain`: non-empty valid UTF-8 with no NUL bytes, no non-whitespace ASCII control bytes, and no executable or active-markup prefixes (`MZ`, ELF, `<!doctype`, `<html`, `<script`, `<svg`) (`.txt`)
- **Image dimension sniffing (`Haskavel.Storage.Image`)**: `sniffImageDimensionsWith` reads PNG `IHDR`, JPEG `SOF0`/`SOF1`/`SOF2`, and WebP `VP8 `/`VP8L`/`VP8X` headers from the same bounded prefix, without decoding pixels or linking an image codec. Reject truncated or malformed headers and images above your decode-safety caps before `storagePutStream` opens a staging file; the defaults are 8192 by 8192 pixels and `maxImageHeaderBytes` is 65,536.
- **Opaque server-generated keys (`generateObjectKey`)**: User filenames never participate in storage path construction. Keys take the form `attachments/<postId>/<32-hex-csprng>.<ext>`, where the extension comes strictly from the verified MIME type.
- **Filename sanitization and RFC 5987 headers**: `sanitizeOriginalFilename` strips traversal segments, NUL bytes, control characters, and leading dots, truncating to `200` characters. `contentDispositionAttachment` formats `attachment; filename="<ascii-fallback>"; filename*=UTF-8''<percent-encoded>` so filenames cannot inject response headers.

## Route-scoped request body limits

Non-upload routes stay locked at `HTTP_MAX_BODY_BYTES` (default `1 MiB`). `Haskavel.Core.Lifecycle.withMaxRequestBodyPolicy` counts incoming bytes with a streaming `IORef Int64` without buffering chunked bodies in heap memory. In `starter/app/Application.hs`, `starterBodyLimitOverrides` grants the `UPLOAD_MAX_REQUEST_BYTES` (`10 MiB`) envelope exclusively to:

- `POST /posts/:post/attachments`
- `POST /html/posts/:post/attachments`

Requests exceeding the envelope receive HTTP `413 Payload Too Large` immediately, while files between `5 MiB` and `10 MiB` fail validation cleanly on the `attachment` error key.

## Authorization, CSRF, and compensating cleanup outside `TxM`

The starter application wires post attachments through `Models.Attachments`, `Actions.Attachments`, `Http.Controllers.Attachments`, and migration `0007_create_post_attachments.sql` (with its matching SQLite companion in `starter/database/migrations/sqlite/0007_create_post_attachments.sql`):

1. **Pre-upload policy check**: Every attachment route declares `Access 'AuthenticatedAccess`. `Actions.Attachments.attachFileToPost` rechecks `Policies.Attachment.canUploadAttachment` (`canEditPost`) inside `TxM` before streaming any bytes to disk.
2. **CSRF protection across both frontend paths**: Inertia uploads validate `X-XSRF-TOKEN` before parsing the body (`419 Page Expired`). Server HTML and HTMX multipart forms place `<input type="hidden" name="_token" value=...>` first in the form; invalid or missing tokens return `419` with zero database rows and zero leftover objects.
3. **Zero filesystem IO inside `TxM`**: `attachFileToPost` streams the file to `Storage` outside `TxM`, inserts the `post_attachment` metadata row inside `TxM`, and executes a compensating `storageDelete` outside `TxM` if the database transaction rolls back or fails. `deleteAttachment` deletes the database row inside `TxM` and then removes the object from storage outside `TxM`.
4. **Authorized streaming downloads and IDOR protection**: `GET /posts/:post/attachments/:attachment/download` calls `authorizeAttachmentDownload`, which verifies `canDownloadAttachment` and looks up the attachment strictly scoped to its owning `post_id` via `findAttachmentForPost` (returning `404` on cross-post IDOR attempts). Authorized responses stream via `Wai.responseStream` with `Content-Type`, `Content-Disposition: attachment; ...`, `Content-Length`, `X-Content-Type-Options: nosniff`, and `Cache-Control: private, no-store`.

## Compile-time and runtime prop redaction

`ObjectKey` defines `GHC.TypeLits.TypeError` instances for both `ToJSON ObjectKey` and `HasContract ObjectKey`. Public responses expose `AttachmentDto` (`id`, `postId`, `originalFilename`, `contentType`, `byteSize`, `downloadUrl`, `createdAt`) and omit `objectKey`, `sha256Hex`, local filesystem paths, `.tmp` paths, and storage credentials.

## Dual frontend integration

- **Inertia and Vue 3**: `starter/resources/js/components/AttachmentPanel.vue` uses `useForm({ attachment: null })` with `forceFormData: true`, generated `AttachmentDto` types, and generated `routes.posts.attachmentsStore` / `routes.posts.attachmentsDestroy` helpers. Downloads use standard `<a :href="att.downloadUrl">` links so the browser streams files directly.
- **Server HTML and HTMX**: `starter/resources/views/partials/attachments.hamlet` renders a progressive `enctype="multipart/form-data"` form with `_token` first, `hx-encoding="multipart/form-data"` targeting `#post-attachments`, `role="alert"` validation errors, and CSRF-protected delete forms.

## Testing with `InMemoryStorage` fault injection

`Haskavel.Test` exposes streaming support and deterministic one-shot fault hooks on `InMemoryStorage`:

- `readStoredObjects` inspects the exact stored object map.
- `readStorageOpCounts` returns `(puts, deletes, streamedBytes)` to verify zero writes on unauthorized/spoofed uploads and compensating deletes on rollback.
- `failNextStoragePut`, `failNextStorageGet`, and `failNextStorageDelete` inject deterministic `StorageError` failures without touching local disk.

## Configuration

| Environment key | Default | Rule |
| --- | --- | --- |
| `STORAGE_LOCAL_ROOT` | `storage/app` | Non-blank filesystem path without NUL bytes; ignored by `starter/.gitignore`. |
| `UPLOAD_MAX_FILE_BYTES` | `5242880` (`5 MiB`) | Positive 64-bit integer (`> 0`). |
| `UPLOAD_MAX_REQUEST_BYTES` | `10485760` (`10 MiB`) | Positive 64-bit integer `>= UPLOAD_MAX_FILE_BYTES`. |

## Related pages

- [HTTP foundations and media](/guide/http-foundations) covers decoder-free image dimension sniffing, confined static serving, and signed URLs.
- [Configuration and lifecycle](/guide/configuration-and-lifecycle) covers `StorageConfig`, `withMaxRequestBodyPolicy`, and startup validation.
- [Policies and security](/guide/policies-and-security) covers route `Access` policies, multipart CSRF verification, and runtime prop auditing.
- [Environment variables](/reference/configuration) lists every core and starter configuration key.
