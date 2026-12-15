---
description: Confined static file serving with ETags and RFC 9110 byte ranges, signed capability URLs, webhook HMAC verification, Accept-Language negotiation, and decoder-free image dimension sniffing.
---

# HTTP foundations: static files, signed URLs, webhooks, locales, and images

Haskavel ships five small core modules that cover the HTTP and media plumbing most applications otherwise hand-roll. They use the frozen `haskavel-core` dependency set, keep secrets out of logs and props, and return structured errors instead of throwing.

| Module | Responsibility |
| --- | --- |
| `Haskavel.Web.Static` | Confined static file server with ETag, `304`, and RFC 9110 byte ranges |
| `Haskavel.Web.SignedUrl` | Temporary, tamper-proof capability URLs |
| `Haskavel.Web.Webhook` | Timestamped HMAC-SHA256 webhook verification with a replay window |
| `Haskavel.Web.AcceptLanguage` | Deterministic `Accept-Language` negotiation |
| `Haskavel.Storage.Image` | PNG, JPEG, and WebP dimension sniffing without image codecs |

## Confined static file serving

`Haskavel.Web.Static` serves files from a canonical absolute root. The middleware never follows symlinks, rejects `..` segments after percent-decoding, blocks dotfiles by default, and only answers `GET` and `HEAD`. Responses use bounded chunked streaming and propagate I/O errors or unexpected early EOF instead of truncating a `Content-Length`-framed stream.

```haskell
import Haskavel.Web.Static

servePublic :: IO Wai.Middleware
servePublic = do
  result <-
    mkStaticServer
      (defaultStaticConfig "public/static")
        { staticUrlPrefix = ["static"]
        , staticEtagMode = EtagWeak
        , staticCacheRules =
            [ cacheRulePrefix
                "assets/"
                "public, max-age=31536000, immutable"
            ]
        , staticDenyPath = (== "manifest.json")
        , staticChunkSize = 65_536
        }
  case result of
    Left err -> fail (T.unpack (renderStaticConfigError err))
    Right server -> pure (staticMiddleware server)
```

| Request | Response |
| --- | --- |
| `GET /static/app.css` | `200` with `Content-Type`, `Content-Length`, `Accept-Ranges: bytes`, `ETag`, and `Cache-Control` |
| `HEAD /static/app.css` | `200` headers with no body |
| Matching `If-None-Match` | `304` with the validator and no body |
| `Range: bytes=0-1023` | `206` with `Content-Range: bytes 0-1023/<total>` |
| `Range: bytes=-512` | `206` suffix range, or the whole file when it is shorter |
| Unsatisfiable range | `416` with `Content-Range: bytes */<total>` |
| Multi-range or unknown unit | `200` full response per RFC 9110 section 14.2 |
| Traversal, symlink, dotfile, or denied path | `404` |
| Other methods | `405` with `Allow: GET, HEAD` when fallthrough is disabled |

`EtagWeak` derives `W/"<size>-<mtime_us>-<inode>"` without reading the file. `EtagStrong` streams the file through SHA-256. `EtagDisabled` omits the validator. `cacheRulePrefix`, `cacheRuleExtension`, `cacheRuleContentTypePrefix`, and `cacheRuleCustom` are evaluated in order and the first match wins.

`staticMiddlewareWithFallthrough False server` turns misses and unsupported methods under the URL prefix into `404` and `405` instead of delegating to the next WAI application.

## Signed capability URLs

`Haskavel.Web.SignedUrl` derives a dedicated HMAC-SHA256 subkey from the application secret and signs the method, encoded path, sorted non-reserved query pairs, and expiry. Signature comparison uses `constEq`, and query ordering or equivalent percent encodings do not change verification.

```haskell
import Haskavel.Web.SignedUrl

downloadUrl :: Secret ByteString -> Int64 -> IO (Either SignedUrlError Text)
downloadUrl secret now =
  pure $
    temporarySignedUrl
      secret
      (Just "https://app.example.test")
      methodGet
      "/downloads/report.pdf"
      [("user", "42")]
      now
      300
```

`expires` and `signature` are reserved query names. A URL is valid strictly while `now < expires`; tampering returns `SignedUrlInvalidSignature` before expiry can be reported. Verification accepts absolute URLs and origin-relative targets:

```haskell
verifySignedUrl secret methodGet now target
verifySignedUrlRequest secret now request
```

Use signed URLs for local-disk downloads and email links when a session is not available. Do not put secrets in the query string: the signature proves integrity and expiry, not confidentiality.

## Webhook HMAC verification

`Haskavel.Web.Webhook` verifies a Stripe-style header:

```text
X-Haskavel-Signature: t=1700000000,v1=<64 hex HMAC-SHA256>
```

The signed payload is `timestamp <> "." <> rawBody`. The HMAC key is domain-separated with `haskavel.webhook.v1`; candidates are compared without short-circuiting and the timestamp must fall inside the configured window.

```haskell
import Haskavel.Web.Webhook

handleWebhook :: Secret ByteString -> Int64 -> ByteString -> ByteString -> Either WebhookSignatureError ()
handleWebhook secret now rawBody headerValue =
  verifyWebhookSignature
    secret
    defaultWebhookSignatureConfig
    now
    rawBody
    headerValue
```

The default window is 300 seconds and the default header name is `X-Haskavel-Signature`. Multiple `v1` candidates support secret rotation; duplicate timestamps, non-canonical decimals, malformed hex, and missing fields are rejected. After verification, deduplicate provider event IDs durably: the replay window bounds the attack surface but does not replace idempotency.

`signWebhookPayload` renders the same header for outbound deliveries and tests.

## Accept-Language negotiation

`Haskavel.Web.AcceptLanguage` selects one locale from a validated catalog. For each locale, the highest-quality matching range supplies its weight. Equal-quality ranges for the same locale prefer exact matches, then same-primary-language matches, then wildcards. A `q=0` range at the highest matching specificity excludes the locale from negotiation, even if a duplicate or a broader range gives it a positive weight.

```haskell
import Haskavel.Web.AcceptLanguage

localeFor :: ByteString -> Text
localeFor header =
  negotiateAcceptLanguage defaultAcceptLanguageConfig (Just header)
```

`mkAcceptLanguageConfig` rejects an empty catalog and a fallback that is not in the catalog. The default catalog is `en_US`, `es`, `fr` with an `en_US` fallback. Append `acceptLanguageVaryHeader` (`Vary: Accept-Language`) to responses that depend on the negotiated locale. When negotiation finds no acceptable candidate, it returns the configured fallback. This also applies when explicit exclusions eliminate every matching locale.

## Image dimension sniffing

`Haskavel.Storage.Image` reads dimensions from PNG `IHDR`, JPEG `SOF0`/`SOF1`/`SOF2`, and WebP `VP8 `, `VP8L`, or `VP8X` headers. It never decodes pixels and does not link an image codec.

```haskell
import Haskavel.Storage.Image

validateImageHeader :: ByteString -> Either ImageDimensionError ImageDimensions
validateImageHeader =
  sniffImageDimensionsWith
    defaultImageDimensionLimits
      { maxImageWidth = 4096
      , maxImageHeight = 4096
      }
```

The default caps are 8192 by 8192 pixels, and `maxImageHeaderBytes` is 65,536 bytes. Truncated, malformed, unsupported, zero-sized, and oversized images return distinct `ImageDimensionError` constructors. `renderImageDimensionError` produces a user-facing message without echoing raw bytes.

Read the first 64 KiB of a multipart upload before opening a staging file, then pass that prefix to `sniffImageDimensionsWith`. This keeps rejection ahead of durable storage writes.

## Testing checklist

- Static: missing files, raw and percent-encoded traversal, symlinks, dotfiles, malformed and unsatisfiable ranges, `If-Range` mismatch, `HEAD`, `304`, and chunked bodies.
- Signed URLs: expired signatures, tampered path/query/method/expiry, duplicate reserved parameters, and equivalent encodings.
- Webhooks: wrong secret, tampered body, timestamps outside the window in both directions, malformed headers, and multiple candidates.
- Accept-Language: malformed ranges, `q=0` exclusions, wildcards, and fallback behavior.
- Images: truncated PNG/JPEG/WebP headers, zero dimensions, unsupported payloads, and dimension caps.

## Related pages

- [File uploads and local storage](/guide/uploads-and-storage) covers multipart streaming and magic-byte validation.
- [Frontend, Inertia, and views](/guide/frontend-and-views) covers the Vite `/build` mount.
- [Policies and security](/guide/policies-and-security) covers CSRF, origin checks, and secret audits.
