---
description: Honest Inertia v3 protocol feature coverage matrix for Haskavel v0.1, classifying every capability as Supported, Experimental, or Unavailable and linking directly to the client-independent IC-01 through IC-16 conformance fixtures.
---

# Inertia v3 feature matrix

`packages/haskavel-inertia` is a standalone, MIT-licensed Inertia v3 server adapter over Servant and WAI. It does not depend on Vue 3, React, Node.js, Vite, `starter/`, `shakespeare`, `blaze-html`, or Template Haskell, so custom clients and future frontend starters share the exact same HTTP wire contract.

Every claim on this page is verified directly in CI against sixteen client-independent JSON conformance fixtures (`IC-01` through `IC-16`) executed by `Haskavel.InertiaConformanceSpec` over `Network.Wai.Test` without a browser or Node.js runtime.

## Status classifications

- **Supported:** Shipped in `haskavel-inertia` (`0.1.0.0`), covered by Haskell PVP stability guarantees, and verified by one or more `IC-XX` conformance fixtures under `packages/haskavel-inertia/test/Fixtures/Conformance/`.
- **Experimental:** Shipped with narrower constraints or application-layer coupling (noted alongside its boundaries below) and subject to API refinement before `1.0`.
- **Unavailable (Planned Stage 5):** Not implemented in `v0.1`. Explicit boundary probes (`IC-15` and `IC-16`) verify clean, non-silent server behavior so clients do not encounter unexpected crashes or fabricated envelope keys.

## Protocol coverage table

| Inertia v3 capability | Status | Fixture ID(s) | Published wire and API behavior in Haskavel `v0.1` |
| --- | --- | --- | --- |
| Initial HTML root shell (`<script type="application/json" data-page="app">`) | Supported | `IC-01` | Renders `<div id="app"></div>` and the Inertia v3 JSON script element with `Content-Type: text/html; charset=utf-8` and `Vary: X-Inertia, Accept`. |
| Script-element JSON XSS and Unicode line-separator escaping | Supported | `IC-02` | `escapeJsonForScriptTag` escapes `<`, `>`, `&`, `U+2028`, and `U+2029` while preserving exact JSON round-trip fidelity. |
| `X-Inertia: true` JSON visits and cache-safe `Vary` headers | Supported | `IC-03` | Returns `200`, `application/json; charset=utf-8`, `X-Inertia: true`, and `Vary: X-Inertia, Accept` on every HTML, JSON, and error response. |
| Asset versioning (`X-Inertia-Version`) and `409 Conflict` hard reload | Supported | `IC-04`, `IC-05` | Returns `409` with normalized `X-Inertia-Location` (collapsing leading `//` to a single `/`), `Vary: X-Inertia, Accept`, and an empty body without consuming pending session flash. |
| Post/Redirect/Get mutations (`POST`, `PUT`, `PATCH`, `DELETE` to `303`) | Supported | `IC-06` | `BrowserPost`, `BrowserPut`, `BrowserPatch`, and `BrowserDelete` always respond with `303 See Other` and one-shot session flash delivery. |
| Partial reloads (`X-Inertia-Partial-Component`, `Partial-Data`, `Partial-Except`) | Supported | `IC-07`, `IC-08` | Applies `Partial-Data` before `Partial-Except` only when `Partial-Component` matches; always preserves reserved `auth`, `flash`, `errors`, and `csrfToken` keys; returns full props on mismatch or omission. |
| Named validation error bags (`X-Inertia-Error-Bag`) | Supported | `IC-09` | Scopes validation errors under validated alphanumeric, dash, and underscore bag names, ignores unsafe bag headers cleanly, and clears errors after one hop. |
| CSRF protection (`X-XSRF-TOKEN`, `X-CSRF-Token`, `_token` to `419`) | Supported | `IC-10` | Constant-time verification rejects missing or mismatched tokens with `419 Page Expired`, `Vary: X-Inertia, Accept`, and an `Errors/Status` envelope. |
| `HEAD` requests without consuming one-shot flash | Supported | `IC-11` | Uses non-destructive `peekFlashBag` and emits an empty body on both `200` page routes and error responses while keeping headers intact. |
| Structured Inertia error pages (`Errors/Status` for `404`, `409`, `422`, `500`) | Supported | `IC-12`, `IC-13` | Renders `Errors/Status` in HTML and JSON modes with `Production` `422` Aeson redaction, `500` safe redaction, and runtime secret-leak blocking. |
| Shared props precedence and secret-free `auth.user` projection | Supported | `IC-14` | Reserved keys override colliding page props and `extraSharedProps`; page props override `extraSharedProps`; `SharedUser` strips internal session and account IDs; anonymous visits emit `auth.user: null`. |
| Typed `PageRegistry` and single-source TypeScript prop/route contracts | Supported | `IC-01`, `IC-03` | `CollectPages` and `pageRegistryFromApi` derive component-to-contract mappings at compile time and reject duplicate conflicting component registrations. |
| Streaming multipart uploads (`BrowserMultipartPost`) and companion HTML shell injection (`htmlCompanionShell`) | Experimental | `IC-06`, `IC-10` | `BrowserMultipartPost` enforces CSRF `419` and `303` redirects in `haskavel-inertia` while delegating MIME and size policy to `Haskavel.Storage.Upload`; `htmlCompanionShell` lets applications inject non-JS companion markup before the script payload and may refine its hook signature before `1.0`. |
| Deferred props, merge / prepend / deep-merge props, `X-Inertia-Reset`, and once props (`X-Inertia-Except-Once-Props`) | Unavailable (Planned Stage 5) | `IC-15` | Not implemented in `v0.1`. Probes carrying `X-Inertia-Reset` or `X-Inertia-Except-Once-Props` return clean standard `200` envelopes without emitting fake `deferredProps`, `mergeProps`, `prependProps`, `deepMergeProps`, `matchPropsOn`, or `onceProps` keys. |
| History encryption (`encryptHistory` / `clearHistory`), client prefetch tuning, and optional JS SSR | Unavailable (Planned Stage 5) | `IC-16` | Envelopes deterministically emit `clearHistory: false` and `encryptHistory: false`; `haskavel-inertia` stays free of Node.js and JS SSR runtimes and renders the client-mount root shell cleanly; `Purpose: prefetch` executes as a standard stateless read and non-`"true"` `X-Inertia` values fall back to HTML mode cleanly. |

## Conformance fixture catalog (`IC-01` through `IC-16`)

All sixteen fixtures live under `packages/haskavel-inertia/test/Fixtures/Conformance/` and are bundled inside the `haskavel-inertia` `cabal sdist` source tarball via `extra-source-files: test/Fixtures/Conformance/*.json`.

| Fixture ID | File | Category | Coverage summary |
| --- | --- | --- | --- |
| `IC-01` | `ic-01-initial-html-document.json` | Supported | Initial HTML document shell, `Vary: X-Inertia, Accept`, absent `X-Inertia` header, and valid script JSON envelope. |
| `IC-02` | `ic-02-script-tag-xss-escaping.json` | Supported | Script-tag JSON XSS escaping (`<`, `>`, `&`, `U+2028`, `U+2029`) and verbatim JSON round-trip. |
| `IC-03` | `ic-03-json-negotiation-and-vary.json` | Supported | `X-Inertia: true` JSON response negotiation, `Content-Type`, `X-Inertia`, and `Vary` headers. |
| `IC-04` | `ic-04-asset-version-409-and-location.json` | Supported | Stale `X-Inertia-Version` `409 Conflict`, `X-Inertia-Location`, empty body, and pending flash preservation. |
| `IC-05` | `ic-05-protocol-relative-location-collapse.json` | Supported | Collapsing leading `//` paths to a single `/` in `X-Inertia-Location` to prevent open redirects. |
| `IC-06` | `ic-06-mutation-303-redirects.json` | Supported | `POST`, `PUT`, `PATCH`, and `DELETE` `303 See Other` redirects with one-shot flash delivery. |
| `IC-07` | `ic-07-partial-reload-data-and-except.json` | Supported | Combined `Partial-Data` and `Partial-Except` filtering while preserving reserved shared keys. |
| `IC-08` | `ic-08-partial-reload-component-mismatch.json` | Supported | Full-props fallback when `X-Inertia-Partial-Component` mismatches or is omitted. |
| `IC-09` | `ic-09-error-bag-scoping.json` | Supported | Valid `X-Inertia-Error-Bag` scoping, one-hop clearing, and unsafe bag header fallback. |
| `IC-10` | `ic-10-csrf-419-rejection.json` | Supported | `419 Page Expired` CSRF rejection across `POST`, `PUT`, `PATCH`, and `DELETE`. |
| `IC-11` | `ic-11-head-flash-preservation.json` | Supported | `HEAD` empty-body responses on page and `404` routes without consuming pending flash. |
| `IC-12` | `ic-12-errors-status-404-409.json` | Supported | `404` and `409` `Errors/Status` envelopes in both HTML root document and Inertia JSON modes. |
| `IC-13` | `ic-13-errors-status-422-and-500.json` | Supported | `Production` `422` parser redaction, `500` `Errors/Status` rendering, and runtime secret-audit blocking. |
| `IC-14` | `ic-14-shared-props-precedence.json` | Supported | `SharedProps` collision precedence, secret-free `SharedUser`, and anonymous `auth.user: null`. |
| `IC-15` | `ic-15-unsupported-v3-deferred-merge-probes.json` | Unavailable probe | Clean `200` behavior on `X-Inertia-Reset` and `X-Inertia-Except-Once-Props` without fabricated keys. |
| `IC-16` | `ic-16-history-encryption-and-ssr-boundaries.json` | Unavailable probe | Deterministic `clearHistory: false` and `encryptHistory: false`, client-mount HTML without JS SSR, `Purpose: prefetch`, and `X-Inertia: false` HTML fallback. |

## Running the conformance suite locally

Run `Haskavel.InertiaConformanceSpec` alongside `InertiaProtocolSpec` without Docker, PostgreSQL, or Node.js from either the repository root or `packages/haskavel-inertia`:

```sh
cabal test haskavel-inertia-test --test-show-details=direct
```

To verify 1:1 parity between this matrix table and `packages/haskavel-inertia/test/Fixtures/Conformance/` along with all public distribution checks, run:

```sh
python3 scripts/verify-release-readiness.py
```

## Related pages

- [Frontend, Inertia, and views](/guide/frontend-and-views) covers Vue 3 contracts, Vite 6 manifest loading, and the Hamlet + HTMX companion path.
- [Public distribution and packaging](/guide/public-distribution) explains MIT package boundaries, `cabal sdist` tarballs, CLI installation, and trademark policy.
- [Compatibility and PVP policy](/reference/compatibility) documents the pinned toolchain matrix and PVP API baseline.
