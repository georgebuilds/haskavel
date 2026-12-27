---
description: Ship interactive Vue 3 screens with Inertia v3 and server-rendered Hamlet plus HTMX companion pages from one Haskell source of truth, wired to Vite 8 manifests and verified for cross-path parity.
---

# Frontend, Inertia, and views

Haskavel ships two supported Stage 1 browser presentation paths from one Haskell source of truth:

1. **Inertia v3 with Vue 3 and TypeScript** under `/posts`, driven by the framework-agnostic server adapter in `packages/haskavel-inertia/` and Vite 8 in `starter/`.
2. **Server-rendered Hamlet (`shakespeare`) and `blaze-html` with optional HTMX partials** under `/html/posts`, built on `Haskavel.Views` in `packages/haskavel-core/` without importing the Yesod web framework.

Both paths share the same Servant named routes (`Routes.Web`), `HasContract` request validators (`Http.Requests.StorePost`), domain types (`Domain.Posts`), session and CSRF middleware (`Haskavel.Web.Session`), and `TxM` queries (`Models.Publishing`) on SQLite and PostgreSQL. In full generated apps, the Posts title filter matches case-insensitive substrings and treats `%`, `_`, and backslash literally.

## Package boundaries

The workspace keeps frontend tooling strictly separated from the reusable Haskell packages:

- `packages/haskavel-inertia/` is MIT-licensed and does not depend on Vue, React, Node.js, `starter/`, `shakespeare`, `blaze-html`, or Template Haskell. Both the default Vue 3 starter (`--frontend vue`) and the [React 19 + Inertia v3 starter](/guide/react-inertia) (`--frontend react`) reuse this package without changing server code.
- `packages/haskavel-core/src/Haskavel/Views.hs` and `Haskavel.Views.Vite` use generic Shakespeare `Render r` functions over Servant links and do not import `Yesod`, `RenderRoute`, or `WidgetFor`.
- `starter/app/Views/` accepts pure view-model records only and does not import `Models.*`, `Database.Persist`, or `Haskavel.Data.Tx`.

## Inertia v3 protocol summary

For the canonical `v0.3` capability table (Supported, Experimental, and Unavailable) backed 1:1 by the twenty-one client-independent conformance fixtures (`IC-01` through `IC-21`), see the [Inertia v3 feature matrix](/reference/inertia-matrix).

Haskavel ships the Inertia v3 protocol in `Haskavel.Inertia`, `Haskavel.Inertia.Protocol`, and `Haskavel.Inertia.Ssr`:

| Capability | Status | Wire behavior |
| --- | --- | --- |
| Initial HTML root shell | Shipped | Renders `<div id="app"></div>` and `<script type="application/json" data-page="app">` with `<`, `>`, `&`, `U+2028`, and `U+2029` escaped by `escapeJsonForScriptTag`. |
| JSON navigation and cache safety | Shipped | Responds with `application/json; charset=utf-8` and `X-Inertia: true` when requested; emits `Vary: X-Inertia, Accept` on every HTML, JSON, and error response. |
| Asset versioning and `409 Conflict` | Shipped | Compares `X-Inertia-Version` on `GET` and `HEAD`; returns `409 Conflict`, `X-Inertia-Location`, and an empty body without consuming pending session flash messages. |
| Partial reloads | Shipped | Applies `X-Inertia-Partial-Data` and `X-Inertia-Partial-Except` only when `X-Inertia-Partial-Component` matches, while preserving shared `auth`, `flash`, `errors`, and `csrfToken` keys. |
| Shared props, PRG redirects, and error bags | Shipped | Merges `SharedProps` (`auth`, `flash`, `errors`, `csrfToken`), responds to mutations with `303 See Other`, scopes errors under `X-Inertia-Error-Bag` when present, and clears flash and error bags after one hop. |
| CSRF enforcement and error pages | Shipped | Validates `X-XSRF-TOKEN` in constant time (`419 Page Expired` on mismatch) and renders `Errors/Status` on `404`, `403`, and `419` responses. |
| Multipart file uploads | Shipped | `BrowserMultipartPost` streams multipart uploads through `Haskavel.Storage.Upload`, magic-byte verification, and CSRF validation (see [File uploads and local storage](/guide/uploads-and-storage)). |
| Deferred, merge, once, `liveProps`, and history encryption/clearing | Shipped | `InertiaGetLazy` / `PageWith` plus `Deferred`, `Once`, and `Merge` contract wrappers support lazy deferred groups (`IC-17`), merge/prepend/deep-merge + `X-Inertia-Reset` (`IC-18`), `onceProps` + `X-Inertia-Except-Once-Props` (`IC-19`), `encryptHistory` / one-shot `clearHistory` (`IC-20`), and `@inertiajs/core 3.11.0` `liveProps` (`IC-21`). |
| Opt-in transport-free SSR hook | Experimental | `Haskavel.Inertia.Ssr` provides a zero-dependency `SsrRenderer` callback invoked after `secretAudit` only on non-`HEAD` HTML document requests, with a 2 MiB response ceiling, loopback validation, and fail-open circuit breaker (`starter/app/InertiaSsrClient.hs` implements the opt-in loopback HTTP/Unix client). |

## Typed per-request root shell metadata

`InertiaShellRuntime` is an optional Servant `Context` entry for dynamic `<head>` entries, `<html lang>`, and `<body class>` on initial HTML document responses. The existing eleven fields on `InertiaRuntime` are unchanged. Applications that omit `InertiaShellRuntime` keep using `InertiaRuntime.renderRootShell` exactly as before; `defaultInertiaShellRuntime` provides clean opt-in defaults (`lang="en"`, an empty head list, and no body class).

```haskell
shellRuntime :: InertiaShellRuntime
shellRuntime =
  defaultInertiaShellRuntime
    { defaultHead = \_request ->
        pure
          [ HeadTitle "Haskavel"
          , HeadMeta "description" "A Haskell application"
          , headCanonical "https://example.test/"
          ]
    , defaultLang = \_request -> pure "en"
    , defaultBodyClass = \_request -> pure Nothing
    , renderRootShellWithContext = renderInertiaDocumentWithContext
    }

-- Add shellRuntime beside the existing InertiaRuntime in the Servant Context.
-- A custom starter renderer receives RootShellContext and can keep its Vite tags.
```

The reusable package stays template-engine-agnostic. `HeadTitle`, `HeadMeta`, `HeadMetaProperty`, `HeadMetaHttpEquiv`, `HeadLink`, and `HeadJsonLd` represent supported head elements without a raw-HTML constructor. Text and attribute values are HTML-escaped, JSON-LD uses the same script-tag-safe JSON escaping as the page envelope, event-like extra link attributes are rejected, and `javascript:` or `vbscript:` link targets are omitted. Helpers such as `headDescription`, `headCanonical`, `headAlternateLang`, and `headJsonLd` cover common cases. Titles, named meta entries, and canonical links are deduplicated with the later page value replacing the runtime default; other links and JSON-LD blocks retain their order.

Use `PageWith` on an `InertiaGetLazy` route for page-specific values. Pure, prop-derived, and effectful variants are available:

```haskell
withTitleFromProps (.title)
  $ withHeadFromProps (\props -> [HeadMeta "description" props.summary])
  $ withLangFromProps (.locale)
  $ withBodyClass "posts-page"
  $ pageWith loadPostProps
```

Runtime defaults and page overrides are evaluated only for non-`HEAD`, non-Inertia HTML responses. Inertia XHR JSON envelopes are unchanged, and `HEAD` responses do not run shell resolvers or override actions. `withBodyClass ""` explicitly clears a runtime body-class default. The starter wires `InertiaShellRuntime` into its Servant context with the configured app name as its default `HeadTitle`, renders the typed nodes through `starter/app/Views/InertiaRoot.hs` and `inertia-root.hamlet`, and uses `renderInertiaErrorWithShell` so browser error documents receive the same defaults.

## Vue 3 starter and typed contracts

The starter frontend lives under `starter/resources/js/` and consumes only the generated contract files in `starter/resources/js/generated/` (`scalars.ts`, `patch.ts`, `types.ts`, `routes.ts`, and `manifest.json`):

- `resources/js/app.ts` boots Inertia v3 and Vue 3, imports `../css/app.css`, resolves pages eagerly under `./pages/**/*.vue`, and attaches `layouts/AppLayout.vue` by default.
- `resources/js/pages/Posts/Index.vue`, `Create.vue`, `Edit.vue`, and `Errors/Status.vue` call generated `routes.posts.*` helpers exclusively and do not embed hand-coded `"/posts"` URL strings.
- `Edit.vue` narrows the `PostStatus` tagged union (`Draft`, `Scheduled`, `Published`) and sends `Patch` payloads (`keep`, `clear`, `set`) under `strict: true`, `noUncheckedIndexedAccess: true`, and `exactOptionalPropertyTypes: true`.

```vue snippet=vue-01-inertia-patch-form
<script setup lang="ts">
import { router } from "@inertiajs/vue3";
import { usePatchForm } from "../../composables/usePatchForm";
import type { DecimalIntString, IsoDate } from "../../generated/scalars";
import type { PostEditProps, UpdatePostInput } from "../../generated/types";
import { routes } from "../../generated/routes";

interface PostRequiredFields extends Record<string, unknown> {
  slug: string;
  title: string;
  wordBudget: DecimalIntString;
  expectedVersion: DecimalIntString;
}

interface PostPatchFields extends Record<string, unknown> {
  subtitle: string;
  embargoDate: IsoDate;
  body: string;
}

const props = defineProps<PostEditProps>();

const form = usePatchForm<PostRequiredFields, PostPatchFields>(
  {
    slug: props.post.slug,
    title: props.post.title,
    wordBudget: props.post.wordBudget,
    expectedVersion: props.post.version,
  },
  {
    subtitle: props.post.subtitle,
    embargoDate: props.post.embargoDate,
    body: props.post.body,
  },
);

function submitPatch(): void {
  const payload: UpdatePostInput = form.toPayload();
  const target = routes.posts.update({ post: props.post.id });
  router.put(target.url, payload as unknown as Parameters<typeof router.put>[1]);
}
</script>

<template>
  <form @submit.prevent="submitPatch">
    <input v-model="form.required.title" name="title" type="text" />
    <button type="submit">Save changes</button>
  </form>
</template>
```

Verify contract freshness, Vue template type-checking, and production bundling from the repository root:

```sh
cabal run -v0 exe:starter-cli -- contract:generate --check
npm --prefix starter ci
npm --prefix starter run typecheck
npm --prefix starter run build
```

Because `vite build` transpiles TypeScript without type-checking Vue templates, CI runs `contract:generate --check`, `npm --prefix starter run typecheck` (`vue-tsc --noEmit`), and `npm --prefix starter run build` as separate required steps in the `frontend-check` job.

## Vite 8 dev and production manifest wiring

`Haskavel.Views.Vite` (re-exported from `Haskavel.Views`) manages both local Vite HMR and production manifest bundles:

- **Development (`ViteDev`):** When `VITE_DEV_SERVER_URL` is active (default `http://127.0.0.1:5173` in `Development`), `renderViteTags` emits `/@vite/client` and the entry module script tag, and `assetVersion` defaults to `"dev"` so HMR updates modules without triggering `409` reloads.
- **Production (`ViteProd`):** When `APP_ENV=production` (or `VITE_DEV_SERVER_URL` is empty), startup loads `VITE_MANIFEST_PATH` (`public/build/manifest.json`) strictly via `loadViteManifest`. Missing or invalid manifests fail startup fast with `ViteManifestError`. `renderViteTags` emits deduplicated `<link rel="stylesheet">`, `<link rel="modulepreload">`, and `<script type="module">` tags from the manifest.
- **Asset version precedence:** `resolveStarterAssetVersion` applies three ordered rules:
  1. An explicit non-sentinel `ASSET_VERSION` environment variable override.
  2. `"vite-" <> take 16 manifestRawSha256` derived from the raw bytes of `manifest.json` in `ViteProd` mode.
  3. `"dev"` in `ViteDev` mode.
- **Safe static serving:** `viteStaticAssetsMount` mounts `public/build` at `/build` via `MountedWai`. It allows only `GET` and `HEAD` (`405` otherwise), hides `manifest.json`, rejects path traversal and symlink escapes via `canonicalizePath` (`404`), sets accurate `Content-Type` headers, and serves `/build/assets/...` with `Cache-Control: public, max-age=31536000, immutable`.
- **General-purpose static files:** `Haskavel.Web.Static` serves a configured root such as `public/static` with symlink-safe confinement, weak or strong ETags, `304`, ordered cache rules, and RFC 9110 single-range `206` / `416` responses. See [HTTP foundations and media](/guide/http-foundations).

To run Vite locally alongside the starter server during development:

```sh
npm --prefix starter run dev
```

## Server HTML and HTMX companion path

The server-rendered HTML companion lives under `/html/posts` (`HtmlPostsWebRoutes` in `starter/app/Routes/Web.hs`). Those routes appear in `route:list` and `route:list --json` tagged as `html:page` and `html:form`, and they are excluded from generated Inertia TypeScript route helpers so `routes.ts` stays focused on browser SPA targets.

Templates under `starter/resources/views/` use compiled `$(hamletFile ...)` templates by default:

- `layouts/app.hamlet` and `layouts/inertia-root.hamlet` provide the shared document shells and include `renderViteTags`.
- `partials/field-input.hamlet`, `partials/field-textarea.hamlet`, and `partials/flash-banner.hamlet` render accessible form fields, inline `role="alert"` errors, and `role="status"` flash banners with automatic `blaze-html` escaping.
- `posts/index.hamlet`, `posts/create.hamlet`, and `posts/edit.hamlet` render the CRUD views with `csrfHiddenInput`, `methodOverrideInput` (`PUT` and `DELETE`), and progressive `hx-post` / `hx-target` / `hx-swap` attributes.

When a request carries `HX-Request: true`:

- `GET` requests return bare HTML fragments without the outer `<!DOCTYPE html>` layout.
- Invalid form submissions return HTTP `422` with the bare form fragment, inline errors, and preserved draft inputs.
- Valid form submissions persist the record in PostgreSQL and return HTTP `200` with `HX-Redirect` (while plain browser submissions return `303 See Other` with `Location`, preserving draft input via secret-stripped `oldInput` flash on validation failure).

### Optional `DEV_RUNTIME_TEMPLATES` toggle

By default (`DEV_RUNTIME_TEMPLATES=0`), all Hamlet templates compile at build time with full GHC checking over view models and `StarterRoute` links. Setting `DEV_RUNTIME_TEMPLATES=1` in `Development` enables runtime template reloading on `starter/resources/views/posts/edit-runtime.hamlet` via `Text.Hamlet.Runtime`, which uses a flat `Map Text HamletData` binding table rather than arbitrary Haskell expressions.

In `Production`, setting `DEV_RUNTIME_TEMPLATES=1` (or setting `VITE_DEV_SERVER_URL`) is rejected during startup configuration validation with `UnsafeProductionDefault`.

## Cross-path parity and security verification

Both `/posts` and `/html/posts` are verified side by side against isolated PostgreSQL 16 schemas in `starter/test/Feature/CrossPathConsistencySpec.hs` (`CP-01` through `CP-07`), alongside `InertiaStarterSpec.hs` (`IN-01..IN-10`, `VT-01..VT-06`) and `HtmlCompanionSpec.hs` (`HT-01..HT-06`, `XSS-01..XSS-06`):

- Empty states, full CRUD persistence, and author loading via `PostWithAuthor` execute within bounded SQL query counts (`assertMaxQueries`, avoiding N+1 queries).
- Validation failures emit identical field keys and messages across both paths without writing to PostgreSQL.
- Missing records throw `AppHttpError.NotFoundError` and render clean `404` status views without exposing SQL errors.
- Constant-time CSRF validation returns `419 Page Expired` on tampered `X-XSRF-TOKEN` headers or `_token` form fields.
- Automatic HTML and JSON script-tag escaping protects all six `XSS-01..XSS-06` vectors, and `putFlashOldInput` strips `_token`, `_method`, `password`, `password_confirmation`, and `secret` keys before flashing draft inputs.
