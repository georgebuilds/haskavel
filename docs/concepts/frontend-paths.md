---
description: Understand how Inertia v3 + Vue 3 and server-rendered Hamlet + HTMX share identical domain actions, validation, CSRF, and flash bags, why laravel-hs-inertia stays frontend-agnostic, and how laravel-hs dev supervises GHCi and Vite 6.
---

# Inertia v3 and Hamlet/HTMX parity

Laravel Haskell ships two first-class frontend paths side by side in the reference starter:

- **Inertia v3 + Vue 3 + Vite 6** (`/posts`, `/login`, `/register`): Full SPA-like transitions backed by server-side routing, typed `PageRegistry` props, and generated TypeScript contracts.
- **Hamlet + `blaze-html` + HTMX** (`/html/posts`, `/html/login`, `/html/register`): Zero-JS-required server-rendered HTML with progressive HTMX fragment updates and automatic compile-time escaping.

## Shared backend parity across both surfaces

Both frontend paths invoke the exact same `Domain.*` smart constructors, `Laravel.Validation` validators, `Policies.*` checks, `Actions.*` services, and `TxM` persistence helpers:

- **Validation error bags and `oldInput`**: Browser failures flash secret-stripped `oldInput` and `firstFieldErrors` into the signed server-backed session (`lh_session`) and return `303 See Other` (or bare HTML fragments on HTMX requests), so Vue 3 forms and Hamlet forms display identical per-field errors.
- **3-state `Patch` updates**: Vue 3 uses the generated `patch.ts` helper and `usePatchForm.ts` composable (`Keep | Clear | Set`), while Hamlet forms pair hidden `_initial_*` baseline inputs with explicit `clear_*` checkboxes decoded by `decodeHtmlPatchText` and `decodeHtmlPatchDay`.
- **Signed-session CSRF (`419`)**: Inertia echoes `XSRF-TOKEN` via `X-XSRF-TOKEN`; Hamlet and multipart upload forms submit `_token` as the first form field, validated in constant time by `verifyBrowserCsrfMiddleware` without buffering multi-megabyte uploads.
- **Attachments and auth**: Both Vue (`AttachmentPanel.vue`, `pages/Auth/*.vue`) and Hamlet (`partials/attachments.hamlet`, `views/auth/*.hamlet`) hit the same upload policy, download authorization, and session rotation logic.

## Frontend-agnostic `laravel-hs-inertia`

`packages/laravel-hs-inertia` implements the Inertia v3 server protocol (`InertiaGet`, `Page`, `PageRegistry`, `InertiaRuntime`, `X-Inertia`, `409 Conflict` asset version reloads, partial reloads, and `BrowserPost`/`Put`/`Patch`/`Delete` CSRF combinators) with **zero dependency on Vue, React, or Node.js**. Any team adopting a different Inertia client adapter (such as React or Svelte) reuses `laravel-hs-inertia` and generated `types.ts` / `routes.ts` unchanged.

## Hamlet + `blaze-html` without Yesod

Server-rendered HTML pages, the Inertia v3 root shell (`inertia-root.hamlet`), and transactional HTML + plain-text emails (`resources/mail/*.{hamlet,txt}`) use Shakespeare's Hamlet and `blaze-html` directly without adopting the Yesod web framework:

- Compile-time type-checked templates reject typos and missing fields before code runs.
- Every `#{...}` interpolation escapes HTML automatically, preventing script injection and attribute breakouts.
- Typed route interpolation renders Servant `webLinks` directly so broken URLs fail compilation.
- Pure view-model modules (`starter/app/Views/*.hs`) never import `Models.*`, `Database.Persist`, or `Laravel.Data.Tx`.

## Dual GHCi + Vite 6 supervision in `laravel-hs dev`

Running `laravel-hs dev --port 3000 --vite-url http://127.0.0.1:5173` manages both toolchains from one terminal:

- **Outer HTTP gate**: Keeps `http://127.0.0.1:3000` bound continuously across GHCi `:reload` cycles and attaches `X-Laravel-Hs-Reload` headers plus `/__dev/reload-status` diagnostics (`pause` or `serve-stale` on compile errors).
- **Vite 6 HMR child**: Starts alongside GHCi when `package.json` is present (disable with `--no-vite` for backend-only or Hamlet work) and shuts down cleanly in the same process group on `SIGINT` or `SIGTERM`.
- **Production static assets**: `npm run build` outputs a Vite `manifest.json` and fingerprinted assets served safely by `viteStaticAssetsMount` under `/build/assets/` with immutable cache headers.

## Deep-dive guides

- [Frontend, Inertia, and views](/guide/frontend-and-views) documents the Inertia v3 protocol, Vite manifest loading, and Hamlet + HTMX patterns.
- [Reloads and module boundaries](/concepts/reload-and-module-boundaries) explains `Foreign.Store`, `CompatibleSwap`, and `DrainedRebuild`.
- [CLI and dev workflow](/guide/cli-and-dev-workflow) covers all `laravel-hs dev` flags and reload policies.
