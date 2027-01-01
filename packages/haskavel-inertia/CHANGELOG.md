# Revision history for haskavel-inertia

## 0.4.0.0 -- YYYY-MM-DD

- Align with the 0.4 series. The public API does not change.

## 0.3.0.2 -- 2026-12-27

- Align with the Haskavel patch release and verify the package on GHC 9.12.5.

## 0.3.0.1 -- 2026-12-12

* Aligned the package version with Haskavel 0.3.0.1.

## 0.3.0.0 -- 2026-12-11

* Added typed, escaped `HeadNode` and `RootShellContext` rendering for dynamic initial-HTML titles, meta/link entries, JSON-LD, document language, and body class without adding template-engine dependencies.
* Added optional `InertiaShellRuntime` Servant context defaults and `PageWith` pure, prop-derived, and effectful root-shell overrides while preserving the existing `InertiaRuntime` fields and Inertia XHR JSON envelopes.
* Updated the starter root Hamlet shell to render the resolved context and added unit and WAI coverage for defaults, override precedence, escaping, legacy fallback, and XHR/HEAD effect skipping.

## 0.2.1.0 -- 2026-12-07

* Restricted `BrowserGetRedirect` routes to `GET` requests so `HEAD` probes cannot consume one-shot redirect tokens.
* Checked asset version mismatches before session materialization on Inertia GET/HEAD routes and merged `baseObj` over `extraSharedProps` prior to partial-reload filtering.
* Added atomic half-open probe gating to `withSsrCircuitBreaker` in `Haskavel.Inertia.Ssr`.

## 0.2.0.0 -- 2026-12-06

* Reused `escapeJsonForScriptTag` from `haskavel-contract` while preserving its re-export from `Haskavel.Inertia.Protocol`.

* Aligned with the `0.2.0.0` lockstep release train; verified zero server protocol changes required to serve the new React 19 + `@inertiajs/react` starter.
* Added Inertia v3 lazy page support (`InertiaGetLazy`, `PageWith`, `withDeferredProp`, `withOnceProp`, `withMergeProp`, `withPrependProp`, `withDeepMergeProp`, `withMatchPropsOn`, `withLiveProp`, `withEncryptHistory`, `withClearHistory`), `PageMetadata` / `buildPageEnvelopeWith`, `X-Inertia-Reset` and `X-Inertia-Except-Once-Props` handling, `liveProps` metadata helpers, and conformance fixtures `IC-17` through `IC-21`.
* Added transport-free opt-in SSR module `Haskavel.Inertia.Ssr` (`SsrPage`, `SsrError`, `SsrRenderer`, 2 MiB `parseSsrPageBytes`, `isLoopbackSsrEndpoint`, `injectSsrIntoHtml`, `SsrCircuitBreaker`) and `ssrRender` on `InertiaRuntime` with zero new dependencies.

## 0.1.0.0 -- 2026-12-06

* Initial public-beta release of `haskavel-inertia` (2 exposed modules: `Haskavel.Inertia`, `Haskavel.Inertia.Protocol`).
* Provides a reusable, framework-agnostic Inertia v3 protocol adapter over Servant and WAI with compile-time `PageRegistry` checks, partial reloads, flash/validation error bags, and asset version conflict handling.
* See the repository root changelog for the full cross-package release summary: https://github.com/georgebuilds/haskavel/blob/main/CHANGELOG.md
