# Revision history for haskavel-miso

## 0.4.0.0 -- YYYY-MM-DD

- Align with the 0.4 series. The public API does not change.

## 0.3.0.2 -- 2026-12-27

- Align with the patch release and keep the separate Miso 1.15 WebAssembly build plan.

## 0.3.0.1 -- 2026-12-12

- Support the verified Miso 1.15 series and propagate asynchronous fetch cancellation.

* Recorded the tested wasm32-wasi GHC 9.12.4.20261206 compiler in the package metadata.

## 0.3.0.0 -- 2026-12-11

* Aligned with the Haskavel `0.3.0.0` release.

## 0.2.1.0 -- 2026-12-07

* Classified `Response.text()` rejections as transport errors, released promise callbacks on synchronous `then` exceptions, and guarded `onFulfill`/`onReject` exceptions in `Haskavel.Miso.Client`.
* Aligned with the `0.2.1.0` lockstep release train.

## 0.2.0.0 -- 2026-12-06

* Initial opt-in client-only MIT package (`arch(wasm32)` guarded, built strictly under `cabal.project.wasm`) providing browser-side hydration (`Haskavel.Miso.Hydrate`), CSRF-aware typed JSON requests (`Haskavel.Miso.Client`), and 3-state `Patch` form state helpers (`Haskavel.Miso.Patch`) over `haskavel-contract`.
* Excluded from native default/drivers plans and Hackage native release verification so zero WASM or Miso dependencies enter native server builds.
