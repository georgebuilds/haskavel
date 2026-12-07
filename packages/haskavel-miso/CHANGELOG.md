# Revision history for haskavel-miso

## 0.2.0.0 -- 2026-12-06

* Initial opt-in client-only MIT package (`arch(wasm32)` guarded, built strictly under `cabal.project.wasm`) providing browser-side hydration (`Haskavel.Miso.Hydrate`), CSRF-aware typed JSON requests (`Haskavel.Miso.Client`), and 3-state `Patch` form state helpers (`Haskavel.Miso.Patch`) over `haskavel-contract`.
* Excluded from native default/drivers plans and Hackage native release verification so zero WASM or Miso dependencies enter native server builds.
