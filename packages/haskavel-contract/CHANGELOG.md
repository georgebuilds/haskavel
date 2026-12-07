# Revision history for haskavel-contract

## 0.2.0.0 -- 2026-12-06

* Extracted pure zero-C MIT contract and validation package (`Haskavel.Contract` and `Haskavel.Contract.Validation`) for sharing `ViaContract` DTOs, 3-state `Patch`, `FieldErrors` validation, and `escapeJsonForScriptTag` across native GHC servers and WebAssembly frontends.
* Re-exported seamlessly by `haskavel-core` (`reexported-modules: Haskavel.Contract`) while keeping `Secret`, `DatabaseUrl`, and `ObjectKey` `HasContract` instances orphan-free in their home modules.
* See the repository root changelog for the full cross-package release summary: https://github.com/georgebuilds/haskavel/blob/main/CHANGELOG.md
