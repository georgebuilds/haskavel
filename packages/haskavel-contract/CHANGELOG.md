# Revision history for haskavel-contract

## 0.4.0.0 -- YYYY-MM-DD

- Align with the 0.4 series. The public API does not change.

## 0.3.0.2 -- 2026-12-27

- Align with the Haskavel patch release and verify the package on GHC 9.12.5.

## 0.3.0.1 -- 2026-12-12

* Aligned the package version with Haskavel 0.3.0.1.

## 0.3.0.0 -- 2026-12-11

* Aligned with the Haskavel `0.3.0.0` release.

## 0.2.1.0 -- 2026-12-07

* Preserved sub-second precision when encoding `UTCTime` values in `rfc3339UtcContract` (`%Y-%m-%dT%H:%M:%S%QZ`).
* Tightened `validEmail` to reject `<`, `>`, and invalid RFC 5321 local-part characters so validated emails match `Haskavel.Mail.mkMailAddress`.

## 0.2.0.0 -- 2026-12-06

* Extracted pure zero-C MIT contract and validation package (`Haskavel.Contract` and `Haskavel.Contract.Validation`) for sharing `ViaContract` DTOs, 3-state `Patch`, `FieldErrors` validation, and `escapeJsonForScriptTag` across native GHC servers and WebAssembly frontends.
* Re-exported seamlessly by `haskavel-core` (`reexported-modules: Haskavel.Contract`) while keeping `Secret`, `DatabaseUrl`, and `ObjectKey` `HasContract` instances orphan-free in their home modules.
* See the repository root changelog for the full cross-package release summary: https://github.com/georgebuilds/haskavel/blob/main/CHANGELOG.md
