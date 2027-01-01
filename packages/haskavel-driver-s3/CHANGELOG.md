# Revision history for haskavel-driver-s3

## 0.4.0.0 -- YYYY-MM-DD

- Raise the `crypton` lower bound to `2.3.6`. The public API does not change.

## 0.3.0.2 -- 2026-12-27

- Align with the Haskavel patch release and verify the package on GHC 9.12.5.

## 0.3.0.1 -- 2026-12-12

* Aligned the package version with Haskavel 0.3.0.1.

## 0.3.0.0 -- 2026-12-11

* Aligned with the Haskavel `0.3.0.0` release.

## 0.2.1.0 -- 2026-12-07

* Rethrew `BodyTooLargeException` during streaming S3 uploads so callers receive HTTP 413 instead of a generic storage failure.
* Updated `s3DriverVersion` to `haskavel-driver-s3/0.2.1.0` on the `0.2.1.0` lockstep release train.

## 0.2.0.0 -- 2026-12-06

* Aligned with the `0.2.0.0` lockstep release train and updated `s3DriverVersion` to `haskavel-driver-s3/0.2.0.0`.

## 0.1.0.0 -- 2026-12-06

* Initial public-beta release of `haskavel-driver-s3` (1 exposed module: `Haskavel.Driver.S3`).
* Provides an opt-in streaming S3 and MinIO `Storage` driver over `minio-hs`, isolated strictly in `cabal.project.drivers`, with bounded SHA-256 hashing, incomplete multipart upload cleanup, TLS/prefix guards, conditional `s3Extension`, and `storage:s3-status` / `storage:s3-check` CLI commands.
* See the repository root changelog for the full cross-package release summary: https://github.com/georgebuilds/haskavel/blob/main/CHANGELOG.md
