## 2027-01-01

- Recorded that the credentials of affected accounts are unsafe, and that access stays blocked until the owner is proven, in [oauth-sign-in-identity.md](oauth-sign-in-identity.md).
- Recorded the `v0.4.0.0` source prerelease in [index.md](index.md) and [source-toolchain.md](source-toolchain.md).
- Recorded that a sign-in log does not prove who owns a shared row, and that the sessions of shared accounts must end, in [oauth-sign-in-identity.md](oauth-sign-in-identity.md).
- Recorded the writer and conversion rules for raw TOTP secrets in [totp-enrolments.md](totp-enrolments.md).
- Recorded the cutover and rollback rules for trimmed subject IDs in [oauth-sign-in-identity.md](oauth-sign-in-identity.md).
- Recorded what proves the owner of a row when two providers used one name in [oauth-sign-in-identity.md](oauth-sign-in-identity.md).
- Recorded which keys count towards the limit of four, and that each is checked once, in [oauth-id-token-algorithms.md](oauth-id-token-algorithms.md).
- Recorded that up to four keys with the same key ID are tried, in [oauth-id-token-algorithms.md](oauth-id-token-algorithms.md).
- Recorded that subject IDs are used exactly, in [oauth-sign-in-identity.md](oauth-sign-in-identity.md).
- Recorded the trusted audiences of a provider in [oauth-sign-in-identity.md](oauth-sign-in-identity.md).
- Recorded that provider names must be different, and where this is checked, in [oauth-sign-in-identity.md](oauth-sign-in-identity.md).
- Recorded the opt-in ML-DSA algorithms, the limits that the documentation must state, the `AKP` key rules, and the review date in [oauth-id-token-algorithms.md](oauth-id-token-algorithms.md).
- Recorded the stored form of a TOTP enrolment, the meaning of a secret without settings, and the replay rule in [totp-enrolments.md](totp-enrolments.md).
- Recorded the opt-in `PS256` algorithm, its parameters, and the rule of one algorithm for each usable RSA key and its limits in [oauth-id-token-algorithms.md](oauth-id-token-algorithms.md).
- Recorded that the key cache reads its clocks inside a change, the budget of two key requests, that the age limit applies to late responses, and the idle task of a replaced runtime in [oauth-id-token-algorithms.md](oauth-id-token-algorithms.md).
- Recorded the single-step rule of the key request state, who closes a key cache, the RSA size limit, and the two accepted timing exceptions in [oauth-id-token-algorithms.md](oauth-id-token-algorithms.md).
- Recorded the shared key request, its time limit, the two-clock age rule, and the key checks in [oauth-id-token-algorithms.md](oauth-id-token-algorithms.md).

## 2026-12-31

- Recorded the duplicate member rule, the refresh limit, and the unusable key errors in [oauth-id-token-algorithms.md](oauth-id-token-algorithms.md).
- Recorded the per-provider algorithm policy, the skipped keys, and the `crit` rule in [oauth-id-token-algorithms.md](oauth-id-token-algorithms.md).
- Recorded the crypton 2.3.6 pin, its lower bound, and the stored-value tests in [source-toolchain.md](source-toolchain.md).
- Recorded the accepted ID token algorithms, the key matching rules, and their tests in [oauth-id-token-algorithms.md](oauth-id-token-algorithms.md).

## 2026-12-27

- Recorded the eight Hackage packages and verified registry install alongside the GitHub release in [index.md](index.md).
- Recorded the `v0.3.0.2` source prerequisites and corresponding GitHub release archives in [source-toolchain.md](source-toolchain.md) and [index.md](index.md).

## 2026-12-15

- Updated [HTTP request handling](http-request-handling.md) to document authenticated unannotated response `Cache-Control: no-store, private` enforcement, static streaming `IOException`/early-EOF propagation, and revoked-session filtering across in-memory, PostgreSQL, and SQLite session stores.

## 2026-12-13

- Updated [index.md](index.md) after `v0.3.0.1` public tagging and `haskavel-cli-0.3.0.1` Hackage publication so the primary onboarding path uses `cabal install -w ghc-9.10.3 haskavel-cli-0.3.0.1` and default tag-based `haskavel new` across the eight published `0.3.0.1` Hackage packages.
- Recorded the seven published `0.3.0.1` Hackage library packages, pre-tag `haskavel 0.3.0.1` `--framework-path` CLI workflow, and S3 source-pin versus SMTP overlay distribution boundaries in [index.md](index.md).

## 2026-12-11

- Recorded the request cancellation and locale exclusion contracts in [HTTP request handling](http-request-handling.md).
