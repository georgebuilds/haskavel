---
type: "concept"
title: "OAuth ID token algorithms"
tags: ["jwks", "oauth", "oidc", "security"]
generated:
  by: "workflow:signin-algorithms"
  at: "2026-12-31T00:00:00Z"
---

# OAuth ID token algorithms

`Haskavel.OAuth.Provider` verifies `RS256`, `ES256`, and `ES384` ID tokens. The identity provider chooses the algorithm. `none`, the `HS*` family, and every other name are refused before a key is selected.

A key is used only when its `kid`, key type, curve, and its `alg` and `use` (when present) agree with the token header. A mismatch counts as an unknown key and causes one JWKS refresh. RSA keys need at least 2048 bits. ECDSA signatures must use the fixed-length `r || s` form of RFC 7518 section 3.4, so DER signatures are refused.

`Haskavel.OAuth.JwsEcdsa` holds the ECDSA check. The library does not expose it. The test suite compiles it directly, because the messages in the published Wycheproof vectors are not JWTs. The vectors are in `packages/haskavel-oauth/test/fixtures/es384_wycheproof.json`.

`scripts/verify-oauth-es384.cjs` signs in to the starter through Chromium against a provider on another site. Tests that only inspect headers do not show how a browser treats the session cookie across that redirect. The provider signs with Node's crypto module, so the check also covers interoperability.

ES384 lets providers leave P-256, whose approval for new signatures ends after 2027 in the [NIST transition timelines](https://csrc.nist.gov/projects/crypto-transitions/timelines). It is an interim step, because NIST deprecates P-384 after 2028.
