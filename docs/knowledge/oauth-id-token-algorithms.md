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

Each provider has an `IdTokenPolicy`, a non-empty allowlist that is also checked before the keys are fetched. `defaultIdTokenPolicy` holds the three algorithms above. `OAUTH_GOOGLE_ID_TOKEN_ALGORITHMS` and `OAUTH_OIDC_ID_TOKEN_ALGORITHMS` replace it, and an unknown name or an empty entry stops startup. A new algorithm must not join the default without a changelog decision. `IdTokenAlgorithm` is exported without its constructors, so that adding one is not a breaking change. `Haskavel.OAuth.IdTokenAlgorithm` holds the constructors and is not exposed.

A key is used only when its `kid`, key type, curve, and its `alg` and `use` (when present) agree with the token header. A mismatch counts as an unknown key and causes a JWKS refresh, at most once every 10 seconds for each `jwks_uri`. Concurrent callbacks share one refresh. It counts from its start and runs in its own thread, so a cancelled sign-in neither frees the limit nor loses the result. Cache age and refresh spacing use the monotonic clock. Only the claims use the system time. A key with a wrongly typed field, duplicate members, or a `key_ops` that does not allow verification is skipped when the key set is decoded. It must not be read as a key with that field absent, because an absent `use` or `alg` is accepted. Any `crit` header is refused, because Haskavel does not implement a critical extension. RSA keys need at least 2048 bits. On 2027-01-01 some of Yahoo's published `RS256` keys were 1024-bit, so tokens signed by those are refused. ECDSA signatures must use the fixed-length `r || s` form of RFC 7518 section 3.4, so DER signatures are refused.

Aeson keeps one of two members with the same name. Provider bytes therefore go through the unexposed `Haskavel.OAuth.StrictJson`, which refuses duplicates in the token header, the claims, and the key set. Do not decode them with `eitherDecode`. `Haskavel.OAuth.KeySet`, also unexposed, remembers why a key was skipped. A set without any usable key, and a token that names a skipped key, must produce an error that says so and not an unknown key error.

`OAuthProviderGitHub` does not verify ID tokens. A configuration of that kind with OIDC fields is refused, so that it cannot skip verification silently.

`Haskavel.OAuth.JwsEcdsa` holds the ECDSA check. The library does not expose it. The test suite compiles it directly, because the messages in the published Wycheproof vectors are not JWTs. The vectors are in `packages/haskavel-oauth/test/fixtures/es384_wycheproof.json`.

`scripts/verify-oauth-es384.cjs` signs in to the starter through Chromium against a provider on another site. Tests that only inspect headers do not show how a browser treats the session cookie across that redirect. The provider signs with Node's crypto module, so the check also covers interoperability. The Google slot of the same application has an allowlist without `ES384` and must refuse a token that the OIDC slot accepts.

ES384 lets providers leave P-256, whose approval for new signatures ends after 2027 in the [NIST transition timelines](https://csrc.nist.gov/projects/crypto-transitions/timelines). It is an interim step, because NIST deprecates P-384 after 2028.
