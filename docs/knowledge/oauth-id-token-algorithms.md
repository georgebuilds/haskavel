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

Each provider has an `IdTokenPolicy`, a non-empty allowlist that is also checked before the keys are fetched. `defaultIdTokenPolicy` holds the three algorithms above. `OAUTH_GOOGLE_ID_TOKEN_ALGORITHMS` and `OAUTH_OIDC_ID_TOKEN_ALGORITHMS` replace it, and a blank value, an unknown name, an empty entry, or a repeated name stops startup when that provider has a client ID and OAuth is not disabled. A new algorithm must not join the default without a changelog decision. `IdTokenAlgorithm` is exported without its constructors, so that adding one is not a breaking change. `Haskavel.OAuth.IdTokenAlgorithm` holds the constructors and is not exposed.

A key is used only when its `kid`, key type, curve, and its `alg` and `use` (when present) agree with the token header. A mismatch counts as an unknown key and causes a JWKS refresh, at most once every 10 seconds for each `jwks_uri`. A key is skipped when the key set is decoded if it has a wrongly typed field, duplicate members, a `null` in `kid`, `alg`, `use`, or `key_ops`, a `key_ops` that does not allow verification, or values that could not verify an ID token. It must not be read as a key with that field absent, because an absent `use` or `alg` is accepted. Any `crit` header is refused, because Haskavel does not implement a critical extension. RSA keys need at least 2048 bits and can have at most 16384, a limit that is checked before the number is converted. On 2027-01-01 some of Yahoo's published `RS256` keys were 1024-bit, so tokens signed by those are refused. ECDSA signatures must use the fixed-length `r || s` form of RFC 7518 section 3.4, so DER signatures are refused.

Aeson keeps one of two members with the same name. Provider bytes therefore go through the unexposed `Haskavel.OAuth.StrictJson`, which refuses duplicates in the token header, the claims, each key, and the top level of the key set. Duplicates inside other key set members are not checked, because nothing reads them. Do not decode them with `eitherDecode`. `Haskavel.OAuth.KeySet`, also unexposed, remembers why a key was skipped. A set without any usable key, and a token that names a skipped key, must produce an error that says so and not an unknown key error.

`Haskavel.OAuth.KeySet` allows one key request at a time for each `jwks_uri`, and every callback that needs it gets its result, including a failure. This covers cold, expired, and refreshed sets. The request has its own thread, a 10-second limit that includes the response body, and a number that stops an older response from replacing newer keys. A DNS lookup cannot be interrupted, so a slow one can exceed the limit.

Every change of the cache goes through `changeState`, which masks exceptions. A change must not run an action from a caller, such as the clock, because that action could hold up every URL and the close call. The clock is therefore read before the change, and read again if the keys changed in between. A request is in the state exactly while its result is missing: one step starts its thread and adds it, and one step removes it and writes its result. Keep that rule, because a request that is added or removed in two steps can lose its callers when a sign-in is cancelled. `closeJwksCache` removes and answers all requests in one step. It then stops their threads independently and waits for them for at most one second. `defaultOAuthRuntime` calls it after the drain attempt of Haskavel's server, also when the drain times out, and a custom runtime must call it itself. `KeySetSpec` tests these rules, also with random interleavings.

The time between two moments is the larger of the elapsed time and the system clock time. Linux stops the elapsed time during suspend, and a system clock can be set back, so neither clock is enough alone. A suspend together with a clock that is set back by a similar time is an accepted exception. The cache reads both clocks when it checks an age or starts a request, because a time from before the token request can be too old. The five-minute limit applies to every set that the cache gives, including a newer set from another callback and a late response. A late response causes one more request and then an error. `defaultOAuthRuntime` keeps one idle task until the server shuts down, so an application that replaces its runtime often collects idle tasks. This is a known limit. The HTTPS check runs before the cache is read.

`OAuthProviderGitHub` does not verify ID tokens. A configuration of that kind with OIDC fields or the `openid` scope is refused, and so are OIDC variables with the `OAUTH_GITHUB_` prefix, so that it cannot skip verification silently.

`Haskavel.OAuth.JwsEcdsa` holds the ECDSA check. The library does not expose it. The test suite compiles it directly, because the messages in the published Wycheproof vectors are not JWTs. The vectors are in `packages/haskavel-oauth/test/fixtures/es384_wycheproof.json`.

`scripts/verify-oauth-es384.cjs` signs in to the starter through Chromium against a provider on another site. Tests that only inspect headers do not show how a browser treats the session cookie across that redirect. The provider signs with Node's crypto module, so the check also covers interoperability. The Google slot of the same application has an allowlist without `ES384` and must refuse a token that the OIDC slot accepts.

ES384 lets providers leave P-256, whose approval for new signatures ends after 2027 in the [NIST transition timelines](https://csrc.nist.gov/projects/crypto-transitions/timelines). It is an interim step, because NIST deprecates P-384 after 2028.
