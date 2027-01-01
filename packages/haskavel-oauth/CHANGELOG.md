# Changelog for `haskavel-oauth`

## Unreleased

- Verify `ES384` OIDC ID tokens with P-384 keys. The token `alg`, key type, curve, and JWK `alg` must agree, and signatures must use the 96-byte `r || s` encoding. `RS256` and `ES256` are unchanged.
- **Breaking:** add `idTokenPolicy` to `OAuthProviderConfig`. Code that builds the record directly must set it, usually to `defaultIdTokenPolicy`:

  ```haskell
  OAuthProviderConfig
    { -- the existing fields do not change
      idTokenPolicy = defaultIdTokenPolicy
    }
  ```

- Add `Haskavel.OAuth.IdTokenPolicy`, a per-provider allowlist of ID token algorithms. `OAUTH_GOOGLE_ID_TOKEN_ALGORITHMS` and `OAUTH_OIDC_ID_TOKEN_ALGORITHMS` set it from the environment. The default accepts `RS256`, `ES256`, and `ES384`.
- Add `ps256`, which verifies `PS256` ID tokens with SHA-256 for the message and for MGF1, and a salt of 32 bytes. It is not in `defaultIdTokenPolicy`. Providers opt in with `allowOnly` or the environment variables.
- When a policy allows both `RS256` and `PS256`, use each RSA key that can verify for exactly one of them. An RSA key without an `alg`, or whose modulus the `JwkSet` contains for both algorithms, also under different key IDs, is not used, and a token that names it is refused with the reason. Every RSA entry in the `JwkSet` counts, and an entry that was skipped during decoding does not. `decodeJwkSet`, which the sign-in uses, skips every entry that could not verify an ID token. The `FromJSON` instance skips an entry whose `key_ops` does not allow `verify`, but it can keep another one that could not verify, for example with `"use": "enc"` and without `key_ops`. A `JwkSet` that is built by hand contains what the caller puts in it. The check covers one key set under one policy. A policy with one of the two algorithms does not change.
- Add `mlDsa44`, `mlDsa65`, and `mlDsa87`, which verify ID tokens as RFC 9964 defines, with the implementation in crypton. They are not in `defaultIdTokenPolicy`. Providers opt in with `allowOnly` or the environment variables. A key needs the type `AKP`, the same `alg`, and a `pub` of the exact length.
- **Breaking:** add `jwkPublicKey` to `Jwk`, for the member `pub` of an `AKP` key. Code that builds the record with all its fields must set it, usually to `Nothing`.
- Skip an `AKP` key that has the private member `priv`. Keep other valid ML-DSA keys when the key set is decoded, so a key set with only such keys decodes. Without the algorithm in the policy, an ML-DSA token is refused for its algorithm before any key is looked up. With it, a token that names a usable key for the same algorithm can sign in. `OAuthUnknownIdTokenKey` means that no usable key matches, for example when an `RS256` token has a `kid` that only an ML-DSA key has. A token that names a skipped key is refused with the reason instead.
- Changed error texts for ML-DSA:
  - An ML-DSA token that the policy does not allow is refused with `id_token algorithm is not allowed for this provider: <alg>`. Before, the text was `Unsupported id_token algorithm: <alg>`.
  - The startup error for an invalid allowlist now expects a `comma-separated list of RS256, PS256, ES256, ES384, ML-DSA-44, ML-DSA-65, ML-DSA-87`.
  - The reason for a skipped key with `priv` contains `the published key has the private member priv`.
- Keep a provider key that declares `PS256` when the key set is decoded, so a key set with only such keys decodes. Without `PS256` in the policy, a `PS256` token is refused for its algorithm before any key is looked up. A token with an allowed algorithm, for example `RS256`, that names a key for `PS256` is refused with `OAuthUnknownIdTokenKey`.
- **Changed:** refuse two configured providers with the same name. `parseOAuthConfig` reports `OAUTH_OIDC_PROVIDER_NAME` with the name. `defaultOAuthRuntime`, `oauthWaiMount`, and `oauthExtensionWithConfig` refuse an enabled configuration that code builds. Before, one provider replaced the other, or both used the same stored accounts.
- Add `oauthProvidersFromList`, which builds the provider map and refuses repeated names, and `checkOAuthProviders`, which checks a complete configuration. A provider that `Map.fromList` or `Map.insert` already replaced cannot be found.
- **Changed:** refuse an ID token whose `aud` has a value other than the client ID that is not in the provider's trusted audiences (OpenID Connect Core 1.0 section 3.1.3.7). The `azp` rules do not change: a token with several audiences needs an `azp` that is the client ID. The error names the setting, and does not contain the audience.
- **Breaking:** add `trustedAudiences` to `OAuthProviderConfig`. `OAUTH_GOOGLE_TRUSTED_AUDIENCES` and `OAUTH_OIDC_TRUSTED_AUDIENCES` set it. It is empty by default. A blank value, an empty entry, or a repeated entry stops the application at startup, when that provider is configured. So does `OAUTH_GITHUB_TRUSTED_AUDIENCES`, because GitHub sign-in does not verify an ID token.
- **Changed:** `oidcSubject` and `oiSubject` contain the exact `sub` of the ID token. Before, outer whitespace was removed. A `sub` that is empty or only whitespace is still refused, now with `The sub claim in id_token is empty or only whitespace`. There is no fallback to a trimmed ID. The callback logs `oauth.identity.subject_outer_whitespace` as a warning with the provider name, and without the ID.
- Try each usable key that matches the `kid`, key type, and algorithm of a token, in the order of the key set, and at most four. Before, only the first was tried. Skipped keys, RSA keys that the policy does not let Haskavel use, and keys with malformed values in a `JwkSet` that your code builds do not count. If none fits, the error says how many keys were tried, for example `id_token signature is invalid (tried 2 keys with this key ID)`, and why another key with the same ID is not usable. If only one key has that ID, the error text is the same as before. If the other keys with that ID are not usable, the text now names the reason for the first of them. A signature that does not fit does not cause a key request, as before.
- An RSA key with a short modulus is reported as `RSA modulus must have at least 2048 bits` for both RSA algorithms.
- Refuse a blank allowlist variable, an unknown name, an empty entry, and a repeated name at startup, when that provider is configured.
- Skip a provider key that cannot be used instead of refusing the whole key set: one with a wrongly typed field, duplicate members, a `null` in `kid`, `alg`, `use`, or `key_ops`, a `key_ops` that does not allow verification, another use, type, curve, or algorithm, or public key values that are not valid. An RSA modulus of more than 16384 bits is not valid. A token that names a skipped key is refused with the reason.
- Report a key set without any usable key as an `Invalid JWKS` error with the reasons.
- Add `decodeJwkSet`, which applies these rules to the bytes of a key set and refuses duplicate top-level members. The `FromJSON` instance of `JwkSet` checks only the shape and the `key_ops` of each entry. It now skips entries that fail these checks, so its result can be empty.
- Refuse an ID token with any `crit` header. Earlier versions accepted an empty list and `null`, which RFC 7515 does not allow.
- Refuse an ID token whose header or claims contain the same JSON member twice.
- Check the token header and the provider's policy before the keys are fetched.
- Limit each HTTP request to a provider to 10 seconds, including the response body. Earlier versions limited only the time to the response headers. A DNS lookup cannot be interrupted, so a slow one can take longer.
- Share one key request, and its failure, between callbacks that need keys at the same time. An older response does not replace newer keys.
- Limit the refresh that an unknown or skipped key ID causes to one every 10 seconds for each `jwks_uri`. A cancelled sign-in still counts.
- Expire cached keys and the refresh limit when either the elapsed time or the system clock says so. Both clocks are read when the age is checked, and not before the token request. A suspend together with a system clock that was set back by a similar time can hide the age from both. The limit also applies to a key response that arrives late: the sign-in asks once more, and fails only if the second response is also too old. One sign-in uses at most two key requests. `lookupJwksCache` follows the same rule, so a call with a fixed time can now return `Nothing`. Add `newJwksCacheWithClock`, which takes a `Clock`, for runtimes that you build yourself and for tests. The clock must return promptly and must not wait for anything.
- Ignore whitespace around the URL in `lookupJwksCache` and `storeJwksCache`, as sign-in does.
- Add `closeJwksCache`, which answers waiting sign-ins with an error and ends running key requests. `defaultOAuthRuntime` closes its cache after the drain attempt of Haskavel's server, also when the drain times out. A custom runtime must close its own cache.
- Check the HTTPS requirement of a provider before its keys are read from the cache.
- Refuse an `OAuthProviderGitHub` configuration that sets `jwksUri`, `expectedIssuer`, an `idTokenPolicy` other than `defaultIdTokenPolicy`, or the `openid` scope. Refuse `OAUTH_GITHUB_ISSUER`, `OAUTH_GITHUB_JWKS_URL`, and `OAUTH_GITHUB_ID_TOKEN_ALGORITHMS` at startup when GitHub sign-in is configured. Earlier versions ignored them.
- Raise the `crypton` lower bound to `2.3.6`. PKCE verifiers stored with 2.3.3 still decrypt.

## 0.3.0.2 -- 2026-12-27

- Align with the Haskavel patch release and verify the package on GHC 9.12.5.

## 0.3.0.1 -- 2026-12-12

- Require at least 2048 significant modulus bits, an odd modulus, an odd public exponent in `[3, n - 1]`, canonical `Base64urlUInt` RSA integers, and 32-octet P-256 coordinates when verifying JWKS-signed ID tokens.
- Raise the declared `crypton` lower bound to `2.1.9` to match `Crypto.PubKey.RSA.PKCS15.verifyDigest`.
- Require the issued-at claim on provider-signed ID tokens.
- Bundled the reference SQL migrations used by the PostgreSQL and SQLite integration tests in the source archive.

## 0.3.0.0 -- 2026-12-11

- Verify OIDC ID token signatures against the provider's JWKS before trusting claims. Supports `RS256` and `ES256`, rejects `alg: none` and unsupported algorithms, caches keys for five minutes, and refreshes once on an unknown `kid`.
- Added `Haskavel.OAuth.Jwks` for RFC 7517 JWK/JWKS parsing and the bounded process-local cache. Generic OIDC configuration now requires `OAUTH_OIDC_JWKS_URL`; Google defaults to `https://www.googleapis.com/oauth2/v3/certs` with an `OAUTH_GOOGLE_JWKS_URL` override.

## 0.2.1.0 - 2026-12-07

- Enforced `OAUTH_ENABLED=false` kill switch, aligned `APP_URL` fallback parity, and failed fast on invalid `buildStarterOAuthMounts` configuration.
- Updated `oauthDriverVersion` and OAuth provider `User-Agent` headers to `haskavel-oauth/0.2.1.0`.

## 0.2.0.0 - 2026-12-06

- Initial MIT release of Haskavel's optional PKCE OAuth2 and OIDC social login package isolated in `cabal.project.drivers` (`+with-oauth`).
- Single-use DB-backed `oauth_login_attempt` storage with AES-256-GCM encrypted PKCE S256 verifiers and session-hash binding (`0011_create_oauth_identities.sql`).
- Pre-registration account-hijack defence, GitHub `/user/emails` verification, OIDC Core Section 3.1.3.7 TLS-channel ID token validation (zero `jose`/`lens` dependencies), CSRF-protected link/unlink flows with last-login-method lockout protection, and `mountSubApp` `routes.ts` parity.
