# Changelog for `haskavel-oauth`

## 0.4.0.0 -- YYYY-MM-DD

Read the [upgrade steps](https://georgebuilds.github.io/haskavel/guide/upgrading.html#upgrading-from-0-3-x-to-0-4-0-0) before you change the version.

### Actions for an upgrade

- Use a different name for each provider. `parseOAuthConfig` reports `OAUTH_OIDC_PROVIDER_NAME` with the repeated name. `defaultOAuthRuntime`, `oauthWaiMount`, and `oauthExtensionWithConfig` refuse an enabled configuration that code builds. Before, one provider replaced the other, or both used the same stored accounts.
- List the audiences that you trust. An ID token is refused if its `aud` has a value other than the client ID that is not in the provider's trusted audiences (OpenID Connect Core 1.0 section 3.1.3.7). The `azp` rules do not change: a token with several audiences needs an `azp` that is the client ID. The error names the setting, and does not contain the audience.
- Correct accounts that 0.3.x stored with a trimmed subject ID. `oidcSubject` and `oiSubject` now contain the exact `sub` of the ID token, without a fallback to a trimmed one. A `sub` that is empty or only whitespace is still refused, now with `The sub claim in id_token is empty or only whitespace`. For outer whitespace, the callback logs the warning `oauth.identity.subject_outer_whitespace` with the provider name, and without the ID.
- Remove OIDC settings from GitHub sign-in. An `OAuthProviderGitHub` configuration is refused if it sets `jwksUri`, `expectedIssuer`, an `idTokenPolicy` other than `defaultIdTokenPolicy`, `trustedAudiences`, or the `openid` scope. `OAUTH_GITHUB_ISSUER`, `OAUTH_GITHUB_JWKS_URL`, `OAUTH_GITHUB_ID_TOKEN_ALGORITHMS`, and `OAUTH_GITHUB_TRUSTED_AUDIENCES` stop the application at startup when GitHub sign-in is configured. Earlier versions ignored them.
- Close the key cache of a custom runtime with the new `closeJwksCache`. It answers waiting sign-ins with an error and ends running key requests. `defaultOAuthRuntime` closes its cache after the drain attempt of Haskavel's server, also when the drain times out.

### Breaking changes

- Add `idTokenPolicy` and `trustedAudiences` to `OAuthProviderConfig`. Code that builds the record directly must set them:

  ```haskell
  OAuthProviderConfig
    { -- the existing fields do not change
      idTokenPolicy = defaultIdTokenPolicy
    , trustedAudiences = []
    }
  ```

- Add `jwkPublicKey` to `Jwk`, for the member `pub` of an `AKP` key. Code that builds the record with all its fields must set it, usually to `Nothing`.
- The `FromJSON` instance of `JwkSet` skips entries that fail the checks for shape and `key_ops`, so its result can be empty. Use `decodeJwkSet` for the bytes of a key set.
- `lookupJwksCache` also measures elapsed time, so a call with a fixed time can now return `Nothing`. `exchangeAuthorizationCode` reads the clock of the cache for the age of the keys, and not its time argument.

### Algorithms

- Verify `ES384` ID tokens with P-384 keys. The token `alg`, key type, curve, and JWK `alg` must agree, and signatures must use the 96-byte `r || s` encoding. `RS256` and `ES256` are unchanged.
- Add `Haskavel.OAuth.IdTokenPolicy`, a per-provider allowlist of ID token algorithms. The default accepts `RS256`, `ES256`, and `ES384`.
- Add `ps256`, which verifies `PS256` ID tokens with SHA-256 for the message and for MGF1, and a salt of 32 bytes. It is not in the default policy.
- When a policy allows both `RS256` and `PS256`, use each RSA key that can verify for exactly one of them. An RSA key is not used if it does not have an `alg`, or if the `JwkSet` contains its modulus for both algorithms, also under different key IDs. A token that names such a key is refused with the reason. Every RSA entry in the `JwkSet` counts. An entry that was skipped during decoding does not. `decodeJwkSet`, which the sign-in uses, skips every entry that could not verify an ID token. The `FromJSON` instance can keep one, for example with `"use": "enc"` and without `key_ops`. A `JwkSet` that is built by hand contains what the caller puts in it. The check covers one key set under one policy. A policy with one of the two algorithms does not change.
- Add `mlDsa44`, `mlDsa65`, and `mlDsa87`, which verify ID tokens as RFC 9964 defines, with the implementation in crypton. They are not in the default policy. A key needs the type `AKP`, the same `alg`, a `pub` of the exact length, and no private member `priv`.

### Settings

- `OAUTH_GOOGLE_ID_TOKEN_ALGORITHMS` and `OAUTH_OIDC_ID_TOKEN_ALGORITHMS` set the allowlist. Code can use `allowOnly`.
- `OAUTH_GOOGLE_TRUSTED_AUDIENCES` and `OAUTH_OIDC_TRUSTED_AUDIENCES` set the trusted audiences. The list is empty by default.
- When the provider is configured, a blank value, an empty entry, or a repeated entry in these settings stops the application at startup. So does an unknown algorithm name.
- Add `oauthProvidersFromList`, which builds the provider map and refuses repeated names, and `checkOAuthProviders`, which checks a complete configuration. A provider that `Map.fromList` or `Map.insert` already replaced cannot be found.

### Keys

- Skip a provider key that cannot be used instead of refusing the whole key set. This covers a wrongly typed field, duplicate members, a `null` in `kid`, `alg`, `use`, or `key_ops`, a `key_ops` that does not allow verification, another use, type, curve, or algorithm, and public key values that are not valid. An RSA modulus of more than 16384 bits is not valid. A token that names a skipped key is refused with the reason.
- Report a key set without any usable key as an `Invalid JWKS` error with the reasons.
- Add `decodeJwkSet`, which applies these rules to the bytes of a key set and refuses duplicate top-level members.
- Keep valid `PS256` and ML-DSA keys when a key set is decoded, so a key set with only such keys decodes. Without the algorithm in the policy, a token that uses it is refused before any key is looked up. A token with an allowed algorithm that names only a key for another algorithm is refused with `OAuthUnknownIdTokenKey`.
- Try each usable key that matches the `kid`, key type, and algorithm of a token, in the order of the key set, and at most four. Before, only the first was tried. Skipped keys, RSA keys that the policy does not let Haskavel use, and keys with malformed values in a `JwkSet` that your code builds do not count. A signature that does not fit does not cause a key request, as before.

### Tokens

- Refuse an ID token with any `crit` header. Earlier versions accepted an empty list and `null`, which RFC 7515 does not allow.
- Refuse an ID token whose header or claims contain the same JSON member twice.
- Check the token header and the provider's policy before the keys are fetched.

### Key requests and the cache

- Limit each HTTP request to a provider to 10 seconds, including the response body. Earlier versions limited only the time to the response headers. A DNS lookup cannot be interrupted, so a slow one can take longer.
- Share one key request, and its failure, between callbacks that need keys at the same time. An older response does not replace newer keys.
- Limit the refresh that an unknown or skipped key ID causes to one every 10 seconds for each `jwks_uri`. A cancelled sign-in still counts.
- Expire cached keys and the refresh limit when either the elapsed time or the system clock says so. Both clocks are read when the age is checked, and not before the token request. A suspend together with a system clock that was set back by a similar time can hide the age from both.
- Apply the age limit to a key response that arrives late too. The sign-in asks once more, and fails only if the second response is also too old. One sign-in uses at most two key requests.
- Add `newJwksCacheWithClock`, which takes a `Clock`, for runtimes that you build yourself and for tests. The clock must return promptly and must not wait for anything.
- Ignore whitespace around the URL in `lookupJwksCache` and `storeJwksCache`, as sign-in does.
- Check the HTTPS requirement of a provider before its keys are read from the cache.

### Changed error texts

- If several keys have the key ID of a token and none fits, the text says how many were tried, for example `id_token signature is invalid (tried 2 keys with this key ID)`, and why another key with the same ID is not usable. If only one key has that ID, the text is the same as before. If the other keys with that ID are not usable, the text names the reason for the first of them.
- An RSA key with a short modulus is reported as `RSA modulus must have at least 2048 bits` for both RSA algorithms.
- A token with an algorithm that Haskavel knows and the policy does not allow is refused with `id_token algorithm is not allowed for this provider: <alg>`. For the algorithms that are new in this release, the text was `Unsupported id_token algorithm: <alg>` before. `RS256` and `ES256` could not be refused in this way before.
- The startup error for an invalid allowlist expects a `comma-separated list of RS256, PS256, ES256, ES384, ML-DSA-44, ML-DSA-65, ML-DSA-87`.
- The reason for a skipped `AKP` key with `priv` contains `the published key has the private member priv`.

### Dependencies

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
