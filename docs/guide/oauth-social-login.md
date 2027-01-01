---
description: Configure Haskavel's optional MIT PKCE OAuth2 and OIDC social login package (haskavel-oauth) isolated in cabal.project.drivers (+with-oauth), covering single-use DB attempts, pre-hijack defence, GitHub email checks, OIDC Core Section 3.1.3.7 trust, and CSRF-protected link/unlink.
---

# OAuth2 and OIDC social login

Haskavel isolates social login inside the optional MIT package **`packages/haskavel-oauth`** under `cabal.project.drivers` (`+with-oauth`), keeping HTTP/TLS client libraries out of the default build plan. Applications built with the default `-with-oauth` flag fail fast at startup with exit code `2` if `OAUTH_ENABLED=true` or any `OAUTH_*_CLIENT_ID` variable is configured.

## Schema and single-use login attempts

Migration `0011_create_oauth_identities.sql` (with its SQLite 3 companion) creates two framework-owned tables verified by `migrate:check-drift`:

- `oauth_identity`: stores `(provider, provider_subject)` uniquely per account alongside `provider_email` and `provider_email_verified`. Provider access and refresh tokens are never persisted.
- `oauth_login_attempt`: stores single-use PKCE/state/nonce attempts bound to the materialized session hash (`session_hash`), with a 32-byte CSPRNG PKCE `code_verifier` encrypted via `Haskavel.Crypto.FieldAead` (`code_verifier_ciphertext`, with fallback decryption for legacy 4-segment envelopes) and a 10-minute default TTL (`OAUTH_ATTEMPT_TTL_SECONDS`).

Using a dedicated table rather than `FlashBag` avoids breaking parallel tabs or prefetch requests, and `consumeOAuthAttemptTx` consumes each `state_hash` atomically exactly once (`WHERE state_hash = ? AND session_hash = ? AND provider = ? AND consumed_at IS NULL AND expires_at > ?`), blocking replay and cross-session callback attacks.

## Enabling `haskavel-oauth`

Build with the optional drivers overlay:

```sh
cabal build --project-file=cabal.project.drivers --builddir=dist-newstyle-drivers all
```

Configure `APP_BASE_URL` and one or more providers (GitHub, Google, or generic OIDC):

```ini
APP_BASE_URL=https://app.example.com
OAUTH_ENABLED=true
OAUTH_LINKING_POLICY=manual_only

OAUTH_GITHUB_CLIENT_ID=your-github-client-id
OAUTH_GITHUB_CLIENT_SECRET=your-github-client-secret

OAUTH_GOOGLE_CLIENT_ID=your-google-client-id
OAUTH_GOOGLE_CLIENT_SECRET=your-google-client-secret
# Optional; defaults to https://www.googleapis.com/oauth2/v3/certs
OAUTH_GOOGLE_JWKS_URL=https://www.googleapis.com/oauth2/v3/certs

OAUTH_OIDC_CLIENT_ID=your-oidc-client-id
OAUTH_OIDC_CLIENT_SECRET=your-oidc-client-secret
OAUTH_OIDC_AUTH_URL=https://idp.example.com/oauth2/authorize
OAUTH_OIDC_TOKEN_URL=https://idp.example.com/oauth2/token
OAUTH_OIDC_JWKS_URL=https://idp.example.com/oauth2/jwks
OAUTH_OIDC_ISSUER=https://idp.example.com
# Optional, from 0.4.0.0; defaults to RS256,ES256,ES384
OAUTH_OIDC_ID_TOKEN_ALGORITHMS=ES384
# Optional, from 0.4.0.0; only if the provider adds other audiences to its tokens
OAUTH_OIDC_TRUSTED_AUDIENCES=https://api.example.com
```

`OAUTH_OIDC_JWKS_URL` is required for generic OIDC providers. Google defaults to its public certificate endpoint, which `OAUTH_GOOGLE_JWKS_URL` can override.

Every `redirect_uri` is constructed strictly from `APP_BASE_URL` via `buildOAuthRedirectUri` (never from incoming `Host` or `X-Forwarded-*` headers), and `return_to` query parameters pass through `sanitizeSafeRelativeUrl`.

## Startup guards and `response_mode=query`

`parseOAuthConfigForMode` enforces strict startup invariants before the HTTP server accepts traffic. It does not check anything when `OAUTH_ENABLED=false`, and it checks the settings of a provider only when that provider has a client ID:

- `response_mode=form_post` is rejected at startup (exit code `2`) to prevent `SameSite=Lax` session cookie omission and CSRF failures; only `response_mode=query` is permitted.
- Production requires `https://` for `APP_BASE_URL` and all provider authorization, token, JWKS, and API endpoints.
- From 0.4.0.0, a blank value, an unknown name, an empty entry, or a repeated name in the [ID token allowlist](#restrict-the-algorithms-of-a-provider) of a configured provider is rejected at startup. So is a blank value, an empty entry, or a repeated entry in its [trusted audiences](#trusted-audiences). OIDC settings with the `OAUTH_GITHUB_` prefix are rejected when GitHub sign-in is configured.
- From 0.4.0.0, two configured providers with the same [name](#provider-names) are rejected at startup.
- Client secrets are wrapped in `Secret ByteString` and redacted from `Show`, config errors, and `starter-cli oauth:status --json`.

### Provider names

The name of a provider is part of its URLs, and `oauth_identity` stores it with each account. The names of the built-in providers are `github` and `google`. The generic OIDC provider is called `oidc`, or what you set in `OAUTH_OIDC_PROVIDER_NAME`.

From 0.4.0.0, each configured provider needs its own name. If `OAUTH_OIDC_PROVIDER_NAME` is `google` and Google is configured too, the application does not start, and the error gives the name. If an existing application stops for this reason, follow the [upgrade steps](/guide/upgrading#two-providers-with-the-same-name).

If your code builds `OAuthConfig` itself, build the map with `oauthProvidersFromList`. It refuses a repeated name:

```haskell
import Haskavel.Config (ConfigError)
import Haskavel.OAuth

withProviders :: OAuthConfig -> [OAuthProviderConfig] -> Either [ConfigError] OAuthConfig
withProviders config providers = do
  byName <- oauthProvidersFromList providers
  Right config {oauthEnabled = True, oauthProviders = byName}
```

`defaultOAuthRuntime`, `oauthWaiMount`, and `oauthExtensionWithConfig` also check an enabled configuration, for example for two map keys whose providers have the same `providerName`. This check has limits:

- If your code used `Map.fromList` or `Map.insert` and the second provider replaced the first, the first one is not in the map any more. Haskavel cannot detect that.
- `oauthWaiMount` reports the error when the mount is evaluated. `validateMountedPrefixes` does that at startup in generated applications. Without it, the first request fails.
- `oauthWaiApp`, `exchangeAuthorizationCode`, and your own routes do not check. Call `checkOAuthProviders` at startup if you use only those.

## Pre-registration account-hijack defence

`oauthWaiApp` enforces strict account-linking rules on callback:

1. **Unverified local accounts are never auto-linked.** If an existing `account_record` matches the provider email and has `email_verified_at IS NULL`, OAuth sign-in returns HTTP `409 Conflict` (`unverified_local_account_conflict`) even when the provider marks the email as verified. This prevents pre-registration takeover.
2. **Default manual linking (`OAUTH_LINKING_POLICY=manual_only`).** Verified local accounts with an existing password require the user to sign in locally and explicitly call `POST /auth/oauth/:provider/link`.
3. **Opt-in verified-email linking.** Setting `OAUTH_LINKING_POLICY=verified_email_clear_password` links only when both the local account (`email_verified_at IS NOT NULL`) and the provider email are verified, clears `password_hash`, revokes prior sessions via `revokeAccountSessions`, and emits `OAuthPasswordClearedOnVerifiedLink`.
4. **Immediate session rotation.** Every successful OAuth sign-in calls `rotateHandleSession`, rotating both the session ID and CSRF token immediately.

## Provider verification and OIDC Core Section 3.1.3.7 trust

- **GitHub (OAuth2):** Exchanges the authorization code + PKCE `code_verifier`, fetches `/user`, and calls `GET /user/emails`. An email is marked `provider_email_verified = True` only when an entry has `primary == true && verified == true`.
- **Google and generic OIDC:** Uses confidential-client back-channel code exchange over validated HTTPS TLS (OIDC Core Section 3.1.3.7, adding zero `jose` or `lens` dependencies). `exchangeAuthorizationCode` checks the token header, gets the provider's keys from `jwks_uri` or from a five-minute cache, and verifies the compact JWT signature before trusting claims. It accepts the [algorithms listed below](#id-token-algorithms), selects the keys by `kid` and `alg`, and rejects `alg: none` and unsupported algorithms. A [key ID that is missing from the cached keys](#provider-keys) causes a refresh. `validateOidcIdTokenClaims` does the same checks with keys that you pass to it, and does not use the network. Both then enforce exact `iss`, `aud` / `azp`, `exp`, a required numeric `iat` with bounded clock skew, constant-time `nonce` hash verification, a [valid `sub`](#subject-ids), and strict `email_verified` parsing. Any front-channel `id_token` or `access_token` query parameter on callback is rejected with HTTP `400`.

### ID token algorithms

The provider chooses the algorithm that signs an ID token. Haskavel verifies these algorithms:

| Algorithm | Key | Available from | Accepted by default |
| --- | --- | --- | --- |
| `RS256` | RSA, with a modulus of at least 2048 bits from 0.3.0.1 | 0.3.0.0 | Yes |
| `ES256` | EC `P-256` | 0.3.0.0 | Yes |
| `ES384` | EC `P-384` | 0.4.0.0 | Yes |
| `PS256` | RSA, with a modulus of at least 2048 bits | 0.4.0.0 | No, [a policy must list it](#accept-ps256) |
| `ML-DSA-44`, `ML-DSA-65`, `ML-DSA-87` | `AKP`, with the same `alg` | 0.4.0.0 | No, [read the limits first](#accept-ml-dsa) |

The token `alg`, the key type, the curve, and the JWK `alg` and `use` (when present) must agree. ECDSA signatures must use the fixed-length `r || s` encoding from RFC 7518 section 3.4, which is 64 bytes for `ES256` and 96 bytes for `ES384`. DER signatures are refused. `PS256` signatures must use SHA-256 for the message and for MGF1, and a salt of exactly 32 bytes, as RFC 7518 section 3.5 requires.

From 0.4.0.0, a token is also refused when its header or its claims contain the same member twice at any depth, or when it has any `crit` header. Haskavel does not implement any critical header extension.

### Provider keys

An unknown key ID, or a key that does not match the algorithm, causes a refresh of the cached keys, so a sign-in continues to work after the provider rotates its keys. From 0.4.0.0:

- Such a refresh happens at most once every 10 seconds for each key set URL. A sign-in that is cancelled during the refresh counts too.
- Callbacks that need keys at the same time share one key request and its result, including a failure.
- Each HTTP request to a provider has its own limit of 10 seconds, which includes the response body. A DNS lookup cannot be interrupted, so a request with a slow lookup can take longer.
- The age of the keys is the larger of the elapsed time and the system clock time, and both are read when the age is checked. Keys therefore expire after the computer was suspended, and also after the system clock was set back. If both happen, and the clock goes back by about the time of the suspend, neither clock shows that time, and the keys can stay in use longer. A suspend in the instant between the check and the use of the keys is not noticed either.
- The age counts from the start of the key request, and keys older than five minutes are not used. If a response arrives too late, for example because the computer was suspended during the request, the sign-in asks the provider once more. The sign-in fails only if that response is also too late. One sign-in uses at most two key requests.

If the provider signs with a new key before it publishes that key, sign-ins can fail until the next refresh.

From 0.4.0.0, Haskavel skips a single key that it cannot use, and the other keys in the set stay usable. It skips a key when:

- A field has the wrong type, or the key contains the same member twice. A `null` in `kid`, `alg`, `use`, or `key_ops` counts as a wrong type.
- `key_ops` does not contain `verify`, contains an operation twice, or contradicts `"use": "sig"`, for example with `encrypt`.
- The key could not verify an ID token: it does not have a `kid`, it has another `use`, `alg`, key type, or curve, or its public key values are not valid. An RSA modulus can have at most 16384 bits.

A provider whose allowlist has both `RS256` and `PS256` also [needs one algorithm for each usable RSA key](#move-a-provider-from-rs256-to-ps256).

A token that names a key that cannot be used can cause the same refresh, which helps when the provider corrects the key. If that does not help, the token is refused and the log gives the reason. If the set does not have any usable key, or contains `keys` twice, the sign-in fails with an `Invalid JWKS` error that gives the reasons. Haskavel does not look for duplicate members inside other top-level members of the key set, because it does not use them.

`defaultOAuthRuntime` closes its key cache when Haskavel's server shuts down, after it has tried to drain the open requests. This also happens when the drain times out, and sign-ins that still wait for keys then get an error. In every other case, your code must call `closeJwksCache` after the last sign-in that uses the cache:

- You build an `OAuthRuntime` yourself, with a cache from `newJwksCache`. The code that creates the cache closes it.
- You run the application in a server of your own, without Haskavel's graceful shutdown. Close `oauthRuntimeJwksCache` after your server has stopped.
- You replace a runtime while the application runs. Close the cache of the old runtime.

Closing answers every waiting sign-in with an error at once, and then waits up to one second for the key requests to end. You can call it more than once.

Use a separate cache for each HTTP manager that trusts different certificates. `exchangeAuthorizationCode` uses the clock of the cache for the age of the keys, and its time argument only for the claims of the ID token.

`newJwksCache` uses the system clock. `newJwksCacheWithClock` takes another `Clock`, such as `env.clock` when you build an `OAuthRuntime` yourself, or the clock of a test. Both actions of the clock must return promptly and must not wait for anything, because they run while the cache is locked. A clock that blocks is an application error: it can block every sign-in that uses the cache, and the shutdown. This also applies to the `clock` of the `AppEnv` that you pass to `defaultOAuthRuntime`. The built-in `systemClock` is safe.

RSA keys need at least 2048 bits. Some of the `RS256` keys that Yahoo published on 2027-01-01 were 1024-bit, so tokens signed by those keys are refused. Yahoo's key set can differ between requests, and we do not know which key it signs with. An allowlist with only `ES256` does not make Yahoo use `ES256`.

With the default policy, you do not need to configure anything when a provider moves to `ES384`. NIST [disallows new P-256 signatures after 2027](https://csrc.nist.gov/projects/crypto-transitions/timelines) and deprecates P-384 after 2028, so `ES384` is an interim step.

#### Keys with the same ID

[RFC 7517 section 4.5](https://www.rfc-editor.org/rfc/rfc7517.html#section-4.5) says that the keys of a set should have different IDs, but it does not require that. From 0.4.0.0, if several keys have the `kid` of the token, Haskavel tries each usable key that fits the type and the algorithm of the token, in the order of the key set.

- It tries at most four keys for one token. Keys that it skips do not count. If a provider publishes more usable keys than that with one ID, tokens signed by the later ones are refused.
- If no key fits, the log says how many keys were tried, and whether another key with that ID is not usable and why.
- A signature that does not fit does not cause a refresh of the keys. If a provider changes a key but keeps its `kid`, sign-ins can fail until the cached keys are five minutes old. A new key needs a new ID to avoid that.

### Restrict the algorithms of a provider

From 0.4.0.0, each OIDC provider has its own allowlist. Set it when you know which algorithms the provider uses:

```ini
OAUTH_GOOGLE_ID_TOKEN_ALGORITHMS=RS256
OAUTH_OIDC_ID_TOKEN_ALGORITHMS=ES256,ES384
```

- An unset variable keeps the default: `RS256`, `ES256`, and `ES384`.
- A blank value, a repeated name, an unknown name, or an empty entry stops the application at startup, if the provider has a client ID and OAuth is not disabled. Remove the variable to use the default.
- Names are case-sensitive. `none` and the `HS*` family are not accepted.
- `OAUTH_OIDC_ID_TOKEN_ALGORITHMS` applies to the generic OIDC provider, whatever `OAUTH_OIDC_PROVIDER_NAME` is.
- GitHub sign-in does not use ID tokens, so it does not have an allowlist. If you build an `OAuthProviderGitHub` configuration yourself, leave `jwksUri` and `expectedIssuer` as `Nothing`, set `idTokenPolicy = defaultIdTokenPolicy` and `trustedAudiences = []`, and do not request the `openid` scope. Other values are refused at sign-in, because they ask for a check that does not happen. `OAUTH_GITHUB_ISSUER`, `OAUTH_GITHUB_JWKS_URL`, `OAUTH_GITHUB_ID_TOKEN_ALGORITHMS`, and `OAUTH_GITHUB_TRUSTED_AUDIENCES` stop the application at startup for the same reason, if GitHub sign-in is configured.

A token outside the list is refused before the provider's keys are fetched. The callback returns HTTP `400`, and the log names the refused algorithm. If a provider changes its algorithm, add the new name before the change, or users cannot sign in.

Code that builds `OAuthProviderConfig` directly sets the `idTokenPolicy` field:

```haskell
import Data.List.NonEmpty (NonEmpty (..))
import Haskavel.OAuth

onlyEs384 :: OAuthProviderConfig -> OAuthProviderConfig
onlyEs384 provider = provider {idTokenPolicy = allowOnly (es384 :| [])}
```

An algorithm that a later version adds does not join the default policy automatically.

### Accept PS256

`PS256` is not in the default policy. A provider that signs with it needs an allowlist that contains it, from 0.4.0.0:

```ini
OAUTH_OIDC_ID_TOKEN_ALGORITHMS=PS256
```

In code, the same policy is `allowOnly (ps256 :| [])`.

`PS256` and `RS256` use the same type of RSA key, but a signature for one is refused for the other. A key that declares an `alg` is used for that algorithm only. `PS384` and `PS512` are not supported.

#### Move a provider from RS256 to PS256

[RFC 8725 section 3.1](https://www.rfc-editor.org/rfc/rfc8725.html#section-3.1) requires that a key is used with one algorithm only. When an allowlist has both `RS256` and `PS256`, Haskavel therefore uses each RSA key that can verify an ID token for exactly one of them. It does not use:

- An RSA key that does not declare an `alg`.
- An RSA key that the key set contains for both algorithms, also when the two entries have different key IDs.

If this leaves no usable key with the key ID of the token, the sign-in is refused, and the log says that the key is not usable and why. Other keys in the set stay usable.

The check has limits:

- An entry that Haskavel [skips](#provider-keys) is not considered. If the provider publishes the same RSA key a second time for the other algorithm, but marks that entry as unusable for verification, for example with `"use": "enc"` or with a `key_ops` that does not contain `verify`, the usable entry still works.
- Every RSA entry in a `JwkSet` counts. The sign-in uses `decodeJwkSet`, which skips every entry that could not verify an ID token. The `FromJSON` instance skips an entry whose `key_ops` does not allow `verify`, but it can keep another one that could not verify, for example with `"use": "enc"` and without `key_ops`. A `JwkSet` that your code builds itself contains what you put in it. If an entry that is kept has the same RSA key for the other algorithm, the key is refused.
- It covers one key set under one allowlist. It does not compare different providers, different allowlists, or earlier key sets, so it cannot show that a provider used the same key for another algorithm there.

To move a provider:

1. Check the key set of the provider. The `RS256` key must declare `"alg": "RS256"`. For `PS256`, the provider must publish a separate RSA key with its own `kid` and `"alg": "PS256"`. Look at the document at `jwks_uri` itself. Discovery metadata that lists `PS256` does not show that such a key exists. If the `RS256` key does not declare its `alg`, the next step stops the sign-ins that work now.
2. Set the allowlist to both algorithms, for example `OAUTH_OIDC_ID_TOKEN_ALGORITHMS=RS256,PS256`, and deploy it before the provider signs with `PS256`. Add the other algorithms that the provider uses.
3. Let the provider sign with the `PS256` key. The `kid` in the header of a new token must be the `kid` of that key in the published set. A `kid` that belongs to a key with `"alg": "RS256"` is refused.
4. Remove `RS256` from the allowlist when the provider does not sign with it any more.

If the provider cannot declare the algorithm of each key, do not list both. Change the allowlist from `RS256` to `PS256` at the same time as the provider changes, and expect refused sign-ins until both changes are complete. The `kid` of the new tokens must belong to an RSA key in the published set that declares `"alg": "PS256"` or does not declare an `alg`. A key that declares `"alg": "RS256"` is refused for `PS256` with this allowlist too.

With only one of the two algorithms in the allowlist, Haskavel does not make these two checks. A key that declares another `alg` is still not used. The default policy is such a list, because it does not contain `PS256`.

### Accept ML-DSA

From 0.4.0.0, Haskavel can verify ID tokens that are signed with `ML-DSA-44`, `ML-DSA-65`, or `ML-DSA-87` ([RFC 9964](https://www.rfc-editor.org/rfc/rfc9964.html)). None of them is in the default policy, and each one needs its own entry:

```ini
OAUTH_OIDC_ID_TOKEN_ALGORITHMS=ES384,ML-DSA-65
```

In code, the same policy is `allowOnly (es384 :| [mlDsa65])`. Read these limits before you allow an algorithm:

- The implementation is [`mldsa-native`](https://github.com/pq-code-package/mldsa-native) 2.0.0, which is part of crypton 2.3.6. Its authors [describe two kinds of proofs](https://github.com/pq-code-package/mldsa-native/blob/v2.0.0/README.md#formal-verification). For the C backend, they prove the absence of specific classes of undefined behaviour, such as out-of-bounds memory accesses and integer overflows. For the individual x86-64 and AArch64 assembly routines, they prove functional correctness and memory safety. These proofs do not show that the complete verifier, as crypton ships it, is correct.
- We did not find an independent formal audit of `mldsa-native` or of crypton's use of it.
- Our tests use published vectors from NIST and Wycheproof, and the examples of RFC 9964. They also verify signatures from OpenSSL. They cannot show that every invalid signature is refused.
- We did not test a real provider, because we did not find one that signs ID tokens with ML-DSA.
- This setting covers the signature of the ID token only. It does not make your sign-in or your application resistant to quantum computers. For example, it does not change how the TLS connections authenticate the provider. That depends on the certificate of the server, the signature scheme, and which certificates your application trusts.

We plan to review these limits by 2027-03-31.

The provider's key must have `"kty": "AKP"`, an `alg` that is equal to the `alg` of the token, and a `pub` value of the exact length. A key with the private member `priv` is skipped. If a provider publishes such a key, its private key is not secret any more, so tell the provider. Signatures must have the exact length too, and must use pure ML-DSA with an empty context, as RFC 9964 requires:

| Algorithm | Public key | Signature |
| --- | --- | --- |
| `ML-DSA-44` | 1312 bytes | 2420 bytes |
| `ML-DSA-65` | 1952 bytes | 3309 bytes |
| `ML-DSA-87` | 2592 bytes | 4627 bytes |

All other rules on this page also apply to these keys and tokens. To move a provider to ML-DSA, add the new name to the allowlist before the provider changes, and remove the old name when the provider does not use it any more. While both are listed, a token that is signed with either algorithm is accepted.

### Trusted audiences

The `aud` claim says which applications an ID token is for. It must always contain your client ID. [OpenID Connect Core 1.0 section 3.1.3.7](https://openid.net/specs/openid-connect-core-1_0.html#IDTokenValidation) also requires that a token is refused if it names another audience that you do not trust. From 0.4.0.0, Haskavel trusts only your client ID by default.

Some providers add an audience, for example the address of your API. If you trust every one of them, list them for that provider:

```ini
OAUTH_OIDC_TRUSTED_AUDIENCES=https://api.example.com,reporting-service
```

- `OAUTH_GOOGLE_TRUSTED_AUDIENCES` is the same setting for Google.
- Every audience in the token must be your client ID or in the list. The comparison is exact and case-sensitive.
- You do not need to list your client ID, and a token without it is refused, whatever the list contains.
- A token with more than one audience must also have an `azp` claim that is your client ID. An `azp` with another value is always refused.
- A blank value, an empty entry, or a repeated entry stops the application at startup, if the provider has a client ID and OAuth is not disabled. Spaces around an entry are ignored.
- The list is for audiences, not for login clients. A token that was issued to another client is still refused.

A refused token gives HTTP `400`, and the log says `id_token names an untrusted audience` and which setting to use. The log does not contain the audience, because it comes from the token. To find it, check the settings of your client at the provider.

Code that builds `OAuthProviderConfig` directly sets the `trustedAudiences` field. This is also the way to list an audience that contains a comma.

### Subject IDs

The `sub` claim is the provider's ID for the user. Together with the provider name, it selects the account. From 0.4.0.0, Haskavel uses the exact value, as OpenID Connect requires: `abc` and `abc` with a space after it are two users. It does not try a trimmed value.

- A `sub` that is empty or only whitespace is refused with HTTP `400`. This is stricter than the standard, which does not mention whitespace. Such an ID is almost certainly a fault of the provider, and it is not visible in a log or an admin page.
- For a `sub` with whitespace at its start or end, the callback writes the warning `oauth.identity.subject_outer_whitespace`. The entry has the provider name, but not the ID. If you used 0.3.x with that provider, [correct the stored accounts](/guide/upgrading#subject-ids-that-were-trimmed). If you call `exchangeAuthorizationCode` yourself, this entry is not written.
- Haskavel does not call the UserInfo endpoint of an OIDC provider, and `userInfoEndpoint` has an effect only for GitHub. If your code calls it, compare the `sub` of the response with `oiSubject` exactly, and do not use the response if they are different ([OpenID Connect Core 1.0 section 5.3.2](https://openid.net/specs/openid-connect-core-1_0.html#UserInfoResponse)).

## Link, unlink, and `routes.ts` parity

`oauthWaiMount` mounts `/auth/oauth/:provider/{redirect,callback,link,unlink}` through `mountSubApp` (excluded from `routes.ts`), keeping `starter-cli contract:generate --check` byte-identical across default (`-with-oauth`) and drivers (`+with-oauth`) builds.

- `POST /auth/oauth/:provider/link` requires an authenticated session and valid CSRF token (`419` otherwise), binds `intent = 'link'` and `account_id` in `oauth_login_attempt`, and rejects callbacks if the active session account no longer matches.
- `POST /auth/oauth/:provider/unlink` requires an authenticated session, valid CSRF token (`419` otherwise), and recent re-authentication (`OAUTH_RECENT_AUTH_WINDOW_SECONDS`), and refuses with HTTP `409` (`cannot_unlink_last_method`) when `password_hash` is empty and no other linked OAuth provider remains.
