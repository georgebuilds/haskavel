# Changelog for `haskavel-oauth`

## Unreleased

- Verify `ES384` OIDC ID tokens with P-384 keys. The token `alg`, key type, curve, and JWK `alg` must agree, and signatures must use the 96-byte `r || s` encoding. `RS256` and `ES256` are unchanged.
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
