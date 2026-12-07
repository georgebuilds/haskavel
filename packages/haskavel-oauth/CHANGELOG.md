# Changelog for `haskavel-oauth`

## 0.2.1.0 - 2026-12-07

- Enforced `OAUTH_ENABLED=false` kill switch, aligned `APP_URL` fallback parity, and failed fast on invalid `buildStarterOAuthMounts` configuration.
- Updated `oauthDriverVersion` and OAuth provider `User-Agent` headers to `haskavel-oauth/0.2.1.0`.

## 0.2.0.0 - 2026-12-06

- Initial MIT release of Haskavel's optional PKCE OAuth2 and OIDC social login package isolated in `cabal.project.drivers` (`+with-oauth`).
- Single-use DB-backed `oauth_login_attempt` storage with AES-256-GCM encrypted PKCE S256 verifiers and session-hash binding (`0011_create_oauth_identities.sql`).
- Pre-registration account-hijack defence, GitHub `/user/emails` verification, OIDC Core Section 3.1.3.7 TLS-channel ID token validation (zero `jose`/`lens` dependencies), CSRF-protected link/unlink flows with last-login-method lockout protection, and `mountSubApp` `routes.ts` parity.
