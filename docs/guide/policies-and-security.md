---
description: Protect Haskavel routes and actions with type-level Access combinators, pure Policies.* modules, AppM action rechecks, CIDR-validated trusted proxies, CSRF enforcement across Inertia, HTML, and multipart forms, security headers, route body limits, and compile-time plus runtime secret-leakage guards.
---

# Policies and browser security defaults

Haskavel enforces authorization and browser security defaults at four layers:

1. **Type-level route access declarations (`Haskavel.Auth.Policy`)**: Every endpoint in `Routes.Web` and `Routes.Api` declares an explicit `Access` level, verified at compile time by `RequireDeclaredAccess` and at startup by `assertAllRoutesDeclareAccess`.
2. **Pure resource policies (`Policies.*`)**: Fine-grained ownership and status checks live in pure functions (`Principal -> Resource -> Either PolicyError ()`) with zero database or HTTP dependencies.
3. **Action-layer permission rechecks (`Actions.*`)**: Application services inside `AppM` re-verify resource policies before executing `TxM` mutations so console commands, background jobs, and direct service callers cannot bypass HTTP guards.
4. **Browser security defaults (`Haskavel.Web.Security`)**: WAI middleware enforces CIDR-validated proxy resolution, HTTPS-aware cookie flags, Origin/Fetch-Metadata and constant-time CSRF checks across JSON, HTML forms, and multipart uploads, default security headers, per-route body size limits, and secret-leakage guards.

## Type-level route `Access` levels

`Haskavel.Auth.Policy` defines a promoted `RouteAccessLevel` kind and a Servant combinator `Access (level :: RouteAccessLevel) :> sub`:

| Route access level | Meaning | Browser denial | API (`/api/*`) denial |
| --- | --- | --- | --- |
| `PublicAccess` | Open to anonymous and authenticated requests | Allowed | Allowed |
| `GuestOnlyAccess` | Requires an anonymous visitor (for login, register, password reset) | `303 See Other` to `/posts` | `403 Forbidden` JSON |
| `AuthenticatedAccess` | Requires an authenticated session | `303 See Other` to `/login` (with sanitized `intendedUrl` flash) | `401 Unauthorized` JSON |
| `VerifiedAccess` | Requires an authenticated session with a verified email address | `303 See Other` to `/verify-email` | `403 Forbidden` JSON |
| `RoleAccess "editor"` | Requires an authenticated, verified principal holding `"editor"` or `"admin"` | `403 Forbidden` Inertia/HTML error page | `403 Forbidden` JSON |

Declare `Access` on every named route record field:

```haskell snippet=hs-04-access-policy
data PostsApiRoutes mode = PostsApiRoutes
  { index ::
      mode
        :- Access 'AuthenticatedAccess
        :> Get '[JSON] (PageResponse PostSummaryDto)
  , publish ::
      mode
        :- Access ('RoleAccess "editor")
        :> Capture "post" PostId
        :> "publish"
        :> Post '[JSON] PostDto
  , destroy ::
      mode
        :- Access 'VerifiedAccess
        :> Capture "post" PostId
        :> DeleteNoContent
  }
```

### Compile-time and startup enforcement

- **Compile-time witness**: `RequireDeclaredAccess api` traverses Servant route trees (`NamedRoutes`, `(:<|>)`, static path segments, captures, query parameters, headers, and request bodies) and emits a GHC `TypeError` whenever an endpoint reaches a leaf verb without an enclosing `Access level :> ...` wrapper. Place `assertApiAccessDeclared (Proxy @WebRoutes)` and `assertApiAccessDeclared (Proxy @ApiRoutes)` in your route modules so missing declarations fail compilation.
- **Execution order**: `HasServer (Access level :> sub)` uses Servant's `addAuthCheck` and `delayedFailFatal` so access checks run strictly after path and HTTP method matching and strictly before `ReqBody` decoding or handler execution.
- **Startup and CLI inventory**: `RouteMeta` carries `routeAccess :: Text` (initialized to `"undeclared"` on leaf combinators and overwritten by `Access` or explicit `MountedWai` metadata). `assertAllRoutesDeclareAccess` aborts startup if any route remains `"undeclared"`. Run `haskavel route:list` or `haskavel route:list --json` to inspect the `ACCESS` column and `"access"` field for every registered route.

## Pure resource policies (`Policies.*`)

Route-level `Access` answers coarse authentication, verification, and role questions. Resource ownership and lifecycle rules live in pure modules such as `Policies.Post` and `Policies.Attachment`:

```haskell snippet=hs-09-resource-policy
canEditPost :: Principal -> DomainPost -> Either PolicyError ()
canEditPost p post
  | not (isAuthenticated p) = Left (PolicyUnauthenticated "posts.edit")
  | not p.principalEmailVerified =
      Left (PolicyForbidden "posts.edit" "Verify your email address before editing posts.")
  | isPostAuthor p post || isEditorOrAdmin p = Right ()
  | otherwise =
      Left
        ( PolicyForbidden
            "posts.edit"
            "Only the post author, an editor, or an admin may edit this post."
        )
```

Because policies do not perform IO or SQL queries, you can test the full authorization matrix (anonymous, unverified, author, other author, editor, admin across draft and published states) in milliseconds without a database.

Inside HTTP handlers, lift policy checks with `authorizePolicy` (`AppM`) or `authorizePolicyWeb` (`WebM`):

- `authorizePolicy (canViewPost principal post)` maps `PolicyUnauthenticated` to `UnauthorizedError` (`401`) and `PolicyForbidden` to `ForbiddenError` (`403`).
- `authorizePolicyWeb` is `liftApp . authorizePolicy`: it throws the same `UnauthorizedError` (`401`) or `ForbiddenError` (`403`) `AppHttpError` inside `WebM` (which Inertia handlers render as `Errors/Status`), while route-level `Access` guards handle browser login and verification redirects before handlers run.

## Action-layer permission rechecks (`Actions.*`)

Domain mutations (`Actions.Posts.createPostAction`, `updatePostAction`, `publishPostAction`, `deletePostAction`) accept an explicit `Principal` inside `AppM` and recheck `Policies.Post.*` before opening or committing `TxM` writes:

- Controllers delegate mutations to `Actions.Posts` instead of duplicating write logic.
- Console commands, tinker sessions, and background job workers call the same `Actions.Posts` entry points and receive `ActionPolicyError PolicyError` whenever the acting `Principal` lacks permission.
- Distinct error types are preserved end to end: `ActionPolicyError` maps to `401`/`403`, `ActionValidationError` and `ActionFieldErrors` map to `422` (or `303` with flash errors on browser forms), `ActionStaleVersion` and `ActionConflict` map to `409`, `ActionDomainError` maps to `409`/`422`, and `ActionNotFound` maps to `404`.

## Trusted proxies and `TRUSTED_PROXY_CIDRS`

`Haskavel.Config` parses `TRUSTED_PROXY_CIDRS` as a comma-separated list of IPv4 (`a.b.c.d/0..32`) and IPv6 (`addr/0..128`) CIDR blocks.

- Malformed entries fail startup with `InvalidEnvValue`.
- In `APP_ENV=production`, setting `TRUST_PROXY_HEADERS=true` with an empty `TRUSTED_PROXY_CIDRS` fails startup with `UnsafeProductionDefault`.
- When `TRUST_PROXY_HEADERS=false`, or when the immediate TCP peer (`Wai.remoteHost`) does not match a configured CIDR, `resolveProxyContext` ignores `X-Forwarded-For` and `X-Forwarded-Proto` completely so clients cannot spoof their IP address or HTTPS status.
- When the immediate peer matches a trusted CIDR (including IPv4-mapped IPv6 addresses such as `::ffff:10.0.0.1`), `resolveProxyContext` walks `X-Forwarded-For` from right to left, skips trusted proxy hops, and selects the rightmost untrusted client IP alongside the trusted `X-Forwarded-Proto`.

## Secure cookie defaults

`effectiveSecureCookies appEnv isHttps` sets the `Secure` attribute on `haskavel_session` and `XSRF-TOKEN` whenever `appEnv == Production` or the resolved request is HTTPS (`isHttpsRequest == True`):

- `haskavel_session`: `HttpOnly`, `SameSite=Lax`, `Path=/`, HMAC-SHA256 signed, plus `Secure` in production or over trusted HTTPS.
- `XSRF-TOKEN`: readable by browser scripts (`HttpOnly = False`), `SameSite=Lax`, `Path=/`, plus `Secure` in production or over trusted HTTPS.

## CSRF and Origin protection

`verifyBrowserCsrfMiddleware` protects every unsafe method (`POST`, `PUT`, `PATCH`, `DELETE`) unless a route explicitly opts out via a custom `csrfExemptMatcher` (the starter default is `const False`):

1. **Fetch Metadata and Origin checks**: Requests with `Sec-Fetch-Site: cross-site`, `Origin: null`, or a cross-origin `Origin` header are rejected immediately with `419 Page Expired` and a structured `LogWarn http.security.csrf_rejected` event.
2. **Header fast path**: `X-XSRF-TOKEN` (URL-decoded) and `X-CSRF-Token` are verified in constant time against the active session's CSRF token.
3. **URL-encoded HTML forms**: When `Content-Type` is `application/x-www-form-urlencoded`, the middleware reads the body up to the request limit, validates `_token` in constant time, and replays the exact body chunks downstream via `Wai.setRequestBodyChunks`.
4. **Multipart uploads (`multipart/form-data`)**: The middleware peeks at most `65536` bytes (`64 KiB`) to locate and verify the `_token` form part without buffering multi-megabyte uploads in memory, then prepends the peeked chunks ahead of the unread request stream so downstream upload handlers see the complete body intact.

## Default security headers and route body limits

`withBrowserSecurityDefaults` composes three protections around the WAI application:

- **Default security headers (`withSecurityHeaders`)**:
  - `X-Content-Type-Options: nosniff`
  - `X-Frame-Options: DENY`
  - `Referrer-Policy: strict-origin-when-cross-origin`
  - `Cache-Control: no-store, private` on responses emitting `Set-Cookie`, authenticated HTML and Inertia responses, and authenticated non-5xx responses (including JSON API endpoints) that do not already carry a `Cache-Control` header, while preserving explicit `Cache-Control` headers on immutable static assets under `/build/assets/` and other non-HTML, non-Inertia responses.
- **Per-route request body limits (`withRouteBodyLimits`)**:
  - Enforces `HTTP_MAX_BODY_BYTES` (default `1 MiB`) globally on both `Content-Length` and chunked request streams, returning `413 Payload Too Large` before downstream handlers run.
  - Accepts explicit per-route `RouteBodyLimitOverride` entries (for example `10 MiB` on `POST /posts/:post/attachments`) without raising the global cap for JSON and form endpoints.

## Secret-leakage prevention (compile time and runtime)

Haskavel blocks credential leakage at both compile time and runtime:

- **Compile-time `TypeError` guards**:
  - `ToJSON (Secret a)`, `ToJSON DatabaseUrl`, `ToJSON PasswordHash`, `ToJSON OpaqueToken`, `ToJSON EncryptedField`, `ToJSON FieldAeadKeyEntry`, `ToJSON FieldAeadKeyring`, `ToJSON TotpSecret`, and `ToJSON RecoveryCode` fail compilation.
  - `HasContract (Secret a)`, `HasContract DatabaseUrl`, `HasContract PasswordHash`, `HasContract EncryptedField`, `HasContract FieldAeadKeyEntry`, `HasContract FieldAeadKeyring`, `HasContract TotpSecret`, and `HasContract RecoveryCode` fail compilation so secret types cannot enter shared Haskell/TypeScript contracts or Inertia page props.
- **Redacted `Show` instances**: `Secret a`, `DatabaseUrl`, `PasswordHash`, `OpaqueToken`, `EncryptedField`, `FieldAeadKeyEntry`, `FieldAeadKeyring`, `TotpSecret`, `RecoveryCode`, and `Principal` redact secret material, database passwords, hashes, ciphertexts, and session IDs.
- **Flash `oldInput` scrubbing**: `stripSecretInputKeys` removes sensitive keys (`password`, `password_confirmation`, `reset_token`, `verification_token`, `session_id`, `_token`, `csrf`, `secret`, `cvv`, `cvc`, `card_number`, `credit_card`, `api_key`, `authorization`, `private_key`, and related patterns) before storing flash input.
- **Runtime prop audit (`assertNoSecretLeak`)**: In `Development` and `Test` environments, `InertiaRuntime` scans outgoing Inertia envelopes for forbidden secret keys and canary secret values (`SESSION_SECRET`, `DATABASE_URL`). If a leak occurs, the server returns HTTP `500` and logs `http.security.secret_leak_blocked` with the offending JSON paths only, without echoing any secret values.

## Related pages

- [Authentication and sessions](/guide/authentication-and-sessions) covers account registration, login throttling, email verification, and password resets.
- [Configuration and lifecycle](/guide/configuration-and-lifecycle) documents `TRUSTED_PROXY_CIDRS` and production startup checks.
- [Environment variables](/reference/configuration) lists every core configuration key, default, and validation rule.
