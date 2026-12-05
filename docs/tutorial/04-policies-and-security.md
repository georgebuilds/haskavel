---
description: Declare compile-time Access levels on Routes.Web and Routes.Api, enforce pure Policies.Post and Actions.Posts permission checks, verify CSRF 419, configure TRUSTED_PROXY_CIDRS and secure cookies, and block Secret leakage at compile time.
---

# Chapter 4: Policies and browser security

## Goal and prerequisites

In this chapter you will trace four layers of authorization and browser security across the team publishing application: compile-time route `Access` declarations, pure resource policies (`Policies.Post` and `Policies.Attachment`), defense-in-depth action rechecks (`Actions.Posts`), and WAI browser security defaults (CSRF `419`, CIDR-validated trusted proxies, secure cookies, security headers, per-route body caps, and compile-time `Secret` redaction).

Complete [Chapter 3: Validation, smart types, and Patch](/tutorial/03-validation-and-patch) before continuing.

## Files touched

- `packages/laravel-hs-core/src/Laravel/Auth/Policy.hs` (`Access`, `RouteAccessLevel`, `RequireDeclaredAccess`, `assertApiAccessDeclared`, `assertAllRoutesDeclareAccess`)
- `packages/laravel-hs-core/src/Laravel/Web/Security.hs` (`withBrowserSecurityDefaults`, `verifyBrowserCsrfMiddleware`, `resolveProxyContext`, `effectiveSecureCookies`, `assertNoSecretLeak`)
- `starter/app/Routes/Web.hs` and `starter/app/Routes/Api.hs`
- `starter/app/Policies/Post.hs` and `starter/app/Policies/Attachment.hs`
- `starter/app/Actions/Posts.hs` (`createPostAction`, `updatePostAction`, `publishPostAction`, `deletePostAction`)
- `starter/app/Application.hs`

## Step-by-step implementation

### 1. Declare route `Access` levels at the type level

Every endpoint in `Routes.Web` and `Routes.Api` carries a promoted `Access level :>` combinator (`'PublicAccess`, `'GuestOnlyAccess`, `'AuthenticatedAccess`, `'VerifiedAccess`, or `'RoleAccess "editor"`). Look at `PostsApiRoutes` in `starter/app/Routes/Api.hs`:

```haskell
data PostsApiRoutes mode = PostsApiRoutes
  { show ::
      mode
        :- Access 'AuthenticatedAccess
          :> Capture "post" PostId
          :> Get '[JSON] (ViaContract PostDto)
  , patch ::
      mode
        :- Access 'VerifiedAccess
          :> Capture "post" PostId
          :> ReqBody '[JSON] (ViaContract UpdatePostInput)
          :> Patch '[JSON] (ViaContract PostDto)
  , publish ::
      mode
        :- Access ('RoleAccess "editor")
          :> Capture "post" PostId
          :> "publish"
          :> Post '[JSON] (ViaContract PostDto)
  , destroy ::
      mode
        :- Access 'VerifiedAccess
          :> Capture "post" PostId
          :> DeleteNoContent
  }
```

Two witnesses prevent forgotten auth guards:

- **Compile time**: `_verifyWebRoutesAccess = assertApiAccessDeclared (Proxy @(NamedRoutes WebRoutes))` and `_verifyApiRoutesAccess = assertApiAccessDeclared (Proxy @(NamedRoutes ApiRoutes))` fail GHC compilation if any route reaches a leaf verb without an enclosing `Access` combinator.
- **Startup and CLI**: `Application.buildWaiApplicationWithSharedProps` calls `assertAllRoutesDeclareAccess`, and `laravel-hs route:list` prints the `ACCESS` column for every route.

### 2. Authorize resource ownership with pure `Policies.Post`

Coarse route access checks run before request-body decoding. Fine-grained ownership and lifecycle checks live in pure functions under `starter/app/Policies/Post.hs` with zero database or HTTP imports:

- `canViewPost :: Principal -> DomainPost -> Either PolicyError ()`
- `canCreatePost :: Principal -> Either PolicyError ()`
- `canEditPost :: Principal -> DomainPost -> Either PolicyError ()` (author, editor, or admin with verified email)
- `canDeletePost :: Principal -> DomainPost -> Either PolicyError ()` (admin, or the author of an unpublished `Draft`)
- `canPublishPost :: Principal -> DomainPost -> Either PolicyError ()` (verified `"editor"` or `"admin"`)
- `canDownloadAttachment :: Principal -> DomainPost -> Either PolicyError ()`

Because these policies are pure functions, you can test every role and post-status combination in milliseconds without opening a database connection.

### 3. Recheck permissions inside `Actions.Posts`

HTTP routes are not the only entry points into mutations. Background jobs, console commands, and `tinker` sessions also call `Actions.Posts`:

- `createPostAction`, `updatePostAction`, `publishPostAction`, and `deletePostAction` each require an explicit `Principal` inside `AppM` and re-evaluate `Policies.Post.*` before writing inside `TxM`.
- A denied call returns `Left (ActionPolicyError pErr)`, which `actionErrorToAppHttpError` maps to `401 Unauthorized` or `403 Forbidden` consistently across Inertia, Hamlet, and JSON APIs.

### 4. Enforce CSRF (`419`), trusted proxy CIDRs, cookies, and body limits

`Application.hs` wraps the application in `withBrowserSecurityDefaults`:

- **CSRF and Fetch Metadata**: Unsafe browser requests (`POST`, `PUT`, `PATCH`, `DELETE`) reject `Sec-Fetch-Site: cross-site` or cross-origin `Origin` headers immediately with HTTP `419 Page Expired`, then verify `X-XSRF-TOKEN` / `X-CSRF-Token` (or `_token` in URL-encoded and multipart forms) in constant time.
- **Trusted proxies**: `resolveProxyContext` ignores `X-Forwarded-For` and `X-Forwarded-Proto` unless `TRUST_PROXY_HEADERS=true` and the TCP peer matches `TRUSTED_PROXY_CIDRS`.
- **Secure cookies and headers**: `effectiveSecureCookies` sets `Secure` on `lh_session` and `XSRF-TOKEN` in `Production` or over trusted HTTPS, alongside `X-Content-Type-Options: nosniff`, `X-Frame-Options: DENY`, `Referrer-Policy: strict-origin-when-cross-origin`, and `Cache-Control: no-store, private` on authenticated pages.
- **Per-route body limits**: Standard endpoints stay capped at `HTTP_MAX_BODY_BYTES` (`1 MiB`), while attachment upload routes receive a targeted override (`10 MiB`), returning HTTP `413 Payload Too Large` before handlers run.

### 5. Block `Secret` leakage at compile time and runtime

`Secret a`, `DatabaseUrl`, `PasswordHash`, and `OpaqueToken` define GHC `TypeError` instances for both `ToJSON` and `HasContract`, making it a compile error to place any secret field in an Inertia page prop or JSON DTO. In `Development` and `Test`, `InertiaRuntime` also runs `assertNoSecretLeak` against outgoing envelopes.

## Observable checkpoint

Verify every authorization and security invariant:

1. **Inspect declared access metadata on every route**:
   ```sh
   cabal run -v0 exe:laravel-hs -- route:list
   ```
2. **Unauthorized editing or publishing returns HTTP `403`, and missing CSRF returns HTTP `419`**:
   - Sign in as `author@example.test` and attempt `POST /api/posts/1/publish`; confirm HTTP `403 Forbidden`.
   - Send a `POST /posts` browser request without `X-XSRF-TOKEN` or `_token`; confirm HTTP `419 Page Expired`.
3. **Compile-time `Secret` redaction fails GHC compilation as expected**:
   ```sh
   cabal exec -- ghc -fno-code -package laravel-hs-core -package aeson -package bytestring \
     packages/laravel-hs-core/test/CompileFail/SecretToJsonFail.hs
   # Expect non-zero exit with GHC TypeError refusing ToJSON (Secret a)
   ```
4. **Policy and security test suites pass**:
   ```sh
   cabal test application-test --test-show-details=direct --test-option='--skip=Postgres' --test-option='--match=Policy'
   cabal test laravel-hs-core-test --test-show-details=direct --test-option='--match=Security'
   ```

## Next chapter and related core concept

- **Next**: [Chapter 5: File uploads and local storage](/tutorial/05-uploads-and-storage)
- **Related core concept**: [AppM, WebM, and TxM](/concepts/monads-and-transactions) and [Policies and browser security defaults](/guide/policies-and-security)
