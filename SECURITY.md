# Security Policy

## Supported versions

Haskavel is currently in pre-1.0 development. Security fixes are applied to the `main` branch.

## OIDC ID token verification

OAuth/OIDC providers that return an `id_token` are verified with the provider's published JSON Web Key Set. Haskavel fetches `jwks_uri` over HTTPS with a timeout that (from 0.4.0.0) includes the response body, selects a key by the JWT header's `kid` and `alg`, verifies the compact JWT signature, and accepts only `RS256`, `ES256`, and from 0.4.0.0 `ES384` and, when a provider's allowlist contains it, `PS256`. The key type and curve must match the algorithm. From 0.4.0.0, a per-provider allowlist can restrict the accepted algorithms, an RSA key is used for only one of `RS256` and `PS256`, a key that cannot be used is skipped without disabling the other keys, and duplicate JSON members in the token or at the top level of the key set are refused. It rejects `alg: none`, unsupported algorithms, missing key ids, unknown key ids (after a JWKS refresh that is limited to one every 10 seconds from 0.4.0.0), and unsupported critical header parameters before evaluating `iss`, `aud`, `exp`, `iat`, or `nonce`. JWKS responses are cached in process for five minutes and are never persisted.

## Reporting a vulnerability

Please do not open public GitHub issues for security vulnerabilities.

Instead, report vulnerabilities privately through [GitHub Security Advisories](https://github.com/georgebuilds/haskavel/security/advisories/new). Include:

- A clear description of the vulnerability and affected package or module.
- Reproduction steps or a minimal proof of concept.
- Any suggested mitigation or patch, if available.

We aim to acknowledge reports within 72 hours and coordinate disclosure once a fix is verified on `main`.
