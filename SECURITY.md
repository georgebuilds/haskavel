# Security Policy

## Supported versions

Haskavel is currently in pre-1.0 development. Security fixes are applied to the `main` branch.

## OIDC ID token verification

OAuth/OIDC providers that return an `id_token` are verified with the provider's published JSON Web Key Set. Haskavel fetches `jwks_uri` over HTTPS with a bounded timeout, selects a key by the JWT header's `kid` and `alg`, verifies the compact JWT signature, and accepts only `RS256`, `ES256`, and (from 0.4.0.0) `ES384`. The key type and curve must match the algorithm. From 0.4.0.0, a per-provider allowlist can narrow the accepted algorithms, and a wrongly typed key is skipped without disabling the other keys. It rejects `alg: none`, unsupported algorithms, missing or unknown key ids after one bounded JWKS refresh, and unsupported critical header parameters before evaluating `iss`, `aud`, `exp`, `iat`, or `nonce`. JWKS responses are cached in process for five minutes and are never persisted.

## Reporting a vulnerability

Please do not open public GitHub issues for security vulnerabilities.

Instead, report vulnerabilities privately through [GitHub Security Advisories](https://github.com/georgebuilds/haskavel/security/advisories/new). Include:

- A clear description of the vulnerability and affected package or module.
- Reproduction steps or a minimal proof of concept.
- Any suggested mitigation or patch, if available.

We aim to acknowledge reports within 72 hours and coordinate disclosure once a fix is verified on `main`.
