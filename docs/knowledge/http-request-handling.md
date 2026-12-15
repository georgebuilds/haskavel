---
type: "concept"
title: "HTTP request handling"
tags: ["http", "lifecycle", "localization", "security", "sessions"]
generated:
  by: "workflow:quality-pass"
  at: "2026-12-15T22:40:00Z"
---

# HTTP request handling

The graceful shutdown middleware counts admitted requests until their application and response callbacks complete or are canceled. Admission and cleanup registration share an asynchronous-exception mask. The callbacks inherit the caller's masking state. Health probes bypass the counter so monitoring can continue during drain.

Accept-Language negotiation weights each catalog locale using its highest-quality match. An explicit zero at the highest matching specificity excludes that locale from negotiation, including when a duplicate range gives it positive weight. The configured fallback still applies when no candidate remains.

`withSecurityHeaders` applies `Cache-Control: no-store, private` to responses emitting `Set-Cookie`, authenticated HTML and Inertia responses, and authenticated non-5xx responses (including JSON API endpoints) that do not already carry a `Cache-Control` header. Explicit `Cache-Control` headers on non-HTML, non-Inertia responses such as static assets are preserved without invoking the authentication check.

`Haskavel.Web.Static` propagates `IOException` failures and throws an EOF `IOException` on unexpected short reads during `streamStaticRange` instead of finishing a `Content-Length`-framed stream early.

Session stores (`newInMemorySessionStore` and `postgresSessionStore` on PostgreSQL and SQLite) filter revoked sessions across flash mutations, flash pops, account bindings, and `rotateSession` so revoked sessions cannot leak flash or CSRF state and at most one concurrent rotation inherits flash state from an active session.
