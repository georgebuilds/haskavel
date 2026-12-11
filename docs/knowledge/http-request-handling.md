---
type: "concept"
title: "HTTP request handling"
tags: ["http", "lifecycle", "localization"]
generated:
  by: "workflow:quality-pass"
  at: "2026-12-11T23:04:25Z"
---

# HTTP request handling

The graceful shutdown middleware counts admitted requests until their application and response callbacks complete or are canceled. Admission and cleanup registration share an asynchronous-exception mask. The callbacks inherit the caller's masking state. Health probes bypass the counter so monitoring can continue during drain.

Accept-Language negotiation weights each catalog locale using its highest-quality match. An explicit zero at the highest matching specificity excludes that locale from negotiation, including when a duplicate range gives it positive weight. The configured fallback still applies when no candidate remains.
