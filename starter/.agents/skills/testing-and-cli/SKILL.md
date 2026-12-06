---
name: testing-and-cli
description: Use when writing Hspec feature/DB/Inertia tests or running haskavel CLI, dev server, tinker, or generators.
---

# Testing and CLI

## Test harnesses (`Haskavel.Test`)
- Write feature, contract, Inertia, and database specs under `test/` using `Haskavel.Test`, `Haskavel.Test.Database`, `Haskavel.Test.Inertia`, and `Haskavel.Test.Contract`.
- Prefer rollback-scoped transactions for fast DB tests and isolated schemas for migration or concurrency tests.
- Guard hot query paths against regressions with `assertMaxQueries`.

## Daily CLI workflow
- Start supervised GHCi hot reload and Vite 6 HMR together with `haskavel dev` (or `haskavel dev --no-vite` for backend-only work).
- Evaluate pure domain logic offline or run bracket-scoped database queries in `app/Dev.hs` via `haskavel tinker`.
- Scaffold new code cleanly with `haskavel make:controller`, `haskavel make:request`, `haskavel make:model`, and `haskavel make:job`.
- Inspect registered commands with `haskavel list --json`, routes with `haskavel route:list --json`, and skills with `haskavel skills:check --json`.
