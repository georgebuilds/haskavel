---
name: testing-and-cli
description: Use when writing Hspec feature/DB/Inertia tests or running laravel-hs CLI, dev server, tinker, or generators.
---

# Testing and CLI

## Test harnesses (`Laravel.Test`)
- Write feature, contract, Inertia, and database specs under `test/` using `Laravel.Test`, `Laravel.Test.Database`, `Laravel.Test.Inertia`, and `Laravel.Test.Contract`.
- Prefer rollback-scoped transactions for fast DB tests and isolated schemas for migration or concurrency tests.
- Guard hot query paths against regressions with `assertMaxQueries`.

## Daily CLI workflow
- Start supervised GHCi hot reload and Vite 6 HMR together with `laravel-hs dev` (or `laravel-hs dev --no-vite` for backend-only work).
- Evaluate pure domain logic offline or run bracket-scoped database queries in `app/Dev.hs` via `laravel-hs tinker`.
- Scaffold new code cleanly with `laravel-hs make:controller`, `laravel-hs make:request`, `laravel-hs make:model`, and `laravel-hs make:job`.
- Inspect registered commands with `laravel-hs list --json`, routes with `laravel-hs route:list --json`, and skills with `laravel-hs skills:check --json`.
