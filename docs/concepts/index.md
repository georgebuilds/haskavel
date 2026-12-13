---
description: "Concise mental models explaining the architectural invariants behind Haskavel: AppM/WebM/TxM, typed routing and ViaContract, cohesive Persistent models and Esqueleto scopes, dual frontend parity, and optional driver isolation."
---

# Core concepts

The [Team Publishing Tutorial](/tutorial/) shows how to build and verify a full application step by step. Core Concepts explain *why* Haskavel is shaped the way it is so you can extend routes, models, actions, and drivers without guessing which invariants the compiler enforces.

## Recommended reading order

1. [AppM, WebM, and TxM](/concepts/monads-and-transactions): Why the framework uses concrete `ReaderT` monads over explicit capability records, how `ResourceScope` manages startup and shutdown, and why `TxM` omits `MonadIO` and nested transaction calls.
2. [Routing, PageRegistry, and ViaContract](/concepts/routing-and-contracts): How cycle-free Servant `NamedRoutes` decouple route declarations from controllers, how `PageRegistry` checks Inertia page components at compile time, and how `HasContract` + `ViaContract` generate both Aeson codecs and TypeScript types including 3-state `Patch`.
3. [Cohesive models and Esqueleto scopes](/concepts/models-and-queries): Why Persistent entities live in bounded-context modules (`Models.Accounts`, `Models.Publishing`, `Models.Attachments`), how `QueryScope` and batch loaders eliminate hidden N+1 queries, and why SQL-first migrations with catalog drift checks replace destructive auto-sync.
4. [Inertia v3 and Hamlet/HTMX parity](/concepts/frontend-paths): How Inertia v3 + Vue 3 and server-rendered Hamlet + HTMX share identical domain actions, validation bags, CSRF guards, and flash messages, and how `haskavel dev` supervises GHCi and Vite 6 together.
5. [Packages and optional driver isolation](/concepts/packages-and-drivers): How the default MIT workspace (five framework packages plus the reference starter) stays free of cloud SDKs via `cabal.project.drivers`, how `Haskavel.Extension` wires extensions deterministically, and how CI enforces dependency and license boundaries.

## Deep-dive companion pages

When you want extended code walkthroughs and reference tables on specific mechanics, continue into these companion pages:

- [Architecture and package layers](/concepts/architecture): Full Layer 0 through Layer 4 import DAG inside `haskavel-core` and directory layout.
- [Deep dive: AppM, WebM, and TxM](/concepts/appm-webm-txm): Line-by-line inspection of `AppEnv`, `RequestContext`, compile-fail fixtures, and commit-outcome handling.
- [Deep dive: Type-safe contracts](/concepts/type-safe-contracts): Complete combinator reference, branded IDs, tagged unions, and golden-fixture manual overrides.
- [Reloads and module boundaries](/concepts/reload-and-module-boundaries): How `Foreign.Store`, `BootStore`, `CompatibleSwap`, and `DrainedRebuild` keep GHCi reloads fast and leak-free.
- [Laravel to Haskavel glossary](/reference/laravel-to-haskell): Side-by-side mapping of 13 familiar Laravel concepts onto exact Haskavel modules, types, and CLI commands.
