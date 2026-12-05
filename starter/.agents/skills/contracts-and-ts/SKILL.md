---
name: contracts-and-ts
description: Use when changing shared Haskell/TypeScript request DTOs, response props, Patch fields, or manual overrides.
---

# Contracts and TypeScript

## Single-source contracts (`Laravel.Contract`)
- Define request DTOs and Inertia page props in `app/Http/Requests/StorePost.hs` (`Http.Requests.StorePost`) or new modules created with `laravel-hs make:request`.
- Implement `HasContract` using `objectContract`, `reqField`, `nullableField`, and `patchField`, and derive `ToJSON` and `FromJSON` via `ViaContract`.
- Represent tri-state updates explicitly with `Patch` (`Keep`, `Clear`, `Set`) so omitted fields remain distinct from explicit `null` clears.

## Manual overrides and golden fixtures (`Laravel.Contract.TypeScript`)
- Register any manual contract override in `starterManualContracts` alongside a golden JSON fixture verified during generation.
- Keep `Int64` branded identifiers serialized as decimal strings to avoid JavaScript precision loss.

## Generation and verification
- Regenerate `resources/js/generated/` with `laravel-hs contract:generate` whenever routes, page props, or DTOs change.
- Verify zero drift with `laravel-hs contract:generate --check --json` and verify TypeScript and Vue SFC types with `npm run typecheck`.
