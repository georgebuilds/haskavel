---
description: Learn how cycle-free Servant NamedRoutes, MountedWai prefixes, compile-time PageRegistry checks, HasContract with ViaContract, 3-state Patch, and golden-fixture manual overrides keep backend and frontend contracts synchronized.
---

# Routing, PageRegistry, and ViaContract

Web applications drift when route paths, access policies, JSON serializers, and TypeScript interfaces live in separate files maintained by hand. Laravel Haskell derives all four from a single set of Haskell declarations.

## Cycle-free `Routes.Web` and `Routes.Api`

Route tables are Servant `NamedRoutes` records (`starter/app/Routes/Web.hs` and `starter/app/Routes/Api.hs`) that import only request/response contract types and `Domain.*` IDs. They never import controllers:

- Controllers import `webLinks` and `apiLinks` to generate compile-time checked redirect URLs (`webLinks.posts.edit pid`).
- `starter/app/Application.hs` is the single composition root connecting route records to controller functions, so editing a controller does not trigger a recompile of route modules or unrelated controllers.
- Every endpoint declares a promoted `Access` level (`'PublicAccess`, `'GuestOnlyAccess`, `'AuthenticatedAccess`, `'VerifiedAccess`, or `'RoleAccess "editor"`), verified at compile time by `RequireDeclaredAccess` (`assertApiAccessDeclared`) and at startup by `assertAllRoutesDeclareAccess`.

## Prefix mounting with `MountedWai`

Sub-applications that do not fit typed Servant endpoints, such as Vite production static assets (`/build/assets/`), health/ping hooks (`/internal/ping`), or the dev-only mail preview (`/_dev/mail`), mount via `mountWai` (`MountedWai`). `validateMountedPrefixes` detects prefix collisions at startup, and `laravel-hs route:list` prints every mounted prefix alongside Servant routes as surface `wai:mount`.

## Compile-time Inertia `PageRegistry`

Browser Inertia routes declare both the Vue component name and its prop record type in the route signature:

```haskell
edit ::
  mode
    :- Access 'VerifiedAccess
      :> Capture "post" PostId
      :> "edit"
      :> InertiaGet "Posts/Edit" PostEditProps
```

The handler must return `WebM (Page "Posts/Edit" PostEditProps)`. Returning the wrong component name or prop type fails GHC compilation. `pageRegistryFromApi` discovers every `InertiaGet` page from `Routes.Web`, enforces unique component names, and feeds `laravel-hs contract:generate` so shared Inertia fields (`errors`, `flash`, `csrfToken`) are appended automatically in `types.ts`.

## Single-source `HasContract`, `ViaContract`, and `Patch`

One `HasContract` instance drives Aeson `ToJSON`/`FromJSON` (via `deriving (ToJSON, FromJSON) via (ViaContract MyDto)`) and deterministic TypeScript generation (`scalars.ts`, `types.ts`, `patch.ts`, `routes.ts`, and `manifest.json`):

- **Explicit presence semantics**: `reqField`, `nullableField`, `optField`, and `patchField` prevent ambiguity between missing keys, explicit `null`, and present values under TypeScript's `exactOptionalPropertyTypes: true`.
- **3-state `Patch a` (`Keep | Clear | Set`)**: Encodes omitted keys as `Keep`, explicit `null` as `Clear`, and values as `Set v` consistently across Aeson, generated `patch.ts`, Vue 3's `usePatchForm.ts`, Server HTML clear sentinels, and SQL `UPDATE` statements.
- **Safe `Int64` and branded IDs**: 64-bit integers serialize as canonical decimal strings (`DecimalIntString`) to prevent IEEE 754 precision loss above `2^53 - 1`, and `idContract` emits branded TypeScript types (`PostId`, `UserId`, `AttachmentId`) so IDs cannot be swapped across parameters.
- **Golden-fixture manual overrides**: When a wire format requires `manualOverrideContract` (such as `ExternalPermalink`), `verifyManualFixtures` requires non-empty `goldenSamples` and a committed JSON fixture that round-trips cleanly before `contract:generate` succeeds.

## Deep-dive guides

- [Deep dive: Type-safe contracts](/concepts/type-safe-contracts) covers every combinator, tagged union, and compile-fail fixture.
- [Routing and contracts](/guide/routing-and-contracts) covers `route:list`, `contract:generate --check`, and `MountedWai` wiring.
- [Validation, smart constructors, and Patch](/guide/validation-and-patches) traces `Patch` and `Laravel.Validation` end to end.
