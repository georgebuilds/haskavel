---
description: Define cycle-free Servant named routes, mount WAI sub-applications safely, serve typed Inertia v3 pages via PageRegistry, generate deterministic TypeScript contracts, and verify them with laravel-hs CLI commands and compile-failure fixtures.
---

# Routing, typed Inertia pages, and contracts

Laravel Haskell keeps routes, HTTP wire codecs, Inertia v3 page components, and TypeScript definitions synchronized from one Haskell source of truth with zero Template Haskell and zero orphan instances.

## Cycle-free named routes and typed links

Route declarations live in `starter/app/Routes/Web.hs` and `starter/app/Routes/Api.hs`. Neither route module imports any controller or `Application`:

- `Routes.Web` declares `WebRoutes` and `PostsWebRoutes` using Servant `NamedRoutes`, `Capture`, `QueryParam`, and `Laravel.Inertia` combinators (`InertiaGet`, `BrowserPut`, `BrowserDelete`).
- `Routes.Api` declares `ApiRoutes` and `PostsApiRoutes` using Servant `NamedRoutes`, `ReqBody`, and `ViaContract` JSON responses.
- Both modules expose `webLinks` and `apiLinks` built via `Servant.Links.allFieldLinks' renderRelativeLink`. Controllers import `webLinks` and `apiLinks` directly without creating module cycles.
- `starter/app/Application.hs` is the sole composition root, binding controllers, `Extension.extRoutes`, application `MountedWai` sub-applications, `InertiaRuntime`, and WAI timeout/body-limit middleware.

`Laravel.Routing` provides non-orphan `HasRouteInventory` instances for core Servant combinators (`:>`, `Capture`, `QueryParam'`, `QueryParams`, `QueryFlag`, `ReqBody`, `Verb`, `NamedRoutes`, `Raw`, and `:<|>`), while `Laravel.Inertia` owns the `HasLink`, `HasServer`, and `HasRouteInventory` instances for `InertiaGet`, `BrowserForm`, `BrowserMultipartPost`, `BrowserDelete`, and `BrowserGetRedirect`.

## Mounting WAI sub-applications

`MountedWai` is defined in `Laravel.Extension` and re-exported by `Laravel.Routing` alongside:

- `mountWai :: [Text] -> Text -> Wai.Application -> MountedWai` (normalizes prefix segments via `normalizeMountPrefix`).
- `mountSubApp :: [MountedWai] -> Wai.Application -> Wai.Application` (matches longest mount prefixes first, strips the prefix cleanly from both `pathInfo` and `rawPathInfo` while preserving the leading `/` and `rawQueryString`, and falls through to the primary Servant application).
- `validateMountedPrefixes :: [MountedWai] -> [RouteMeta] -> Either [Text] ()` (rejects empty prefixes, duplicate prefixes, and collisions with declared Servant routes at startup).
- `mountedWaiRouteMeta :: MountedWai -> RouteMeta` (surfaces every mounted sub-app in `route:list [--json]` under `"surface": "wai:mount"` while excluding it from generated TypeScript route helpers).

The starter mounts a `/internal/ping` WAI sub-application alongside any `Extension.extRoutes` supplied by enabled extensions.

## Typed Inertia v3 pages and `PageRegistry`

`packages/laravel-hs-inertia/` is a framework-agnostic server adapter over `laravel-hs-core`, WAI, and Servant. It does not depend on Vue, React, Node.js, Template Haskell, or any server template engine.

- **`Page (pageId :: Symbol) props`**: An `InertiaGet "Posts/Edit" PostEditProps` route constrains its `WebM` handler to return `Page "Posts/Edit" PostEditProps`. Returning the wrong component symbol or prop record fails GHC compilation at the exact record field in `Application.hs`.
- **Actionable `HasContract` errors**: Using a prop or request record that lacks a `HasContract` instance triggers a custom GHC `TypeError` pointing directly to `instance HasContract`, `objectContract`, and `ViaContract`.
- **`PageRegistry`**: `pageRegistryFromApi (Proxy @(NamedRoutes WebRoutes))` discovers every `InertiaGet` page automatically from the route tree and rejects empty or duplicate conflicting component registrations with `DuplicatePageComponent`.
- **Protocol primitives (`Laravel.Inertia.Protocol`)**: Handles `X-Inertia: true`, `Vary: X-Inertia, Accept`, HTTP `409 Conflict` + `X-Inertia-Location` on stale `X-Inertia-Version`, partial reloads (`X-Inertia-Partial-Component`, `X-Inertia-Partial-Data`, `X-Inertia-Partial-Except`, always retaining `errors`, `flash`, and `csrfToken`), script-tag JSON escaping (`\u003c`, `\u003e`, `\u0026`), and signed-session CSRF validation (`419 Page Expired`) via `Laravel.Web.Session`.

## Single-source `HasContract` codecs and TypeScript generation

Every request DTO, API payload, and Inertia page prop record declares one `HasContract` instance using `Laravel.Contract` combinators and derives Aeson `ToJSON`/`FromJSON` via `DerivingVia (ViaContract a)`:

| Wire construct | Haskell combinator | JSON representation | TypeScript output (`exactOptionalPropertyTypes: true`) |
| --- | --- | --- | --- |
| Three-state partial update | `patchField` over `Patch a` (`Keep \| Clear \| Set a`) | `Keep` omits key; `Clear` emits `null`; `Set x` emits `x` | `readonly field?: T \| null;` |
| Nullable vs. optional | `nullableField` vs. `optField` | `nullableField` always emits key (`null` on `Nothing`); `optField` omits `Nothing` and rejects explicit `null` | `readonly field: T \| null;` vs. `readonly field?: T;` |
| Tagged sum types | `taggedSumContract`, `emptyVariant`, `variant` | Object with string discriminator field (`"tag"`) | Discriminated union for exhaustive `switch` narrowing |
| Branded string IDs | `idContract` | JSON string (for example `"9007199254740993"`) | `string & { readonly __brand: "PostId" }` |
| 64-bit integers and safe numbers | `int64DecimalContract`, `integerDecimalContract`, `safeIntContract` | Canonical decimal string for `Int64`/`Integer` (rejects raw JSON numbers); `safeIntContract` enforces `[-9007199254740991, 9007199254740991]` | `DecimalIntString` + `parseDecimalBigInt`; `number` |
| Calendar dates and UTC timestamps | `isoDateContract`, `rfc3339UtcContract` | `"YYYY-MM-DD"` and `"YYYY-MM-DDTHH:MM:SSZ"` | `IsoDate`, `Rfc3339Utc` + `parseIsoDate`, `parseRfc3339Utc` |
| Manual override escape hatch | `manualOverrideContract` | Custom encoder/decoder verified against golden JSON fixture | `// MANUAL CONTRACT OVERRIDE` banner + `manifest.json` entry |

### Manual override verification

Any `manualOverrideContract` (such as `ExternalPermalink` in `starter/app/Domain/Posts.hs`) must be registered in `SomeManualContract` and backed by a checked golden JSON fixture (for example `starter/test/Fixtures/Contracts/ExternalPermalink.json`). `verifyManualFixtures` fails hard with exit code `2` if:

- a `TsManualOverride` AST declaration is omitted from `[SomeManualContract]` (`UnregisteredManualDecl`),
- the golden fixture file does not exist (`MissingManualFixture`),
- `goldenSamples` is empty (`EmptyGoldenSamples`), or
- `decodeManual` / `encodeManual` does not round-trip the golden JSON value (`ManualDecodeFailed`, `ManualRoundTripMismatch`).

## CLI commands (`route:list` and `contract:generate`)

Both commands are built in `Laravel.Cli.Command`, wired in `starter/cmd/CliMain.hs`, and dispatched transparently by `exe:laravel-hs` under `"scope": "project"`:

```sh
# Inspect routes as an aligned table or versioned JSON (schemaVersion: 1)
cabal run -v0 exe:laravel-hs -- route:list
cabal run -v0 exe:laravel-hs -- route:list --json

# Generate starter/resources/js/generated/{scalars.ts,patch.ts,types.ts,routes.ts,manifest.json}
cabal run -v0 exe:laravel-hs -- contract:generate

# CI drift gate (writes nothing; exit 0 when clean, 2 on validation error, 3 on drift)
cabal run -v0 exe:laravel-hs -- contract:generate --check

# Type-check generated contracts and starter TS/Vue fixtures under strict + exactOptionalPropertyTypes
npm --prefix starter ci
npm --prefix starter run typecheck
```

`route:list --json` writes deterministic sorted-key pretty JSON strictly to `stdout` with empty `stderr`. `contract:generate [--check]` writes all status, validation, and drift diagnostics to `stderr` with empty `stdout`:

| Command | Exit codes | `stdout` | `stderr` |
| --- | --- | --- | --- |
| `route:list` | `0` (`1` on bad flag) | Aligned route table (including `wai:mount` rows) | Empty on success |
| `route:list --json` | `0` (`1` on bad flag) | Sorted `schemaVersion: 1` JSON | Empty on success |
| `contract:generate [--out DIR]` | `0` / `2` (`1` on bad flag) | Empty | Written file list (`0`) or validation/fixture error (`2`) |
| `contract:generate --check [--out DIR]` | `0` / `2` / `3` (`1` on bad flag) | Empty | Up-to-date (`0`), validation error (`2`), or missing/out-of-date drift list (`3`) |

## Compile-failure and property verification

`packages/laravel-hs-test/` provides `Laravel.Test.Contract` and `Laravel.Test.CompileFail` (re-exported by `Laravel.Test`). Running `cabal test all --test-show-details=direct` verifies:

- isolated GHC negative fixtures under `starter/test/Fixtures/CompileFail/` (`StaleHaskellLink.hs`, `MismatchedPageSymbol.hs`, `MismatchedPageProps.hs`, `MissingHasContract.hs`),
- isolated TypeScript and Vue negative fixtures under `starter/test/Fixtures/CompileFail/ts/` (`StaleRouteAndProps.ts` and `InvalidPatchUsage.ts` via `tsc --noEmit`, and `StaleVuePage.vue` via `vue-tsc --noEmit`),
- generated `patch.ts` tri-state helpers (`PatchFieldState`, `diffNullableField`, `applyPatchField`) paired with `starter/resources/js/composables/usePatchForm.ts` (see [Validation, smart constructors, and Patch updates](/guide/validation-and-patches)),
- manual override failure modes (`Feature.ManualOverrideSpec`),
- WAI mount prefix stripping, collision rejection, and `PageRegistry` (`Feature.RoutingAndMountSpec`),
- Inertia v3 wire protocol, CSRF, and XSS escaping (`Feature.InertiaProtocolSpec`), and
- QuickCheck wire round-trip and determinism properties (`Properties.ContractPropertySpec`).
