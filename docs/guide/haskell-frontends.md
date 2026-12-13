---
description: Sharing pure zero-C Haskell contracts across native GHC servers and opt-in Miso/WASM browser clients via haskavel-contract and haskavel-miso, with an empirical frontend comparison rubric.
---

# Haskell frontends (Miso and WebAssembly)

Haskavel ships three first-class frontend paths by default (Hamlet + HTMX, Inertia v3 + Vue 3, and Inertia v3 + React 19) plus an opt-in Haskell-to-WebAssembly path powered by `packages/haskavel-contract` and `packages/haskavel-miso` for teams that prefer sharing Haskell domain types and validation directly between server and browser without TypeScript code generation.

The 0.3.0.1 client uses Miso 1.15. The fetch helpers report synchronous browser setup failures through the result callback and propagate asynchronous cancellation to the caller.

## Package boundary: pure zero-C `haskavel-contract`

Browser WebAssembly cannot compile `haskavel-core` directly because `haskavel-core` links native C and server libraries (`postgresql-libpq`, `persistent-sqlite`, `crypton`, `warp`, `network`, `unix`). Haskavel separates the pure contract layer into `packages/haskavel-contract` (MIT, zero C dependencies):

- **Dependencies:** `base`, `aeson`, `bytestring`, `containers`, `scientific`, `text`, and `time` only.
- **Modules:** `Haskavel.Contract` (`HasContract`, `ViaContract`, 3-state `Patch`, `Deferred`, `Once`, `Merge`, `encodeContract`, `decodeContract`, `escapeJsonForScriptTag`) and `Haskavel.Contract.Validation` (`Validation`, `FieldErrors`, `validateAll`, `validatePatch`, pure field validators).
- **Orphan-free re-export:** `haskavel-core` depends on `haskavel-contract`, re-exports `Haskavel.Contract` via Cabal `reexported-modules`, and defines the compile-time `HasContract` guards for `Secret`, `DatabaseUrl`, and `ObjectKey` in their home modules (`Haskavel.Config.Secret` and `Haskavel.Services`). Existing native server code importing `Haskavel.Contract` or `Haskavel.Validation` compiles unchanged.

## Opt-in client-only `haskavel-miso` and `cabal.project.wasm`

`packages/haskavel-miso` is a client-only MIT package guarded with `if !arch(wasm32) { buildable: False }`:

- **Plan isolation:** `packages/haskavel-miso` is never included in native `cabal.project` or `cabal.project.drivers`. Native builds contain zero `miso`, `jsaddle`, or `ghc-experimental` packages (enforced by `scripts/audit-plan.py`).
- **Pinned WASM overlay:** `cabal.project.wasm` and `cabal.project.wasm.freeze` pin `ghc-wasm-meta` commit `6900cbe85411a6ee8a0b39b6696f224356b1f134` (`FLAVOUR=9.12`, `wasm32-wasi-ghc 9.12.4.20261206`), Hackage index state `2026-12-07T00:50:20Z`, `miso == 1.15.0.0` with `+aeson -template-haskell`, and `text -simdutf`. Client code avoids `Miso.Lens.TH` so Template Haskell is never required on `wasm32`.
- **XSS-safe hydration (`Haskavel.Miso.Hydrate`):** The server embeds initial props inside `<script type="application/json" data-miso-props="app">` escaped through `Haskavel.Contract.escapeJsonForScriptTag` (escaping `<`, `>`, `&`, `U+2028`, and `U+2029`). The browser reads and decodes the exact same `HasContract` type with `hydratePropsFromScript "app"`.
- **CSRF-aware typed fetch (`Haskavel.Miso.Client`):** `getContract`, `postContract`, and `patchContract` send `X-CSRF-Token`, `Accept: application/json`, and `Content-Type: application/json`, decode responses via `decodeContract`, and map HTTP `422` validation envelopes directly into `FieldErrors`.
- **Three-state `Patch` drafts (`Haskavel.Miso.Patch`):** `PatchDraft` (`mkPatchDraft`, `editPatchDraft`, `clearPatchDraft`, `toPatchValue`) tracks untouched (`Keep`), cleared (`Clear`), and edited (`Set`) fields identically to `usePatchForm` in Vue 3 and React 19.

## Full-stack example (`examples/miso-notes/`)

`examples/miso-notes/` demonstrates the three-package split:

- `examples/miso-notes/shared` (`Domain.Notes`): depends strictly on `haskavel-contract` with zero `#ifdef` CPP forks and compiles natively on every PR (`cabal build` against `examples/miso-notes/cabal.project`) as well as to WebAssembly (`cabal.project.wasm`).
- `examples/miso-notes/server`: native WAI server rendering the XSS-safe hydration script tag and serving CSRF-protected `/api/notes` endpoints over `Domain.Notes`.
- `examples/miso-notes/client`: `arch(wasm32)` Miso MVU executable hydrating `NotesPageProps`, validating inputs with `validateCreateNote`, and submitting `PATCH` clear updates via `patchContract`.

Run the verification script locally:

```sh
# Native contract tests, workflow SQLite checks, and native shared/server compile
bash scripts/verify-workflows-and-miso.sh

# Include pinned GHC WASM build, license audit, and bundle size measurement
bash scripts/verify-workflows-and-miso.sh --wasm
```

### Run the Notes example in a browser

From the repository root, create the three assets the native example serves. The browser entry point initializes WASI, connects GHC’s JavaScript imports and calls the exported Haskell startup function. The build uses the WASM project’s freeze.

```bash
assets="$(mktemp -d)"
(
  source "$HOME/.ghc-wasm/env"
  wasm32-wasi-cabal build --project-file=cabal.project.wasm --builddir=dist-newstyle-wasm exe:miso-notes-client
  wasm="$(wasm32-wasi-cabal list-bin -v0 --project-file=cabal.project.wasm --builddir=dist-newstyle-wasm exe:miso-notes-client)"
  cp "$wasm" "$assets/miso-notes-client.wasm"
  node "$(wasm32-wasi-ghc --print-libdir)/post-link.mjs" -i "$wasm" -o "$assets/ghc_wasm_jsffi.js"
)
cp examples/miso-notes/client/browser.mjs "$assets/browser.mjs"
npm install --prefix "$assets" --no-audit --no-fund @bjorn3/browser_wasi_shim@0.4.2 esbuild@0.25.12
"$assets/node_modules/.bin/esbuild" "$assets/browser.mjs" --bundle --format=esm --external:./ghc_wasm_jsffi.js --outfile="$assets/miso-notes.js"
MISO_NOTES_STATIC_DIR="$assets" cabal run --project-file=examples/miso-notes/cabal.project exe:miso-notes-server
```

Open [the local Notes app](http://127.0.0.1:8081). The first note is **Welcome to Haskavel + Miso**. Create a note and reload the page to see it again while the in-memory example server is still running.

## Empirical frontend comparison rubric

All measurements below were captured directly from this repository on Ubuntu 24.04 (`x86_64`) using `scripts/verify-workflows-and-miso.sh` and starter production builds (`gzip -9`).

| Frontend path | Measured payload & runtime footprint | Incremental client rebuild | Type-safety seam | Best-fit workload |
| --- | --- | --- | --- | --- |
| **Hamlet + HTMX** | `0 B` compiled JS bundle in starter (`Haskavel.Views` renders HTML + `HX-Redirect` server-side; zero Node/Vite build step) | `~367 ms` GHCi reload | Compile-time Hamlet templates + typed Servant links | Admin consoles, ops desks, content-heavy apps |
| **Inertia v3 + Vue 3** (default) | `227.89 KiB` raw / `73.56 KiB` gzipped JS (`starter/public/build/assets/app-*.js` via Vite 6) | Instant Vite HMR | Generated `types.ts` + `routes.ts` + `vue-tsc` | Full interactive SaaS apps with mainstream JS/TS hiring |
| **Inertia v3 + React 19** (`--frontend react`) | `373.42 KiB` raw / `115.28 KiB` gzipped JS (`haskavel new --frontend react` via Vite 6) | Instant Vite HMR | Same generated contracts + `tsc --noEmit` | React-first engineering teams adopting Haskell backends |
| **Miso / GHC WASM** (opt-in) | `4.33 MiB` raw / `891.02 KiB` gzipped `.wasm` unoptimized; `1.92 MiB` raw / `712.33 KiB` gzipped after `wasm-opt -Oz` (`examples/miso-notes/client`, 80 permissive BSD/MIT/ISC packages) | `2.14 s` (`Main.hs` touch to `.wasm` link) | Zero-codegen shared Haskell modules via `haskavel-contract` | Haskell-only teams with rich shared client/server domain logic that tolerate a ~712 KiB gzipped initial WASM download |

## Choosing a frontend path

- Choose **Inertia v3 + Vue 3** or **Inertia v3 + React 19** when initial page-load latency, third-party UI component ecosystems, or mainstream frontend hiring matter most.
- Choose **Hamlet + HTMX** when you want zero Node build tooling, minimal browser JavaScript, and direct server-rendered HTML fragments.
- Choose **Miso / GHC WASM** when sharing non-trivial Haskell validation, domain types, and business rules directly in the browser outweighs the larger compressed `.wasm` payload (`712.33 KiB` gzipped with `wasm-opt -Oz` vs. `73.56 KiB` for Vue 3) and separate `ghc-wasm-meta` toolchain setup.

The manual WASM release check extracts the Contract and Miso archives, builds the example and browser bridge, and uses Chromium to clear a note summary and reload it. Install Node 22 and Google Chrome for this check, or set `CHROME_BIN` to the installed Chromium executable.
