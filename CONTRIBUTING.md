# Contributing to Haskavel

Thank you for your interest in contributing to Haskavel.

## Toolchain

This repository pins:

- GHC `9.12.5` and Cabal `3.18.2.0`
- Fourmolu `0.17.0.0` (configured via `fourmolu.yaml`)
- Node `22+`
- Native `libpq`, `zlib`, and `openssl` headers
- PostgreSQL `16` (optional for local zero-Docker SQLite tests; required for the full PostgreSQL integration suite)

## Pull request workflow

1. Branch from `main` using a descriptive branch name (for example `feat/...`, `fix/...`, or `docs/...`).
2. Keep pull requests focused and small. `main` is protected and merges via squash commits after all required CI checks pass.
3. Follow the repository's gitmoji commit and PR title style (leading emoji plus lowercase imperative summary, for example `✨ add ...`, `🐛 fix ...`, `🔧 update ...`, `📝 document ...`).
4. Update the affected pages under `docs/` in the same PR whenever setup, toolchain pins, runnable commands, or user-facing behavior change.

## Local verification

Build all default packages with warnings treated as errors:

```bash
cabal build all --ghc-options="-Werror"
```

Run the zero-Docker test suite (unit, CLI, compile-fail, and SQLite 3 parity tests):

```bash
cabal test all --test-show-details=direct --test-option='--skip=Postgres'
```

Run the full suite including live PostgreSQL 16 integration tests:

```bash
cabal test all --test-show-details=direct
```

Sign in to the starter through Chromium with `ES384`, `PS256`, and `ML-DSA-65` ID tokens, and check that a provider's allowlist refuses other ones (needs Node 24.6 or later, the optional drivers build, `playwright-core`, and a Chromium or Chrome binary):

```bash
npm install --prefix /tmp/haskavel-browser --no-audit --no-fund playwright-core@1.66.0
drivers=(--project-file=cabal.project.drivers --builddir=dist-newstyle-drivers)
cabal build "${drivers[@]}" exe:application exe:starter-cli
CHROME_BIN="$(command -v google-chrome)" NODE_PATH=/tmp/haskavel-browser/node_modules \
  node scripts/verify-oauth-id-tokens.cjs \
  "$(cabal list-bin -v0 "${drivers[@]}" exe:application)" \
  "$(cabal list-bin -v0 "${drivers[@]}" exe:starter-cli)"
```

Verify formatting, contracts, frontend build, dependency licenses, and docs:

```bash
find packages starter -name '*.hs' -print0 | xargs -0 fourmolu --mode check
cabal run -v0 exe:starter-cli -- contract:generate --check
npm --prefix starter ci && npm --prefix starter run typecheck && npm --prefix starter run build
python3 scripts/audit-plan.py --plan dist-newstyle/cache/plan.json
npm --prefix docs ci && npm --prefix docs run build && npm --prefix docs run verify:dist
```

## Architectural guardrails

- Keep default `cabal.project` MIT-compatible and free of cloud SDKs or optional production drivers (those live behind `cabal.project.drivers`).
- Do not add `.hs-boot` files or orphan instances.
- Do not modify existing SQL migrations (`0001..0009` in PostgreSQL or SQLite); add new ordered migrations with matching SQLite companions when schema changes are needed.

## License

By contributing, you agree that your contributions will be licensed under the MIT License (see [LICENSE](LICENSE)).
