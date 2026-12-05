## Summary

- What changed and why:

## Verification

- [ ] `cabal build all --ghc-options="-Werror"`
- [ ] `cabal test all --test-show-details=direct --test-option='--skip=Postgres'` (or full PostgreSQL 16 suite when touching DB code)
- [ ] `find packages starter -name '*.hs' -print0 | xargs -0 fourmolu --mode check`
- [ ] Updated affected `docs/` pages and verified with `npm --prefix docs run build` (when changing setup, commands, or user-facing behavior)
