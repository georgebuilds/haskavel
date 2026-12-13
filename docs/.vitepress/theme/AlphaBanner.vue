<script setup lang="ts">
import { data as pins } from '../toolchain.data'
import { data as versions } from '../versions.data'
</script>

<template>
  <aside class="lh-alpha-banner" role="note" aria-label="Release status">
    <div class="lh-alpha-banner-inner">
      <span class="lh-alpha-pill">Recommended prerelease · v{{ versions.recommendedVersion }}</span>
      <span class="lh-alpha-copy">
        Pinned toolchain: GHC {{ pins.ghc }}, Cabal {{ pins.cabal }}, PostgreSQL {{ pins.postgres }}, Node {{ pins.node }} · MIT License · Independent Laravel-inspired framework for Haskell.
      </span>
    </div>
  </aside>
</template>
