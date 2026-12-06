<script setup lang="ts">
import { data as pins } from '../toolchain.data'
</script>

<template>
  <aside class="lh-alpha-banner" role="note" aria-label="Pre-1.0 alpha status">
    <div class="lh-alpha-banner-inner">
      <span class="lh-alpha-pill">Pre-1.0 Alpha</span>
      <span class="lh-alpha-copy">
        Pinned toolchain: GHC {{ pins.ghc }}, Cabal {{ pins.cabal }}, PostgreSQL {{ pins.postgres }}, Node {{ pins.node }} · MIT License · Independent Laravel-inspired framework for Haskell.
      </span>
    </div>
  </aside>
</template>
