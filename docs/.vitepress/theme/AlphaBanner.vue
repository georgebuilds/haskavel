<script setup lang="ts">
import { data as pins } from '../toolchain.data'
</script>

<template>
  <aside class="lh-alpha-banner" role="note" aria-label="Public Beta v0.1 status">
    <div class="lh-alpha-banner-inner">
      <span class="lh-alpha-pill">Public Beta v0.1</span>
      <span class="lh-alpha-copy">
        Pinned toolchain: GHC {{ pins.ghc }}, Cabal {{ pins.cabal }}, PostgreSQL {{ pins.postgres }}, Node {{ pins.node }} · MIT License · Independent Laravel-inspired framework for Haskell.
      </span>
    </div>
  </aside>
</template>
