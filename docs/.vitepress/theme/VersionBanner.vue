<script setup lang="ts">
import { computed } from 'vue'
import { useData } from 'vitepress'
import { data as versionsData } from '../versions.data'

const { page } = useData()

const isSnapshot = computed(() => !versionsData.currentVersion.isLatest)

const latestPageHref = computed(() => {
  const rel = page.value.relativePath || 'index.md'
  const htmlPath = rel.replace(/(^|\/)index\.md$/, '$1').replace(/\.md$/, '.html')
  return `${versionsData.latestBase}${htmlPath}`
})
</script>

<template>
  <aside
    v-if="isSnapshot"
    class="lh-version-banner vp-raw"
    role="note"
    aria-label="Documentation snapshot notice"
  >
    <span class="lh-version-banner-pill">Snapshot {{ versionsData.currentVersion.id }}</span>
    <span class="lh-version-banner-copy">
      Snapshot {{ versionsData.currentVersion.id }} ({{ versionsData.currentVersion.packageVersion ?? versionsData.packageVersion }}): You are reading a pinned documentation snapshot.
    </span>
    <a class="lh-version-banner-link" :href="latestPageHref" target="_self">
      View latest documentation
    </a>
  </aside>
</template>
