<script setup lang="ts">
import { computed, onBeforeUnmount, onMounted, ref } from 'vue'
import { useData } from 'vitepress'
import { data as versionsData } from '../versions.data'

defineProps<{
  mobile?: boolean
}>()

const { page } = useData()
const open = ref(false)
const rootEl = ref<HTMLElement | null>(null)

const currentPageSuffix = computed(() => {
  const rel = page.value.relativePath || 'index.md'
  if (page.value.isNotFound) return ''
  return rel.replace(/(^|\/)index\.md$/, '$1').replace(/\.md$/, '.html')
})

function versionHref(entry: { base: string; isLatest: boolean }): string {
  const normalizedBase = entry.base.endsWith('/') ? entry.base : `${entry.base}/`
  if (!entry.isLatest) {
    return normalizedBase
  }
  return `${normalizedBase}${currentPageSuffix.value}`
}

function toggleMenu(): void {
  open.value = !open.value
}

function closeMenu(): void {
  open.value = false
}

function onDocumentClick(event: MouseEvent): void {
  if (!open.value || !rootEl.value) return
  if (event.target instanceof Node && !rootEl.value.contains(event.target)) {
    open.value = false
  }
}

function onKeydown(event: KeyboardEvent): void {
  if (event.key === 'Escape') {
    open.value = false
  }
}

onMounted(() => {
  document.addEventListener('click', onDocumentClick)
  document.addEventListener('keydown', onKeydown)
})

onBeforeUnmount(() => {
  document.removeEventListener('click', onDocumentClick)
  document.removeEventListener('keydown', onKeydown)
})
</script>

<template>
  <div
    ref="rootEl"
    class="lh-version-nav vp-raw"
    :class="{ 'lh-version-nav-mobile': mobile }"
  >
    <a
      class="lh-api-nav-link"
      :href="versionsData.apiIndexHref"
      target="_self"
    >
      API Reference
    </a>

    <div class="lh-version-switcher">
      <button
        type="button"
        class="lh-version-trigger"
        :aria-expanded="open ? 'true' : 'false'"
        aria-haspopup="menu"
        aria-label="Select documentation version"
        @click="toggleMenu"
      >
        <span>{{ versionsData.currentVersion.label }}</span>
        <span class="lh-version-caret" aria-hidden="true">▾</span>
      </button>

      <ul
        class="lh-version-menu"
        :class="{ 'lh-version-menu-open': open }"
        role="menu"
        aria-label="Documentation versions"
      >
        <li
          v-for="entry in versionsData.versions"
          :key="entry.id"
          role="none"
        >
          <a
            role="menuitem"
            class="lh-version-option"
            :class="{ 'lh-version-option-active': entry.id === versionsData.currentVersionId }"
            :aria-current="entry.id === versionsData.currentVersionId ? 'page' : undefined"
            :href="versionHref(entry)"
            target="_self"
            @click="closeMenu"
          >
            <span>{{ entry.label }}</span>
          </a>
        </li>
      </ul>
    </div>
  </div>
</template>
