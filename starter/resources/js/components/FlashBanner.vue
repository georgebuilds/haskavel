<script setup lang="ts">
export interface FlashMessages {
  readonly success?: string | null;
  readonly notice?: string | null;
  readonly error?: string | null;
}

const props = defineProps<{
  flash?: FlashMessages | undefined;
}>();
</script>

<template>
  <div v-if="props.flash?.success" class="lh-flash lh-flash-ok" role="status">
    {{ props.flash.success }}
  </div>
  <div v-if="props.flash?.notice" class="lh-flash lh-flash-notice" role="status">
    {{ props.flash.notice }}
  </div>
  <div v-if="props.flash?.error" class="lh-flash lh-flash-err" role="alert">
    {{ props.flash.error }}
  </div>
</template>
