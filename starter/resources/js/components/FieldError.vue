<script setup lang="ts">
const props = defineProps<{
  id?: string | undefined;
  message?: string | undefined;
}>();
</script>

<template>
  <p v-if="props.message" :id="props.id" class="lh-error" role="alert">
    {{ props.message }}
  </p>
</template>
