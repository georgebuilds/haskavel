<script setup lang="ts">
import { Head, Link } from "@inertiajs/vue3";
import type { InertiaErrorProps } from "../../generated/types";
import { routes } from "../../generated/routes";

const props = defineProps<InertiaErrorProps>();
</script>

<template>
  <Head :title="`Error ${props.status}`" />

  <section class="lh-card" role="alert">
    <h1>Error {{ props.status }}</h1>
    <p class="lh-muted">{{ props.message }}</p>
    <p>
      <Link class="lh-btn lh-btn-primary" :href="routes.posts.index().url">
        Return to posts
      </Link>
    </p>
  </section>
</template>
