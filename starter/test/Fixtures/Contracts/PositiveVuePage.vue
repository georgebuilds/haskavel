<script setup lang="ts">
import type { PostEditProps } from "../../../resources/js/generated/types";
import { routes } from "../../../resources/js/generated/routes";

const props = defineProps<PostEditProps>();
const editTarget = routes.posts.edit({ post: props.post.id });
</script>

<template>
  <article>
    <h1>{{ props.post.title }}</h1>
    <p>{{ editTarget.url }}</p>
  </article>
</template>
