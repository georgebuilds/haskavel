<script setup lang="ts">
import { Link } from "@inertiajs/vue3";
import type { PostsIndexProps } from "../../generated/types";
import { routes } from "../../generated/routes";

const props = defineProps<PostsIndexProps>();
</script>

<template>
  <main>
    <h1>Posts</h1>
    <ul>
      <li v-for="post in props.posts" :key="post.id">
        <Link :href="routes.posts.edit({ post: post.id }).url">{{ post.title }}</Link>
      </li>
    </ul>
  </main>
</template>
