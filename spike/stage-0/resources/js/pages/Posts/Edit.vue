<script setup lang="ts">
import { computed, ref } from "vue";
import { Link, router } from "@inertiajs/vue3";
import type { PostEditProps, UpdatePostInput } from "../../generated/types";
import { routes } from "../../generated/routes";

const props = defineProps<PostEditProps>();

const title = ref(props.post.title);
const subtitleMode = ref<"keep" | "clear" | "set">("keep");
const subtitleText = ref(props.post.subtitle ?? "");
const wordBudget = ref(props.post.wordBudget);

const targetRoute = computed(() => routes.posts.update({ post: props.post.id }));
const selfEditRoute = computed(() => routes.posts.edit({ post: props.post.id }));

function buildPayload(): UpdatePostInput {
  const base: UpdatePostInput = {
    title: title.value,
    status: props.post.status,
    wordBudget: wordBudget.value,
  };
  if (subtitleMode.value === "clear") {
    return { ...base, subtitle: null };
  }
  if (subtitleMode.value === "set") {
    return { ...base, subtitle: subtitleText.value };
  }
  return base;
}

function savePost(): void {
  router.visit(targetRoute.value.url, {
    method: targetRoute.value.method,
    data: buildPayload() as never,
    preserveScroll: true,
  });
}
</script>

<template>
  <main>
    <p v-if="props.flash.success" role="status">{{ props.flash.success }}</p>
    <h1>Edit post {{ props.post.id }}</h1>

    <form @submit.prevent="savePost">
      <label>
        Title
        <input v-model="title" name="title" type="text" />
      </label>
      <p v-if="props.errors.title" role="alert">{{ props.errors.title }}</p>

      <fieldset>
        <legend>Subtitle patch mode</legend>
        <label><input v-model="subtitleMode" type="radio" value="keep" /> Keep current</label>
        <label><input v-model="subtitleMode" type="radio" value="clear" /> Clear to null</label>
        <label><input v-model="subtitleMode" type="radio" value="set" /> Set new value</label>
        <input v-if="subtitleMode === 'set'" v-model="subtitleText" type="text" />
      </fieldset>

      <p v-if="props.post.status.tag === 'Published'">
        Published at {{ props.post.status.publishedAt }}
      </p>

      <button type="submit">Save changes</button>
      <Link :href="selfEditRoute.url">Reload edit</Link>
      <Link :href="routes.posts.index().url">Back to posts</Link>
    </form>
  </main>
</template>
