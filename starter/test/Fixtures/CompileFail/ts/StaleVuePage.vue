<script setup lang="ts">
import type { PostEditProps, PostId, UpdatePostInput } from "../../../../resources/js/generated/types";
import { routes } from "../../../../resources/js/generated/routes";

const props = defineProps<PostEditProps>();
const brokenTarget = routes.posts.edit({});
const wrongBrand: PostId = props.post.authorId;
const brokenPatch: UpdatePostInput = {
  title: props.post.title,
  subtitle: undefined,
  status: { tag: "Draft" },
  wordBudget: "100",
};
</script>

<template>
  <section>
    <p>{{ props.post.nonExistentField }}</p>
    <p>{{ brokenTarget.url }}</p>
    <p>{{ wrongBrand }}</p>
    <p>{{ brokenPatch.title }}</p>
  </section>
</template>
