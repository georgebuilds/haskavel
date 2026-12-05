<script setup lang="ts">
import { computed, ref } from "vue";
import { Head, Link, router, usePage } from "@inertiajs/vue3";
import FieldError from "../../components/FieldError.vue";
import type { IsoDate } from "../../generated/scalars";
import type {
  PostEditProps,
  PostStatus,
  UpdatePostInput,
} from "../../generated/types";
import { routes } from "../../generated/routes";

type PatchMode = "keep" | "clear" | "set";

const props = defineProps<PostEditProps>();
const page = usePage();

const title = ref<string>(props.post.title);
const subtitleMode = ref<PatchMode>("keep");
const subtitleValue = ref<string>(props.post.subtitle ?? "");
const embargoMode = ref<PatchMode>("keep");
const embargoValue = ref<string>(props.post.embargoDate ?? "");
const wordBudget = ref<string>(props.post.wordBudget);
const body = ref<string>(props.post.body);
const processing = ref<boolean>(false);

const errors = computed<Record<string, string>>(() => {
  const raw = page.props.errors;
  if (raw && typeof raw === "object") {
    return raw as Record<string, string>;
  }
  return {};
});

function describeStatus(status: PostStatus): string {
  switch (status.tag) {
    case "Draft":
      return "Draft";
    case "Scheduled":
      return `Scheduled for ${status.scheduledFor}`;
    case "Published":
      return `Published at ${status.publishedAt} (reviewer ${status.reviewerId})`;
  }
}

function buildUpdatePayload(): UpdatePostInput {
  const base: {
    title: string;
    subtitle?: string | null;
    embargoDate?: IsoDate | null;
    status: PostStatus;
    wordBudget: string;
    body?: string | null;
  } = {
    title: title.value,
    status: props.post.status,
    wordBudget: wordBudget.value,
    body: body.value,
  };

  if (subtitleMode.value === "clear") {
    base.subtitle = null;
  } else if (subtitleMode.value === "set") {
    base.subtitle = subtitleValue.value;
  }

  if (embargoMode.value === "clear") {
    base.embargoDate = null;
  } else if (embargoMode.value === "set" && embargoValue.value.trim().length > 0) {
    base.embargoDate = embargoValue.value.trim() as IsoDate;
  }

  return base;
}

function submitUpdate(): void {
  const target = routes.posts.update({ post: props.post.id });
  const payload: UpdatePostInput = buildUpdatePayload();
  router.put(target.url, payload as unknown as Parameters<typeof router.put>[1], {
    preserveState: true,
    preserveScroll: true,
    onStart: () => {
      processing.value = true;
    },
    onFinish: () => {
      processing.value = false;
    },
  });
}

function deletePost(): void {
  router.delete(routes.posts.destroy({ post: props.post.id }).url);
}
</script>

<template>
  <Head :title="`Edit: ${props.post.title}`" />

  <form class="lh-form" @submit.prevent="submitUpdate">
    <div class="lh-form-header">
      <h1>Edit post: {{ props.post.title }}</h1>
      <Link class="lh-back-link" :href="routes.posts.index().url">
        Back to all posts
      </Link>
    </div>

    <div class="lh-editorial-bar">
      <div>
        <strong>Current status:</strong>
        <span class="lh-status-badge">{{ describeStatus(props.post.status) }}</span>
      </div>
      <span class="lh-muted">Updated {{ props.post.updatedAt }}</span>
    </div>

    <div class="lh-field">
      <label class="lh-label" for="edit-title">Title</label>
      <input id="edit-title" v-model="title" type="text" required />
      <FieldError id="edit-title-error" :message="errors.title" />
    </div>

    <div class="lh-field">
      <label class="lh-label" for="edit-subtitle-mode">Subtitle update mode</label>
      <select id="edit-subtitle-mode" v-model="subtitleMode">
        <option value="keep">Keep existing subtitle</option>
        <option value="set">Set new subtitle</option>
        <option value="clear">Clear subtitle</option>
      </select>
      <input
        v-if="subtitleMode === 'set'"
        id="edit-subtitle"
        v-model="subtitleValue"
        type="text"
        placeholder="New subtitle"
      />
      <FieldError id="edit-subtitle-error" :message="errors.subtitle" />
    </div>

    <div class="lh-field">
      <label class="lh-label" for="edit-embargo-mode">Embargo date update mode</label>
      <select id="edit-embargo-mode" v-model="embargoMode">
        <option value="keep">Keep existing embargo date</option>
        <option value="set">Set new embargo date</option>
        <option value="clear">Clear embargo date</option>
      </select>
      <input
        v-if="embargoMode === 'set'"
        id="edit-embargo"
        v-model="embargoValue"
        type="date"
      />
      <FieldError id="edit-embargo-error" :message="errors.embargoDate" />
    </div>

    <div class="lh-field">
      <label class="lh-label" for="edit-budget">Word budget</label>
      <input id="edit-budget" v-model="wordBudget" type="text" required />
      <FieldError id="edit-budget-error" :message="errors.wordBudget" />
    </div>

    <div class="lh-field">
      <label class="lh-label" for="edit-body">Body markdown</label>
      <textarea id="edit-body" v-model="body" rows="8" />
      <FieldError id="edit-body-error" :message="errors.body" />
    </div>

    <div class="lh-form-footer">
      <div class="lh-actions">
        <Link
          class="lh-btn lh-btn-ghost"
          :href="routes.posts.edit({ post: props.post.id }).url"
        >
          Reload post
        </Link>
        <button
          type="button"
          class="lh-btn lh-btn-danger"
          @click="deletePost"
        >
          Delete post
        </button>
      </div>
      <button
        type="submit"
        class="lh-btn lh-btn-primary"
        :disabled="processing"
      >
        Save changes
      </button>
    </div>
  </form>
</template>
