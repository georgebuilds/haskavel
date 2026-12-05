<script setup lang="ts">
import { computed, ref } from "vue";
import { Head, Link, router, usePage } from "@inertiajs/vue3";
import AttachmentPanel from "../../components/AttachmentPanel.vue";
import FieldError from "../../components/FieldError.vue";
import { usePatchForm } from "../../composables/usePatchForm";
import type { DecimalIntString, IsoDate } from "../../generated/scalars";
import type {
  PostEditProps,
  PostStatus,
  UpdatePostInput,
} from "../../generated/types";
import { routes } from "../../generated/routes";

interface PostRequiredFields extends Record<string, unknown> {
  slug: string;
  title: string;
  status: PostStatus;
  wordBudget: DecimalIntString;
  expectedVersion: DecimalIntString;
}

interface PostPatchFields extends Record<string, unknown> {
  subtitle: string;
  embargoDate: IsoDate;
  body: string;
}

const props = defineProps<PostEditProps>();
const page = usePage();

const form = usePatchForm<PostRequiredFields, PostPatchFields>(
  {
    slug: props.post.slug,
    title: props.post.title,
    status: props.post.status,
    wordBudget: props.post.wordBudget,
    expectedVersion: props.post.version,
  },
  {
    subtitle: props.post.subtitle,
    embargoDate: props.post.embargoDate,
    body: props.post.body,
  },
);

const processing = ref<boolean>(false);
const clientWordBudgetError = ref<string | null>(null);

const errors = computed<Record<string, string>>(() => {
  const raw = page.props.errors;
  if (raw && typeof raw === "object") {
    return raw as Record<string, string>;
  }
  return {};
});

const flashError = computed<string | null>(() => {
  const rawFlash = page.props.flash as { error?: string | null } | undefined;
  return rawFlash?.error ?? null;
});

const hasStaleVersionConflict = computed<boolean>(
  () => Boolean(errors.value.version) || form.required.expectedVersion !== props.post.version,
);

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

function syncFromServer(): void {
  form.resetFromServer(
    {
      slug: props.post.slug,
      title: props.post.title,
      status: props.post.status,
      wordBudget: props.post.wordBudget,
      expectedVersion: props.post.version,
    },
    {
      subtitle: props.post.subtitle,
      embargoDate: props.post.embargoDate,
      body: props.post.body,
    },
  );
}

function onSubtitleInput(event: Event): void {
  const target = event.target as HTMLInputElement;
  form.setPatchDraft("subtitle", target.value);
}

function onEmbargoInput(event: Event): void {
  const target = event.target as HTMLInputElement;
  const trimmed = target.value.trim();
  if (trimmed.length === 0) {
    form.clearPatchField("embargoDate");
  } else {
    form.setPatchDraft("embargoDate", trimmed as IsoDate);
  }
}

function onBodyInput(event: Event): void {
  const target = event.target as HTMLTextAreaElement;
  form.setPatchDraft("body", target.value);
}

function submitUpdate(): void {
  const trimmedBudget = form.required.wordBudget.trim();
  if (!/^-?\d+$/.test(trimmedBudget)) {
    clientWordBudgetError.value = "Word budget must be a whole number.";
    return;
  }
  clientWordBudgetError.value = null;
  form.required.wordBudget = trimmedBudget as DecimalIntString;
  const target = routes.posts.update({ post: props.post.id });
  const payload: UpdatePostInput = form.toPayload();
  router.put(target.url, payload as unknown as Parameters<typeof router.put>[1], {
    preserveState: true,
    preserveScroll: true,
    onStart: () => {
      processing.value = true;
    },
    onSuccess: () => {
      if (!errors.value.version && Object.keys(errors.value).length === 0) {
        syncFromServer();
      }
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

    <div
      v-if="hasStaleVersionConflict"
      class="lh-flash lh-flash-err"
      role="alert"
    >
      <p>{{ flashError ?? errors.version ?? "A newer version of this post was saved." }}</p>
      <button
        type="button"
        class="lh-btn lh-btn-ghost"
        @click="syncFromServer"
      >
        Load latest server version (v{{ props.post.version }})
      </button>
    </div>

    <div class="lh-editorial-bar">
      <div>
        <strong>Current status:</strong>
        <span class="lh-status-badge">{{ describeStatus(props.post.status) }}</span>
      </div>
      <span class="lh-muted">
        Version {{ props.post.version }} · Updated {{ props.post.updatedAt }}
      </span>
    </div>

    <div class="lh-field">
      <label class="lh-label" for="edit-slug">URL Slug</label>
      <input id="edit-slug" v-model="form.required.slug" type="text" required />
      <FieldError id="edit-slug-error" :message="errors.slug" />
    </div>

    <div class="lh-field">
      <label class="lh-label" for="edit-title">Title</label>
      <input id="edit-title" v-model="form.required.title" type="text" required />
      <FieldError id="edit-title-error" :message="errors.title" />
    </div>

    <div class="lh-field">
      <label class="lh-label" for="edit-subtitle">
        Subtitle ({{ form.patchStateOf("subtitle").tag }})
      </label>
      <input
        id="edit-subtitle"
        :value="form.drafts.subtitle ?? ''"
        type="text"
        placeholder="Optional subtitle"
        :disabled="form.cleared.subtitle"
        @input="onSubtitleInput"
      />
      <div class="lh-actions">
        <button
          type="button"
          class="lh-btn lh-btn-ghost"
          @click="form.clearPatchField('subtitle')"
        >
          Clear subtitle
        </button>
        <button
          type="button"
          class="lh-btn lh-btn-ghost"
          @click="form.restorePatchField('subtitle')"
        >
          Keep original
        </button>
      </div>
      <FieldError id="edit-subtitle-error" :message="errors.subtitle" />
    </div>

    <div class="lh-field">
      <label class="lh-label" for="edit-embargo">
        Embargo date ({{ form.patchStateOf("embargoDate").tag }})
      </label>
      <input
        id="edit-embargo"
        :value="form.drafts.embargoDate ?? ''"
        type="date"
        :disabled="form.cleared.embargoDate"
        @input="onEmbargoInput"
      />
      <div class="lh-actions">
        <button
          type="button"
          class="lh-btn lh-btn-ghost"
          @click="form.clearPatchField('embargoDate')"
        >
          Clear embargo date
        </button>
        <button
          type="button"
          class="lh-btn lh-btn-ghost"
          @click="form.restorePatchField('embargoDate')"
        >
          Keep original
        </button>
      </div>
      <FieldError id="edit-embargo-error" :message="errors.embargoDate" />
    </div>

    <div class="lh-field">
      <label class="lh-label" for="edit-budget">Word budget</label>
      <input
        id="edit-budget"
        v-model="form.required.wordBudget"
        type="text"
        inputmode="numeric"
        required
      />
      <FieldError
        id="edit-budget-error"
        :message="clientWordBudgetError ?? errors.wordBudget"
      />
    </div>

    <div class="lh-field">
      <label class="lh-label" for="edit-body">Body markdown</label>
      <textarea
        id="edit-body"
        :value="form.drafts.body ?? ''"
        rows="8"
        @input="onBodyInput"
      />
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

  <AttachmentPanel
    :post-id="props.post.id"
    :attachments="props.attachments"
    :max-attachment-bytes="props.maxAttachmentBytes"
    :allowed-attachment-mimes="props.allowedAttachmentMimes"
  />
</template>
