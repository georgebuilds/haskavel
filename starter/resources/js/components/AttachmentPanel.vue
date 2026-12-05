<script setup lang="ts">
import { ref } from "vue";
import { router, useForm } from "@inertiajs/vue3";
import type { DecimalIntString } from "../generated/scalars";
import type { AttachmentDto, PostId } from "../generated/types";
import { routes } from "../generated/routes";
import FieldError from "./FieldError.vue";

const props = defineProps<{
  postId: PostId;
  attachments: readonly AttachmentDto[];
  maxAttachmentBytes: DecimalIntString;
  allowedAttachmentMimes: readonly string[];
}>();

const fileInputRef = ref<HTMLInputElement | null>(null);
const form = useForm<{ attachment: File | null }>({
  attachment: null,
});

function onFileChange(event: Event): void {
  const input = event.target as HTMLInputElement;
  form.attachment = input.files?.[0] ?? null;
}

function submitUpload(): void {
  const target = routes.posts.attachmentsStore({ post: props.postId });
  form.post(target.url, {
    forceFormData: true,
    preserveScroll: true,
    onSuccess: () => {
      form.reset("attachment");
      if (fileInputRef.value) {
        fileInputRef.value.value = "";
      }
    },
  });
}

function removeAttachment(att: AttachmentDto): void {
  const target = routes.posts.attachmentsDestroy({
    post: props.postId,
    attachment: att.id,
  });
  router.delete(target.url, { preserveScroll: true });
}

function formatBytes(raw: string): string {
  const n = Number(raw);
  if (!Number.isFinite(n) || n < 1024) return `${raw} B`;
  if (n < 1024 * 1024) return `${(n / 1024).toFixed(1)} KiB`;
  return `${(n / (1024 * 1024)).toFixed(2)} MiB`;
}
</script>

<template>
  <section class="lh-card" aria-labelledby="attachments-heading">
    <h2 id="attachments-heading">Attachments</h2>
    <p class="lh-muted">
      Max size: {{ formatBytes(props.maxAttachmentBytes) }} · Allowed:
      {{ props.allowedAttachmentMimes.join(", ") }}
    </p>
    <form class="lh-form" @submit.prevent="submitUpload" novalidate>
      <div class="lh-field">
        <label class="lh-label" for="post-attachment-input">Attach file</label>
        <input
          id="post-attachment-input"
          ref="fileInputRef"
          name="attachment"
          type="file"
          :accept="props.allowedAttachmentMimes.join(',')"
          @change="onFileChange"
        />
        <progress v-if="form.progress" :value="form.progress.percentage" max="100">
          {{ form.progress.percentage }}%
        </progress>
        <FieldError id="post-attachment-error" :message="form.errors.attachment" />
      </div>
      <button
        type="submit"
        class="lh-btn lh-btn-primary"
        :disabled="form.processing || form.attachment === null"
      >
        {{ form.processing ? "Uploading..." : "Upload attachment" }}
      </button>
    </form>

    <p v-if="props.attachments.length === 0" class="lh-muted">
      No attachments uploaded yet.
    </p>
    <ul v-else>
      <li v-for="att in props.attachments" :key="att.id">
        <a :href="att.downloadUrl">{{ att.originalFilename }}</a>
        <span> ({{ att.contentType }}, {{ formatBytes(att.byteSize) }})</span>
        <button
          type="button"
          class="lh-btn lh-btn-danger"
          @click="removeAttachment(att)"
        >
          Delete
        </button>
      </li>
    </ul>
  </section>
</template>
