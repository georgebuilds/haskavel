<script setup lang="ts">
import { Head, Link, useForm } from "@inertiajs/vue3";
import FieldError from "../../components/FieldError.vue";
import type { DecimalIntString, IsoDate } from "../../generated/scalars";
import type { CreatePostInput, PostCreateProps } from "../../generated/types";
import { routes } from "../../generated/routes";

const props = defineProps<PostCreateProps>();

const form = useForm({
  title: "",
  subtitle: "",
  embargoDate: "",
  wordBudget: props.defaultWordBudget,
  body: "",
});

function buildPayload(trimmedBudget: DecimalIntString): CreatePostInput {
  const trimmedSub = form.subtitle.trim();
  const trimmedEmbargo = form.embargoDate.trim();
  return {
    title: form.title,
    subtitle: trimmedSub.length > 0 ? trimmedSub : null,
    embargoDate: trimmedEmbargo.length > 0 ? (trimmedEmbargo as IsoDate) : null,
    body: form.body,
    wordBudget: trimmedBudget,
  };
}

function submitCreate(): void {
  const trimmedBudget = form.wordBudget.trim();
  if (!/^-?\d+$/.test(trimmedBudget)) {
    form.setError("wordBudget", "Word budget must be a whole number.");
    return;
  }
  form.clearErrors("wordBudget");
  form
    .transform(() => buildPayload(trimmedBudget as DecimalIntString))
    .post(routes.posts.store().url, {
      preserveState: true,
    });
}
</script>

<template>
  <Head title="Create post" />

  <form class="lh-form" @submit.prevent="submitCreate">
    <div class="lh-form-header">
      <h1>Create post</h1>
      <Link class="lh-back-link" :href="routes.posts.index().url">
        Back to all posts
      </Link>
    </div>

    <div class="lh-field">
      <label class="lh-label" for="create-title">Title</label>
      <input id="create-title" v-model="form.title" type="text" required />
      <FieldError id="create-title-error" :message="form.errors.title" />
    </div>

    <div class="lh-field">
      <label class="lh-label" for="create-subtitle">Subtitle</label>
      <input id="create-subtitle" v-model="form.subtitle" type="text" />
      <FieldError id="create-subtitle-error" :message="form.errors.subtitle" />
    </div>

    <div class="lh-field">
      <label class="lh-label" for="create-embargo">
        Embargo date (ISO YYYY-MM-DD)
      </label>
      <input id="create-embargo" v-model="form.embargoDate" type="date" />
      <FieldError
        id="create-embargo-error"
        :message="form.errors.embargoDate"
      />
    </div>

    <div class="lh-field">
      <label class="lh-label" for="create-budget">Word budget</label>
      <input
        id="create-budget"
        v-model="form.wordBudget"
        type="text"
        inputmode="numeric"
        required
      />
      <FieldError id="create-budget-error" :message="form.errors.wordBudget" />
    </div>

    <div class="lh-field">
      <label class="lh-label" for="create-body">Body markdown</label>
      <textarea id="create-body" v-model="form.body" rows="8" />
      <FieldError id="create-body-error" :message="form.errors.body" />
    </div>

    <div class="lh-form-footer">
      <span class="lh-status-badge">Initial status: {{ props.defaultStatus.tag }}</span>
      <button
        type="submit"
        class="lh-btn lh-btn-primary"
        :disabled="form.processing"
      >
        Create post
      </button>
    </div>
  </form>
</template>
