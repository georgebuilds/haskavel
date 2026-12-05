<script setup lang="ts">
import { Head, Link, useForm } from "@inertiajs/vue3";
import FieldError from "../../components/FieldError.vue";
import type {
  ForgotPasswordInput,
  ForgotPasswordProps,
} from "../../generated/types";
import { routes } from "../../generated/routes";

defineProps<ForgotPasswordProps>();

const form = useForm<ForgotPasswordInput>({
  email: "",
});

function submitForgotPassword(): void {
  form.post(routes.auth.forgotSubmit().url, {
    preserveState: true,
  });
}
</script>

<template>
  <Head title="Forgot password" />

  <form class="lh-form" @submit.prevent="submitForgotPassword">
    <div class="lh-form-header">
      <h1>Forgot password</h1>
      <Link class="lh-nav-link" :href="routes.auth.loginPage().url">
        Back to sign in
      </Link>
    </div>

    <p class="lh-muted">
      Enter your email address and we will send a single-use password reset link
      if an account matches.
    </p>

    <div class="lh-field">
      <label class="lh-label" for="forgot-email">Email address</label>
      <input
        id="forgot-email"
        v-model="form.email"
        type="email"
        autocomplete="email"
        required
      />
      <FieldError id="forgot-email-error" :message="form.errors.email" />
    </div>

    <div class="lh-form-footer">
      <span class="lh-muted">Reset links expire automatically.</span>
      <button
        type="submit"
        class="lh-btn lh-btn-primary"
        :disabled="form.processing"
      >
        Send reset link
      </button>
    </div>
  </form>
</template>
