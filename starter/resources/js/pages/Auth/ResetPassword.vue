<script setup lang="ts">
import { Head, Link, useForm } from "@inertiajs/vue3";
import FieldError from "../../components/FieldError.vue";
import type {
  ResetPasswordInput,
  ResetPasswordProps,
} from "../../generated/types";
import { routes } from "../../generated/routes";

const props = defineProps<ResetPasswordProps>();

const form = useForm<ResetPasswordInput>({
  token: props.token,
  password: "",
  passwordConfirmation: "",
});

function submitResetPassword(): void {
  form.post(routes.auth.resetSubmit().url, {
    preserveState: true,
    onFinish: () => {
      form.reset("password", "passwordConfirmation");
    },
  });
}
</script>

<template>
  <Head title="Reset password" />

  <form class="lh-form" @submit.prevent="submitResetPassword">
    <div class="lh-form-header">
      <h1>Reset password</h1>
      <Link class="lh-nav-link" :href="routes.auth.loginPage().url">
        Back to sign in
      </Link>
    </div>

    <FieldError id="reset-token-error" :message="form.errors.token" />

    <div class="lh-field">
      <label class="lh-label" for="reset-password">New password</label>
      <input
        id="reset-password"
        v-model="form.password"
        type="password"
        autocomplete="new-password"
        required
      />
      <p class="lh-help">Use at least 12 characters.</p>
      <FieldError id="reset-password-error" :message="form.errors.password" />
    </div>

    <div class="lh-field">
      <label class="lh-label" for="reset-password-confirmation">
        Confirm new password
      </label>
      <input
        id="reset-password-confirmation"
        v-model="form.passwordConfirmation"
        type="password"
        autocomplete="new-password"
        required
      />
      <FieldError
        id="reset-password-confirmation-error"
        :message="form.errors.passwordConfirmation"
      />
    </div>

    <div class="lh-form-footer">
      <span class="lh-muted">
        Updating your password signs out all other active sessions.
      </span>
      <button
        type="submit"
        class="lh-btn lh-btn-primary"
        :disabled="form.processing"
      >
        Update password
      </button>
    </div>
  </form>
</template>
