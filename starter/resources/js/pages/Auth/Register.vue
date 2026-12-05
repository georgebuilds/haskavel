<script setup lang="ts">
import { Head, Link, useForm } from "@inertiajs/vue3";
import FieldError from "../../components/FieldError.vue";
import type { RegisterInput, RegisterProps } from "../../generated/types";
import { routes } from "../../generated/routes";

defineProps<RegisterProps>();

const form = useForm<RegisterInput>({
  email: "",
  displayName: "",
  password: "",
  passwordConfirmation: "",
});

function submitRegister(): void {
  form.post(routes.auth.registerSubmit().url, {
    preserveState: true,
    onFinish: () => {
      form.reset("password", "passwordConfirmation");
    },
  });
}
</script>

<template>
  <Head title="Create account" />

  <form class="lh-form" @submit.prevent="submitRegister">
    <div class="lh-form-header">
      <h1>Create account</h1>
      <Link class="lh-nav-link" :href="routes.auth.loginPage().url">
        Already have an account?
      </Link>
    </div>

    <div class="lh-field">
      <label class="lh-label" for="register-display-name">Display name</label>
      <input
        id="register-display-name"
        v-model="form.displayName"
        type="text"
        autocomplete="name"
        required
      />
      <FieldError
        id="register-display-name-error"
        :message="form.errors.displayName"
      />
    </div>

    <div class="lh-field">
      <label class="lh-label" for="register-email">Email address</label>
      <input
        id="register-email"
        v-model="form.email"
        type="email"
        autocomplete="email"
        required
      />
      <FieldError id="register-email-error" :message="form.errors.email" />
    </div>

    <div class="lh-field">
      <label class="lh-label" for="register-password">Password</label>
      <input
        id="register-password"
        v-model="form.password"
        type="password"
        autocomplete="new-password"
        required
      />
      <p class="lh-help">Use at least 12 characters.</p>
      <FieldError
        id="register-password-error"
        :message="form.errors.password"
      />
    </div>

    <div class="lh-field">
      <label class="lh-label" for="register-password-confirmation">
        Confirm password
      </label>
      <input
        id="register-password-confirmation"
        v-model="form.passwordConfirmation"
        type="password"
        autocomplete="new-password"
        required
      />
      <FieldError
        id="register-password-confirmation-error"
        :message="form.errors.passwordConfirmation"
      />
    </div>

    <div class="lh-form-footer">
      <Link class="lh-nav-link" :href="routes.auth.loginPage().url">
        Back to sign in
      </Link>
      <button
        type="submit"
        class="lh-btn lh-btn-primary"
        :disabled="form.processing"
      >
        Create account
      </button>
    </div>
  </form>
</template>
