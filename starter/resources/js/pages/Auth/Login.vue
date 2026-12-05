<script setup lang="ts">
import { Head, Link, useForm } from "@inertiajs/vue3";
import FieldError from "../../components/FieldError.vue";
import type { LoginInput, LoginProps } from "../../generated/types";
import { routes } from "../../generated/routes";

defineProps<LoginProps>();

const form = useForm<LoginInput>({
  email: "",
  password: "",
});

function submitLogin(): void {
  form.post(routes.auth.loginSubmit().url, {
    preserveState: true,
    onFinish: () => {
      form.reset("password");
    },
  });
}
</script>

<template>
  <Head title="Sign in" />

  <form class="lh-form" @submit.prevent="submitLogin">
    <div class="lh-form-header">
      <h1>Sign in</h1>
      <Link class="lh-nav-link" :href="routes.auth.registerPage().url">
        Create account
      </Link>
    </div>

    <div class="lh-field">
      <label class="lh-label" for="login-email">Email address</label>
      <input
        id="login-email"
        v-model="form.email"
        type="email"
        autocomplete="email"
        required
      />
      <FieldError id="login-email-error" :message="form.errors.email" />
    </div>

    <div class="lh-field">
      <label class="lh-label" for="login-password">Password</label>
      <input
        id="login-password"
        v-model="form.password"
        type="password"
        autocomplete="current-password"
        required
      />
      <FieldError id="login-password-error" :message="form.errors.password" />
    </div>

    <div class="lh-form-footer">
      <Link class="lh-nav-link" :href="routes.auth.forgotPage().url">
        Forgot your password?
      </Link>
      <button
        type="submit"
        class="lh-btn lh-btn-primary"
        :disabled="form.processing"
      >
        Sign in
      </button>
    </div>
  </form>
</template>
