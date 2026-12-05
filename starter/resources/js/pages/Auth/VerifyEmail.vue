<script setup lang="ts">
import { Head, Link, useForm } from "@inertiajs/vue3";
import type { EmptyBody, VerifyEmailProps } from "../../generated/types";
import { routes } from "../../generated/routes";

const props = defineProps<VerifyEmailProps>();

const resendForm = useForm<EmptyBody>({});
const logoutForm = useForm<EmptyBody>({});

function submitResend(): void {
  resendForm.post(routes.auth.verifyResend().url);
}

function submitLogout(): void {
  logoutForm.post(routes.auth.logout().url);
}
</script>

<template>
  <Head title="Verify email" />

  <section class="lh-card">
    <div class="lh-header-row">
      <h1>Verify your email address</h1>
      <span class="lh-status-badge">
        {{ props.verified ? "Verified" : "Pending verification" }}
      </span>
    </div>

    <p class="lh-muted">Signed in as {{ props.email }}.</p>

    <template v-if="props.verified">
      <p>Your email address has been verified.</p>
      <Link class="lh-btn lh-btn-primary" :href="routes.posts.index().url">
        Continue to posts
      </Link>
    </template>

    <template v-else>
      <p>
        Check your inbox for a single-use verification link before creating new
        posts.
      </p>
      <div class="lh-actions">
        <button
          type="button"
          class="lh-btn lh-btn-primary"
          :disabled="resendForm.processing"
          @click="submitResend"
        >
          Resend verification email
        </button>
        <button
          type="button"
          class="lh-btn lh-btn-secondary"
          :disabled="logoutForm.processing"
          @click="submitLogout"
        >
          Sign out
        </button>
      </div>
    </template>
  </section>
</template>
