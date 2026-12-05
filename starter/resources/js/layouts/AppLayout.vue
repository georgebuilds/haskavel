<script setup lang="ts">
import { computed } from "vue";
import { Link, router, usePage } from "@inertiajs/vue3";
import FlashBanner, { type FlashMessages } from "../components/FlashBanner.vue";
import { routes } from "../generated/routes";

interface SharedUser {
  readonly id: string;
  readonly email: string | null;
  readonly displayName: string | null;
  readonly roles: readonly string[];
  readonly emailVerified: boolean;
}

interface SharedPageProps {
  readonly auth?: {
    readonly user: SharedUser | null;
  };
  readonly flash?: FlashMessages;
}

const page = usePage();
const shared = computed(() => page.props as unknown as SharedPageProps);
const currentUser = computed(() => shared.value.auth?.user ?? null);

function submitLogout(): void {
  router.post(routes.auth.logout().url);
}
</script>

<template>
  <div class="lh-shell">
    <header class="lh-topbar">
      <div class="lh-topbar-inner">
        <Link class="lh-brand" :href="routes.posts.index().url">
          Laravel Haskell Editorial
        </Link>
        <nav class="lh-nav" aria-label="Primary">
          <template v-if="currentUser">
            <Link class="lh-nav-link" :href="routes.posts.index().url">Posts</Link>
            <Link class="lh-nav-link" :href="routes.posts.create().url">New post</Link>
            <a class="lh-nav-link" href="/html/posts">HTML companion</a>
            <span class="lh-muted">
              {{ currentUser.displayName ?? currentUser.email ?? currentUser.id }}
            </span>
            <Link
              v-if="!currentUser.emailVerified"
              class="lh-status-badge"
              :href="routes.auth.verifyNotice().url"
            >
              Unverified
            </Link>
            <button type="button" class="lh-btn lh-btn-ghost" @click="submitLogout">
              Sign out
            </button>
          </template>
          <template v-else>
            <Link class="lh-nav-link" :href="routes.auth.loginPage().url">Sign in</Link>
            <Link class="lh-nav-link" :href="routes.auth.registerPage().url">Register</Link>
            <a class="lh-nav-link" href="/html/login">HTML companion</a>
          </template>
        </nav>
      </div>
    </header>

    <FlashBanner :flash="shared.flash" />

    <main id="main-content" class="lh-main">
      <slot />
    </main>
  </div>
</template>
