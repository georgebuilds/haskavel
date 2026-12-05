<script setup lang="ts">
import { computed } from "vue";
import { Link, usePage } from "@inertiajs/vue3";
import FlashBanner, { type FlashMessages } from "../components/FlashBanner.vue";
import { routes } from "../generated/routes";

interface SharedPageProps {
  readonly auth?: {
    readonly user: {
      readonly id: string;
      readonly roles: readonly string[];
    } | null;
  };
  readonly flash?: FlashMessages;
}

const page = usePage();
const shared = computed(() => page.props as unknown as SharedPageProps);
</script>

<template>
  <div class="lh-shell">
    <header class="lh-topbar">
      <div class="lh-topbar-inner">
        <Link class="lh-brand" :href="routes.posts.index().url">
          Laravel Haskell Editorial
        </Link>
        <nav class="lh-nav" aria-label="Primary">
          <Link class="lh-nav-link" :href="routes.posts.index().url">Posts</Link>
          <Link class="lh-nav-link" :href="routes.posts.create().url">New post</Link>
          <a class="lh-nav-link" href="/html/posts">HTML companion</a>
          <span v-if="shared.auth?.user" class="lh-muted">
            User {{ shared.auth.user.id }}
          </span>
        </nav>
      </div>
    </header>

    <FlashBanner :flash="shared.flash" />

    <main id="main-content" class="lh-main">
      <slot />
    </main>
  </div>
</template>
