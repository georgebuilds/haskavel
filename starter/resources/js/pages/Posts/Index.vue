<script setup lang="ts">
import { ref } from "vue";
import { Head, Link, router } from "@inertiajs/vue3";
import type { PostId, PostStatus, PostsIndexProps } from "../../generated/types";
import { routes } from "../../generated/routes";

const props = defineProps<PostsIndexProps>();
const searchTerm = ref<string>(props.filters.search ?? "");

function statusLabel(status: PostStatus): string {
  switch (status.tag) {
    case "Draft":
      return "Draft";
    case "Scheduled":
      return `Scheduled (${status.scheduledFor})`;
    case "Published":
      return `Published (${status.publishedAt})`;
  }
}

function submitSearch(): void {
  const trimmed = searchTerm.value.trim();
  const target =
    trimmed.length > 0
      ? routes.posts.index({ search: trimmed })
      : routes.posts.index();
  router.get(
    target.url,
    {},
    {
      only: ["posts", "pagination", "filters"],
      preserveState: true,
      replace: true,
    },
  );
}

function resetSearch(): void {
  searchTerm.value = "";
  router.get(
    routes.posts.index().url,
    {},
    {
      only: ["posts", "pagination", "filters"],
      preserveState: true,
      replace: true,
    },
  );
}

function pageUrl(targetPage: number): string {
  const activeSearch = props.filters.search;
  if (activeSearch && activeSearch.length > 0) {
    return routes.posts.index({ search: activeSearch, page: targetPage }).url;
  }
  return routes.posts.index({ page: targetPage }).url;
}

function deletePost(postId: PostId): void {
  router.delete(routes.posts.destroy({ post: postId }).url, {
    preserveScroll: true,
  });
}
</script>

<template>
  <Head title="Posts" />

  <section class="lh-card">
    <div class="lh-header-row">
      <div>
        <h1>Posts</h1>
        <p class="lh-muted">
          Typed Inertia v3 and Vue 3 CRUD powered by generated Haskell contracts.
        </p>
      </div>
      <Link class="lh-btn lh-btn-primary" :href="routes.posts.create().url">
        Create post
      </Link>
    </div>

    <form class="lh-search-form" @submit.prevent="submitSearch">
      <label class="lh-sr-only" for="vue-posts-search">Search posts</label>
      <input
        id="vue-posts-search"
        v-model="searchTerm"
        type="search"
        placeholder="Filter by title..."
      />
      <button type="submit" class="lh-btn lh-btn-secondary">Filter</button>
      <button
        v-if="props.filters.search"
        type="button"
        class="lh-btn lh-btn-ghost"
        @click="resetSearch"
      >
        Reset
      </button>
    </form>

    <div
      v-if="props.posts.length === 0"
      class="lh-empty-state"
      data-empty-state="posts"
    >
      <h2>No posts yet</h2>
      <p>Create the first post to populate the publishing index.</p>
      <Link class="lh-btn lh-btn-primary" :href="routes.posts.create().url">
        Create post
      </Link>
    </div>

    <div v-else>
      <table class="lh-table">
        <thead>
          <tr>
            <th>Title</th>
            <th>Author</th>
            <th>Status</th>
            <th>Word budget</th>
            <th>Updated</th>
            <th>Actions</th>
          </tr>
        </thead>
        <tbody>
          <tr v-for="item in props.posts" :key="item.id">
            <td>
              <Link
                class="lh-row-title"
                :href="routes.posts.edit({ post: item.id }).url"
              >
                {{ item.title }}
              </Link>
              <p v-if="item.subtitle" class="lh-row-sub">{{ item.subtitle }}</p>
            </td>
            <td>{{ item.authorName }}</td>
            <td>
              <span class="lh-status-badge">{{ statusLabel(item.status) }}</span>
            </td>
            <td>{{ item.wordBudget }}</td>
            <td>{{ item.updatedAt }}</td>
            <td class="lh-actions">
              <Link
                class="lh-btn lh-btn-ghost"
                :href="routes.posts.edit({ post: item.id }).url"
              >
                Edit
              </Link>
              <button
                type="button"
                class="lh-btn lh-btn-danger"
                @click="deletePost(item.id)"
              >
                Delete
              </button>
            </td>
          </tr>
        </tbody>
      </table>

      <nav class="lh-pagination" aria-label="Pagination">
        <span class="lh-muted">
          Page {{ props.pagination.currentPage }} of
          {{ Math.max(1, props.pagination.totalPages) }}
          ({{ props.pagination.totalCount }} total)
        </span>
        <div class="lh-actions">
          <Link
            v-if="props.pagination.hasPrevPage"
            class="lh-btn lh-btn-ghost"
            :href="pageUrl(props.pagination.currentPage - 1)"
          >
            Previous
          </Link>
          <Link
            v-if="props.pagination.hasNextPage"
            class="lh-btn lh-btn-ghost"
            :href="pageUrl(props.pagination.currentPage + 1)"
          >
            Next
          </Link>
        </div>
      </nav>
    </div>
  </section>
</template>
