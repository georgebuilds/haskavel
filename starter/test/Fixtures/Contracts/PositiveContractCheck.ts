import {
  parseDecimalBigInt,
  parseIsoDate,
  parseRfc3339Utc,
  type WireShape,
} from "../../../resources/js/generated/scalars";
import type {
  ExternalPermalink,
  PostDto,
  PostId,
  PostStatus,
  UpdatePostInput,
} from "../../../resources/js/generated/types";
import { routes } from "../../../resources/js/generated/routes";

export const patchKeepFixture: WireShape<UpdatePostInput> = {
  slug: "starter-contract-proof",
  title: "Starter contract proof",
  status: { tag: "Draft" },
  wordBudget: "1500",
  expectedVersion: "1",
};

export const patchClearFixture: WireShape<UpdatePostInput> = {
  slug: "starter-contract-proof",
  title: "Starter contract proof",
  subtitle: null,
  embargoDate: null,
  status: { tag: "Scheduled", scheduledFor: "2026-12-10T14:00:00Z" },
  wordBudget: "1500",
  expectedVersion: "1",
};

export const publishedPostFixture: WireShape<PostDto> = {
  id: "9007199254740993",
  authorId: "42",
  slug: "laravel-haskell-starter-post",
  title: "Laravel Haskell Starter Post",
  subtitle: "Typed routing and contracts",
  embargoDate: "2026-12-10",
  body: "Single-source contracts keep Haskell and TypeScript aligned.",
  status: {
    tag: "Published",
    publishedAt: "2026-12-04T10:00:00Z",
    reviewerId: "7",
  },
  wordBudget: "9007199254740993",
  version: "1",
  updatedAt: "2026-12-04T10:00:00Z",
};

export const manualOverrideFixture: ExternalPermalink =
  "https://example.test/posts/starter";

export function describePostStatus(status: PostStatus): string {
  switch (status.tag) {
    case "Draft":
      return "draft";
    case "Scheduled":
      return `scheduled:${parseRfc3339Utc(status.scheduledFor).toISOString()}`;
    case "Published":
      return `published:${status.reviewerId}:${parseRfc3339Utc(status.publishedAt).toISOString()}`;
  }
}

export function checkTypedRoutes(postId: PostId): readonly string[] {
  const parts = parseIsoDate("2026-12-10");
  const budget = parseDecimalBigInt("9007199254740993");
  return [
    routes.posts.index().url,
    routes.posts.index({ search: `budget-${budget}-${parts.year}` }).url,
    routes.posts.edit({ post: postId }).url,
    routes.posts.update({ post: postId }).url,
    routes.posts.destroy({ post: postId }).url,
    routes.api.posts.show({ post: postId }).url,
    routes.api.posts.patch({ post: postId }).url,
  ];
}
