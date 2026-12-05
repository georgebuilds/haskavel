import type { PostDto, UpdatePostInput, UserId } from "../../../../resources/js/generated/types";
import { routes } from "../../../../resources/js/generated/routes";

// 1. Missing required path parameter `post` -> TS2345
export const missingParamTarget = routes.posts.edit({});

// 2. Nominal branded ID mismatch: UserId passed where PostId is required -> TS2345
export function wrongBrandCall(userId: UserId) {
  return routes.posts.edit({ post: userId });
}

// 3. Explicit undefined assigned to optional Patch property under exactOptionalPropertyTypes -> TS2322
export const undefinedSubtitlePatch: UpdatePostInput = {
  slug: "broken-patch",
  title: "Broken patch",
  subtitle: undefined,
  status: { tag: "Draft" },
  wordBudget: "100",
  expectedVersion: "1",
};

// 4. Non-existent field on PostDto -> TS2339
export function readMissingField(post: PostDto): string {
  return post.nonExistentField;
}
