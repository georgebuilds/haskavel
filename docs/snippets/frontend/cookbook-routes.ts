import { routes as starterRoutes, type RouteTarget } from "../../../starter/resources/js/generated/routes";
import type { PostId } from "../../../starter/resources/js/generated/types";

export type { RouteTarget };

export const routes = {
  ...starterRoutes,
  api: {
    ...starterRoutes.api,
    posts: {
      ...starterRoutes.api.posts,
      summary: (params: { readonly post: PostId }): RouteTarget<"get"> => ({
        method: "get",
        url: `/api/posts/${encodeURIComponent(String(params.post))}/summary`,
      }),
    },
  },
} as const;
