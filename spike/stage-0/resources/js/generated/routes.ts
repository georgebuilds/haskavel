// Generated in resources/js/generated/routes.ts by `cabal run contract-gen`
// DO NOT EDIT MANUALLY. Source of truth: Routes.Web and Routes.Api.
import type { PostId } from "./types";

export interface RouteTarget<M extends "get" | "post" | "put" | "patch" | "delete"> {
  readonly method: M;
  readonly url: string;
}

export const routes = {
  api: {
    posts: {
      patch: (params: { readonly post: PostId }): RouteTarget<"patch"> => ({ method: "patch", url: `/api/posts/${encodeURIComponent(params.post)}` }),
      show: (params: { readonly post: PostId }): RouteTarget<"get"> => ({ method: "get", url: `/api/posts/${encodeURIComponent(params.post)}` }),
    },
  },
  posts: {
    edit: (params: { readonly post: PostId }): RouteTarget<"get"> => ({ method: "get", url: `/posts/${encodeURIComponent(params.post)}/edit` }),
    index: (): RouteTarget<"get"> => ({ method: "get", url: "/posts" }),
    update: (params: { readonly post: PostId }): RouteTarget<"put"> => ({ method: "put", url: `/posts/${encodeURIComponent(params.post)}` }),
  },
} as const;
