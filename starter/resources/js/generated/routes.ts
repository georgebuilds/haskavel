// Generated in resources/js/generated/routes.ts by `laravel-hs contract:generate`
// DO NOT EDIT MANUALLY. Source of truth: Routes.Web and Routes.Api.
import type { PostId } from "./types";

export interface RouteTarget<M extends "get" | "post" | "put" | "patch" | "delete"> {
  readonly method: M;
  readonly url: string;
}

type QueryValue = string | number | boolean | readonly (string | number | boolean)[] | undefined;

function appendQuery(base: string, query?: Readonly<Record<string, QueryValue>>): string {
  if (!query) {
    return base;
  }
  const sp = new URLSearchParams();
  for (const [key, val] of Object.entries(query)) {
    if (val === undefined) {
      continue;
    }
    if (Array.isArray(val)) {
      for (const item of val) {
        sp.append(key, String(item));
      }
    } else if (typeof val === "boolean") {
      if (val) {
        sp.set(key, "true");
      }
    } else {
      sp.set(key, String(val));
    }
  }
  const qs = sp.toString();
  return qs.length > 0 ? `${base}?${qs}` : base;
}

export const routes = {
  api: {
    posts: {
      patch: (params: { readonly post: PostId }): RouteTarget<"patch"> => ({ method: "patch", url: `/api/posts/${encodeURIComponent(String(params.post))}` }),
      show: (params: { readonly post: PostId }): RouteTarget<"get"> => ({ method: "get", url: `/api/posts/${encodeURIComponent(String(params.post))}` }),
    },
  },
  posts: {
    create: (): RouteTarget<"get"> => ({ method: "get", url: "/posts/create" }),
    destroy: (params: { readonly post: PostId }): RouteTarget<"delete"> => ({ method: "delete", url: `/posts/${encodeURIComponent(String(params.post))}` }),
    edit: (params: { readonly post: PostId }): RouteTarget<"get"> => ({ method: "get", url: `/posts/${encodeURIComponent(String(params.post))}/edit` }),
    index: (query?: { readonly search?: string; readonly page?: number }): RouteTarget<"get"> => ({ method: "get", url: appendQuery("/posts", query) }),
    store: (): RouteTarget<"post"> => ({ method: "post", url: "/posts" }),
    update: (params: { readonly post: PostId }): RouteTarget<"put"> => ({ method: "put", url: `/posts/${encodeURIComponent(String(params.post))}` }),
  },
} as const;
