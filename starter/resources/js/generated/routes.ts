// Generated in resources/js/generated/routes.ts by `laravel-hs contract:generate`
// DO NOT EDIT MANUALLY. Source of truth: Routes.Web and Routes.Api.
import type { AttachmentId, PostId } from "./types";

export interface RouteTarget<M extends "get" | "post" | "put" | "patch" | "delete"> {
  readonly method: M;
  readonly url: string;
}

type QueryValue = string | number | boolean | readonly (string | number | boolean)[] | undefined;

function appendQuery(
  base: string,
  query?: Readonly<Record<string, QueryValue>>,
  flagKeys?: readonly string[],
): string {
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
      if (flagKeys?.includes(key)) {
        if (val) {
          sp.set(key, "true");
        }
      } else {
        sp.set(key, String(val));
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
    auth: {
      login: (): RouteTarget<"post"> => ({ method: "post", url: "/api/auth/login" }),
      me: (): RouteTarget<"get"> => ({ method: "get", url: "/api/auth/me" }),
    },
    posts: {
      destroy: (params: { readonly post: PostId }): RouteTarget<"delete"> => ({ method: "delete", url: `/api/posts/${encodeURIComponent(String(params.post))}` }),
      patch: (params: { readonly post: PostId }): RouteTarget<"patch"> => ({ method: "patch", url: `/api/posts/${encodeURIComponent(String(params.post))}` }),
      publish: (params: { readonly post: PostId }): RouteTarget<"post"> => ({ method: "post", url: `/api/posts/${encodeURIComponent(String(params.post))}/publish` }),
      show: (params: { readonly post: PostId }): RouteTarget<"get"> => ({ method: "get", url: `/api/posts/${encodeURIComponent(String(params.post))}` }),
    },
  },
  auth: {
    forgotPage: (): RouteTarget<"get"> => ({ method: "get", url: "/forgot-password" }),
    forgotSubmit: (): RouteTarget<"post"> => ({ method: "post", url: "/forgot-password" }),
    loginPage: (): RouteTarget<"get"> => ({ method: "get", url: "/login" }),
    loginSubmit: (): RouteTarget<"post"> => ({ method: "post", url: "/login" }),
    logout: (): RouteTarget<"post"> => ({ method: "post", url: "/logout" }),
    registerPage: (): RouteTarget<"get"> => ({ method: "get", url: "/register" }),
    registerSubmit: (): RouteTarget<"post"> => ({ method: "post", url: "/register" }),
    resetPage: (params: { readonly token: string }): RouteTarget<"get"> => ({ method: "get", url: `/reset-password/${encodeURIComponent(String(params.token))}` }),
    resetSubmit: (): RouteTarget<"post"> => ({ method: "post", url: "/reset-password" }),
    verifyConsume: (params: { readonly token: string }): RouteTarget<"get"> => ({ method: "get", url: `/verify-email/${encodeURIComponent(String(params.token))}` }),
    verifyNotice: (): RouteTarget<"get"> => ({ method: "get", url: "/verify-email" }),
    verifyResend: (): RouteTarget<"post"> => ({ method: "post", url: "/verify-email/resend" }),
  },
  posts: {
    attachmentsDestroy: (params: { readonly post: PostId; readonly attachment: AttachmentId }): RouteTarget<"delete"> => ({ method: "delete", url: `/posts/${encodeURIComponent(String(params.post))}/attachments/${encodeURIComponent(String(params.attachment))}` }),
    attachmentsDownload: (params: { readonly post: PostId; readonly attachment: AttachmentId }): RouteTarget<"get"> => ({ method: "get", url: `/posts/${encodeURIComponent(String(params.post))}/attachments/${encodeURIComponent(String(params.attachment))}/download` }),
    attachmentsStore: (params: { readonly post: PostId }): RouteTarget<"post"> => ({ method: "post", url: `/posts/${encodeURIComponent(String(params.post))}/attachments` }),
    create: (): RouteTarget<"get"> => ({ method: "get", url: "/posts/create" }),
    destroy: (params: { readonly post: PostId }): RouteTarget<"delete"> => ({ method: "delete", url: `/posts/${encodeURIComponent(String(params.post))}` }),
    edit: (params: { readonly post: PostId }): RouteTarget<"get"> => ({ method: "get", url: `/posts/${encodeURIComponent(String(params.post))}/edit` }),
    index: (query?: { readonly search?: string; readonly page?: number }): RouteTarget<"get"> => ({ method: "get", url: appendQuery("/posts", query) }),
    publish: (params: { readonly post: PostId }): RouteTarget<"post"> => ({ method: "post", url: `/posts/${encodeURIComponent(String(params.post))}/publish` }),
    store: (): RouteTarget<"post"> => ({ method: "post", url: "/posts" }),
    update: (params: { readonly post: PostId }): RouteTarget<"put"> => ({ method: "put", url: `/posts/${encodeURIComponent(String(params.post))}` }),
  },
} as const;
