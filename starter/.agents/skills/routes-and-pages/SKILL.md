---
name: routes-and-pages
description: Use when declaring Servant named routes, WAI mounts, Inertia v3 + Vue 3 pages, or Hamlet + HTMX companion views.
---

# Routes and Pages

## Typed routing (`Haskavel.Routing`)
- Declare browser routes in `app/Routes/Web.hs` (`Routes.Web`) and JSON endpoints in `app/Routes/Api.hs` (`Routes.Api`) using Servant `NamedRoutes`.
- Keep route records cycle-free: `Routes.Web` and `Routes.Api` import request/domain types, never controllers.
- Register mounted WAI sub-apps (`MountedWai`) in `app/Application.hs` and inspect the full table with `haskavel route:list --json`.

## Inertia v3 + Vue 3 pages (`Haskavel.Inertia`)
- Return typed `Page "<Component>" <Props>` values from `WebM` handlers and render pages under `resources/js/pages/`.
- Never hand-code application URLs in Vue components; import generated helpers from `resources/js/generated/routes.ts`.
- Keep CSRF tokens, signed session cookies, and `X-Inertia-Version` handling wired through `InertiaRuntime`.

## Hamlet + HTMX companion views (`Haskavel.Views`)
- Render typed route links through `app/Views/Routes.hs` (`Views.Routes`) and keep `app/Views/Posts.hs` (`Views.Posts`) pure over view models.
- Place compiled Hamlet templates under `resources/views/` and keep HTML escaping enabled by default.
- Do not enable `DEV_RUNTIME_TEMPLATES=1` in `Production`; startup rejects unsafe production defaults.
