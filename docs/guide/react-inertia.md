---
description: Build a React 19 and TypeScript Inertia v3 application on Haskavel using haskavel new --frontend react, shared generated contracts, usePatchForm, and Vite 8 React Refresh.
---

# React 19 and Inertia v3

Haskavel's server adapter (`haskavel-inertia`) and single-source TypeScript contract generator (`Haskavel.Contract.TypeScript`) are completely frontend-framework agnostic. While Vue 3 (`--frontend vue`) remains the default starter, you can scaffold a React 19 + TypeScript + Vite 8 application over the exact same Haskell controllers, routes, and generated contracts with `--frontend react`.

## Scaffold a React 19 application

Pass `--frontend react` to `haskavel new`:

```sh
haskavel new my-react-app --frontend react --json
cd my-react-app
npm install
haskavel migrate
haskavel dev
```

The `--frontend react` preset keeps every backend module, SQL migration, Hamlet companion view, and generated contract file identical to the default starter while writing a React 19 frontend stack:

- **`package.json`**: `react` (`^19.1.0`), `react-dom` (`^19.1.0`), `@inertiajs/react` (`^3.11.0`, aligned with `@inertiajs/vue3`), `@vitejs/plugin-react`, `vite` (`^6.0.5`), and `typescript` (`^5.9.3`), with `"typecheck": "tsc --noEmit"` and `"build": "vite build"`.
- **`tsconfig.json`**: enables `"jsx": "react-jsx"`, `"strict": true`, `"exactOptionalPropertyTypes": true`, `"noUncheckedIndexedAccess": true`, and `"skipLibCheck": true`, explicitly including `"resources/js/**/*.ts"` and `"resources/js/**/*.tsx"` so every TSX page is type-checked.
- **`vite.config.ts` and `app/Config.hs`**: configure `@vitejs/plugin-react` with entry `"resources/js/app.tsx"` and manifest output at `"public/build/manifest.json"`.
- **`resources/js/app.tsx` and `resources/js/pages/**/*.tsx`**: wire `createInertiaApp` and React 19 `createRoot`, shared `AppLayout.tsx`, `FieldError.tsx`, `FlashBanner.tsx`, `Posts/{Index,Create,Edit}.tsx`, `Errors/Status.tsx`, and `resources/js/hooks/usePatchForm.ts`.

## Shared contracts and 3-state `Patch` forms

Running `haskavel contract:generate` emits the exact same four framework-neutral TypeScript modules (`scalars.ts`, `patch.ts`, `types.ts`, `routes.ts`) for both Vue 3 and React 19 projects.

The generated React hook `resources/js/hooks/usePatchForm.ts` mirrors the reference starter's Vue 3 composable (`starter/resources/js/composables/usePatchForm.ts`) 1:1 on top of `diffNullableField` and `applyPatchField` from `resources/js/generated/patch.ts`:

- Untouched nullable fields (`tag: "keep"`) are omitted from the JSON body.
- Cleared fields (`tag: "clear"`, whether clicked explicitly or emptied) serialize as explicit `null`.
- Modified fields (`tag: "set"`) serialize with their updated value.

```tsx snippet=tsx-01-inertia-patch-form
import { Head, Link, router } from "@inertiajs/react";
import { type FormEvent, useState } from "react";
import { applyPatchField, diffNullableField } from "@/generated/patch";
import { routes } from "@/generated/routes";
import type { PostEditProps, UpdatePostInput } from "@/generated/types";

export function EditPostPatchForm(props: PostEditProps) {
  const [title, setTitle] = useState<string>(props.post.title);
  const [subtitle, setSubtitle] = useState<string | null>(props.post.subtitle);
  const [clearSubtitle, setClearSubtitle] = useState<boolean>(false);

  function submit(event: FormEvent<HTMLFormElement>): void {
    event.preventDefault();
    const payload: Record<string, unknown> = {
      slug: props.post.slug,
      title,
      wordBudget: props.post.wordBudget,
      expectedVersion: props.post.version,
    };
    const subtitlePatch = diffNullableField(props.post.subtitle, subtitle, clearSubtitle);
    applyPatchField(payload, "subtitle", subtitlePatch);
    const typedPayload = payload as unknown as UpdatePostInput;
    router.put(routes.posts.update({ post: props.post.id }).url, { ...typedPayload });
  }

  return (
    <>
      <Head title={`Edit ${props.post.title}`} />
      <form onSubmit={submit}>
        <input value={title} onChange={(e: { target: { value: string } }) => setTitle(e.target.value)} />
        <button type="button" onClick={() => { setClearSubtitle(true); setSubtitle(null); }}>
          Clear subtitle
        </button>
        <Link href={routes.posts.index().url}>Back</Link>
        <button type="submit">Save</button>
      </form>
    </>
  );
}
```

## Vite 8 React Refresh dev preamble

Source-generated starters use Vite 8 with Node.js 22.12+ or 20.19+ on the Node 20 line. The React entry imports `@vitejs/plugin-react/preamble` and loads page modules on demand so React Refresh is ready before they execute. Production uses the standard manifest and excludes the development refresh runtime. The verification script uses Chromium for the Inertia search and reset form and verifies that a page edit hot-reloads without a document reload. Set `CHROME_BIN` if your Chromium executable is outside `PATH` or is named differently from `google-chrome`.

## CSRF and security hygiene in React pages

- **Inertia visits (`router.*` and `useForm`)**: `@inertiajs/react` automatically reads the `XSRF-TOKEN` cookie set by `Haskavel.Web.Session` and sends the `X-XSRF-TOKEN` header on every mutating visit.
- **Raw `fetch` calls**: if you issue a custom `fetch` POST/PUT/PATCH/DELETE (for example a standalone streaming upload), read `csrfToken` from page props or the `XSRF-TOKEN` cookie and send `X-XSRF-TOKEN` explicitly.
- **Zero raw HTML injection**: never use `dangerouslySetInnerHTML` on user-provided content. Render server-validated URLs only when binding `href` attributes (such as branded `ExternalPermalink` values).

## Type-checking and production builds

Run the full frontend verification loop inside your React project:

```sh
# Confirm Haskell contracts match generated TypeScript files
haskavel contract:generate --check --json

# Type-check all generated .ts and .tsx files strictly
npm run typecheck

# Build hashed production assets into public/build/manifest.json
npm run build
```

Because `PostId` and `UserId` are branded TypeScript types (`string & { readonly __brand: "PostId" }`), passing a plain `string`, passing a `UserId` where a `PostId` is required, or omitting a required parameter in `routes.posts.edit({})` fails `tsc --noEmit` immediately with `TS2322` or `TS2345`. (Documentation snippets under `docs/snippets/` run a lightweight ambient-stub smoke check to keep root `starter/package.json` React-free, while `scripts/verify-react-starter.sh` runs full `tsc --noEmit` against real React 19 and `@inertiajs/react` packages in CI.)

## Related pages

- [Frontend, Inertia, and views](/guide/frontend-and-views) covers the shared `haskavel-inertia` protocol, Vite manifest loading, and Hamlet + HTMX companion views.
- [React tutorial variant](/tutorial/react-variant) maps the 7-chapter Team Publishing Tutorial onto `--frontend react`.
- [Validation, smart constructors, and Patch](/guide/validation-and-patches) details 3-state `Patch` semantics on the Haskell backend.
- [haskavel CLI](/reference/cli) documents all `haskavel new` options and JSON output fields.
