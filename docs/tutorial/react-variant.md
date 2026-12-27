---
description: Follow the 7-chapter Team Publishing Tutorial using React 19 and TypeScript via haskavel new --frontend react.
---

# Team Publishing Tutorial: React 19 Variant

Every Haskell chapter of the [Team Publishing Tutorial](/tutorial/) (migrations, Argon2id auth, smart constructors, policies, uploads, typed mail, and testing) works identically with React 19 because `haskavel-inertia` and `haskavel contract:generate` produce framework-neutral HTTP envelopes and TypeScript contracts.

## Chapter-by-chapter mapping

1. **Chapter 1 (Setup and migrations):** Replace the initial scaffold command with:
   ```sh
   haskavel new team-publishing --frontend react
   cd team-publishing
   npm install
   haskavel migrate
   haskavel dev
   ```
   Verify `resources/js/app.tsx` and `resources/js/pages/Posts/{Index,Create,Edit}.tsx`. With a source-generated Vite 8 starter, check the React Refresh preamble import in `resources/js/app.tsx`.

2. **Chapter 2 (Accounts and session auth):** Add your `Login.tsx`, `Register.tsx`, `ForgotPassword.tsx`, `ResetPassword.tsx`, and `VerifyEmail.tsx` pages under `resources/js/pages/Auth/` using `useForm` from `@inertiajs/react` and the generated `routes.auth.*` helpers. Session cookies, CSRF tokens, and privilege-change session rotation work unchanged.

3. **Chapter 3 (Validation, smart types, and Patch):** Use `resources/js/hooks/usePatchForm.ts` inside `Posts/Edit.tsx` to bind nullable `Patch` fields (`subtitle`, `embargoDate`, `body`). Untouched fields are omitted (`keep`), explicit clears send `null` (`clear`), and edits send the new value (`set`), producing byte-identical JSON payloads to the reference starter's Vue `usePatchForm` composable (`starter/resources/js/composables/usePatchForm.ts`).

4. **Chapter 4 (Policies and browser security):** Keep all authorization checks on the server (`Access` combinators + `Policies.Post` + `Actions.Posts`). Never use `dangerouslySetInnerHTML` in TSX pages.

5. **Chapter 5 (File uploads and local storage):** Submit multipart `FormData` uploads through Inertia `useForm` / `router.post` (which automatically sends `X-XSRF-TOKEN`), or attach `X-XSRF-TOKEN` explicitly when using raw `fetch`.

6. **Chapter 6 (Typed mail and dev capture):** `Mailable` templates render server-side with Hamlet and work identically regardless of whether your browser SPA uses Vue 3 or React 19.

7. **Chapter 7 (Testing and verification):** Swap `vue-tsc --noEmit` for `npm run typecheck` (`tsc --noEmit`), and keep `haskavel contract:generate --check`, `haskavel migrate:check-drift`, `haskavel skills:check`, `npm run build`, and `cabal test` unchanged.

## Related pages

- [React 19 and Inertia v3 guide](/guide/react-inertia) covers React Refresh, `usePatchForm`, and strict TSX configuration in depth.
- [Team Publishing Tutorial overview](/tutorial/) has the full 7-chapter backend walkthrough.
