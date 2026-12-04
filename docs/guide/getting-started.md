---
description: Set up the Stage 0 posts demo, fetch a seeded draft, and inspect the Laravel Haskell route inventory.
---

<script setup lang="ts">
import { data } from '../.vitepress/stage-zero.data'
</script>

# Getting started

Run the posts demo from a local copy of the Laravel Haskell repository. This Stage 0 spike lets you explore a small Haskell web app with Laravel-style routes, controllers, and request types.

## Prerequisites

- GHC and `cabal` from [GHCup](https://www.haskell.org/ghcup/) or your existing Haskell toolchain. Make sure the pinned compiler, <code>{{ data.compiler }}</code>, is on your `PATH`. Cabal reads the pin from `spike/stage-0/cabal.project`.
- PostgreSQL client development libraries (`libpq`) for compiling the spike. The in-memory server in this guide does not need a running PostgreSQL service.

## Run the posts app

The spike uses Cabal today, and Square 1.7 plans an Artisan-style CLI for Laravel Haskell under the provisional name `laravel-hs`, with commands including `new`, `dev`, `tinker`, and `route:list`.

From the repository root, start the in-memory demo on port `3000`.

```sh
cd spike/stage-0
PORT=3000 cabal run exe:spike-dev
```

Keep the server running. In a second terminal, fetch the seeded post.

```sh
curl -fsS \
  http://127.0.0.1:3000/api/posts/1
```

The JSON response contains the post with `id` `1`, title `Welcome to Laravel Haskell`, and status `draft`. Stop the server with <kbd>Ctrl</kbd>+<kbd>C</kbd>. Restarting it restores the seed data.

## Inspect the routes

From `spike/stage-0`, run the route inventory. This command works with the demo server stopped.

```sh
cabal run exe:route-list
```

The table shows each declared route's HTTP method, path, name, surface (`web` or `api`), and target. Look for `api.posts.show` to find the route you just tried.

## Follow the request

Open these files relative to `spike/stage-0`.

- In `app/Routes/Api.hs`, `showPost` declares the captured post ID and the JSON response type.
- In `app/Application.hs`, the runtime dispatch matches the request and calls the controller.
- In `app/Http/Controllers/Posts.hs`, `apiShow` reads the post and maps it to a response.
- In `app/Http/Requests/StorePost.hs`, `PostDto` defines the fields that appear in the JSON.
