---
description: Set up the Stage 0 posts demo, run the GHCi reload server and pure REPL, and inspect the Laravel Haskell route inventory.
---

<script setup lang="ts">
import { data } from '../.vitepress/stage-zero.data'
</script>

# Getting started

Run the posts demo from a local copy of the Laravel Haskell repository. This Stage 0 spike lets you explore a small Haskell web app with Laravel-style routes, controllers, request types, and a supervised GHCi reload loop.

## Prerequisites

- GHC and `cabal` from [GHCup](https://www.haskell.org/ghcup/) or your existing Haskell toolchain. Make sure the pinned compiler, <code>{{ data.compiler }}</code>, is on your `PATH`. Cabal reads the pin from `spike/stage-0/cabal.project`.
- PostgreSQL client development libraries (`libpq`) for compiling the spike, plus a running local PostgreSQL database reachable via `DATABASE_URL` when running `spike-dev` or `spike-app`. Pure REPL sessions (`cabal repl lib:spike-app`) and `route-list` do not require PostgreSQL to be running.

## Run the posts app

The spike uses Cabal today, and Square 1.7 plans an Artisan-style CLI for Laravel Haskell under the provisional name `laravel-hs`, with commands including `new`, `dev`, `tinker`, and `route:list`.

Copy the sample environment file or export `DATABASE_URL` (defaults live in `spike/stage-0/.env.example`), then start the supervised GHCi reload server on port `3000`.

```sh
cd spike/stage-0
cp .env.example .env
PORT=3000 cabal run exe:spike-dev
```

`spike-dev` binds `http://127.0.0.1:3000` once, keeps a PostgreSQL connection pool inside `BootStore` across compatible edits, watches `app/`, `resources/views/`, and `.env`, and exposes live reload state at `GET /__dev/reload-status`. Set `DEV_ON_COMPILE_ERROR=pause` (default, HTTP `503` diagnostic) or `DEV_ON_COMPILE_ERROR=serve-stale` (explicit header and warning banner) to control compile-error behavior.

Keep the server running. In a second terminal, fetch the seeded post.

```sh
curl -fsS \
  http://127.0.0.1:3000/api/posts/1
```

The JSON response contains the post with `id` `1`, title `Welcome to Laravel Haskell`, and status `draft`. Stop the server with <kbd>Ctrl</kbd>+<kbd>C</kbd>, which drains in-flight requests, closes the PostgreSQL pool, and shuts down the child GHCi process group cleanly.

## Explore domain rules in the REPL

Load the shared `app/` library directly in GHCi without starting the web server or connecting to PostgreSQL:

```sh
cd spike/stage-0
cabal repl lib:spike-app
```

Inside GHCi, pure domain functions such as `Domain.Posts.mkPostTitle` and `Domain.Posts.publishPost` run immediately. For scoped database checks, `Application.runTinker` acquires a small pool via `bracket` and releases every connection before returning to the prompt.

## Inspect the routes

From `spike/stage-0`, run the route inventory. This command works with the demo server and PostgreSQL stopped.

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
