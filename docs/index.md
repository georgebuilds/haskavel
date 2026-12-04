---
layout: home
title: Laravel Haskell
titleTemplate: false
search: false
markdownStyles: false
---

<script setup lang="ts">
import { withBase } from 'vitepress'

const guide = withBase('/guide/getting-started.html')
</script>

<main class="lh-home">
  <section class="lh-hero">
    <div class="lh-hero-copy">
      <p class="lh-stage">Stage 0 spike</p>
      <h1><span>Laravel</span> Haskell</h1>
      <p class="lh-lede">Laravel-inspired web development in Haskell.</p>
      <p class="lh-intro">Run a small posts app and follow a request from a typed route to a JSON response.</p>
      <a class="lh-button" :href="guide">Get started</a>
    </div>
    <div class="lh-example">
      <h2>Inside the posts API</h2>
      <ol class="lh-trace">
        <li><span>Route</span><code>Routes.Api</code></li>
        <li><span>Controller</span><code>apiShow</code></li>
        <li><span>Response</span><code>PostDto</code></li>
      </ol>
    </div>
  </section>
  <section class="lh-explore" aria-labelledby="explore">
    <h2 id="explore">Explore the spike</h2>
    <div class="lh-explore-links">
      <article>
        <h3><a :href="guide + '#run-the-posts-app'">Run the posts app</a></h3>
        <p>Start the live-reloading dev server and fetch a seeded draft.</p>
      </article>
      <article>
        <h3><a :href="guide + '#inspect-the-routes'">Inspect the routes</a></h3>
        <p>List the browser and JSON API routes from the same Cabal project.</p>
      </article>
      <article>
        <h3><a :href="guide + '#follow-the-request'">Follow the request</a></h3>
        <p>Find the route definition, handler, and response type in the source.</p>
      </article>
    </div>
  </section>
</main>
