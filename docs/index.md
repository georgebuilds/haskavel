---
layout: home
title: Laravel Haskell
titleTemplate: false
search: false
markdownStyles: false
description: An MIT-licensed, Laravel-inspired web framework for Haskell in active Stage 1 development, with typed routes, shared Haskell and TypeScript contracts, single-connection transactions, and a supervised GHCi reload loop.
---

<script setup lang="ts">
import { withBase } from 'vitepress'

const link = (path: string) => withBase(path)
</script>

<main class="lh-home">
  <section class="lh-hero">
    <div class="lh-hero-copy">
      <p class="lh-stage">Stage 1 in active development</p>
      <h1><span>Laravel</span> Haskell</h1>
      <p class="lh-lede">Laravel-inspired web development in Haskell.</p>
      <p class="lh-intro">An MIT-licensed, multi-package framework with typed routes, one contract for JSON and TypeScript, single-connection transactions, and a reload loop that tells you exactly what it is serving.</p>
      <div class="lh-actions">
        <a class="lh-button" :href="link('/guide/getting-started.html')">Get started</a>
        <a class="lh-button lh-button-secondary" :href="link('/concepts/architecture.html')">Read the concepts</a>
      </div>
    </div>
    <div class="lh-example">
      <h2>Follow one request</h2>
      <ol class="lh-trace">
        <li><span>Route</span><code>Routes.Api / Routes.Web<small>Servant NamedRoutes that do not import controllers</small></code></li>
        <li><span>Handler</span><code>AppM / WebM<small>Concrete ReaderT monads over a capability record</small></code></li>
        <li><span>Transaction</span><code>TxM<small>One borrowed PostgreSQL connection, no MonadIO</small></code></li>
        <li><span>Response</span><code>ViaContract PostDto / Page "Posts/Edit"<small>One codec for Aeson and the generated types.ts</small></code></li>
      </ol>
    </div>
  </section>

  <section class="lh-section" aria-labelledby="shipped">
    <div class="lh-section-head">
      <h2 id="shipped">What ships today</h2>
      <p>Stage 0 proved the architecture through six measured gates. Stage 1 turns that proof into reusable packages. Everything on this list builds and passes its tests from the repository root.</p>
    </div>
    <ul class="lh-features">
      <li class="lh-feature">
        <span class="lh-pill">Shipped</span>
        <h3>Six Cabal packages</h3>
        <p><code>laravel-hs-core</code>, <code>-inertia</code>, <code>-test</code>, <code>-cli</code>, the <code>starter</code> application, and an isolated S3 driver overlay. The default plan does not include any cloud SDK.</p>
      </li>
      <li class="lh-feature">
        <span class="lh-pill">Shipped</span>
        <h3>Typed config and lifecycle</h3>
        <p>Applicative environment validation, redacted <code>Secret</code> values, LIFO <code>ResourceScope</code> cleanup, request timeouts, body limits, and graceful <code>SIGTERM</code> draining.</p>
      </li>
      <li class="lh-feature">
        <span class="lh-pill">Shipped</span>
        <h3>Routes and contracts</h3>
        <p>Cycle-free named routes, typed Inertia v3 pages, and <code>HasContract</code> codecs that generate <code>types.ts</code> and <code>routes.ts</code> with a CI drift check.</p>
      </li>
      <li class="lh-feature">
        <span class="lh-pill">Shipped</span>
        <h3>Data layer</h3>
        <p>Opaque <code>TxM</code> transactions, savepoints, constraint mapping, signed cursor pagination, composable scopes, and explicit batch loaders.</p>
      </li>
      <li class="lh-feature">
        <span class="lh-pill">Shipped</span>
        <h3>PostgreSQL test fixtures</h3>
        <p>Rollback-scoped and isolated-schema tests, deterministic fakes, factories, idempotent seeders, and <code>assertMaxQueries</code> for N+1 regressions.</p>
      </li>
      <li class="lh-feature">
        <span class="lh-pill">Shipped</span>
        <h3>dev and tinker</h3>
        <p><code>laravel-hs dev</code> supervises GHCi behind a stable HTTP gate. <code>laravel-hs tinker</code> evaluates expressions with bracket-scoped database helpers.</p>
      </li>
    </ul>
    <p class="lh-note">Authentication, the Vue starter pages and Vite supervision, mail delivery, uploads, durable jobs in the reusable packages, and production cloud drivers are <strong>not shipped yet</strong>. The <a :href="link('/reference/roadmap.html')">roadmap</a> tracks each one by stage.</p>
  </section>

  <section class="lh-section" aria-labelledby="proof">
    <div class="lh-section-head">
      <h2 id="proof">Measured, not promised</h2>
      <p>Each architectural choice was settled by an experiment on pinned toolchains. These numbers come from the <a :href="link('/reference/stage-0-benchmarks.html')">Stage 0 evidence</a> on an Apple M4 reference machine.</p>
    </div>
    <ul class="lh-metrics">
      <li class="lh-metric"><strong>6 / 6</strong><span>Architecture gates passed before Stage 1 began</span></li>
      <li class="lh-metric"><strong>342.6 ms</strong><span>Median edit-to-response for a controller change</span></li>
      <li class="lh-metric"><strong>464.7 ms</strong><span>Median edit-to-response for a model change, including a pool rebuild</span></li>
      <li class="lh-metric"><strong>+0 FDs</strong><span>File descriptor growth across 20 consecutive reloads</span></li>
    </ul>
  </section>

  <section class="lh-explore" aria-labelledby="explore">
    <h2 id="explore">Explore the documentation</h2>
    <div class="lh-explore-links">
      <article>
        <h3><a :href="link('/guide/getting-started.html')">Guide</a></h3>
        <p>Install the toolchain, run the starter, and learn each subsystem in order.</p>
        <ul>
          <li><a :href="link('/guide/routing-and-contracts.html')">Routing and contracts</a></li>
          <li><a :href="link('/guide/data-and-testing.html')">Data layer and testing</a></li>
          <li><a :href="link('/guide/migrations.html')">Migrations and schema drift</a></li>
          <li><a :href="link('/guide/cli-and-dev-workflow.html')">CLI and dev workflow</a></li>
        </ul>
      </article>
      <article>
        <h3><a :href="link('/concepts/architecture.html')">Core concepts</a></h3>
        <p>Understand the design decisions and the invariants the compiler enforces.</p>
        <ul>
          <li><a :href="link('/concepts/appm-webm-txm.html')">AppM, WebM, and TxM</a></li>
          <li><a :href="link('/concepts/type-safe-contracts.html')">Type-safe contracts</a></li>
          <li><a :href="link('/concepts/laravel-to-haskell.html')">Laravel to Haskell</a></li>
        </ul>
      </article>
      <article>
        <h3><a :href="link('/cookbook/typed-endpoint.html')">Cookbook</a></h3>
        <p>Follow complete recipes grounded in the starter application.</p>
        <ul>
          <li><a :href="link('/cookbook/typed-endpoint.html')">Add a typed API endpoint</a></li>
          <li><a :href="link('/cookbook/n-plus-one-free-queries.html')">N+1-free list queries</a></li>
          <li><a :href="link('/cookbook/testing-strategies.html')">Choose a testing strategy</a></li>
        </ul>
      </article>
      <article>
        <h3><a :href="link('/reference/packages.html')">Reference</a></h3>
        <p>Look up modules, environment variables, CLI flags, and error codes.</p>
        <ul>
          <li><a :href="link('/reference/configuration.html')">Environment variables</a></li>
          <li><a :href="link('/reference/cli.html')">laravel-hs CLI</a></li>
          <li><a :href="link('/reference/troubleshooting.html')">Troubleshooting</a></li>
        </ul>
      </article>
    </div>
  </section>
</main>
