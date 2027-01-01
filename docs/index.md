---
layout: home
title: Haskavel
titleTemplate: false
search: false
markdownStyles: false
description: "An MIT-licensed, Laravel-inspired full-stack web framework for Haskell: typed routes, Inertia v3 + Vue 3 and Hamlet/HTMX views, single-connection transactions, accounts, policies, durable queues, scheduling, cache, shared rate limiting, observability and health probes, opt-in S3/SMTP drivers, and non-root container deployment."
---

<script setup lang="ts">
import { withBase } from 'vitepress'
import TinkerTerminal from './.vitepress/theme/TinkerTerminal.vue'
import { data as versions } from './.vitepress/versions.data'

const link = (path: string) => withBase(path)
</script>

<main class="lh-home">
  <section class="lh-hero">
    <div class="lh-hero-copy">
      <p class="lh-stage">Recommended prerelease · v{{ versions.recommendedVersion }}</p>
      <div class="lh-hero-lockup">
        <img
          class="lh-hero-logo lh-logo-light"
          :src="link('/logo.svg')"
          alt=""
          aria-hidden="true"
          width="512"
          height="405"
          decoding="async"
        />
        <img
          class="lh-hero-logo lh-logo-dark"
          :src="link('/logo-dark.svg')"
          alt=""
          aria-hidden="true"
          width="512"
          height="405"
          decoding="async"
        />
        <h1>Hask<span>avel</span></h1>
      </div>
      <p class="lh-lede">An MIT-licensed, Laravel-inspired full-stack web framework for Haskell.</p>
      <p class="lh-intro">Build a local publishing app, submit its first post, and reload the saved title. The walkthrough uses SQLite and a server-rendered Haskell form.</p>
      <div class="lh-actions">
        <a class="lh-button" :href="link('/guide/getting-started.html')">Save your first SQLite post</a>
        <a class="lh-button lh-button-secondary" :href="link('/tutorial/')">7-Chapter Tutorial</a>
        <a class="lh-button lh-button-secondary" :href="link('/reference/laravel-to-haskell.html')">Laravel to Haskavel Glossary</a>
        <a class="lh-button lh-button-secondary" href="/haskavel/api/index.html" target="_self">API Reference (Haddock)</a>
      </div>
    </div>
    <TinkerTerminal />
  </section>

  <section class="lh-request-band" aria-labelledby="request-flow">
    <div class="lh-example">
      <h2 id="request-flow">Follow one request</h2>
      <ol class="lh-trace">
        <li><span>Route</span><code>Access 'VerifiedAccess :&gt; Routes.Web / Routes.Api<small>Compile-time checked Servant NamedRoutes with explicit access levels</small></code></li>
        <li><span>Handler</span><code>AppM / WebM<small>Concrete ReaderT monads over explicit capability records</small></code></li>
        <li><span>Transaction</span><code>TxM<small>One borrowed database connection, without MonadIO or nested checkouts</small></code></li>
        <li><span>Response</span><code>ViaContract PostDto / Page "Posts/Edit"<small>One contract for Aeson JSON, generated types.ts, and Inertia v3 + Vue 3</small></code></li>
      </ol>
    </div>
  </section>

  <section class="lh-section" aria-labelledby="shipped">
    <div class="lh-section-head">
      <h2 id="shipped">What ships in v{{ versions.recommendedVersion }}</h2>
      <p>Every subsystem below is built, tested, and wired into the reference team publishing application on the pinned MIT-licensed toolchain.</p>
    </div>
    <ul class="lh-features">
      <li class="lh-feature">
        <span class="lh-pill">Shipped</span>
        <h3>Zero-Docker SQLite &amp; PostgreSQL 16</h3>
        <p><code>haskavel new</code> defaults to local SQLite with companion migrations and drift checks. Switch to PostgreSQL 16 via <code>--db postgres</code> or <code>.env</code> without changing application code.</p>
      </li>
      <li class="lh-feature">
        <span class="lh-pill">Shipped</span>
        <h3>Accounts, validation &amp; policies</h3>
        <p>Argon2id hashing (<code>crypton</code>), SQL sessions with rotation, applicative <code>Validation</code> with 3-state <code>Patch</code> and optimistic <code>version</code> locking, type-level <code>Access</code> routes, pure <code>Policies.*</code>, CSRF (<code>419</code>), and <code>Secret</code> redaction.</p>
      </li>
      <li class="lh-feature">
        <span class="lh-pill">Shipped</span>
        <h3>Inertia v3 + Vue 3 &amp; Hamlet/HTMX</h3>
        <p>Single-source <code>HasContract</code> TypeScript and route generation, dual Vue 3 and server-rendered Hamlet + HTMX views, supervised <code>haskavel dev</code> reloads, offline <code>tinker</code>, and <code>make:*</code> generators.</p>
      </li>
      <li class="lh-feature">
        <span class="lh-pill">Shipped</span>
        <h3>Durable queues, scheduler &amp; rate limits</h3>
        <p>PostgreSQL 16 <code>SKIP LOCKED</code> workers with lease heartbeats, overlap-safe POSIX cron scheduling over advisory locks, typed <code>Haskavel.Cache</code> with <code>Clock</code> TTLs, and shared HTTP/API rate limiting.</p>
      </li>
      <li class="lh-feature">
        <span class="lh-pill">Shipped</span>
        <h3>Streaming uploads, typed mail &amp; opt-in S3/SMTP</h3>
        <p>Magic-byte verified local storage and Hamlet + plain-text <code>Mailable</code> capture (<code>/_dev/mail</code>) by default, plus isolated streaming <code>haskavel-driver-s3</code> and MIT <code>haskavel-driver-smtp</code> under <code>cabal.project.drivers</code>.</p>
        <p><a :href="link('/guide/post-quantum-tls.html')">Post-quantum TLS</a>: with the pinned driver versions, the S3, SMTP, Redis and OAuth packages can use X25519MLKEM768 when the server supports it.</p>
      </li>
      <li class="lh-feature">
        <span class="lh-pill">Shipped</span>
        <h3>Observability, health probes &amp; containers</h3>
        <p>Correlated 7-field JSON logs with W3C <code>traceparent</code>, vendor-neutral <code>Tracer</code> and <code>MetricsSink</code> hooks, redacted <code>500</code> <code>ErrorReferenceId</code> pages, <code>/healthz</code> and <code>/readyz</code> drain probes, and multi-stage non-root Debian containers with chaos and RSS/GC drills.</p>
      </li>
    </ul>
    <p class="lh-note">Install <a href="https://hackage.haskell.org/package/haskavel-cli-0.3.0.2"><code>haskavel-cli-0.3.0.2</code></a> from Hackage or build the CLI from the <a :href="link('/guide/public-distribution.html#build-the-downloaded-archives-with-the-supported-freezes')">v0.4.0.0 source archives</a>. Eight <code>0.3.0.2</code> packages are published on Hackage (<a href="https://hackage.haskell.org/package/haskavel-contract-0.3.0.2"><code>haskavel-contract</code></a>, <a href="https://hackage.haskell.org/package/haskavel-core-0.3.0.2"><code>haskavel-core</code></a>, <a href="https://hackage.haskell.org/package/haskavel-inertia-0.3.0.2"><code>haskavel-inertia</code></a>, <a href="https://hackage.haskell.org/package/haskavel-test-0.3.0.2"><code>haskavel-test</code></a>, <a href="https://hackage.haskell.org/package/haskavel-cli-0.3.0.2"><code>haskavel-cli</code></a>, <a href="https://hackage.haskell.org/package/haskavel-driver-redis-0.3.0.2"><code>haskavel-driver-redis</code></a>, <a href="https://hackage.haskell.org/package/haskavel-oauth-0.3.0.2"><code>haskavel-oauth</code></a>, and WebAssembly <a href="https://hackage.haskell.org/package/haskavel-miso-0.3.0.2"><code>haskavel-miso</code></a>); see <a :href="link('/guide/public-distribution.html')">Public distribution and packaging</a> for the S3 source pin and SMTP repository overlay. The <a href="/haskavel/v0.1/index.html" target="_self">v0.1 documentation snapshot</a> and <a :href="link('/reference/beta-readiness.html')">v0.1 readiness report</a> cover the historical Public Beta release.</p>
  </section>

  <section class="lh-section" aria-labelledby="proof">
    <div class="lh-section-head">
      <h2 id="proof">Measured, not promised</h2>
      <p>Core reload, transaction, template, and dependency boundaries were benchmarked on pinned toolchains before package extraction. Full numbers live in the <a :href="link('/reference/stage-0-benchmarks.html')">reference benchmarks</a>.</p>
    </div>
    <ul class="lh-metrics">
      <li class="lh-metric"><strong>342.6 ms</strong><span>Median edit-to-response for a controller change under supervised GHCi</span></li>
      <li class="lh-metric"><strong>464.7 ms</strong><span>Median edit-to-response for a cohesive model edit, including pool rebuild</span></li>
      <li class="lh-metric"><strong>+0 FDs</strong><span>File descriptor growth across 20 consecutive live reload cycles</span></li>
      <li class="lh-metric"><strong>0 Cloud SDKs</strong><span>In the default MIT workspace plan; drivers stay isolated in <code>cabal.project.drivers</code></span></li>
    </ul>
  </section>

  <section class="lh-explore" aria-labelledby="explore">
    <h2 id="explore">Explore the documentation</h2>
    <div class="lh-explore-links">
      <article>
        <h3><a :href="link('/tutorial/')">Team Publishing Tutorial</a></h3>
        <p>Build an authenticated multi-user publishing app across seven ordered chapters.</p>
        <ul>
          <li><a :href="link('/guide/getting-started.html')">Fresh-checkout quickstart</a></li>
          <li><a :href="link('/tutorial/01-setup-and-migrations.html')">Ch. 1: Setup and migrations</a></li>
          <li><a :href="link('/tutorial/02-accounts-and-auth.html')">Ch. 2: Accounts and session auth</a></li>
          <li><a :href="link('/tutorial/07-testing-and-verification.html')">Ch. 7: Testing and verification</a></li>
        </ul>
      </article>
      <article>
        <h3><a :href="link('/concepts/')">Core Concepts</a></h3>
        <p>Understand the mental models and the invariants GHC enforces at compile time.</p>
        <ul>
          <li><a :href="link('/concepts/monads-and-transactions.html')">AppM, WebM, and TxM</a></li>
          <li><a :href="link('/concepts/routing-and-contracts.html')">Routing, PageRegistry, and ViaContract</a></li>
          <li><a :href="link('/concepts/models-and-queries.html')">Cohesive models and Esqueleto scopes</a></li>
          <li><a :href="link('/concepts/frontend-paths.html')">Inertia v3 and Hamlet/HTMX parity</a></li>
          <li><a :href="link('/concepts/packages-and-drivers.html')">Packages and driver isolation</a></li>
        </ul>
      </article>
      <article>
        <h3><a :href="link('/guide/database-backends.html')">Guides &amp; Cookbook</a></h3>
        <p>Deep-dive subsystem guides and practical recipes grounded in the starter app.</p>
        <ul>
          <li><a :href="link('/guide/database-backends.html')">SQLite &amp; PostgreSQL backends</a></li>
          <li><a :href="link('/guide/policies-and-security.html')">Policies and browser security</a></li>
          <li><a :href="link('/guide/queues-and-jobs.html')">Queues and background jobs</a></li>
          <li><a :href="link('/guide/scheduling-cache-and-rate-limits.html')">Scheduling, cache, and rate limits</a></li>
          <li><a :href="link('/guide/production-drivers.html')">Production drivers (S3 &amp; SMTP)</a></li>
          <li><a :href="link('/guide/observability-and-health.html')">Observability and health probes</a></li>
          <li><a :href="link('/guide/deployment-and-operations.html')">Deployment and operations</a></li>
          <li><a :href="link('/guide/operator-diagnostics.html')">Operator diagnostics</a></li>
          <li><a :href="link('/cookbook/typed-endpoint.html')">Recipe: Add a typed API endpoint</a></li>
          <li><a :href="link('/cookbook/n-plus-one-free-queries.html')">Recipe: N+1-free list queries</a></li>
        </ul>
      </article>
      <article>
        <h3><a :href="link('/reference/laravel-to-haskell.html')">Reference &amp; Glossary</a></h3>
        <p>Translate Laravel primitives, look up modules, CLI flags, and status codes.</p>
        <ul>
          <li><a :href="link('/reference/laravel-to-haskell.html')">Laravel to Haskavel glossary</a></li>
          <li><a href="/haskavel/api/index.html" target="_self">Unified Haddock API reference</a></li>
          <li><a :href="link('/reference/packages.html')">Package map</a></li>
          <li><a :href="link('/reference/cli.html')">haskavel CLI</a></li>
          <li><a :href="link('/reference/beta-readiness.html')">Beta readiness (v0.1)</a></li>
          <li><a :href="link('/reference/roadmap.html')">Roadmap and status</a></li>
        </ul>
      </article>
    </div>
  </section>
</main>
