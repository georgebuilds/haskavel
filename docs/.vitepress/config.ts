import { fileURLToPath } from 'node:url'
import { defineConfig, type DefaultTheme } from 'vitepress'
import { generateLlmsFiles } from '../scripts/generate-llms.mjs'

const docsVersion = process.env.DOCS_VERSION ?? 'latest'
const isSnapshot = docsVersion !== 'latest'
const base = process.env.DOCS_BASE ?? '/haskavel/'
const normalizedBase = base.endsWith('/') ? base : `${base}/`
const outDir = process.env.DOCS_OUT_DIR ?? '.vitepress/dist'
const docsOrigin = process.env.DOCS_ORIGIN ?? 'https://georgebuilds.github.io'
// Set DOCS_ORIGIN to change the origin used by canonical metadata and sitemap.xml.
const siteUrl = new URL(normalizedBase, docsOrigin)
const canonicalSiteUrl = new URL('/haskavel/', docsOrigin)
const ogImageUrl = new URL('og-image.png', isSnapshot ? canonicalSiteUrl : siteUrl).href

const quickstart: DefaultTheme.SidebarItem = {
  text: 'Quickstart',
  collapsed: false,
  items: [
    { text: 'Getting started', link: '/guide/getting-started' },
  ],
}

const tutorial: DefaultTheme.SidebarItem = {
  text: 'Tutorial: Team Publishing App',
  collapsed: false,
  items: [
    { text: 'Overview', link: '/tutorial/' },
    { text: '1. Setup and migrations', link: '/tutorial/01-setup-and-migrations' },
    { text: '2. Accounts and session auth', link: '/tutorial/02-accounts-and-auth' },
    { text: '3. Validation, smart types, and Patch', link: '/tutorial/03-validation-and-patch' },
    { text: '4. Policies and browser security', link: '/tutorial/04-policies-and-security' },
    { text: '5. File uploads and local storage', link: '/tutorial/05-uploads-and-storage' },
    { text: '6. Typed mail and dev capture', link: '/tutorial/06-typed-mail-and-capture' },
    { text: '7. Testing and verification', link: '/tutorial/07-testing-and-verification' },
    { text: 'React 19 tutorial variant', link: '/tutorial/react-variant' },
  ],
}

const concepts: DefaultTheme.SidebarItem = {
  text: 'Core Concepts',
  collapsed: false,
  items: [
    { text: 'Architecture overview', link: '/concepts/' },
    { text: 'AppM, WebM, and TxM', link: '/concepts/monads-and-transactions' },
    { text: 'Routing, PageRegistry, and ViaContract', link: '/concepts/routing-and-contracts' },
    { text: 'Cohesive models and Esqueleto scopes', link: '/concepts/models-and-queries' },
    { text: 'Inertia v3 and Hamlet/HTMX parity', link: '/concepts/frontend-paths' },
    { text: 'Packages and optional driver isolation', link: '/concepts/packages-and-drivers' },
    { text: 'Architecture and package layers', link: '/concepts/architecture' },
    { text: 'Deep dive: AppM, WebM, and TxM', link: '/concepts/appm-webm-txm' },
    { text: 'Deep dive: Type-safe contracts', link: '/concepts/type-safe-contracts' },
    { text: 'Reloads and module boundaries', link: '/concepts/reload-and-module-boundaries' },
    { text: 'Laravel to Haskavel field guide', link: '/concepts/laravel-to-haskell' },
  ],
}

const guides: DefaultTheme.SidebarItem = {
  text: 'Guides',
  collapsed: false,
  items: [
    { text: 'Database backends (SQLite & PostgreSQL)', link: '/guide/database-backends' },
    { text: 'Packages and extensions', link: '/guide/packages-and-extensions' },
    { text: 'Configuration and lifecycle', link: '/guide/configuration-and-lifecycle' },
    { text: 'Routing and contracts', link: '/guide/routing-and-contracts' },
    { text: 'Validation, smart constructors, and Patch', link: '/guide/validation-and-patches' },
    { text: 'Data layer and PostgreSQL testing', link: '/guide/data-and-testing' },
    { text: 'Migrations and schema drift', link: '/guide/migrations' },
    { text: 'Authentication and sessions', link: '/guide/authentication-and-sessions' },
    { text: 'Policies and security', link: '/guide/policies-and-security' },
    { text: 'Uploads and local storage', link: '/guide/uploads-and-storage' },
    { text: 'Typed mail and local capture', link: '/guide/mail-and-capture' },
    { text: 'Queues and background jobs', link: '/guide/queues-and-jobs' },
    { text: 'Durable workflows', link: '/guide/durable-workflows' },
    { text: 'Scheduling, cache, and rate limits', link: '/guide/scheduling-cache-and-rate-limits' },
    { text: 'Production drivers (S3 & SMTP)', link: '/guide/production-drivers' },
    { text: 'Redis and Valkey 8 drivers', link: '/guide/redis-valkey-drivers' },
    { text: 'Realtime SSE and notifications', link: '/guide/realtime-and-notifications' },
    { text: 'OAuth2 and OIDC social login', link: '/guide/oauth-social-login' },
    { text: 'Observability and health probes', link: '/guide/observability-and-health' },
    { text: 'Deployment and operations', link: '/guide/deployment-and-operations' },
    { text: 'Operator diagnostics', link: '/guide/operator-diagnostics' },
    { text: 'Frontend, Inertia, and views', link: '/guide/frontend-and-views' },
    { text: 'React 19 and Inertia v3', link: '/guide/react-inertia' },
    { text: 'Haskell frontends (Miso & WASM)', link: '/guide/haskell-frontends' },
    { text: 'CLI and dev workflow', link: '/guide/cli-and-dev-workflow' },
    { text: 'Upgrading and dependency pins', link: '/guide/upgrading' },
    { text: 'Public distribution and packaging', link: '/guide/public-distribution' },
    { text: 'Stage 0 spike walkthrough', link: '/guide/stage-0-walkthrough' },
  ],
}

const cookbook: DefaultTheme.SidebarItem = {
  text: 'Cookbook',
  collapsed: true,
  items: [
    { text: 'Add a typed API endpoint', link: '/cookbook/typed-endpoint' },
    { text: 'N+1-free list queries', link: '/cookbook/n-plus-one-free-queries' },
    { text: 'Package a reusable extension', link: '/cookbook/reusable-extension' },
    { text: 'Choose a testing strategy', link: '/cookbook/testing-strategies' },
  ],
}

const reference: DefaultTheme.SidebarItem = {
  text: 'Reference & Glossary',
  collapsed: false,
  items: [
    { text: 'Laravel to Haskavel glossary', link: '/reference/laravel-to-haskell' },
    { text: 'A-to-Z framework glossary', link: '/reference/glossary' },
    { text: 'Package map', link: '/reference/packages' },
    { text: 'Inertia v3 feature matrix', link: '/reference/inertia-matrix' },
    { text: 'Compatibility and PVP policy', link: '/reference/compatibility' },
    { text: 'Environment variables', link: '/reference/configuration' },
    { text: 'haskavel CLI', link: '/reference/cli' },
    { text: 'Errors and status codes', link: '/reference/error-handling' },
    { text: 'Stage 0 benchmarks', link: '/reference/stage-0-benchmarks' },
    { text: 'Troubleshooting', link: '/reference/troubleshooting' },
    { text: 'Beta readiness (v0.1)', link: '/reference/beta-readiness' },
    { text: 'Roadmap and status', link: '/reference/roadmap' },
  ],
}

const mainSidebar: DefaultTheme.SidebarItem[] = [
  quickstart,
  tutorial,
  concepts,
  guides,
  cookbook,
  reference,
]

export default defineConfig({
  title: 'Haskavel',
  description:
    'An MIT-licensed, Laravel-inspired full-stack web framework for Haskell: typed routes, Inertia v3 + Vue 3 contracts, single-connection transactions, SQL-first migrations, durable queues, scheduling, cache, shared rate limiting, observability and health probes, opt-in S3/SMTP drivers, and containerized deployment.',
  lang: 'en-US',
  base,
  outDir,
  ignoreDeadLinks: [/^\/haskavel\/api\//, /^\/haskavel\/v0\.1\//],
  vite: {
    resolve: {
      alias: [
        {
          find: /^.*\/VPNavBarTitle\.vue$/,
          replacement: fileURLToPath(
            new URL('./theme/VPNavBarTitle.vue', import.meta.url),
          ),
        },
      ],
    },
  },
  markdown: { theme: { light: 'github-light-high-contrast', dark: 'github-dark' } },
  ...(isSnapshot ? {} : { sitemap: { hostname: siteUrl.href } }),
  buildEnd(siteConfig) {
    if (!isSnapshot) {
      generateLlmsFiles({ outDir: siteConfig.outDir, siteUrl })
    }
  },
  head: [
    ['link', { rel: 'icon', href: `${normalizedBase}favicon.ico`, sizes: '48x48' }],
    ['link', { rel: 'icon', href: `${normalizedBase}favicon.svg`, type: 'image/svg+xml' }],
    [
      'link',
      { rel: 'icon', href: `${normalizedBase}favicon-32x32.png`, type: 'image/png', sizes: '32x32' },
    ],
    [
      'link',
      { rel: 'icon', href: `${normalizedBase}favicon-16x16.png`, type: 'image/png', sizes: '16x16' },
    ],
    [
      'link',
      { rel: 'apple-touch-icon', href: `${normalizedBase}apple-touch-icon.png`, sizes: '180x180' },
    ],
    ['link', { rel: 'manifest', href: `${normalizedBase}site.webmanifest` }],
    ['meta', { name: 'theme-color', content: '#fffcfa', media: '(prefers-color-scheme: light)' }],
    ['meta', { name: 'theme-color', content: '#1c181a', media: '(prefers-color-scheme: dark)' }],
    ['meta', { name: 'msapplication-TileColor', content: '#1c181a' }],
    ['meta', { name: 'msapplication-config', content: `${normalizedBase}browserconfig.xml` }],
    ['meta', { property: 'og:site_name', content: 'Haskavel' }],
    ['meta', { property: 'og:type', content: 'website' }],
    ['meta', { property: 'og:image', content: ogImageUrl }],
    ['meta', { property: 'og:image:type', content: 'image/png' }],
    ['meta', { property: 'og:image:width', content: '1200' }],
    ['meta', { property: 'og:image:height', content: '630' }],
    ['meta', { property: 'og:image:alt', content: 'Haskavel' }],
    ['meta', { name: 'twitter:card', content: 'summary_large_image' }],
    ['meta', { name: 'twitter:image', content: ogImageUrl }],
    ['meta', { name: 'twitter:image:alt', content: 'Haskavel' }],
    [
      'script',
      { type: 'application/ld+json' },
      JSON.stringify({
        '@context': 'https://schema.org',
        '@type': 'SoftwareSourceCode',
        name: 'Haskavel',
        description:
          'An MIT-licensed, Laravel-inspired full-stack web framework for Haskell with typed Servant routes, Inertia v3 + Vue 3 and Hamlet/HTMX frontends, single-connection SQL transactions, durable PostgreSQL 16 queues, scheduling, typed cache, shared rate limiting, observability and health probes, opt-in S3 and SMTP drivers, and non-root containerized deployment.',
        url: siteUrl.href,
        image: ogImageUrl,
        codeRepository: 'https://github.com/georgebuilds/haskavel',
        programmingLanguage: ['Haskell', 'TypeScript', 'SQL'],
        license: 'https://opensource.org/licenses/MIT',
        author: {
          '@type': 'Person',
          name: 'georgebuilds',
          url: 'https://georgebuilds.github.io/',
        },
      }),
    ],
    [
      'script',
      {},
      `(function () {
  if (location.hostname === 'localhost' || location.hostname === '127.0.0.1' || location.protocol === 'file:') return;
  var _paq = (window._paq = window._paq || []);
  _paq.push(['trackPageView']);
  _paq.push(['enableLinkTracking']);
  var u = 'https://analytics.georgebuilds.com/';
  _paq.push(['setTrackerUrl', u + 'matomo.php']);
  _paq.push(['setSiteId', '8']);
  var d = document, g = d.createElement('script'), s = d.getElementsByTagName('script')[0];
  g.async = true;
  g.src = u + 'matomo.js';
  if (s && s.parentNode) s.parentNode.insertBefore(g, s);
})();`,
    ],
  ],
  transformHead({ pageData, title, description }) {
    if (pageData.isNotFound) {
      return [['meta', { name: 'robots', content: 'noindex' }]]
    }

    const path = pageData.relativePath.replace(/(^|\/)index\.md$/, '$1').replace(/\.md$/, '.html')
    const canonicalUrl = new URL(path, isSnapshot ? canonicalSiteUrl : siteUrl).href
    const headTags: [string, Record<string, string>][] = []

    if (isSnapshot) {
      headTags.push(['meta', { name: 'robots', content: 'noindex' }])
    }

    headTags.push(
      ['link', { rel: 'canonical', href: canonicalUrl }],
      ['meta', { property: 'og:url', content: canonicalUrl }],
      ['meta', { property: 'og:title', content: title }],
      ['meta', { property: 'og:description', content: description }],
    )

    return headTags
  },
  themeConfig: {
    nav: [
      { text: 'Quickstart', link: '/guide/getting-started', activeMatch: '^/guide/' },
      { text: 'Tutorial', link: '/tutorial/', activeMatch: '^/tutorial/' },
      { text: 'Core Concepts', link: '/concepts/', activeMatch: '^/concepts/' },
      { text: 'Glossary', link: '/reference/laravel-to-haskell', activeMatch: '^/reference/laravel-to-haskell' },
      {
        text: 'More',
        items: [
          { text: 'Cookbook', link: '/cookbook/typed-endpoint' },
          { text: 'Package map', link: '/reference/packages' },
          { text: 'Inertia v3 feature matrix', link: '/reference/inertia-matrix' },
          { text: 'Public distribution', link: '/guide/public-distribution' },
          { text: 'Compatibility and PVP', link: '/reference/compatibility' },
          { text: 'Environment variables', link: '/reference/configuration' },
          { text: 'haskavel CLI', link: '/reference/cli' },
          { text: 'Operator diagnostics', link: '/guide/operator-diagnostics' },
          { text: 'Beta readiness (v0.1)', link: '/reference/beta-readiness' },
          { text: 'Roadmap and status', link: '/reference/roadmap' },
        ],
      },
      {
        text: 'Siblings',
        items: [
          { text: 'Haskavel (Haskell)', link: '/' },
          { text: 'Camavel (OCaml, in development)', link: 'https://georgebuilds.github.io/' },
          { text: 'More projects', link: 'https://georgebuilds.github.io/' },
        ],
      },
    ],
    sidebar: {
      '/guide/': mainSidebar,
      '/tutorial/': mainSidebar,
      '/concepts/': mainSidebar,
      '/cookbook/': mainSidebar,
      '/reference/': mainSidebar,
    },
    outline: { level: [2, 3], label: 'On this page' },
    docFooter: { prev: 'Previous page', next: 'Next page' },
    search: { provider: 'local' },
    socialLinks: [
      { icon: 'github', link: 'https://github.com/georgebuilds/haskavel' },
    ],
    footer: {
      message:
        'Released under the MIT License. Laravel is a registered trademark of Laravel Holdings Inc. Haskavel is an independent open-source project and is not affiliated with or endorsed by Laravel.',
      copyright: 'Public Beta v0.1 · Independent Haskell web framework by georgebuilds.',
    },
  },
})
