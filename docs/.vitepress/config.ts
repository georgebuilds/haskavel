import { defineConfig, type DefaultTheme } from 'vitepress'

const base = '/laravel-haskell/'
// Set DOCS_ORIGIN to change the origin used by metadata and the sitemap.
const siteUrl = new URL(base, process.env.DOCS_ORIGIN ?? 'https://georgebuilds.github.io')

const guide: DefaultTheme.SidebarItem = {
  text: 'Guide',
  collapsed: false,
  items: [
    { text: 'Getting started', link: '/guide/getting-started' },
    { text: 'Packages and extensions', link: '/guide/packages-and-extensions' },
    { text: 'Configuration and lifecycle', link: '/guide/configuration-and-lifecycle' },
    { text: 'Routing and contracts', link: '/guide/routing-and-contracts' },
    { text: 'Validation, smart constructors, and Patch', link: '/guide/validation-and-patches' },
    { text: 'Data layer and PostgreSQL testing', link: '/guide/data-and-testing' },
    { text: 'Database backends (SQLite & PostgreSQL)', link: '/guide/database-backends' },
    { text: 'Migrations and schema drift', link: '/guide/migrations' },
    { text: 'Authentication and sessions', link: '/guide/authentication-and-sessions' },
    { text: 'Policies and security', link: '/guide/policies-and-security' },
    { text: 'Uploads and local storage', link: '/guide/uploads-and-storage' },
    { text: 'Typed mail and local capture', link: '/guide/mail-and-capture' },
    { text: 'Frontend, Inertia, and views', link: '/guide/frontend-and-views' },
    { text: 'CLI and dev workflow', link: '/guide/cli-and-dev-workflow' },
    { text: 'Stage 0 spike walkthrough', link: '/guide/stage-0-walkthrough' },
  ],
}

const concepts: DefaultTheme.SidebarItem = {
  text: 'Core concepts',
  collapsed: false,
  items: [
    { text: 'Architecture and package layers', link: '/concepts/architecture' },
    { text: 'AppM, WebM, and TxM', link: '/concepts/appm-webm-txm' },
    { text: 'Type-safe contracts', link: '/concepts/type-safe-contracts' },
    { text: 'Reloads and module boundaries', link: '/concepts/reload-and-module-boundaries' },
    { text: 'Laravel to Haskell', link: '/concepts/laravel-to-haskell' },
  ],
}

const cookbook: DefaultTheme.SidebarItem = {
  text: 'Cookbook',
  collapsed: false,
  items: [
    { text: 'Add a typed API endpoint', link: '/cookbook/typed-endpoint' },
    { text: 'N+1-free list queries', link: '/cookbook/n-plus-one-free-queries' },
    { text: 'Package a reusable extension', link: '/cookbook/reusable-extension' },
    { text: 'Choose a testing strategy', link: '/cookbook/testing-strategies' },
  ],
}

const reference: DefaultTheme.SidebarItem = {
  text: 'Reference',
  collapsed: false,
  items: [
    { text: 'Package map', link: '/reference/packages' },
    { text: 'Environment variables', link: '/reference/configuration' },
    { text: 'laravel-hs CLI', link: '/reference/cli' },
    { text: 'Errors and status codes', link: '/reference/error-handling' },
    { text: 'Stage 0 benchmarks', link: '/reference/stage-0-benchmarks' },
    { text: 'Troubleshooting', link: '/reference/troubleshooting' },
    { text: 'Glossary', link: '/reference/glossary' },
    { text: 'Roadmap and status', link: '/reference/roadmap' },
  ],
}

export default defineConfig({
  title: 'Laravel Haskell',
  description:
    'An MIT-licensed, Laravel-inspired web framework for Haskell in active Stage 1 development: typed routes, shared Haskell and TypeScript contracts, single-connection transactions, and a supervised GHCi reload loop.',
  lang: 'en-US',
  base,
  markdown: { theme: { light: 'github-light-high-contrast', dark: 'github-dark' } },
  sitemap: { hostname: siteUrl.href },
  head: [
    ['meta', { property: 'og:site_name', content: 'Laravel Haskell' }],
    ['meta', { property: 'og:type', content: 'website' }],
    ['meta', { name: 'twitter:card', content: 'summary' }],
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
    const url = new URL(path, siteUrl).href

    return [
      ['link', { rel: 'canonical', href: url }],
      ['meta', { property: 'og:url', content: url }],
      ['meta', { property: 'og:title', content: title }],
      ['meta', { property: 'og:description', content: description }],
    ]
  },
  themeConfig: {
    nav: [
      { text: 'Guide', link: '/guide/getting-started', activeMatch: '^/guide/' },
      { text: 'Concepts', link: '/concepts/architecture', activeMatch: '^/concepts/' },
      { text: 'Cookbook', link: '/cookbook/typed-endpoint', activeMatch: '^/cookbook/' },
      {
        text: 'Reference',
        activeMatch: '^/reference/',
        items: [
          { text: 'Package map', link: '/reference/packages' },
          { text: 'Environment variables', link: '/reference/configuration' },
          { text: 'laravel-hs CLI', link: '/reference/cli' },
          { text: 'Errors and status codes', link: '/reference/error-handling' },
          { text: 'Stage 0 benchmarks', link: '/reference/stage-0-benchmarks' },
          { text: 'Troubleshooting', link: '/reference/troubleshooting' },
          { text: 'Glossary', link: '/reference/glossary' },
        ],
      },
      { text: 'Roadmap', link: '/reference/roadmap' },
    ],
    sidebar: [guide, concepts, cookbook, reference],
    outline: { level: [2, 3], label: 'On this page' },
    docFooter: { prev: 'Previous page', next: 'Next page' },
    search: { provider: 'local' },
    footer: { message: 'An independent project inspired by Laravel.' },
  },
})
