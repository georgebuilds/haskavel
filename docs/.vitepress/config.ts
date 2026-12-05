import { defineConfig } from 'vitepress'

const base = '/laravel-haskell/'
// Set DOCS_ORIGIN to change the origin used by metadata and the sitemap.
const siteUrl = new URL(base, process.env.DOCS_ORIGIN ?? 'https://georgebuilds.github.io')

export default defineConfig({
  title: 'Laravel Haskell',
  description: 'Run the Stage 0 spike for Laravel-inspired web development in Haskell.',
  lang: 'en-US',
  base,
  markdown: { theme: { light: 'github-light-high-contrast', dark: 'github-dark' } },
  sitemap: { hostname: siteUrl.href },
  head: [
    ['meta', { property: 'og:site_name', content: 'Laravel Haskell' }],
    ['meta', { property: 'og:type', content: 'website' }],
    ['meta', { name: 'twitter:card', content: 'summary' }],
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
      { text: 'Getting started', link: '/guide/getting-started' },
      { text: 'Packages & extensions', link: '/guide/packages-and-extensions' },
      { text: 'Config & lifecycle', link: '/guide/configuration-and-lifecycle' },
      { text: 'Routing & contracts', link: '/guide/routing-and-contracts' },
      { text: 'Data & testing', link: '/guide/data-and-testing' },
      { text: 'CLI & dev workflow', link: '/guide/cli-and-dev-workflow' },
    ],
    sidebar: {
      '/guide/': [
        {
          text: 'Guide',
          items: [
            { text: 'Getting started', link: '/guide/getting-started' },
            { text: 'Packages and extensions', link: '/guide/packages-and-extensions' },
            { text: 'Configuration and lifecycle', link: '/guide/configuration-and-lifecycle' },
            { text: 'Routing and contracts', link: '/guide/routing-and-contracts' },
            { text: 'Data layer and PostgreSQL testing', link: '/guide/data-and-testing' },
            { text: 'CLI and dev workflow', link: '/guide/cli-and-dev-workflow' },
          ],
        },
      ],
    },
    search: { provider: 'local' },
    footer: { message: 'An independent project inspired by Laravel.' },
  },
})
