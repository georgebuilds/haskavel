import { h } from 'vue'
import DefaultTheme from 'vitepress/theme'
import type { Theme } from 'vitepress'
import AlphaBanner from './AlphaBanner.vue'
import './style.css'

const theme: Theme = {
  extends: DefaultTheme,
  Layout: () =>
    h(DefaultTheme.Layout, null, {
      'layout-top': () => h(AlphaBanner),
      'nav-bar-title-before': () => h('span', { class: 'lh-mark', 'aria-hidden': 'true' }),
    }),
  enhanceApp({ router }) {
    if (typeof window === 'undefined') return
    if (
      window.location.hostname === 'localhost' ||
      window.location.hostname === '127.0.0.1' ||
      window.location.protocol === 'file:'
    ) {
      return
    }
    let previousUrl = window.location.href
    router.onAfterRouteChange = () => {
      const currentUrl = window.location.href
      if (currentUrl === previousUrl) return
      const paq = (window as Window & { _paq?: unknown[][] })._paq
      if (paq) {
        paq.push(['setReferrerUrl', previousUrl])
        paq.push(['setCustomUrl', currentUrl])
        paq.push(['setDocumentTitle', document.title])
        paq.push(['trackPageView'])
        paq.push(['enableLinkTracking'])
      }
      previousUrl = currentUrl
    }
  },
}

export default theme
