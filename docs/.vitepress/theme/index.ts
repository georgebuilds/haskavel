import { h } from 'vue'
import DefaultTheme from 'vitepress/theme'
import type { Theme } from 'vitepress'
import AlphaBanner from './AlphaBanner.vue'
import VersionBanner from './VersionBanner.vue'
import VersionNav from './VersionNav.vue'
import './style.css'

const theme: Theme = {
  extends: DefaultTheme,
  Layout: () =>
    h(DefaultTheme.Layout, null, {
      'layout-top': () => h(AlphaBanner),
      'nav-bar-content-after': () => h(VersionNav),
      'nav-screen-content-after': () => h(VersionNav, { mobile: true }),
      'doc-before': () => h(VersionBanner),
      'home-hero-before': () => h(VersionBanner),
    }),
}

export default theme
