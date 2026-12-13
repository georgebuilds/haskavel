import { readFileSync } from 'node:fs'
import { fileURLToPath } from 'node:url'

const versionsPath = fileURLToPath(new URL('../versions.json', import.meta.url))

export interface DocsVersionEntry {
  id: string
  label: string
  base: string
  isLatest: boolean
  status: string
  gitRef?: string
  packageVersion?: string
  canonicalBase?: string
}

export interface DocsVersionsData {
  schemaVersion: number
  latestVersion: string
  recommendedVersion: string
  packageVersion: string
  versions: DocsVersionEntry[]
  currentVersionId: string
  currentBase: string
  currentVersion: DocsVersionEntry
  latestBase: string
  apiIndexHref: string
}

declare const data: DocsVersionsData
export { data }

export default {
  watch: [versionsPath],
  load(): DocsVersionsData {
    const raw = JSON.parse(readFileSync(versionsPath, 'utf8')) as {
      schemaVersion: number
      latestVersion: string
      recommendedVersion: string
      packageVersion: string
      versions: DocsVersionEntry[]
    }

    if (raw.schemaVersion !== 1 || !Array.isArray(raw.versions) || raw.versions.length === 0) {
      throw new Error('docs/versions.json must declare schemaVersion 1 and a non-empty versions list')
    }

    const latestEntry = raw.versions.find((entry) => entry.isLatest) ?? raw.versions[0]
    const currentVersionId = process.env.DOCS_VERSION ?? latestEntry.id
    const currentVersion =
      raw.versions.find((entry) => entry.id === currentVersionId) ?? latestEntry
    const currentBase = process.env.DOCS_BASE ?? currentVersion.base
    const latestBase = latestEntry.base.endsWith('/') ? latestEntry.base : `${latestEntry.base}/`

    return {
      schemaVersion: raw.schemaVersion,
      latestVersion: raw.latestVersion,
      recommendedVersion: raw.recommendedVersion,
      packageVersion: raw.packageVersion,
      versions: raw.versions,
      currentVersionId: currentVersion.id,
      currentBase,
      currentVersion,
      latestBase,
      apiIndexHref: `${latestBase}api/index.html`,
    }
  },
}
