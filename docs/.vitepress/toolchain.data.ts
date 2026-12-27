import { readFileSync } from 'node:fs'
import { fileURLToPath } from 'node:url'

const rootCabalProject = fileURLToPath(new URL('../../cabal.project', import.meta.url))
const rootFreeze = fileURLToPath(new URL('../../cabal.project.freeze', import.meta.url))
const driversFreeze = fileURLToPath(new URL('../../cabal.project.drivers.freeze', import.meta.url))
const ciWorkflow = fileURLToPath(new URL('../../.github/workflows/ci.yml', import.meta.url))
const starterLock = fileURLToPath(new URL('../../starter/package-lock.json', import.meta.url))
const coreCabal = fileURLToPath(
  new URL('../../packages/haskavel-core/haskavel-core.cabal', import.meta.url),
)
const pvpManifest = fileURLToPath(new URL('../reference/pvp-manifest.json', import.meta.url))

export interface ToolchainPins {
  ghc: string
  cabal: string
  hls: string
  fourmolu: string
  indexState: string
  defaultFreezeCount: number
  driversFreezeCount: number
  postgres: string
  sqlite: string
  persistentSqlite: string
  node: string
  vite: string
  viteMajor: string
  vue: string
  inertiaVue3: string
  typescript: string
  vueTsc: string
  releaseVersion: string
  releaseTag: string
  ciPlatforms: string[]
}

declare const data: ToolchainPins
export { data }

function extractOrThrow(content: string, pattern: RegExp, label: string): string {
  const match = content.match(pattern)?.[1]
  if (!match) {
    throw new Error(`Expected ${label} pin in repository toolchain files`)
  }
  return match
}

function lockVersion(lock: { packages?: Record<string, { version?: string }> }, key: string): string {
  const ver = lock.packages?.[key]?.version
  if (!ver) {
    throw new Error(`Expected ${key} version in starter/package-lock.json`)
  }
  return ver
}

function formatCiPlatform(runner: string): string {
  if (runner === 'macos-15') return 'macos-15 (arm64)'
  if (runner === 'ubuntu-24.04') return 'ubuntu-24.04 (x86_64)'
  return runner
}

export default {
  watch: [
    rootCabalProject,
    rootFreeze,
    driversFreeze,
    ciWorkflow,
    starterLock,
    coreCabal,
    pvpManifest,
  ],
  load(): ToolchainPins {
    const cabalText = readFileSync(rootCabalProject, 'utf8').replace(/\r\n/g, '\n')
    const freezeText = readFileSync(rootFreeze, 'utf8').replace(/\r\n/g, '\n')
    const driversFreezeText = readFileSync(driversFreeze, 'utf8').replace(/\r\n/g, '\n')
    const ciText = readFileSync(ciWorkflow, 'utf8').replace(/\r\n/g, '\n')
    const coreText = readFileSync(coreCabal, 'utf8').replace(/\r\n/g, '\n')
    const lock = JSON.parse(readFileSync(starterLock, 'utf8'))
    const manifest = JSON.parse(readFileSync(pvpManifest, 'utf8'))

    const compiler = extractOrThrow(cabalText, /^with-compiler:[ \t]*(\S+)/m, 'with-compiler')
    const indexState = extractOrThrow(cabalText, /^index-state:[ \t]*(\S+)/m, 'index-state')
    const releaseVersion = extractOrThrow(coreText, /^version:[ \t]*(\S+)/m, 'haskavel-core version')
    const hls: string = manifest?.toolchain?.hls
    if (!hls) {
      throw new Error('Expected toolchain.hls in docs/reference/pvp-manifest.json')
    }

    const vite = lockVersion(lock, 'node_modules/vite')
    const matrixRaw = extractOrThrow(ciText, /^\s*os:\s*\[([^\]]+)\]/m, 'build-and-test matrix os')
    const postgres = extractOrThrow(ciText, /^\s*postgres:\s*\[([^\]]+)\]/m, 'PostgreSQL matrix')
    const ciPlatforms = matrixRaw
      .split(',')
      .map((s) => s.trim().replace(/^['"]|['"]$/g, ''))
      .filter(Boolean)
      .map(formatCiPlatform)

    return {
      ghc: compiler.replace(/^ghc-/, ''),
      cabal: extractOrThrow(ciText, /cabal-version:[ \t]*["']?([^"'\s]+)["']?/m, 'cabal-version'),
      hls,
      fourmolu: extractOrThrow(
        ciText,
        /fourmolu\/releases\/download\/v([\d.]+)\//,
        'fourmolu version',
      ),
      indexState,
      defaultFreezeCount: (freezeText.match(/any\.[\w-]+ ==/g) ?? []).length,
      driversFreezeCount: (driversFreezeText.match(/any\.[\w-]+ ==/g) ?? []).length,
      postgres,
      sqlite: '3',
      persistentSqlite: extractOrThrow(
        freezeText,
        /any\.persistent-sqlite ==([0-9.]+)/,
        'persistent-sqlite freeze pin',
      ),
      node: extractOrThrow(ciText, /node-version:[ \t]*["']?([^"'\s]+)["']?/m, 'node-version'),
      vite,
      viteMajor: vite.split('.')[0],
      vue: lockVersion(lock, 'node_modules/vue'),
      inertiaVue3: lockVersion(lock, 'node_modules/@inertiajs/vue3'),
      typescript: lockVersion(lock, 'node_modules/typescript'),
      vueTsc: lockVersion(lock, 'node_modules/vue-tsc'),
      releaseVersion,
      releaseTag: `v${releaseVersion}`,
      ciPlatforms,
    }
  },
}
