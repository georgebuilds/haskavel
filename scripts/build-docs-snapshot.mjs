#!/usr/bin/env node
import { spawnSync } from 'node:child_process'
import { cpSync, existsSync, mkdtempSync, readdirSync, readFileSync, rmSync, symlinkSync, writeFileSync } from 'node:fs'
import { tmpdir } from 'node:os'
import { dirname, join, resolve } from 'node:path'
import { fileURLToPath } from 'node:url'

const SCRIPTS_DIR = dirname(fileURLToPath(import.meta.url))
const REPO_ROOT = resolve(SCRIPTS_DIR, '..')
const DOCS_DIR = join(REPO_ROOT, 'docs')
const VERSIONS_PATH = join(DOCS_DIR, 'versions.json')
const DIST_DIR = join(DOCS_DIR, '.vitepress', 'dist')
const SNAPSHOTS_WORK_DIR = join(DOCS_DIR, '.vitepress', 'dist-snapshots')

const FRAMEWORK_CABAL_FILES = [
  'packages/haskavel-contract/haskavel-contract.cabal',
  'packages/haskavel-core/haskavel-core.cabal',
  'packages/haskavel-inertia/haskavel-inertia.cabal',
  'packages/haskavel-test/haskavel-test.cabal',
  'packages/haskavel-cli/haskavel-cli.cabal',
  'packages/haskavel-driver-s3/haskavel-driver-s3.cabal',
  'packages/haskavel-driver-smtp/haskavel-driver-smtp.cabal',
  'packages/haskavel-driver-redis/haskavel-driver-redis.cabal',
  'packages/haskavel-oauth/haskavel-oauth.cabal',
]

function countHtmlFiles(dir, excludedSubdirs = new Set()) {
  let count = 0
  if (!existsSync(dir)) return 0
  for (const entry of readdirSync(dir, { withFileTypes: true })) {
    if (entry.isDirectory()) {
      if (excludedSubdirs.has(entry.name)) continue
      count += countHtmlFiles(join(dir, entry.name))
    } else if (entry.isFile() && entry.name.endsWith('.html')) {
      count += 1
    }
  }
  return count
}

function readCabalVersion(relPath) {
  const full = join(REPO_ROOT, relPath)
  const text = readFileSync(full, 'utf8').replace(/\r\n/g, '\n')
  const match = text.match(/^version:[ \t]*(\S+)/m)
  if (!match) {
    throw new Error(`Could not find version field in ${relPath}`)
  }
  return match[1]
}

function runVitePressBuild(envOverrides, cwd = REPO_ROOT) {
  const res = spawnSync('npm', ['--prefix', 'docs', 'run', 'build'], {
    cwd,
    env: { ...process.env, ...envOverrides },
    stdio: 'inherit',
  })
  if (res.status !== 0) {
    process.exit(res.status ?? 1)
  }
}

const PASSERBY_HEAD_ENTRY =
  `['script', { defer: '', src: 'https://analytics.georgebuilds.com/b.js', 'data-site': 'w2ee2v' }]`
const MATOMO_HEAD_ENTRY_RE =
  /\[\s*['"]script['"]\s*,\s*\{\s*\}\s*,\s*`[\s\S]*?matomo\.js[\s\S]*?`\s*,?\s*\]/
const MATOMO_ENHANCE_APP_RE =
  /\n([ \t]*)enhanceApp\(\{\s*router\s*\}\)\s*\{[\s\S]*?_paq[\s\S]*?\n\1\},?/

function migrateSnapshotAnalytics(wtDir) {
  const configPath = join(wtDir, 'docs', '.vitepress', 'config.ts')
  if (existsSync(configPath)) {
    const configText = readFileSync(configPath, 'utf8')
    if (/(?:_paq|matomo\.js|matomo\.php)/.test(configText)) {
      const updated = configText.replace(MATOMO_HEAD_ENTRY_RE, PASSERBY_HEAD_ENTRY)
      if (updated === configText || /(?:_paq|matomo\.js|matomo\.php)/.test(updated)) {
        throw new Error(`Failed to replace legacy Matomo snippet in snapshot ${configPath}`)
      }
      writeFileSync(configPath, updated, 'utf8')
    }
  }

  const themePath = join(wtDir, 'docs', '.vitepress', 'theme', 'index.ts')
  if (existsSync(themePath)) {
    const themeText = readFileSync(themePath, 'utf8')
    if (themeText.includes('_paq')) {
      const updated = themeText.replace(MATOMO_ENHANCE_APP_RE, '')
      if (updated === themeText || updated.includes('_paq')) {
        throw new Error(`Failed to remove legacy Matomo route hook in snapshot ${themePath}`)
      }
      writeFileSync(themePath, updated, 'utf8')
    }
  }
}

function runGit(args, cwd = REPO_ROOT) {
  const res = spawnSync('git', args, { cwd, encoding: 'utf8' })
  if (res.status !== 0) {
    throw new Error(`git ${args.join(' ')} failed: ${(res.stderr || res.stdout || '').trim()}`)
  }
  return res.stdout.trim()
}

const startedAt = Date.now()
const docsOrigin = process.env.DOCS_ORIGIN ?? 'https://georgebuilds.github.io'

const manifest = JSON.parse(readFileSync(VERSIONS_PATH, 'utf8'))
if (manifest.schemaVersion !== 1) {
  throw new Error(`Expected docs/versions.json schemaVersion 1, got ${manifest.schemaVersion}`)
}
if (!Array.isArray(manifest.versions) || manifest.versions.length === 0) {
  throw new Error('docs/versions.json must define a non-empty versions array')
}

const latestEntries = manifest.versions.filter((v) => v.isLatest)
if (latestEntries.length !== 1) {
  throw new Error(`Expected exactly 1 latest entry in docs/versions.json, found ${latestEntries.length}`)
}
const latestEntry = latestEntries[0]

for (const relCabal of FRAMEWORK_CABAL_FILES) {
  const pkgVer = readCabalVersion(relCabal)
  if (pkgVer !== manifest.packageVersion) {
    throw new Error(
      `Version mismatch: docs/versions.json packageVersion=${manifest.packageVersion}, but ${relCabal} declares ${pkgVer}`,
    )
  }
}

console.log(
  `Verified docs/versions.json (schemaVersion=${manifest.schemaVersion}, packageVersion=${manifest.packageVersion} across ${FRAMEWORK_CABAL_FILES.length}/${FRAMEWORK_CABAL_FILES.length} framework packages)`,
)

// 1. Build latest site at /haskavel/
console.log(`Building latest docs (${latestEntry.id} -> ${latestEntry.base})...`)
runVitePressBuild({
  DOCS_BASE: latestEntry.base,
  DOCS_VERSION: latestEntry.id,
  DOCS_OUT_DIR: '.vitepress/dist',
  DOCS_ORIGIN: docsOrigin,
})

const snapshotEntries = manifest.versions.filter((v) => !v.isLatest)
const assembledSummaries = []

// 2. Build each non-latest snapshot (e.g. v0.1 -> /haskavel/v0.1/ from gitRef tag v0.1.0.0)
for (const entry of snapshotEntries) {
  if (!/^[A-Za-z0-9._-]+$/.test(entry.id)) {
    throw new Error(`Invalid snapshot id in docs/versions.json: ${entry.id}`)
  }
  const workDir = join(SNAPSHOTS_WORK_DIR, entry.id)
  const targetDir = join(DIST_DIR, entry.id)
  rmSync(workDir, { recursive: true, force: true })
  rmSync(targetDir, { recursive: true, force: true })

  if (entry.gitRef) {
    if (!/^[A-Za-z0-9._/-]+$/.test(entry.gitRef)) {
      throw new Error(`Invalid gitRef in docs/versions.json for ${entry.id}: ${entry.gitRef}`)
    }
    const wtRoot = mkdtempSync(join(tmpdir(), `haskavel-docs-snap-${entry.id}-`))
    const wtDir = join(wtRoot, 'repo')
    console.log(
      `Building snapshot ${entry.id} (${entry.label} -> ${entry.base}) from git ref ${entry.gitRef}...`,
    )
    try {
      runGit(['worktree', 'add', '--detach', wtDir, entry.gitRef])
      migrateSnapshotAnalytics(wtDir)
      const mainNodeModules = join(DOCS_DIR, 'node_modules')
      const wtNodeModules = join(wtDir, 'docs', 'node_modules')
      if (existsSync(mainNodeModules) && !existsSync(wtNodeModules)) {
        symlinkSync(mainNodeModules, wtNodeModules, 'dir')
      }
      const starterNodeModules = join(REPO_ROOT, 'starter', 'node_modules')
      const wtStarterNodeModules = join(wtDir, 'starter', 'node_modules')
      if (existsSync(starterNodeModules) && !existsSync(wtStarterNodeModules)) {
        symlinkSync(starterNodeModules, wtStarterNodeModules, 'dir')
      }
      runVitePressBuild(
        {
          DOCS_BASE: entry.base,
          DOCS_VERSION: entry.id,
          DOCS_OUT_DIR: `.vitepress/dist-snapshots/${entry.id}`,
          DOCS_ORIGIN: docsOrigin,
        },
        wtDir,
      )
      cpSync(join(wtDir, 'docs', '.vitepress', 'dist-snapshots', entry.id), targetDir, {
        recursive: true,
      })
    } finally {
      spawnSync('git', ['worktree', 'remove', '--force', wtDir], {
        cwd: REPO_ROOT,
        stdio: 'ignore',
      })
      rmSync(wtRoot, { recursive: true, force: true })
    }
  } else {
    console.log(`Building snapshot ${entry.id} (${entry.label} -> ${entry.base})...`)
    runVitePressBuild({
      DOCS_BASE: entry.base,
      DOCS_VERSION: entry.id,
      DOCS_OUT_DIR: `.vitepress/dist-snapshots/${entry.id}`,
      DOCS_ORIGIN: docsOrigin,
    })
    cpSync(workDir, targetDir, { recursive: true })
  }

  for (const forbidden of ['sitemap.xml', 'llms.txt', 'llms-full.txt']) {
    const candidate = join(targetDir, forbidden)
    if (existsSync(candidate)) {
      rmSync(candidate, { force: true })
    }
  }

  const snapHtmlCount = countHtmlFiles(targetDir)
  assembledSummaries.push({ id: entry.id, base: entry.base, targetDir, htmlPages: snapHtmlCount })
}

const excludedTopDirs = new Set(['api', ...snapshotEntries.map((e) => e.id)])
const latestHtmlCount = countHtmlFiles(DIST_DIR, excludedTopDirs)
const elapsedSec = ((Date.now() - startedAt) / 1000).toFixed(1)

console.log(
  `Assembled latest (${latestEntry.base}: ${latestHtmlCount} HTML pages) and ${assembledSummaries.length} snapshot(s) in ${elapsedSec}s:`,
)
for (const item of assembledSummaries) {
  console.log(`  - ${item.id} (${item.base}): ${item.htmlPages} HTML pages -> ${item.targetDir}`)
}
