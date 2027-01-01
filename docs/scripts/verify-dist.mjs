import { existsSync, readdirSync, readFileSync, statSync } from 'node:fs'
import { dirname, join, normalize, relative, resolve } from 'node:path'
import { fileURLToPath } from 'node:url'

const BASE = '/haskavel/'
const SCRIPTS_DIR = dirname(fileURLToPath(import.meta.url))
const DOCS_DIR = resolve(SCRIPTS_DIR, '..')
const REPO_ROOT = resolve(DOCS_DIR, '..')
const DIST = resolve(DOCS_DIR, '.vitepress/dist')
const VERSIONS_PATH = join(DOCS_DIR, 'versions.json')

const args = new Set(process.argv.slice(2))
const skipApi = args.has('--skip-api')
const skipSnapshots = args.has('--skip-snapshots')

const MIT_API_PACKAGES = [
  'haskavel-contract',
  'haskavel-core',
  'haskavel-inertia',
  'haskavel-test',
  'haskavel-cli',
  'haskavel-driver-s3',
  'haskavel-driver-smtp',
  'haskavel-driver-redis',
  'haskavel-oauth',
]

const REQUIRED_BRAND_ASSETS = [
  'logo.svg',
  'logo-dark.svg',
  'favicon.svg',
  'favicon.ico',
  'favicon-16x16.png',
  'favicon-32x32.png',
  'favicon-48x48.png',
  'apple-touch-icon.png',
  'android-chrome-192x192.png',
  'android-chrome-512x512.png',
  'android-chrome-maskable-512x512.png',
  'mstile-150x150.png',
  'site.webmanifest',
  'browserconfig.xml',
  'og-image.png',
]

const REQUIRED_PAGES = [
  'index.html',
  '404.html',
  'sitemap.xml',
  'llms.txt',
  'llms-full.txt',
  'guide/getting-started.html',
  'guide/packages-and-extensions.html',
  'guide/configuration-and-lifecycle.html',
  'guide/routing-and-contracts.html',
  'guide/data-and-testing.html',
  'guide/database-backends.html',
  'guide/migrations.html',
  'guide/authentication-and-sessions.html',
  'guide/validation-and-patches.html',
  'guide/policies-and-security.html',
  'guide/uploads-and-storage.html',
  'guide/mail-and-capture.html',
  'guide/queues-and-jobs.html',
  'guide/durable-workflows.html',
  'guide/scheduling-cache-and-rate-limits.html',
  'guide/production-drivers.html',
  'guide/post-quantum-tls.html',
  'guide/redis-valkey-drivers.html',
  'guide/realtime-and-notifications.html',
  'guide/oauth-social-login.html',
  'guide/observability-and-health.html',
  'guide/deployment-and-operations.html',
  'guide/operator-diagnostics.html',
  'guide/frontend-and-views.html',
  'guide/react-inertia.html',
  'guide/haskell-frontends.html',
  'guide/cli-and-dev-workflow.html',
  'guide/upgrading.html',
  'guide/public-distribution.html',
  'guide/stage-0-walkthrough.html',
  'tutorial/index.html',
  'tutorial/01-setup-and-migrations.html',
  'tutorial/02-accounts-and-auth.html',
  'tutorial/03-validation-and-patch.html',
  'tutorial/04-policies-and-security.html',
  'tutorial/05-uploads-and-storage.html',
  'tutorial/06-typed-mail-and-capture.html',
  'tutorial/07-testing-and-verification.html',
  'tutorial/react-variant.html',
  'concepts/index.html',
  'concepts/monads-and-transactions.html',
  'concepts/routing-and-contracts.html',
  'concepts/models-and-queries.html',
  'concepts/frontend-paths.html',
  'concepts/packages-and-drivers.html',
  'concepts/architecture.html',
  'concepts/appm-webm-txm.html',
  'concepts/type-safe-contracts.html',
  'concepts/reload-and-module-boundaries.html',
  'concepts/laravel-to-haskell.html',
  'cookbook/typed-endpoint.html',
  'cookbook/n-plus-one-free-queries.html',
  'cookbook/reusable-extension.html',
  'cookbook/testing-strategies.html',
  'reference/laravel-to-haskell.html',
  'reference/glossary.html',
  'reference/packages.html',
  'reference/inertia-matrix.html',
  'reference/compatibility.html',
  'reference/configuration.html',
  'reference/cli.html',
  'reference/error-handling.html',
  'reference/stage-0-benchmarks.html',
  'reference/troubleshooting.html',
  'reference/beta-readiness.html',
  'reference/roadmap.html',
]

const POST_V01_PAGES = new Set([
  'guide/post-quantum-tls.html',
  'guide/durable-workflows.html',
  'guide/haskell-frontends.html',
  'guide/react-inertia.html',
  'guide/redis-valkey-drivers.html',
  'guide/realtime-and-notifications.html',
  'guide/oauth-social-login.html',
  'tutorial/react-variant.html',
])

const REQUIRED_SNAPSHOT_HTML = REQUIRED_PAGES.filter(
  (rel) => rel.endsWith('.html') && !POST_V01_PAGES.has(rel),
)

const REQUIRED_SEARCH_TERMS = [
  'Haskavel',
  'haskavel',
  'AppM',
  'TxM',
  'PostTitle',
  'postgresSessionStore',
  'Eloquent',
  'enqueueMailTx',
  'enqueueJobTx',
  'cacheRemember',
  'parseCronExpr',
  'UploadPolicy',
  'newS3Storage',
  'newSmtpMailer',
  'parseTraceparent',
  'ErrorReferenceId',
  'readyzWaiApp',
  'GHCRTS',
  'entrypoint.sh',
  'check-pvp.py',
  'check-release-plan.py',
  'index-state',
  'CHANGELOG.md',
  'IC-01',
  'InertiaConformanceSpec',
  'verify-release-readiness',
  'operator-diagnosis-drill',
  'verify-pilots',
  'pilot-issue-tracker',
  'pilot-ops-desk',
  'OB-TIME',
  'usePatchForm',
  'React Refresh dev preamble',
  'redisSessionStore',
  'readyzWaiAppWithProbes',
  'broadcastStreamWaiApp',
  'enqueueNotificationTx',
  'oauthWaiMount',
  'validateOidcIdTokenClaims',
]

const UMBRELLA_BRAND_RE = /\b(?:Caravel|GeorgeBuilds framework family)\b/i
const PASSERBY_SCRIPT_RE =
  /<script\b(?=[^>]*\bdefer(?:=["'][^"']*["'])?)(?=[^>]*\bsrc=["']https:\/\/analytics\.georgebuilds\.com\/b\.js["'])(?=[^>]*\bdata-site=["']w2ee2v["'])[^>]*><\/script>/i
const LEGACY_MATOMO_RE = /(?:_paq|matomo\.js|matomo\.php)/

function walkFiles(dir, predicate, out = []) {
  if (!existsSync(dir)) return out
  for (const entry of readdirSync(dir, { withFileTypes: true })) {
    const full = join(dir, entry.name)
    if (entry.isDirectory()) walkFiles(full, predicate, out)
    else if (entry.isFile() && predicate(entry.name, full)) out.push(full)
  }
  return out
}

function safeDecodeFragment(raw) {
  try {
    return decodeURIComponent(raw)
  } catch {
    return raw
  }
}

function verify404ClientBundle(siteRoot, siteBase, relLabel, requireVersionBanner, errors) {
  const file404 = join(siteRoot, '404.html')
  if (!existsSync(file404)) return
  const html = readFileSync(file404, 'utf8')
  const appScriptMatch = html.match(/<script type="module" src="([^"]+)"/)
  if (!appScriptMatch) {
    errors.push(`${relLabel}: missing client app module script`)
    return
  }
  const appRel = appScriptMatch[1].startsWith(siteBase)
    ? appScriptMatch[1].slice(siteBase.length)
    : appScriptMatch[1]
  const appFile = join(siteRoot, appRel)
  if (!existsSync(appFile)) {
    errors.push(`${relLabel}: missing app bundle ${appRel}`)
    return
  }
  const appBundle = readFileSync(appFile, 'utf8')
  const chunksDir = join(siteRoot, 'assets', 'chunks')
  const themeChunks = existsSync(chunksDir)
    ? readdirSync(chunksDir)
        .filter((f) => f.startsWith('theme.') && f.endsWith('.js'))
        .map((f) => readFileSync(join(chunksDir, f), 'utf8'))
    : []
  const combinedClientBundle = [appBundle, ...themeChunks].join('\n')
  const releaseMarker = requireVersionBanner ? 'Public Beta v0.1' : 'Recommended prerelease'
  if (
    !combinedClientBundle.includes('lh-alpha-banner') ||
    !combinedClientBundle.includes(releaseMarker) ||
    !combinedClientBundle.includes('Independent Laravel-inspired framework for Haskell.')
  ) {
    errors.push(
      `${relLabel}: client app/theme bundle is missing the release banner or non-affiliation notice`,
    )
  }
  if (requireVersionBanner && !combinedClientBundle.includes('lh-version-banner')) {
    errors.push(`${relLabel}: client app/theme bundle does not include snapshot version banner`)
  }
}

const errors = []
if (!existsSync(DIST)) {
  console.error(`Missing build output directory: ${DIST}`)
  process.exit(1)
}

// 1. Validate docs/versions.json and framework package version parity
let versionsManifest = null
if (!existsSync(VERSIONS_PATH)) {
  errors.push('Missing docs/versions.json version manifest')
} else {
  versionsManifest = JSON.parse(readFileSync(VERSIONS_PATH, 'utf8'))
  if (versionsManifest.schemaVersion !== 1) {
    errors.push(`docs/versions.json: expected schemaVersion 1, got ${versionsManifest.schemaVersion}`)
  }
  const latestEntry = versionsManifest.versions?.find((v) => v.isLatest)
  if (!latestEntry || latestEntry.base !== BASE) {
    errors.push(`docs/versions.json: expected latest entry with base ${BASE}`)
  }
  if (latestEntry?.packageVersion !== versionsManifest.packageVersion) {
    errors.push('docs/versions.json: latest entry must match packageVersion')
  }
  const frameworkRoot = join(REPO_ROOT, 'packages')
  for (const pkg of readdirSync(frameworkRoot).filter((name) => name.startsWith('haskavel-'))) {
    const cabalPath = join(frameworkRoot, pkg, `${pkg}.cabal`)
    const version = readFileSync(cabalPath, 'utf8').match(/^version:[ \t]*(\S+)/m)?.[1]
    if (version !== versionsManifest.packageVersion) {
      errors.push(`${pkg}.cabal version (${version}) must match docs/versions.json (${versionsManifest.packageVersion})`)
    }
  }
}

const snapshotEntries = (versionsManifest?.versions ?? []).filter((v) => !v.isLatest)
const snapshotIds = new Set(snapshotEntries.map((v) => v.id))

for (const rel of REQUIRED_PAGES) {
  const full = join(DIST, rel)
  if (!existsSync(full) || statSync(full).size === 0) {
    errors.push(`Missing or empty required file: ${rel}`)
  }
}

for (const rel of REQUIRED_BRAND_ASSETS) {
  const full = join(DIST, rel)
  if (!existsSync(full) || statSync(full).size === 0) {
    errors.push(`Missing or empty required brand asset: ${rel}`)
  }
}

const manifestPath = join(DIST, 'site.webmanifest')
if (existsSync(manifestPath)) {
  try {
    const manifest = JSON.parse(readFileSync(manifestPath, 'utf8'))
    if (manifest.start_url !== BASE) {
      errors.push(`site.webmanifest: expected start_url "${BASE}", got "${manifest.start_url}"`)
    }
    if (manifest.scope !== BASE) {
      errors.push(`site.webmanifest: expected scope "${BASE}", got "${manifest.scope}"`)
    }
    for (const icon of manifest.icons ?? []) {
      if (typeof icon.src !== 'string' || !icon.src.startsWith(BASE)) {
        errors.push(`site.webmanifest: icon src must start with ${BASE}, got "${icon.src}"`)
      } else {
        const iconFile = join(DIST, icon.src.slice(BASE.length))
        if (!existsSync(iconFile) || statSync(iconFile).size === 0) {
          errors.push(`site.webmanifest: missing icon target ${icon.src}`)
        }
      }
    }
  } catch (err) {
    errors.push(`site.webmanifest: invalid JSON (${err instanceof Error ? err.message : String(err)})`)
  }
}

const browserconfigPath = join(DIST, 'browserconfig.xml')
if (existsSync(browserconfigPath)) {
  const browserconfig = readFileSync(browserconfigPath, 'utf8')
  if (!browserconfig.includes(`src="${BASE}mstile-150x150.png"`)) {
    errors.push(`browserconfig.xml: expected tile icon src="${BASE}mstile-150x150.png"`)
  }
}

// 2. Verify /haskavel/api/ Haddock portal (unless --skip-api)
const apiRoot = join(DIST, 'api')
let apiHtmlCount = 0
if (!skipApi) {
  const requiredApiFiles = [
    'api/index.html',
    'api/doc-index.html',
    'api/doc-index.json',
    'api/quick-jump.min.js',
    ...MIT_API_PACKAGES.map((pkg) => `api/${pkg}/index.html`),
  ]
  for (const rel of requiredApiFiles) {
    const full = join(DIST, rel)
    if (!existsSync(full) || statSync(full).size === 0) {
      errors.push(`Missing or empty required Haddock API file: ${rel}`)
    }
  }

  for (const excluded of ['smtp-mail', 'application']) {
    if (existsSync(join(apiRoot, excluded))) {
      errors.push(`dist/api/${excluded} must be excluded from the unified Haddock API portal`)
    }
  }

  const remainingHaddockBins = walkFiles(apiRoot, (name) => name.endsWith('.haddock'))
  if (remainingHaddockBins.length > 0) {
    errors.push(
      `Found ${remainingHaddockBins.length} leftover *.haddock binary file(s) under dist/api/`,
    )
  }

  const apiIndexPath = join(apiRoot, 'index.html')
  if (existsSync(apiIndexPath)) {
    const apiIndexHtml = readFileSync(apiIndexPath, 'utf8')
    if (/\bsmtp-mail\b/i.test(apiIndexHtml)) {
      errors.push('dist/api/index.html must not list vendored smtp-mail')
    }
  }

  const crossLinkChecks = [
    {
      rel: 'api/haskavel-test/Haskavel-Test-Database.html',
      needle: '../haskavel-core/',
      label: 'haskavel-test -> ../haskavel-core/',
    },
    {
      rel: 'api/haskavel-cli/Haskavel-Cli-Command.html',
      needle: '../haskavel-inertia/',
      label: 'haskavel-cli -> ../haskavel-inertia/',
    },
    {
      rel: 'api/haskavel-driver-s3/Haskavel-Driver-S3.html',
      needle: '../haskavel-core/',
      label: 'haskavel-driver-s3 -> ../haskavel-core/',
    },
    {
      rel: 'api/haskavel-driver-s3/src/Haskavel.Driver.S3.html',
      needle: '../../haskavel-core/src/',
      label: 'haskavel-driver-s3/src -> ../../haskavel-core/src/',
    },
    {
      rel: 'api/haskavel-driver-redis/Haskavel-Driver-Redis-Session.html',
      needle: '../haskavel-core/',
      label: 'haskavel-driver-redis -> ../haskavel-core/',
    },
    {
      rel: 'api/haskavel-oauth/Haskavel-OAuth-Routes.html',
      needle: '../haskavel-core/',
      label: 'haskavel-oauth -> ../haskavel-core/',
    },
    {
      rel: 'api/haskavel-core/Haskavel-Prelude.html',
      needle: 'https://hackage.haskell.org/package/',
      label: 'haskavel-core -> Hackage external dependency docs',
    },
  ]
  for (const check of crossLinkChecks) {
    const full = join(DIST, check.rel)
    if (!existsSync(full)) {
      errors.push(`Missing Haddock cross-link check target: ${check.rel}`)
    } else if (!readFileSync(full, 'utf8').includes(check.needle)) {
      errors.push(`${check.rel}: missing expected cross-link (${check.label}: ${check.needle})`)
    }
  }
}

// 3. Verify versioned snapshots under /haskavel/<id>/ (unless --skip-snapshots)
let snapshotHtmlCount = 0
if (!skipSnapshots) {
  if (snapshotEntries.length === 0) {
    errors.push('docs/versions.json must register at least one versioned snapshot (e.g. v0.1)')
  }
  for (const snap of snapshotEntries) {
    const snapRoot = join(DIST, snap.id)
    if (!existsSync(snapRoot)) {
      errors.push(`Missing snapshot directory: ${snap.id}/`)
      continue
    }
    for (const rel of REQUIRED_SNAPSHOT_HTML) {
      const full = join(snapRoot, rel)
      if (!existsSync(full) || statSync(full).size === 0) {
        errors.push(`Missing or empty snapshot page: ${snap.id}/${rel}`)
      }
    }
    for (const forbidden of ['sitemap.xml', 'llms.txt', 'llms-full.txt']) {
      if (existsSync(join(snapRoot, forbidden))) {
        errors.push(`Snapshot ${snap.id}/ must not ship duplicate ${forbidden}`)
      }
    }
    const snapChunksDir = join(snapRoot, 'assets', 'chunks')
    const snapSearchChunks = existsSync(snapChunksDir)
      ? readdirSync(snapChunksDir).filter(
          (f) => f.includes('localSearchIndex') && f.endsWith('.js'),
        )
      : []
    if (
      snapSearchChunks.length === 0 ||
      snapSearchChunks.every((f) => statSync(join(snapChunksDir, f)).size === 0)
    ) {
      errors.push(`Snapshot ${snap.id}/ is missing non-empty local static search index chunk`)
    }
    verify404ClientBundle(snapRoot, snap.base, `${snap.id}/404.html`, true, errors)
  }
}

// 4. Scan all HTML files (latest, snapshots, and /api/)
const allHtmlFiles = walkFiles(DIST, (name) => name.endsWith('.html'))
const pageIds = new Map()
let latestHtmlCount = 0

function classifyHtml(relFile) {
  const firstSeg = relFile.split('/')[0]
  if (firstSeg === 'api') return { kind: 'api', snapshot: null }
  if (snapshotIds.has(firstSeg)) {
    return {
      kind: 'snapshot',
      snapshot: snapshotEntries.find((s) => s.id === firstSeg),
    }
  }
  return { kind: 'latest', snapshot: null }
}

for (const file of allHtmlFiles) {
  const html = readFileSync(file, 'utf8')
  const relFile = relative(DIST, file).replace(/\\/g, '/')
  const ids = new Set()
  for (const m of html.matchAll(/\bid="([^"]+)"/g)) ids.add(m[1])
  for (const m of html.matchAll(/<a\b[^>]*\bname="([^"]+)"/gi)) ids.add(m[1])
  pageIds.set(file, ids)

  const { kind, snapshot } = classifyHtml(relFile)
  if (kind === 'api' && skipApi) continue
  if (kind === 'snapshot' && skipSnapshots) continue

  if (/<meta\b[^>]*name=["']keywords["']/i.test(html)) {
    errors.push(`${relFile}: must not emit <meta name="keywords">`)
  }
  if (html.includes('src/Laravel/')) {
    errors.push(`${relFile}: contains stale src/Laravel/ path (expected src/Haskavel/)`)
  }
  if (UMBRELLA_BRAND_RE.test(html)) {
    errors.push(`${relFile}: contains forbidden umbrella brand string`)
  }
  if (!PASSERBY_SCRIPT_RE.test(html)) {
    errors.push(`${relFile}: missing passerby analytics beacon (site w2ee2v)`)
  }
  if (LEGACY_MATOMO_RE.test(html)) {
    errors.push(`${relFile}: contains legacy Matomo tracking snippet`)
  }

  if (kind === 'api') {
    apiHtmlCount += 1
    if (!html.includes('lh-api-bar') || !html.includes(`href="${BASE}"`)) {
      errors.push(`${relFile}: missing lh-api-bar navigation linking back to ${BASE}`)
    }
    continue
  }

  if (kind === 'snapshot') {
    snapshotHtmlCount += 1
    const snapRel = relFile.slice(snapshot.id.length + 1)
    if (!/<meta\b[^>]*name=["']robots["'][^>]*content=["'][^"']*noindex/i.test(html)) {
      errors.push(`${relFile}: snapshot page must emit <meta name="robots" content="noindex">`)
    }
    if (snapRel !== '404.html') {
      const canonicalMatch = html.match(/<link\b[^>]*rel=["']canonical["'][^>]*href=["']([^"']+)["']/i)
      if (!canonicalMatch) {
        errors.push(`${relFile}: snapshot page missing canonical link to latest docs`)
      } else {
        const canonicalPath = new URL(canonicalMatch[1]).pathname
        if (!canonicalPath.startsWith(BASE) || canonicalPath.startsWith(snapshot.base)) {
          errors.push(
            `${relFile}: snapshot canonical URL must point to latest (${BASE}), got ${canonicalMatch[1]}`,
          )
        }
      }
      if (!html.includes('lh-version-banner')) {
        errors.push(`${relFile}: snapshot page missing lh-version-banner`)
      }
      if (
        !html.includes('lh-alpha-banner') ||
        !html.includes('Public Beta v0.1') ||
        !html.includes('Independent Laravel-inspired framework for Haskell.')
      ) {
        errors.push(
          `${relFile}: missing persistent Public Beta v0.1 banner or non-affiliation notice`,
        )
      }
      if (!html.includes('lh-version-switcher') || !html.includes(`${BASE}api/index.html`)) {
        errors.push(`${relFile}: missing top-nav Version Switcher or static API Reference link`)
      }
      if (!html.includes('Siblings')) {
        errors.push(`${relFile}: missing preserved Siblings dropdown in top navigation`)
      }
    }
    continue
  }

  // Latest HTML pages
  latestHtmlCount += 1
  const requiredLatestHeadNeedles = [
    `href="${BASE}favicon.ico"`,
    `href="${BASE}favicon.svg"`,
    `href="${BASE}favicon-32x32.png"`,
    `href="${BASE}favicon-16x16.png"`,
    `href="${BASE}apple-touch-icon.png"`,
    `href="${BASE}site.webmanifest"`,
    `content="${BASE}browserconfig.xml"`,
    'name="theme-color" content="#fffcfa" media="(prefers-color-scheme: light)"',
    'name="theme-color" content="#1c181a" media="(prefers-color-scheme: dark)"',
    'name="msapplication-TileColor" content="#1c181a"',
    'property="og:image:type" content="image/png"',
    'property="og:image:width" content="1200"',
    'property="og:image:height" content="630"',
    'property="og:image:alt" content="Haskavel"',
    'name="twitter:card" content="summary_large_image"',
    'name="twitter:image:alt" content="Haskavel"',
  ]
  for (const needle of requiredLatestHeadNeedles) {
    if (!html.includes(needle)) {
      errors.push(`${relFile}: missing required brand/SEO head tag (${needle})`)
    }
  }
  if (!/<meta\b[^>]*property="og:image"[^>]*content="https:\/\/[^"]+\/og-image\.png"/i.test(html)) {
    errors.push(`${relFile}: missing absolute og:image meta tag pointing to og-image.png`)
  }
  if (!/<meta\b[^>]*name="twitter:image"[^>]*content="https:\/\/[^"]+\/og-image\.png"/i.test(html)) {
    errors.push(`${relFile}: missing absolute twitter:image meta tag pointing to og-image.png`)
  }
  if (!/"@type":"SoftwareSourceCode"[^<]*"image":"https:\/\/[^"]+\/og-image\.png"/.test(html)) {
    errors.push(`${relFile}: SoftwareSourceCode JSON-LD missing absolute og-image.png image URL`)
  }
  if (relFile === '404.html') {
    verify404ClientBundle(DIST, BASE, '404.html', false, errors)
  } else {
    if (!html.includes(`${BASE}logo.svg`) || !html.includes(`${BASE}logo-dark.svg`)) {
      errors.push(`${relFile}: missing light/dark vector logo references (${BASE}logo.svg / logo-dark.svg)`)
    }
    if (
      !html.includes('lh-alpha-banner') ||
      !html.includes('Recommended prerelease') ||
      !html.includes('Independent Laravel-inspired framework for Haskell.')
    ) {
      errors.push(
        `${relFile}: missing recommended prerelease banner or non-affiliation notice`,
      )
    }
    if (!html.includes('lh-version-switcher') || !html.includes(`${BASE}api/index.html`)) {
      errors.push(`${relFile}: missing top-nav Version Switcher or static API Reference link`)
    }
    if (!html.includes('Siblings')) {
      errors.push(`${relFile}: missing preserved Siblings dropdown in top navigation`)
    }
  }
}

// README links open the deployed documentation, so check their fragments against this build.
const readme = readFileSync(join(REPO_ROOT, 'README.md'), 'utf8')
for (const match of readme.matchAll(/\]\(https:\/\/georgebuilds\.github\.io\/haskavel\/([^#)]+)#([^)]+)\)/g)) {
  if (!pageIds.get(join(DIST, match[1]))?.has(safeDecodeFragment(match[2]))) {
    errors.push(`README.md: missing documentation target ${match[1]}#${match[2]}`)
  }
}

// 5. Link, fragment, asset, and base-path compliance check across all scanned HTML files
let rootRelativeBypassCount = 0
let brokenLinkOrFragmentCount = 0
let missingAssetCount = 0

const UPSTREAM_BASE_PRELUDE_REEXPORT_TARGETS = new Set([
  'List.html',
  'Foldable.html',
  'Data.html',
  'B.html',
  'System-Random-Stateful.html',
  '=)',
])

for (const file of allHtmlFiles) {
  const relFile = relative(DIST, file).replace(/\\/g, '/')
  const { kind } = classifyHtml(relFile)
  if (kind === 'api' && skipApi) continue
  if (kind === 'snapshot' && skipSnapshots) continue

  let html = readFileSync(file, 'utf8')
  if (kind === 'api') {
    // Haddock 2.31.1 emits self-links and inherited method anchors inside
    // derived/external instance blocks whose targets live in external packages.
    html = html
      .replace(/<div class="subs methods">[\s\S]*?<\/div>/g, '')
      .replace(/<a\b[^>]*href="#[^"]+"[^>]*class="selflink"[^>]*>#<\/a>/g, '')
  }

  for (const m of html.matchAll(/\b(href|src)="([^"]+)"/g)) {
    const attr = m[1]
    const raw = m[2].trim()
    if (!raw || /^(https?:|mailto:|tel:|data:|javascript:|\/\/)/i.test(raw)) continue
    const [pathWithQuery, fragment] = raw.split('#')
    const [pathOnly] = pathWithQuery.split('?')

    if (!pathOnly) {
      if (kind === 'api' && relFile.includes('/src/') && /^local-\d+$/.test(fragment ?? '')) {
        continue
      }
      if (fragment && !pageIds.get(file)?.has(safeDecodeFragment(fragment))) {
        brokenLinkOrFragmentCount += 1
        errors.push(`${relFile}: missing same-page anchor #${fragment}`)
      }
      continue
    }

    if (
      relFile === 'api/haskavel-core/Haskavel-Prelude.html' &&
      UPSTREAM_BASE_PRELUDE_REEXPORT_TARGETS.has(pathOnly)
    ) {
      continue
    }

    let candidate
    if (pathOnly.startsWith('/')) {
      if (!pathOnly.startsWith(BASE)) {
        rootRelativeBypassCount += 1
        errors.push(`${relFile}: root-relative URL bypasses base (${BASE}): ${raw}`)
        continue
      }
      if (skipApi && pathOnly.startsWith(`${BASE}api/`)) {
        continue
      }
      if (skipSnapshots && snapshotEntries.some((s) => pathOnly.startsWith(s.base))) {
        continue
      }
      candidate = join(DIST, pathOnly.slice(BASE.length))
    } else {
      candidate = resolve(dirname(file), pathOnly)
    }

    const resolved =
      existsSync(candidate) && statSync(candidate).isDirectory()
        ? join(candidate, 'index.html')
        : existsSync(candidate)
          ? candidate
          : existsSync(`${candidate}.html`)
            ? `${candidate}.html`
            : null

    if (!resolved || !normalize(resolved).startsWith(DIST) || statSync(resolved).size === 0) {
      if (attr === 'src' || !pathOnly.endsWith('.html')) {
        missingAssetCount += 1
      } else {
        brokenLinkOrFragmentCount += 1
      }
      errors.push(`${relFile}: broken internal link or missing asset: ${raw}`)
      continue
    }

    if (fragment && resolved.endsWith('.html')) {
      const targetIds = pageIds.get(resolved)
      const decoded = safeDecodeFragment(fragment)
      if (!targetIds || !targetIds.has(decoded)) {
        brokenLinkOrFragmentCount += 1
        errors.push(
          `${relFile}: broken fragment #${fragment} on target ${relative(DIST, resolved)}`,
        )
      }
    }
  }
}

// 6. Verify root sitemap.xml excludes noindex snapshots
let sitemapUrlCount = 0
const sitemapPath = join(DIST, 'sitemap.xml')
if (existsSync(sitemapPath)) {
  const sitemap = readFileSync(sitemapPath, 'utf8')
  for (const m of sitemap.matchAll(/<loc>([^<]+)<\/loc>/g)) {
    sitemapUrlCount += 1
    const pathname = new URL(m[1]).pathname
    if (!pathname.startsWith(BASE)) {
      errors.push(`sitemap.xml: URL outside base ${BASE}: ${m[1]}`)
    }
    for (const snap of snapshotEntries) {
      if (pathname.startsWith(snap.base)) {
        errors.push(`sitemap.xml: must exclude noindex snapshot URL ${m[1]}`)
      }
    }
  }
  if (sitemapUrlCount === 0) {
    errors.push('sitemap.xml contains zero <loc> entries')
  }
}

// 7. Verify llms.txt and llms-full.txt per https://llmstxt.org/
const llmsPath = join(DIST, 'llms.txt')
const llmsFullPath = join(DIST, 'llms-full.txt')
let llmsLinkCount = 0
let llmsFullBytes = 0
const PLANNING_LABEL_RE = /\b(?:Square|Squares|Gate|Gates|Batch|Batches)\s+`?\d/i
const AI_ATTRIBUTION_RE =
  /\b(?:(?:Generated|Written)\s+(?:by|with)\s+(?:AI|Claude|GPT|Gemini|Codex|Antigravity|Copilot)|Co-Authored-By:|Claude|Anthropic|OpenAI|Gemini|Antigravity)\b/i

if (existsSync(llmsPath)) {
  const llmsText = readFileSync(llmsPath, 'utf8')
  if (!llmsText.startsWith('# Haskavel\n')) {
    errors.push('llms.txt: must start with H1 "# Haskavel"')
  }
  if (!/^> /m.test(llmsText)) {
    errors.push('llms.txt: missing blockquote summary')
  }
  for (const heading of [
    '## Quickstart',
    '## Tutorial',
    '## Core Concepts',
    '## Guides',
    '## Cookbook',
    '## Reference',
  ]) {
    if (!llmsText.includes(heading)) {
      errors.push(`llms.txt: missing required section heading ${heading}`)
    }
  }
  if (!llmsText.includes(`${BASE}llms-full.txt`)) {
    errors.push(`llms.txt: missing link to ${BASE}llms-full.txt`)
  }
  if (!llmsText.includes(`${BASE}api/index.html`)) {
    errors.push(`llms.txt: missing link to unified Haddock API reference ${BASE}api/index.html`)
  }
  if (/[\u2014\u2015]/.test(llmsText)) {
    errors.push('llms.txt: contains forbidden em-dash or horizontal bar')
  }
  if (PLANNING_LABEL_RE.test(llmsText)) {
    errors.push('llms.txt: contains internal Square/Gate/Batch planning label')
  }
  if (AI_ATTRIBUTION_RE.test(llmsText)) {
    errors.push('llms.txt: contains AI or agent attribution')
  }
  for (const m of llmsText.matchAll(/\]\((https?:\/\/[^)\s]+)\)/g)) {
    llmsLinkCount += 1
    const parsed = new URL(m[1])
    if (!parsed.pathname.startsWith(BASE)) {
      errors.push(`llms.txt: URL outside base ${BASE}: ${m[1]}`)
      continue
    }
    if (skipApi && parsed.pathname.startsWith(`${BASE}api/`)) {
      continue
    }
    const relTarget = parsed.pathname.slice(BASE.length)
    const candidate =
      relTarget === '' || relTarget.endsWith('/')
        ? join(DIST, relTarget, 'index.html')
        : join(DIST, relTarget)
    if (!existsSync(candidate) || statSync(candidate).size === 0) {
      errors.push(`llms.txt: canonical link target missing in dist: ${m[1]}`)
    }
  }
  if (llmsLinkCount === 0) {
    errors.push('llms.txt: contains zero canonical links')
  }
}

if (existsSync(llmsFullPath)) {
  const llmsFullText = readFileSync(llmsFullPath, 'utf8')
  llmsFullBytes = statSync(llmsFullPath).size
  if (!llmsFullText.includes(BASE)) {
    errors.push(`llms-full.txt: does not reference base path ${BASE}`)
  }
  if (/[\u2014\u2015]/.test(llmsFullText)) {
    errors.push('llms-full.txt: contains forbidden em-dash or horizontal bar')
  }
  if (PLANNING_LABEL_RE.test(llmsFullText)) {
    errors.push('llms-full.txt: contains internal Square/Gate/Batch planning label')
  }
  if (AI_ATTRIBUTION_RE.test(llmsFullText)) {
    errors.push('llms-full.txt: contains AI or agent attribution')
  }
  if (/\{\{\s*(?:pins|workspace|data|pkg|mod|exe|suite)\./.test(llmsFullText)) {
    errors.push('llms-full.txt: contains unresolved Vue template interpolation')
  }
  if (llmsFullText.includes('src/Laravel/')) {
    errors.push('llms-full.txt: contains stale src/Laravel/ path (expected src/Haskavel/)')
  }
}

// 8. Verify latest VitePress local search index
const chunksDir = join(DIST, 'assets', 'chunks')
const searchChunks = existsSync(chunksDir)
  ? readdirSync(chunksDir).filter((f) => f.includes('localSearchIndex') && f.endsWith('.js'))
  : []
let searchChunkBytes = 0
if (searchChunks.length === 0) {
  errors.push('Missing VitePress local static search index chunk under assets/chunks/')
} else {
  const indexText = searchChunks
    .map((f) => {
      const full = join(chunksDir, f)
      searchChunkBytes += statSync(full).size
      return readFileSync(full, 'utf8')
    })
    .join('\n')
  if (searchChunkBytes === 0) {
    errors.push('Local static search index chunk is empty')
  }
  const lowerIndexText = indexText.toLowerCase()
  for (const term of REQUIRED_SEARCH_TERMS) {
    if (!lowerIndexText.includes(term.toLowerCase())) {
      errors.push(`Local search index does not contain required term: ${term}`)
    }
  }
}

if (errors.length > 0) {
  console.error(`verify-dist failed with ${errors.length} issue(s):\n- ${errors.join('\n- ')}`)
  process.exit(1)
}

const totalHtmlScanned = latestHtmlCount + snapshotHtmlCount + apiHtmlCount
console.log(
  [
    `verify-dist passed:`,
    `${totalHtmlScanned} HTML pages scanned (latest=${latestHtmlCount}, snapshots=${snapshotHtmlCount}, api=${apiHtmlCount})`,
    `${REQUIRED_PAGES.length} required routes + ${REQUIRED_BRAND_ASSETS.length} brand assets verified`,
    `${sitemapUrlCount} sitemap URLs under ${BASE}`,
    `${rootRelativeBypassCount} base-path bypasses`,
    `${brokenLinkOrFragmentCount} broken links/fragments`,
    `${missingAssetCount} missing assets`,
    `${searchChunks.length} local search chunk(s) (${searchChunkBytes} bytes, all ${REQUIRED_SEARCH_TERMS.length} terms indexed)`,
    `llms.txt (${llmsLinkCount} canonical links) + llms-full.txt (${llmsFullBytes} bytes) verified`,
  ].join(' | '),
)
