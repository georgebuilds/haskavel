import { existsSync, readdirSync, readFileSync, statSync } from 'node:fs'
import { dirname, join, normalize, relative, resolve } from 'node:path'
import { fileURLToPath } from 'node:url'

const BASE = '/haskavel/'
const DIST = resolve(dirname(fileURLToPath(import.meta.url)), '../.vitepress/dist')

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
  'guide/scheduling-cache-and-rate-limits.html',
  'guide/production-drivers.html',
  'guide/observability-and-health.html',
  'guide/deployment-and-operations.html',
  'guide/frontend-and-views.html',
  'guide/cli-and-dev-workflow.html',
  'guide/upgrading.html',
  'guide/stage-0-walkthrough.html',
  'tutorial/index.html',
  'tutorial/01-setup-and-migrations.html',
  'tutorial/02-accounts-and-auth.html',
  'tutorial/03-validation-and-patch.html',
  'tutorial/04-policies-and-security.html',
  'tutorial/05-uploads-and-storage.html',
  'tutorial/06-typed-mail-and-capture.html',
  'tutorial/07-testing-and-verification.html',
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
  'reference/compatibility.html',
  'reference/configuration.html',
  'reference/cli.html',
  'reference/error-handling.html',
  'reference/stage-0-benchmarks.html',
  'reference/troubleshooting.html',
  'reference/roadmap.html',
]

// Future extension point: unified Haddock (/api/) and minor-version
// snapshots (/v0.x/) stay deferred and must not be linked as active anchors yet.
const RESERVED_FUTURE_PREFIXES = ['/haskavel/api/', '/haskavel/v0.']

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
]

function walkHtml(dir, out = []) {
  for (const entry of readdirSync(dir, { withFileTypes: true })) {
    const full = join(dir, entry.name)
    if (entry.isDirectory()) walkHtml(full, out)
    else if (entry.isFile() && entry.name.endsWith('.html')) out.push(full)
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

const errors = []
if (!existsSync(DIST)) {
  console.error(`Missing build output directory: ${DIST}`)
  process.exit(1)
}

for (const rel of REQUIRED_PAGES) {
  const full = join(DIST, rel)
  if (!existsSync(full) || statSync(full).size === 0) {
    errors.push(`Missing or empty required file: ${rel}`)
  }
}

const htmlFiles = walkHtml(DIST)
const pageIds = new Map()
for (const file of htmlFiles) {
  const html = readFileSync(file, 'utf8')
  const relFile = relative(DIST, file)
  const ids = new Set()
  for (const m of html.matchAll(/\bid="([^"]+)"/g)) ids.add(m[1])
  pageIds.set(file, ids)

  if (relFile === '404.html') {
    // VitePress renders 404.html client-side into #app using the main app bundle
    // and shared theme chunk, mounting DefaultTheme.Layout with the layout-top AlphaBanner.
    const appScriptMatch = html.match(/<script type="module" src="([^"]+)"/)
    if (!appScriptMatch) {
      errors.push('404.html: missing client app module script')
    } else {
      const appRel = appScriptMatch[1].startsWith(BASE)
        ? appScriptMatch[1].slice(BASE.length)
        : appScriptMatch[1]
      const appFile = join(DIST, appRel)
      if (!existsSync(appFile)) {
        errors.push(`404.html: missing app bundle ${appRel}`)
      } else {
        const appBundle = readFileSync(appFile, 'utf8')
        const chunksDirFor404 = join(DIST, 'assets', 'chunks')
        const themeChunks = existsSync(chunksDirFor404)
          ? readdirSync(chunksDirFor404)
              .filter((f) => f.startsWith('theme.') && f.endsWith('.js'))
              .map((f) => readFileSync(join(chunksDirFor404, f), 'utf8'))
          : []
        const combinedClientBundle = [appBundle, ...themeChunks].join('\n')
        if (
          !combinedClientBundle.includes('lh-alpha-banner') ||
          !combinedClientBundle.includes('Pre-1.0 Alpha') ||
          !combinedClientBundle.includes('Independent Laravel-inspired framework for Haskell.')
        ) {
          errors.push(
            '404.html: client app/theme bundle does not include persistent pre-1.0 alpha banner or non-affiliation notice',
          )
        }
      }
    }
  } else if (
    !html.includes('lh-alpha-banner') ||
    !html.includes('Pre-1.0 Alpha') ||
    !html.includes('Independent Laravel-inspired framework for Haskell.')
  ) {
    errors.push(
      `${relFile}: missing persistent pre-1.0 alpha banner or non-affiliation notice`,
    )
  }

  if (/<meta\b[^>]*name=["']keywords["']/i.test(html)) {
    errors.push(`${relFile}: must not emit <meta name="keywords">`)
  }
  if (html.includes('src/Laravel/')) {
    errors.push(`${relFile}: contains stale src/Laravel/ path (expected src/Haskavel/)`)
  }
  if (
    !html.includes('analytics.georgebuilds.com/') ||
    !/setSiteId["'],\s*["']8["']/.test(html)
  ) {
    errors.push(`${relFile}: missing Matomo Site ID 8 tracking snippet`)
  }
}

let rootRelativeBypassCount = 0
let brokenLinkOrFragmentCount = 0
let missingAssetCount = 0

for (const file of htmlFiles) {
  const html = readFileSync(file, 'utf8')
  const relFile = relative(DIST, file)
  for (const m of html.matchAll(/\b(href|src)="([^"]+)"/g)) {
    const attr = m[1]
    const raw = m[2].trim()
    if (!raw || /^(https?:|mailto:|tel:|data:|javascript:|\/\/)/i.test(raw)) continue
    const [pathWithQuery, fragment] = raw.split('#')
    const [pathOnly] = pathWithQuery.split('?')

    if (!pathOnly) {
      if (fragment && !pageIds.get(file)?.has(safeDecodeFragment(fragment))) {
        brokenLinkOrFragmentCount += 1
        errors.push(`${relFile}: missing same-page anchor #${fragment}`)
      }
      continue
    }

    let candidate
    if (pathOnly.startsWith('/')) {
      if (!pathOnly.startsWith(BASE)) {
        rootRelativeBypassCount += 1
        errors.push(`${relFile}: root-relative URL bypasses base (${BASE}): ${raw}`)
        continue
      }
      if (RESERVED_FUTURE_PREFIXES.some((p) => pathOnly.startsWith(p))) {
        brokenLinkOrFragmentCount += 1
        errors.push(`${relFile}: active link points to deferred Stage 4 Square 4.2 path: ${raw}`)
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
        errors.push(`${relFile}: broken fragment #${fragment} on target ${relative(DIST, resolved)}`)
      }
    }
  }
}

let sitemapUrlCount = 0
const sitemapPath = join(DIST, 'sitemap.xml')
if (existsSync(sitemapPath)) {
  const sitemap = readFileSync(sitemapPath, 'utf8')
  for (const m of sitemap.matchAll(/<loc>([^<]+)<\/loc>/g)) {
    sitemapUrlCount += 1
    if (!new URL(m[1]).pathname.startsWith(BASE)) {
      errors.push(`sitemap.xml: URL outside base ${BASE}: ${m[1]}`)
    }
  }
  if (sitemapUrlCount === 0) {
    errors.push('sitemap.xml contains zero <loc> entries')
  }
}

// Verify llms.txt and llms-full.txt per https://llmstxt.org/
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
    const relTarget = parsed.pathname.slice(BASE.length)
    const candidate = relTarget === '' || relTarget.endsWith('/')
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

console.log(
  [
    `verify-dist passed:`,
    `${htmlFiles.length} HTML pages scanned`,
    `${REQUIRED_PAGES.length} required routes verified`,
    `${sitemapUrlCount} sitemap URLs under ${BASE}`,
    `${rootRelativeBypassCount} base-path bypasses`,
    `${brokenLinkOrFragmentCount} broken links/fragments`,
    `${missingAssetCount} missing assets`,
    `${searchChunks.length} local search chunk(s) (${searchChunkBytes} bytes, all ${REQUIRED_SEARCH_TERMS.length} terms indexed)`,
    `llms.txt (${llmsLinkCount} canonical links) + llms-full.txt (${llmsFullBytes} bytes) verified`,
  ].join(' | '),
)
