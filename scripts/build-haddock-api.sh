#!/usr/bin/env bash
set -euo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$REPO_ROOT"

OUT_DIR="${REPO_ROOT}/docs/.vitepress/dist/api"
BUILDDIR="dist-newstyle-drivers"
PROJECT_FILE="cabal.project.drivers"
HACKAGE_LOC='https://hackage.haskell.org/package/$pkg-$version/docs'

while [[ $# -gt 0 ]]; do
  case "$1" in
    --output) OUT_DIR="$2"; shift 2 ;;
    --builddir) BUILDDIR="$2"; shift 2 ;;
    --project-file) PROJECT_FILE="$2"; shift 2 ;;
    *) echo "Unknown argument: $1" >&2; exit 2 ;;
  esac
done

VERSION="$(awk '/^version:[[:space:]]*/ {print $2; exit}' packages/haskavel-core/haskavel-core.cabal)"
TMP_DIR="$(mktemp -d)"
trap 'rm -rf "$TMP_DIR"' EXIT
STAGE_DIR="${TMP_DIR}/interfaces"
STAGE_HTML="${TMP_DIR}/html"
LOG_DIR="${TMP_DIR}/logs"
mkdir -p "$STAGE_DIR" "$STAGE_HTML" "$LOG_DIR"

COMMON_FLAGS=(
  --project-file="$PROJECT_FILE"
  --builddir="$BUILDDIR"
  --haddock-quickjump
  --haddock-hyperlink-source
  --haddock-html-location="$HACKAGE_LOC"
)

find_doc_dir() {
  local pkg="$1"
  local found
  found="$(find "${BUILDDIR}/build" -path "*/${pkg}-${VERSION}/doc/html/${pkg}" -type d | head -n 1)"
  if [[ -z "$found" ]]; then
    found="$(find "${BUILDDIR}/build" -path "*/${pkg}-*/doc/html/${pkg}" -type d | head -n 1)"
  fi
  if [[ -z "$found" || ! -f "${found}/${pkg}.haddock" ]]; then
    echo "Expected Haddock output and ${pkg}.haddock for ${pkg}, found none under ${BUILDDIR}/build" >&2
    exit 1
  fi
  printf '%s\n' "$found"
}

# Wave 1: haskavel-core (base layer of all other framework packages)
cabal haddock "${COMMON_FLAGS[@]}" \
  --haddock-options="--use-contents=../index.html --use-index=../doc-index.html" \
  lib:haskavel-core 2>&1 | tee "${LOG_DIR}/wave1.log"

CORE_DIR="$(find_doc_dir haskavel-core)"
cp "${CORE_DIR}/haskavel-core.haddock" "${STAGE_DIR}/haskavel-core.haddock"
cp -R "$CORE_DIR" "${STAGE_HTML}/haskavel-core"

# Wave 2: packages depending on haskavel-core
CORE_RI="--read-interface=../haskavel-core,../haskavel-core/src,${STAGE_DIR}/haskavel-core.haddock"
cabal haddock "${COMMON_FLAGS[@]}" \
  --haddock-options="${CORE_RI} --use-contents=../index.html --use-index=../doc-index.html" \
  lib:haskavel-inertia lib:haskavel-driver-s3 lib:haskavel-driver-smtp 2>&1 | tee "${LOG_DIR}/wave2.log"

INERTIA_DIR="$(find_doc_dir haskavel-inertia)"
S3_DIR="$(find_doc_dir haskavel-driver-s3)"
SMTP_DIR="$(find_doc_dir haskavel-driver-smtp)"
cp "${INERTIA_DIR}/haskavel-inertia.haddock" "${STAGE_DIR}/haskavel-inertia.haddock"
cp -R "$INERTIA_DIR" "${STAGE_HTML}/haskavel-inertia"
cp -R "$S3_DIR" "${STAGE_HTML}/haskavel-driver-s3"
cp -R "$SMTP_DIR" "${STAGE_HTML}/haskavel-driver-smtp"

# Wave 3: packages depending on haskavel-core and haskavel-inertia
INERTIA_RI="--read-interface=../haskavel-inertia,../haskavel-inertia/src,${STAGE_DIR}/haskavel-inertia.haddock"
cabal haddock "${COMMON_FLAGS[@]}" \
  --haddock-options="${CORE_RI} ${INERTIA_RI} --use-contents=../index.html --use-index=../doc-index.html" \
  lib:haskavel-test lib:haskavel-cli 2>&1 | tee "${LOG_DIR}/wave3.log"

TEST_DIR="$(find_doc_dir haskavel-test)"
CLI_DIR="$(find_doc_dir haskavel-cli)"
cp -R "$TEST_DIR" "${STAGE_HTML}/haskavel-test"
cp -R "$CLI_DIR" "${STAGE_HTML}/haskavel-cli"

# Fail fast on any Haddock parse error or missing cross-link to exported Haskavel.* symbols
python3 - "${LOG_DIR}" <<'PY'
import pathlib, re, sys

log_dir = pathlib.Path(sys.argv[1])
errors = []
for log_file in sorted(log_dir.glob("wave*.log")):
    text = log_file.read_text(encoding="utf-8", errors="replace")
    for line in text.splitlines():
        if re.search(r"haddock:.*parse error|Failed to build documentation", line, re.I):
            errors.append(f"{log_file.name}: {line.strip()}")
        if re.match(r"^\s+-\s+Haskavel\.", line):
            errors.append(f"{log_file.name}: unresolved cross-package symbol {line.strip()}")
if errors:
    print("Haddock hygiene check failed:", file=sys.stderr)
    for err in errors:
        print(f"  - {err}", file=sys.stderr)
    sys.exit(1)
PY

# Wave 4: Assemble clean unified /api/ directory (strictly the 6 MIT packages)
rm -rf "$OUT_DIR"
mkdir -p "$OUT_DIR"

cp -R "${STAGE_HTML}/haskavel-core" "${OUT_DIR}/haskavel-core"
cp -R "${STAGE_HTML}/haskavel-inertia" "${OUT_DIR}/haskavel-inertia"
cp -R "${STAGE_HTML}/haskavel-test" "${OUT_DIR}/haskavel-test"
cp -R "${STAGE_HTML}/haskavel-cli" "${OUT_DIR}/haskavel-cli"
cp -R "${STAGE_HTML}/haskavel-driver-s3" "${OUT_DIR}/haskavel-driver-s3"
cp -R "${STAGE_HTML}/haskavel-driver-smtp" "${OUT_DIR}/haskavel-driver-smtp"

PROLOGUE="${TMP_DIR}/prologue.txt"
cat > "$PROLOGUE" <<EOF
Unified Haskell API reference for Haskavel ${VERSION} (MIT License).

Covers all six distributable framework packages: @haskavel-core@, @haskavel-inertia@,
@haskavel-test@, @haskavel-cli@, and the optional drivers @haskavel-driver-s3@ and
@haskavel-driver-smtp@. Return to the main guide portal at
<https://georgebuilds.github.io/haskavel/>.
EOF

haddock \
  --gen-contents \
  --gen-index \
  --quickjump \
  --title="Haskavel ${VERSION} API Reference" \
  --prologue="$PROLOGUE" \
  --odir="$OUT_DIR" \
  --read-interface="haskavel-core,haskavel-core/src,${OUT_DIR}/haskavel-core/haskavel-core.haddock" \
  --read-interface="haskavel-inertia,haskavel-inertia/src,${OUT_DIR}/haskavel-inertia/haskavel-inertia.haddock" \
  --read-interface="haskavel-test,haskavel-test/src,${OUT_DIR}/haskavel-test/haskavel-test.haddock" \
  --read-interface="haskavel-cli,haskavel-cli/src,${OUT_DIR}/haskavel-cli/haskavel-cli.haddock" \
  --read-interface="haskavel-driver-s3,haskavel-driver-s3/src,${OUT_DIR}/haskavel-driver-s3/haskavel-driver-s3.haddock" \
  --read-interface="haskavel-driver-smtp,haskavel-driver-smtp/src,${OUT_DIR}/haskavel-driver-smtp/haskavel-driver-smtp.haddock"

# Remove binary .haddock interface files after root index generation
find "$OUT_DIR" -name '*.haddock' -delete

# Post-process assembled HTML: inject return bar to /haskavel/ and Matomo Site ID 8
python3 - "$OUT_DIR" "$VERSION" <<'PY'
import pathlib, re, sys

out_dir = pathlib.Path(sys.argv[1])
version = sys.argv[2]

MATOMO_SNIPPET = """<script>(function(){if(location.hostname==='localhost'||location.hostname==='127.0.0.1'||location.protocol==='file:')return;var _paq=(window._paq=window._paq||[]);_paq.push(['trackPageView']);_paq.push(['enableLinkTracking']);var u='https://analytics.georgebuilds.com/';_paq.push(['setTrackerUrl',u+'matomo.php']);_paq.push(['setSiteId','8']);var d=document,g=d.createElement('script'),s=d.getElementsByTagName('script')[0];g.async=true;g.src=u+'matomo.js';if(s&&s.parentNode)s.parentNode.insertBefore(g,s);})();</script>"""

NAV_STYLE = """<style>.lh-api-bar{display:flex;flex-wrap:wrap;align-items:center;justify-content:space-between;gap:8px 16px;padding:8px 16px;background:#f0ebf7;border-bottom:1px solid #d9cbc8;color:#251d20;font-family:-apple-system,BlinkMacSystemFont,'Segoe UI',sans-serif;font-size:13px}.lh-api-bar a{color:#ac2c13;font-weight:600;text-decoration:none}.lh-api-bar a:hover{text-decoration:underline}.lh-api-links{display:flex;flex-wrap:wrap;gap:14px}</style>"""

NAV_BAR = f"""<div class="lh-api-bar" role="navigation" aria-label="Haskavel documentation navigation"><span><strong>Haskavel {version} API Reference</strong> · MIT License · Independent Laravel-inspired framework for Haskell.</span><span class="lh-api-links"><a href="/haskavel/">Docs Home</a><a href="/haskavel/reference/packages.html">Package Map</a><a href="/haskavel/api/index.html">API Contents</a><a href="/haskavel/api/doc-index.html">API Index</a></span></div>"""

for html_file in sorted(out_dir.rglob("*.html")):
    text = html_file.read_text(encoding="utf-8")
    text = re.sub(r'<meta\b[^>]*name=["\']keywords["\'][^>]*>', "", text, flags=re.I)
    if "analytics.georgebuilds.com/" not in text and "</head>" in text:
        text = text.replace("</head>", f"{NAV_STYLE}{MATOMO_SNIPPET}</head>", 1)
    if 'class="lh-api-bar"' not in text:
        text = re.sub(r"(<body\b[^>]*>)", lambda m: m.group(1) + NAV_BAR, text, count=1, flags=re.I)
    html_file.write_text(text, encoding="utf-8")
PY

echo "Assembled unified Haddock API reference (${VERSION}) into ${OUT_DIR}"
