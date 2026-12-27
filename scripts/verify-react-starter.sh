#!/usr/bin/env bash
set -euo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
CLI_BIN=""
JSON_OUT=""
KEEP_TMP=0

while [[ $# -gt 0 ]]; do
  case "$1" in
    --cli-bin)
      CLI_BIN="$2"
      shift 2
      ;;
    --json-out)
      JSON_OUT="$2"
      shift 2
      ;;
    --keep-tmp)
      KEEP_TMP=1
      shift
      ;;
    -h|--help)
      cat <<'EOF'
Usage: scripts/verify-react-starter.sh [--cli-bin PATH] [--json-out PATH] [--keep-tmp]

Scaffolds an isolated React 19 + TypeScript Inertia v3 project via
`haskavel new --frontend react --db sqlite --framework-path <repo>` and verifies:
  - Zero server protocol or contract-generator forks
  - Isolation and zero dangerouslySetInnerHTML / Vue deps
  - Fourmolu formatting, -Werror Haskell build, Hspec, SQLite migrations & drift
  - Shared contract:generate --check parity
  - npm install, strict tsc --noEmit, tsc --listFilesOnly TSX coverage
  - Negative branded-ID (plain string, UserId -> PostId) and route-param TSX fixtures
  - Vue vs. React usePatchForm 1:1 JSON payload parity
  - Chromium Inertia form and live Vite React Refresh
  - Vite 8 production build & manifest + measured gzipped bundle bytes
  - Live HTTP + Inertia v3 + built asset + /healthz + /readyz smoke
  - haskavel skills:check --json (0 findings)
EOF
      exit 0
      ;;
    *)
      echo "Unknown argument: $1" >&2
      exit 2
      ;;
  esac
done

export PATH="$PATH:$HOME/.ghcup/bin"

if [[ -z "$CLI_BIN" ]]; then
  CLI_BIN="$(cd "$REPO_ROOT" && cabal list-bin -v0 exe:haskavel | tail -n 1)"
fi
if [[ ! -x "$CLI_BIN" ]]; then
  echo "FAIL: executable haskavel binary not found at: $CLI_BIN" >&2
  exit 1
fi

TMP_DIR="$(mktemp -d "${TMPDIR:-/tmp}/haskavel-react-starter-XXXXXX")"
SERVER_PID=""
VITE_PID=""
cleanup() {
  if [[ -n "$SERVER_PID" ]]; then
    kill "$SERVER_PID" 2>/dev/null || true
    wait "$SERVER_PID" 2>/dev/null || true
  fi
  if [[ -n "$VITE_PID" ]]; then
    kill "$VITE_PID" 2>/dev/null || true
    wait "$VITE_PID" 2>/dev/null || true
  fi
  if [[ "$KEEP_TMP" -eq 0 ]]; then
    rm -rf "$TMP_DIR"
  else
    echo "Preserved temp workspace at $TMP_DIR" >&2
  fi
}
trap cleanup EXIT

APP_DIR="$TMP_DIR/react-pilot"
echo "==> [1/11] Scaffolding isolated React 19 starter in $APP_DIR"
SCAFFOLD_JSON="$TMP_DIR/scaffold.json"
"$CLI_BIN" new "$APP_DIR" --frontend react --db sqlite --framework-path "$REPO_ROOT" --json > "$SCAFFOLD_JSON"
python3 - "$SCAFFOLD_JSON" <<'PY'
import json, sys
data = json.load(open(sys.argv[1], encoding="utf-8"))
assert data.get("schemaVersion") == 1, data
assert data.get("frontend") == "react", data
assert data.get("database") == "sqlite", data
assert "resources/js/app.tsx" in data.get("createdFiles", []), "missing app.tsx"
assert "resources/js/hooks/usePatchForm.ts" in data.get("createdFiles", []), "missing usePatchForm.ts"
print(f"Scaffold manifest OK: {data['createdCount']} files (frontend={data['frontend']}, database={data['database']})")
PY

echo "==> [2/11] Isolation, Vue-exclusion, and XSS hygiene scan"
python3 - "$APP_DIR" <<'PY'
import json, pathlib, sys
app = pathlib.Path(sys.argv[1])
pkg = json.loads((app / "package.json").read_text(encoding="utf-8"))
all_deps = {**pkg.get("dependencies", {}), **pkg.get("devDependencies", {})}
vue_deps = [k for k in all_deps if "vue" in k.lower()]
assert not vue_deps, f"Unexpected Vue deps in React package.json: {vue_deps}"
assert "@inertiajs/react" in pkg["dependencies"], "Missing @inertiajs/react"
assert "react" in pkg["dependencies"], "Missing react"
assert "react-dom" in pkg["dependencies"], "Missing react-dom"

vue_files = list(app.rglob("*.vue"))
assert not vue_files, f"Unexpected .vue files in React scaffold: {vue_files}"

tsx_files = sorted(app.rglob("*.tsx"))
assert len(tsx_files) >= 7, f"Expected >= 7 TSX files, found {len(tsx_files)}"
for p in tsx_files:
    txt = p.read_text(encoding="utf-8")
    assert "dangerouslySetInnerHTML" not in txt, f"Forbidden dangerouslySetInnerHTML in {p}"

for p in app.rglob("*"):
    if not p.is_file() or p.name == "cabal.project.freeze":
        continue
    if "node_modules" in p.parts or "dist-newstyle" in p.parts:
        continue
    txt = p.read_text(encoding="utf-8", errors="ignore")
    if p.name == "cabal.project":
        assert "/starter" not in txt, f"Unexpected starter/ reference in {p}"
print(f"Hygiene OK: {len(tsx_files)} TSX files, 0 .vue files, 0 dangerouslySetInnerHTML, 0 Vue deps")
PY

echo "==> [3/11] Haskell formatting (fourmolu), -Werror build, and Hspec tests"
(
  cd "$APP_DIR"
  fourmolu --mode check app cmd test
  cabal build lib:react-pilot exe:react-pilot exe:react-pilot-cli test:react-pilot-test --ghc-options="-Werror"
  cabal test test:react-pilot-test --test-show-details=direct
)

APP_CLI_BIN="$(cd "$APP_DIR" && cabal list-bin -v0 exe:react-pilot-cli | tail -n 1)"
APP_WEB_BIN="$(cd "$APP_DIR" && cabal list-bin -v0 exe:react-pilot | tail -n 1)"

echo "==> [4/11] SQLite migrations, live schema-drift, and contract:generate --check"
(
  cd "$APP_DIR"
  "$APP_CLI_BIN" migrate --json > "$TMP_DIR/migrate.json"
  "$APP_CLI_BIN" migrate:check-drift --json > "$TMP_DIR/drift.json"
  "$APP_CLI_BIN" contract:generate --check --json > "$TMP_DIR/contracts.json"
)
python3 - "$TMP_DIR/migrate.json" "$TMP_DIR/drift.json" "$TMP_DIR/contracts.json" "$APP_DIR" <<'PY'
import json, pathlib, sys
mig = json.load(open(sys.argv[1], encoding="utf-8"))
drift = json.load(open(sys.argv[2], encoding="utf-8"))
contracts = json.load(open(sys.argv[3], encoding="utf-8"))
expected_migs = len(list((pathlib.Path(sys.argv[4]) / "database/migrations/sqlite").glob("*.sql")))
assert expected_migs > 0, "no sqlite migrations found"
assert mig.get("appliedCount", 0) >= expected_migs or len(mig.get("applied", [])) >= expected_migs, mig
assert drift.get("findingCount", 1) == 0, drift
assert contracts.get("upToDate") is True, contracts
print(f"SQLite migrations ({expected_migs}), drift (0 findings), and contracts (upToDate=true) OK")
PY

echo "==> [5/11] npm install, strict tsc --noEmit, and tsc --listFilesOnly TSX coverage"
(
  cd "$APP_DIR"
  npm install --no-audit --no-fund
  npm run typecheck
  npx tsc --listFilesOnly > "$TMP_DIR/tsc-files.txt"
)
python3 - "$APP_DIR" "$TMP_DIR/tsc-files.txt" <<'PY'
import pathlib, sys
app = pathlib.Path(sys.argv[1]).resolve()
listed = {pathlib.Path(line.strip()).resolve() for line in open(sys.argv[2], encoding="utf-8") if line.strip()}
tsx_files = sorted(p.resolve() for p in (app / "resources/js").rglob("*.tsx"))
missing = [str(p.relative_to(app)) for p in tsx_files if p not in listed]
assert not missing, f"tsc --listFilesOnly missed TSX files: {missing}"
print(f"TypeScript TSX coverage OK: all {len(tsx_files)} generated .tsx files checked by tsc")
PY

echo "==> [6/11] Negative branded-ID and route-param TSX compile-fail fixtures"
python3 - "$APP_DIR" <<'PY'
import pathlib, subprocess, sys

app = pathlib.Path(sys.argv[1])
probe_dir = app / "resources/js/__compile_fail_probes__"
probe_dir.mkdir(parents=True, exist_ok=True)

probes = {
    "missing_route_param.tsx": (
        'import { routes } from "../generated/routes";\n'
        "export const bad = routes.posts.edit({});\n",
        ("TS2345",),
    ),
    "plain_string_as_post_id.tsx": (
        'import { routes } from "../generated/routes";\n'
        'const raw: string = "42";\n'
        "export const bad = routes.posts.edit({ post: raw });\n",
        ("TS2322", "TS2345"),
    ),
    "user_id_as_post_id.tsx": (
        'import { routes } from "../generated/routes";\n'
        'import type { UserId } from "../generated/types";\n'
        'declare const uid: UserId;\n'
        "export const bad = routes.posts.edit({ post: uid });\n",
        ("TS2322", "TS2345"),
    ),
}

try:
    for name, (src, expected_codes) in probes.items():
        probe_file = probe_dir / name
        probe_file.write_text(src, encoding="utf-8")
        try:
            proc = subprocess.run(
                ["npx", "tsc", "--noEmit"],
                cwd=app,
                capture_output=True,
                text=True,
                check=False,
            )
            combined = proc.stdout + "\n" + proc.stderr
            assert proc.returncode != 0, f"Probe {name} unexpectedly compiled!"
            assert any(code in combined for code in expected_codes), (
                f"Probe {name} failed without expected {expected_codes}:\n{combined}"
            )
            print(f"Compile-fail probe OK: {name} rejected cleanly")
        finally:
            probe_file.unlink(missing_ok=True)
finally:
    if probe_dir.exists():
        probe_dir.rmdir()
PY

echo "==> [7/11] Vue vs. React usePatchForm 1:1 JSON payload parity test"
node --input-type=module - "$REPO_ROOT" "$APP_DIR" <<'NODE'
import { createRequire } from 'node:module';
import { readFileSync } from 'node:fs';
import { join } from 'node:path';

const [repoRoot, appDir] = process.argv.slice(2);
const starterRequire = createRequire(join(repoRoot, 'starter/package.json'));
const appRequire = createRequire(join(appDir, 'package.json'));
const ts = appRequire('typescript');
const vue = starterRequire('vue');

function loadTsModule(filePath, deps) {
  const source = readFileSync(filePath, 'utf8');
  const transpiled = ts.transpileModule(source, {
    compilerOptions: {
      module: ts.ModuleKind.CommonJS,
      target: ts.ScriptTarget.ES2022,
    },
  }).outputText;
  const mod = { exports: {} };
  const localRequire = (spec) => {
    if (deps[spec]) return deps[spec];
    throw new Error(`Unexpected require(${spec}) in ${filePath}`);
  };
  const fn = new Function('require', 'module', 'exports', transpiled);
  fn(localRequire, mod, mod.exports);
  return mod.exports;
}

const patchMod = loadTsModule(join(appDir, 'resources/js/generated/patch.ts'), {});
const vueHookMod = loadTsModule(join(repoRoot, 'starter/resources/js/composables/usePatchForm.ts'), {
  vue,
  '../generated/patch': patchMod,
});
const reactHookMod = loadTsModule(join(appDir, 'resources/js/hooks/usePatchForm.ts'), {
  react: {},
  '../generated/patch': patchMod,
});

const scenarios = [
  {
    name: 'keep-untouched',
    initialReq: { title: 'Hello', wordBudget: '1200' },
    initialPatch: { subtitle: 'Sub', embargoDate: '2026-12-31', body: 'Body' },
    applyVue: () => {},
    reactActions: [],
  },
  {
    name: 'explicit-clear',
    initialReq: { title: 'Hello', wordBudget: '1200' },
    initialPatch: { subtitle: 'Sub', embargoDate: '2026-12-31', body: 'Body' },
    applyVue: (f) => f.clearPatchField('subtitle'),
    reactActions: [{ type: 'clearField', key: 'subtitle' }],
  },
  {
    name: 'emptied-input-without-clear-click',
    initialReq: { title: 'Hello', wordBudget: '1200' },
    initialPatch: { subtitle: 'Sub', embargoDate: '2026-12-31', body: 'Body' },
    applyVue: (f) => f.setPatchDraft('subtitle', null),
    reactActions: [{ type: 'setDraft', key: 'subtitle', value: null }],
  },
  {
    name: 'set-then-restore-to-keep',
    initialReq: { title: 'Hello', wordBudget: '1200' },
    initialPatch: { subtitle: 'Sub', embargoDate: '2026-12-31', body: 'Body' },
    applyVue: (f) => {
      f.setPatchDraft('subtitle', 'Temp');
      f.restorePatchField('subtitle');
    },
    reactActions: [
      { type: 'setDraft', key: 'subtitle', value: 'Temp' },
      { type: 'restoreField', key: 'subtitle' },
    ],
  },
  {
    name: 'set-new-values',
    initialReq: { title: 'Updated', wordBudget: '1500' },
    initialPatch: { subtitle: null, embargoDate: null, body: 'Old' },
    applyVue: (f) => {
      f.setPatchDraft('subtitle', 'New Sub');
      f.setPatchDraft('body', 'New Body');
    },
    reactActions: [
      { type: 'setDraft', key: 'subtitle', value: 'New Sub' },
      { type: 'setDraft', key: 'body', value: 'New Body' },
    ],
  },
  {
    name: 'reset-from-server-then-revert-to-pre-save-value',
    initialReq: { title: 'Hello', wordBudget: '1200' },
    initialPatch: { subtitle: 'A', embargoDate: null, body: 'Body' },
    applyVue: (f) => {
      f.setPatchDraft('subtitle', 'B');
      f.resetFromServer(
        { title: 'Hello', wordBudget: '1200' },
        { subtitle: 'B', embargoDate: null, body: 'Body' },
      );
      f.setPatchDraft('subtitle', 'A');
    },
    reactActions: [
      { type: 'setDraft', key: 'subtitle', value: 'B' },
      {
        type: 'resetFromServer',
        nextRequired: { title: 'Hello', wordBudget: '1200' },
        nextPatchable: { subtitle: 'B', embargoDate: null, body: 'Body' },
      },
      { type: 'setDraft', key: 'subtitle', value: 'A' },
    ],
  },
];

for (const sc of scenarios) {
  const vf = vueHookMod.usePatchForm(sc.initialReq, sc.initialPatch);
  sc.applyVue(vf);
  const vueJson = JSON.stringify(vf.toPayload());

  let rState = reactHookMod.initPatchFormState(sc.initialReq, sc.initialPatch);
  for (const act of sc.reactActions) {
    rState = reactHookMod.patchFormReducer(rState, act);
  }
  const reactJson = JSON.stringify(reactHookMod.patchFormStateToPayload(rState));
  if (vueJson !== reactJson) {
    throw new Error(`Patch parity mismatch in '${sc.name}':\n  Vue:   ${vueJson}\n  React: ${reactJson}`);
  }
  console.log(`Patch parity OK (${sc.name}): ${reactJson}`);
}
NODE

echo "==> [8/11] ViteDev /@react-refresh preamble and live Vite dev server check"
CHROME_BIN="${CHROME_BIN:-$(command -v google-chrome)}"
test -x "$CHROME_BIN"
npm install --prefix "$TMP_DIR/browser" --no-audit --no-fund playwright-core@1.66.0
DEV_PORTS="$(python3 - <<'PY'
import socket
with socket.socket() as s1, socket.socket() as s2:
    s1.bind(("127.0.0.1", 0))
    s2.bind(("127.0.0.1", 0))
    p1, p2 = s1.getsockname()[1], s2.getsockname()[1]
    assert p1 != p2
    print(p1, p2)
PY
)"
APP_DEV_PORT="$(echo "$DEV_PORTS" | awk '{print $1}')"
VITE_DEV_PORT="$(echo "$DEV_PORTS" | awk '{print $2}')"

(
  cd "$APP_DIR"
  VITE_DEV_SERVER_URL="http://127.0.0.1:${VITE_DEV_PORT}" \
  APP_BASE_URL="http://127.0.0.1:${APP_DEV_PORT}" \
  exec ./node_modules/.bin/vite --host 127.0.0.1 --port "$VITE_DEV_PORT" --strictPort > "$TMP_DIR/vite-dev.log" 2>&1
) &
VITE_PID=$!

(
  cd "$APP_DIR"
  APP_ENV=development \
  HTTP_HOST=127.0.0.1 \
  PORT="$APP_DEV_PORT" \
  APP_BASE_URL="http://127.0.0.1:${APP_DEV_PORT}" \
  VITE_DEV_SERVER_URL="http://127.0.0.1:${VITE_DEV_PORT}" \
  exec "$APP_WEB_BIN" > "$TMP_DIR/app-dev.log" 2>&1
) &
SERVER_PID=$!

python3 - "$APP_DEV_PORT" "$VITE_DEV_PORT" <<'PY'
import sys, time, urllib.request

app_port, vite_port = sys.argv[1], sys.argv[2]

def wait_url(url, timeout=20.0):
    deadline = time.time() + timeout
    last_err = None
    while time.time() < deadline:
        try:
            with urllib.request.urlopen(url, timeout=2) as r:
                return r.status, r.read().decode("utf-8", errors="replace")
        except Exception as exc:
            last_err = exc
            time.sleep(0.25)
    raise RuntimeError(f"Timed out waiting for {url}: {last_err}")

st_health, _ = wait_url(f"http://127.0.0.1:{app_port}/healthz")
assert st_health == 200, st_health
st_refresh, refresh_js = wait_url(f"http://127.0.0.1:{vite_port}/@react-refresh")
assert st_refresh == 200 and "injectIntoGlobalHook" in refresh_js, "Vite /@react-refresh failed"

st_posts, html = wait_url(f"http://127.0.0.1:{app_port}/posts")
assert st_posts == 200, st_posts
assert f"http://127.0.0.1:{vite_port}/resources/js/app.tsx" in html, "Missing app.tsx in ViteDev HTML"
assert "/@react-refresh" not in html, "Refresh preamble must load through the Vite entry module"
print("ViteDev entry and /@react-refresh runtime are available")
PY

CHROME_BIN="$CHROME_BIN" NODE_PATH="$TMP_DIR/browser/node_modules" node "$REPO_ROOT/scripts/verify-inertia-starter.cjs" "http://127.0.0.1:$APP_DEV_PORT" react "$APP_DIR/resources/js/pages/Posts/Index.tsx"

kill "$SERVER_PID" "$VITE_PID" 2>/dev/null || true
wait "$SERVER_PID" 2>/dev/null || true
wait "$VITE_PID" 2>/dev/null || true
SERVER_PID=""
VITE_PID=""

echo "==> [9/11] Vite 8 production build & manifest"
(
  cd "$APP_DIR"
  npm run build
)
BUNDLE_METRICS="$TMP_DIR/bundle-metrics.json"
python3 - "$APP_DIR" "$BUNDLE_METRICS" <<'PY'
import gzip, json, pathlib, sys
app = pathlib.Path(sys.argv[1])
manifest_path = app / "public/build/manifest.json"
assert manifest_path.is_file(), "Missing public/build/manifest.json"
manifest = json.loads(manifest_path.read_text(encoding="utf-8"))
entry = manifest.get("resources/js/app.tsx")
assert entry and entry.get("file"), f"Missing resources/js/app.tsx entry in manifest: {manifest}"
js_path = app / "public/build" / entry["file"]
assert js_path.is_file(), f"Missing built JS file: {js_path}"
raw_bytes = js_path.read_bytes()
gz_bytes = len(gzip.compress(raw_bytes, compresslevel=9))
metrics = {
    "entryFile": entry["file"],
    "rawBytes": len(raw_bytes),
    "gzipBytes": gz_bytes,
    "gzipKiB": round(gz_bytes / 1024.0, 2),
}
pathlib.Path(sys.argv[2]).write_text(json.dumps(metrics, indent=2) + "\n", encoding="utf-8")
print(f"Vite build OK: {entry['file']} ({metrics['rawBytes']} B raw, {metrics['gzipKiB']} KiB gzipped)")
PY

echo "==> [10/11] Live production-manifest HTTP, Inertia v3, asset, and health probe smoke"
PROD_PORT="$(python3 - <<'PY'
import socket
with socket.socket() as s:
    s.bind(("127.0.0.1", 0))
    print(s.getsockname()[1])
PY
)"
(
  cd "$APP_DIR"
  APP_ENV=development \
  HTTP_HOST=127.0.0.1 \
  PORT="$PROD_PORT" \
  APP_BASE_URL="http://127.0.0.1:${PROD_PORT}" \
  VITE_DEV_SERVER_URL="" \
  "$APP_WEB_BIN" > "$TMP_DIR/app-prod.log" 2>&1
) &
SERVER_PID=$!

python3 - "$PROD_PORT" "$BUNDLE_METRICS" <<'PY'
import json, sys, time, urllib.request

port = sys.argv[1]
metrics = json.load(open(sys.argv[2], encoding="utf-8"))
entry_file = metrics["entryFile"]

def fetch(path, headers=None):
    req = urllib.request.Request(f"http://127.0.0.1:{port}{path}", headers=headers or {})
    with urllib.request.urlopen(req, timeout=5) as r:
        return r.status, dict(r.headers), r.read().decode("utf-8", errors="replace")

deadline = time.time() + 20.0
last_status = None
while True:
    try:
        st, _, _ = fetch("/healthz")
        last_status = st
        if st == 200:
            break
    except Exception as exc:
        last_status = repr(exc)
    if time.time() >= deadline:
        raise RuntimeError(f"Timed out waiting for /healthz 200 (last={last_status})")
    time.sleep(0.25)

st_r, _, _ = fetch("/readyz")
assert st_r == 200, f"/readyz returned {st_r}"

st_html, _, html = fetch("/posts")
assert st_html == 200, st_html
assert 'data-page="app"' in html, "Missing Inertia data-page script"
assert f"/build/{entry_file}" in html, f"Missing built entry tag /build/{entry_file}"
assert "/@react-refresh" not in html, "Production manifest HTML must omit /@react-refresh preamble"

st_asset, _, js_body = fetch(f"/build/{entry_file}")
assert st_asset == 200 and len(js_body) > 100, f"Built asset /build/{entry_file} failed ({st_asset})"

st_in, hdrs_in, body_in = fetch("/posts", headers={"X-Inertia": "true"})
assert st_in == 200, st_in
page = json.loads(body_in)
assert page.get("component") == "Posts/Index", page
assert "props" in page and "url" in page and "version" in page, page
print(f"Live prod-manifest HTTP + Inertia v3 smoke OK (component={page['component']}, asset=/build/{entry_file})")
PY

CHROME_BIN="$CHROME_BIN" NODE_PATH="$TMP_DIR/browser/node_modules" node "$REPO_ROOT/scripts/verify-inertia-starter.cjs" "http://127.0.0.1:$PROD_PORT" react

kill "$SERVER_PID" 2>/dev/null || true
wait "$SERVER_PID" 2>/dev/null || true
SERVER_PID=""

echo "==> [11/11] Starter skills check (skills:check --json)"
(
  cd "$APP_DIR"
  "$CLI_BIN" skills:check --json > "$TMP_DIR/skills.json"
)
python3 - "$TMP_DIR/skills.json" "$BUNDLE_METRICS" "$JSON_OUT" <<'PY'
import json, pathlib, sys
skills = json.load(open(sys.argv[1], encoding="utf-8"))
metrics = json.load(open(sys.argv[2], encoding="utf-8"))
assert skills.get("findingCount") == 0, skills
print(f"Skills check OK: {skills.get('checkedSkills')} skills checked, 0 findings")
if sys.argv[3]:
    out = {
        "schemaVersion": 1,
        "frontend": "react",
        "bundle": metrics,
        "skillsChecked": skills.get("checkedSkills"),
        "passed": True,
    }
    p = pathlib.Path(sys.argv[3])
    p.parent.mkdir(parents=True, exist_ok=True)
    p.write_text(json.dumps(out, indent=2) + "\n", encoding="utf-8")
PY

echo "React starter verification: ALL 11 STAGES PASSED"
