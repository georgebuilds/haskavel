#!/usr/bin/env bash
set -euo pipefail

# Verifies durable workflows (SQLite --local and optional PG16), pure zero-C
# haskavel-contract tests, native compilation of examples/miso-notes/{shared,server},
# and (with --wasm) the pinned ghc-wasm-meta Miso/WASM build, license audit,
# and empirical bundle/rebuild measurements.

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$REPO_ROOT"

RUN_WASM="false"
RUN_PG="false"
JSON_OUT=""

while [[ $# -gt 0 ]]; do
  case "$1" in
    --wasm) RUN_WASM="true"; shift ;;
    --with-postgres) RUN_PG="true"; shift ;;
    --json-out) JSON_OUT="$2"; shift 2 ;;
    -h|--help)
      echo "Usage: $0 [--wasm] [--with-postgres] [--json-out PATH]"
      exit 0
      ;;
    *) echo "Unknown argument: $1" >&2; exit 2 ;;
  esac
done

echo "==> 1. Pure zero-C haskavel-contract tests and cabal check"
(cd packages/haskavel-contract && cabal check)
(cd packages/haskavel-miso && cabal check)
cabal test haskavel-contract-test --test-show-details=direct

echo "==> 2. Durable workflow CLI, compile-fail, and SQLite --local suites"
cabal test haskavel-cli-test --test-show-details=direct --test-option='--match=WorkflowSpec'
cabal test application-test --test-show-details=direct --test-option='--match=Feature.WorkflowSpec SQLite'
cabal test application-test --test-show-details=direct --test-option='--match=WorkflowMonadIOFail'
cabal test application-test --test-show-details=direct --test-option='--match=Starter SQLite Parity'

if [[ "$RUN_PG" == "true" ]]; then
  echo "==> 2b. Durable workflow PostgreSQL 16 multi-worker suite"
  cabal test application-test --test-show-details=direct --test-option='--match=Postgres Feature.WorkflowSpec'
fi

echo "==> 3. Native compilation of examples/miso-notes/shared and server against haskavel-contract"
(cd examples/miso-notes && cabal build --builddir=../../dist-newstyle-miso-native miso-notes-shared miso-notes-server --ghc-options="-Werror")

WASM_REPORT_JSON="null"
if [[ "$RUN_WASM" == "true" ]]; then
  echo "==> 4. Isolated Miso/WASM build, license audit, and empirical measurements"
  if [[ -f "$HOME/.ghc-wasm/env" ]]; then
    # shellcheck disable=SC1091
    source "$HOME/.ghc-wasm/env"
  fi
  if ! command -v wasm32-wasi-cabal >/dev/null 2>&1; then
    echo "ERROR: wasm32-wasi-cabal not found on PATH. Install pinned ghc-wasm-meta commit 6900cbe85411a6ee8a0b39b6696f224356b1f134 (FLAVOUR=9.12)." >&2
    exit 1
  fi

  if [[ ! -f "$HOME/.ghc-wasm/.cabal/packages/hackage.haskell.org/01-index.tar" ]]; then
    wasm32-wasi-cabal update
  fi

  workspace="$PWD"
  scratch="$(mktemp -d)"
  trap 'rm -rf "$scratch"' EXIT
  mkdir -p "$scratch/packages" "$scratch/examples"
  cp -R examples/miso-notes "$scratch/examples/"
  cp cabal.project.wasm cabal.project.wasm.freeze cabal.project.freeze "$scratch/"
  # sdist is compiler-independent. Use native cabal so the wasm32 wrapper's
  # compiler flags do not become unsupported sdist options.
  cabal sdist --project-file=cabal.project.wasm haskavel-contract haskavel-miso --output-directory="$scratch"
  for package in haskavel-contract haskavel-miso; do
    mkdir "$scratch/packages/$package"
    tar -xzf "$scratch/$package"-*.tar.gz -C "$scratch/packages/$package" --strip-components=1
  done
  cd "$scratch"
  wasm32-wasi-cabal build all --project-file=cabal.project.wasm --builddir=dist-newstyle-wasm --ghc-options="-Werror"
  wasm32-wasi-cabal build test:haskavel-miso-test --enable-tests --project-file=cabal.project.wasm --builddir=dist-newstyle-wasm --ghc-options="-Werror"
  MISO_TEST="$(wasm32-wasi-cabal list-bin -v0 test:haskavel-miso-test --enable-tests --project-file=cabal.project.wasm --builddir=dist-newstyle-wasm)"
  wasmtime run "$MISO_TEST"
  python3 "$workspace/scripts/audit-haskell-advisories.py" --plan dist-newstyle-wasm/cache/plan.json --profile wasm

  WASM_STORE_DIR="${HOME}/.ghc-wasm/.cabal/store"
  python3 "$workspace/scripts/audit-plan.py" \
    --plan dist-newstyle-wasm/cache/plan.json \
    --store-dir "$WASM_STORE_DIR" \
    --ghc-pkg wasm32-wasi-ghc-pkg \
    --forbid-cloud \
    --allow-wasm

  WASM_BIN="$(wasm32-wasi-cabal list-bin -v0 exe:miso-notes-client --project-file=cabal.project.wasm --builddir=dist-newstyle-wasm)"
  mkdir assets
  cp "$WASM_BIN" assets/miso-notes-client.wasm
  node "$(wasm32-wasi-ghc --print-libdir)/post-link.mjs" -i "$WASM_BIN" -o assets/ghc_wasm_jsffi.js
  cp examples/miso-notes/client/browser.mjs assets/
  npm install --prefix assets --no-audit --no-fund @bjorn3/browser_wasi_shim@0.4.2 esbuild@0.25.12 playwright-core@1.66.0
  assets/node_modules/.bin/esbuild assets/browser.mjs --bundle --format=esm --external:./ghc_wasm_jsffi.js --outfile=assets/miso-notes.js
  (
    cd examples/miso-notes
    cabal build exe:miso-notes-server
    server="$(cabal list-bin -v0 exe:miso-notes-server)"
    MISO_NOTES_STATIC_DIR="$scratch/assets" "$server" &
    server_pid=$!
    trap 'kill "$server_pid" 2>/dev/null || true' EXIT
    for attempt in $(seq 1 30); do
      curl -fsS http://127.0.0.1:8081/ -o /dev/null && break
      kill -0 "$server_pid"
      sleep 1
    done
    CHROME_BIN="${CHROME_BIN:-$(command -v google-chrome)}" NODE_PATH="$scratch/assets/node_modules" node "$workspace/scripts/verify-miso-notes.cjs"
  )
  touch examples/miso-notes/client/src/Main.hs
  WASM_REPORT_JSON="$(python3 - "$WASM_BIN" <<'PY'
import gzip, json, pathlib, shutil, subprocess, tempfile, time, sys
wasm_path = pathlib.Path(sys.argv[1])
t0 = time.monotonic()
subprocess.run(
    ["wasm32-wasi-cabal", "build", "exe:miso-notes-client", "--project-file=cabal.project.wasm", "--builddir=dist-newstyle-wasm"],
    check=True,
    stdout=subprocess.DEVNULL,
)
rebuild_s = round(time.monotonic() - t0, 2)
raw_bytes = wasm_path.stat().st_size
gzip_bytes = len(gzip.compress(wasm_path.read_bytes(), compresslevel=9))
opt_raw = None
opt_gzip = None
if shutil.which("wasm-opt"):
    with tempfile.TemporaryDirectory() as td:
        out_p = pathlib.Path(td) / "opt.wasm"
        subprocess.run(["wasm-opt", "-Oz", "--all-features", str(wasm_path), "-o", str(out_p)], check=True)
        opt_raw = out_p.stat().st_size
        opt_gzip = len(gzip.compress(out_p.read_bytes(), compresslevel=9))
print(json.dumps({
    "wasmBin": str(wasm_path),
    "rawBytes": raw_bytes,
    "gzipBytes": gzip_bytes,
    "wasmOptOzRawBytes": opt_raw,
    "wasmOptOzGzipBytes": opt_gzip,
    "incrementalRebuildSeconds": rebuild_s,
}))
PY
)"
  cd "$workspace"
  echo "WASM measurement: ${WASM_REPORT_JSON}"
fi

if [[ -n "$JSON_OUT" ]]; then
  python3 - "$JSON_OUT" "$RUN_PG" "$RUN_WASM" "$WASM_REPORT_JSON" <<'PY'
import json, pathlib, sys
out = pathlib.Path(sys.argv[1])
out.parent.mkdir(parents=True, exist_ok=True)
data = {
    "schemaVersion": 1,
    "postgresSuiteRun": sys.argv[2] == "true",
    "wasmSuiteRun": sys.argv[3] == "true",
    "wasm": json.loads(sys.argv[4]),
}
out.write_text(json.dumps(data, indent=2) + "\n", encoding="utf-8")
PY
fi

echo "verify-workflows-and-miso: OK"
