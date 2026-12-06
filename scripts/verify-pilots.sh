#!/usr/bin/env bash
set -euo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
ONLY=""
SKIP_CONTAINER=false
BENCHMARK_ONBOARDING=false
JSON_SUMMARY=""
CLI_BIN=""
PG_ADMIN_URL="${PILOT_PG_ADMIN_URL:-${TEST_DATABASE_URL:-${DATABASE_URL:-}}}"
KEEP_TEMP=false

for bin_dir in "${HOME}/.cabal/bin" "${HOME}/.ghcup/bin" "${HOME}/.local/bin"; do
  if [ -d "$bin_dir" ] && [[ ":${PATH}:" != *":${bin_dir}:"* ]]; then
    PATH="${bin_dir}:${PATH}"
  fi
done
export PATH

usage() {
  cat <<'EOF'
Usage: scripts/verify-pilots.sh [options]

Options:
  --only <pilot-a|pilot-b>   Run a single external pilot application
  --skip-container           Skip Pilot B Docker container build and boot smoke
  --benchmark-onboarding     Run the timed OB-TIME 30-minute onboarding benchmark
  --json-summary <path>      Write structured JSON summary to file
  --cli-bin <path>           Explicit path to exe:haskavel binary
  --pg-admin-url <url>       PostgreSQL 16 admin connection URL for Pilot B
  --keep-temp                Keep temporary pilot workspace on exit
  -h, --help                 Show this help
EOF
}

while [[ $# -gt 0 ]]; do
  case "$1" in
    --only)
      shift
      [[ $# -gt 0 ]] || { echo "Missing value for --only" >&2; exit 2; }
      ONLY="$1"
      ;;
    --skip-container)
      SKIP_CONTAINER=true
      ;;
    --benchmark-onboarding)
      BENCHMARK_ONBOARDING=true
      ;;
    --json-summary)
      shift
      [[ $# -gt 0 ]] || { echo "Missing value for --json-summary" >&2; exit 2; }
      JSON_SUMMARY="$1"
      ;;
    --cli-bin)
      shift
      [[ $# -gt 0 ]] || { echo "Missing value for --cli-bin" >&2; exit 2; }
      CLI_BIN="$1"
      ;;
    --pg-admin-url)
      shift
      [[ $# -gt 0 ]] || { echo "Missing value for --pg-admin-url" >&2; exit 2; }
      PG_ADMIN_URL="$1"
      ;;
    --keep-temp)
      KEEP_TEMP=true
      ;;
    -h|--help)
      usage
      exit 0
      ;;
    *)
      echo "Unknown option: $1" >&2
      usage >&2
      exit 2
      ;;
  esac
  shift
done

if [[ -z "$CLI_BIN" ]]; then
  CLI_BIN="$(cd "$REPO_ROOT" && cabal list-bin -v0 exe:haskavel 2>/dev/null || true)"
  if [[ -z "$CLI_BIN" || ! -x "$CLI_BIN" ]]; then
    (cd "$REPO_ROOT" && cabal build exe:haskavel >&2)
    CLI_BIN="$(cd "$REPO_ROOT" && cabal list-bin -v0 exe:haskavel)"
  fi
fi

if [[ "$BENCHMARK_ONBOARDING" == "true" ]]; then
  args=("--cli-bin" "$CLI_BIN")
  if [[ -n "$JSON_SUMMARY" ]]; then
    args+=("--json-summary" "$JSON_SUMMARY")
  fi
  exec python3 "${REPO_ROOT}/scripts/pilots/benchmark_onboarding.py" "${args[@]}"
fi

TMP_OUT="$(mktemp -d "${TMPDIR:-/tmp}/haskavel-pilots-summary.XXXXXX")"
trap 'rm -rf "$TMP_OUT"' EXIT

run_pilot_a() {
  local args=("--cli-bin" "$CLI_BIN" "--json-summary" "${TMP_OUT}/pilot-a.json")
  if [[ "$KEEP_TEMP" == "true" ]]; then
    args+=("--keep-temp")
  fi
  python3 "${REPO_ROOT}/scripts/pilots/pilot_issue_tracker.py" "${args[@]}"
}

run_pilot_b() {
  local args=("--cli-bin" "$CLI_BIN" "--json-summary" "${TMP_OUT}/pilot-b.json")
  if [[ -n "$PG_ADMIN_URL" ]]; then
    args+=("--pg-admin-url" "$PG_ADMIN_URL")
  fi
  if [[ "$SKIP_CONTAINER" == "true" ]]; then
    args+=("--skip-container")
  fi
  if [[ "$KEEP_TEMP" == "true" ]]; then
    args+=("--keep-temp")
  fi
  python3 "${REPO_ROOT}/scripts/pilots/pilot_ops_desk.py" "${args[@]}"
}

case "$ONLY" in
  "")
    run_pilot_a >/dev/null
    run_pilot_b >/dev/null
    ;;
  pilot-a)
    run_pilot_a >/dev/null
    ;;
  pilot-b)
    run_pilot_b >/dev/null
    ;;
  *)
    echo "Invalid --only value: ${ONLY} (expected pilot-a or pilot-b)" >&2
    exit 2
    ;;
esac

python3 - "$TMP_OUT" "$JSON_SUMMARY" <<'PY'
import json, pathlib, sys

tmp_out = pathlib.Path(sys.argv[1])
out_path = sys.argv[2]

results = {}
for name in ("pilot-a", "pilot-b"):
    p = tmp_out / f"{name}.json"
    if p.is_file():
        results[name] = json.loads(p.read_text(encoding="utf-8"))

if len(results) == 1:
    combined = next(iter(results.values()))
else:
    combined = {
        "schemaVersion": 1,
        "passed": all(r.get("passed") is True for r in results.values()),
        "pilots": results,
    }

rendered = json.dumps(combined, indent=2, sort_keys=True)
if out_path:
    pathlib.Path(out_path).parent.mkdir(parents=True, exist_ok=True)
    pathlib.Path(out_path).write_text(rendered + "\n", encoding="utf-8")
print(rendered)
PY
