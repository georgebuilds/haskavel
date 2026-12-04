#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "$0")/.."

if [ -d "$HOME/.ghcup/bin" ]; then
  export PATH="$HOME/.ghcup/bin:$PATH"
fi

if [ "$(uname -s)" = "Darwin" ] && command -v brew >/dev/null 2>&1; then
  LIBPQ_PREFIX="$(brew --prefix libpq 2>/dev/null || true)"
  ZLIB_PREFIX="$(brew --prefix zlib 2>/dev/null || true)"
  OPENSSL_PREFIX="$(brew --prefix openssl@3 2>/dev/null || true)"
  if [ -n "${LIBPQ_PREFIX}" ] && [ -d "${LIBPQ_PREFIX}/bin" ]; then
    export PATH="${LIBPQ_PREFIX}/bin:${PATH}"
  fi
  EXTRA_PKG=""
  for pfx in "${LIBPQ_PREFIX}" "${ZLIB_PREFIX}" "${OPENSSL_PREFIX}"; do
    if [ -n "${pfx}" ] && [ -d "${pfx}/lib/pkgconfig" ]; then
      EXTRA_PKG="${EXTRA_PKG:+${EXTRA_PKG}:}${pfx}/lib/pkgconfig"
    fi
  done
  if [ -n "${EXTRA_PKG}" ]; then
    export PKG_CONFIG_PATH="${EXTRA_PKG}${PKG_CONFIG_PATH:+:${PKG_CONFIG_PATH}}"
  fi
fi

JOBS="${CABAL_JOBS:-$(getconf _NPROCESSORS_ONLN 2>/dev/null || sysctl -n hw.ncpu)}"
OUT_DIR="${BENCH_OUT_DIR:-$(pwd)/../../.notes/square-0-1/bench-logs}"
mkdir -p "${OUT_DIR}"

MIN_STORE="$(mktemp -d "${TMPDIR:-/tmp}/lh-0-1-min-store.XXXXXX")"
S3_STORE="$(mktemp -d "${TMPDIR:-/tmp}/lh-0-1-s3-store.XXXXXX")"
MIN_BUILD="$(mktemp -d "${TMPDIR:-/tmp}/lh-0-1-min-dist.XXXXXX")"
S3_BUILD="$(mktemp -d "${TMPDIR:-/tmp}/lh-0-1-s3-dist.XXXXXX")"
BACKUP_DIR="$(mktemp -d "${TMPDIR:-/tmp}/lh-0-1-backup.XXXXXX")"

cp app/Http/Controllers/Posts.hs "${BACKUP_DIR}/Posts.hs"
cp spike-driver-s3/src/Spike/Driver/S3.hs "${BACKUP_DIR}/S3.hs"

cleanup() {
  cp "${BACKUP_DIR}/Posts.hs" app/Http/Controllers/Posts.hs 2>/dev/null || true
  cp "${BACKUP_DIR}/S3.hs" spike-driver-s3/src/Spike/Driver/S3.hs 2>/dev/null || true
  rm -rf "${BACKUP_DIR}"
  if [ "${KEEP_BENCH_STORES:-0}" != "1" ]; then
    rm -rf "${MIN_STORE}" "${S3_STORE}" "${MIN_BUILD}" "${S3_BUILD}"
  fi
}
trap cleanup EXIT

# Pre-fetch source tarballs so cold build timing measures compilation rather than network speed
cabal --store-dir="${MIN_STORE}" --builddir="${MIN_BUILD}" build all --only-download --project-file=cabal.project
cabal --store-dir="${S3_STORE}"  --builddir="${S3_BUILD}"  build all --only-download --project-file=cabal.project.s3

run_timed() {
  local label="$1"
  shift
  local log_file="${OUT_DIR}/${label}.time.log"
  local os_name
  os_name="$(uname -s)"

  if [ "${os_name}" = "Darwin" ]; then
    /usr/bin/time -lp "$@" >"${OUT_DIR}/${label}.build.log" 2>"${log_file}"
  else
    /usr/bin/time -v "$@" >"${OUT_DIR}/${label}.build.log" 2>"${log_file}"
  fi

  python3 - "${label}" "${os_name}" "${log_file}" <<'PY'
import re, sys
label, os_name, path = sys.argv[1], sys.argv[2], sys.argv[3]
text = open(path, encoding="utf-8", errors="replace").read()
if os_name == "Darwin":
    real_m = re.search(r"^real\s+([0-9.]+)", text, re.M)
    rss_m = re.search(r"^\s*([0-9]+)\s+maximum resident set size", text, re.M)
    wall_s = float(real_m.group(1)) if real_m else -1.0
    rss_mib = (int(rss_m.group(1)) / (1024 * 1024)) if rss_m else -1.0
else:
    el_m = re.search(r"Elapsed \(wall clock\) time .*?:\s*(?:(\d+):)?(\d+):([0-9.]+)", text)
    rss_m = re.search(r"Maximum resident set size \(kbytes\):\s*(\d+)", text)
    wall_s = (int(el_m.group(1) or 0) * 3600 + int(el_m.group(2)) * 60 + float(el_m.group(3))) if el_m else -1.0
    rss_mib = (int(rss_m.group(1)) / 1024.0) if rss_m else -1.0
print(f"{label:28s}  wall={wall_s:8.2f}s  peak_child_rss={rss_mib:8.1f} MiB")
PY
}

echo "Running Square 0.1 footprint suite with -j${JOBS} ..."

# (a) Cold minimum starter build
run_timed "a-cold-min-starter" \
  cabal --store-dir="${MIN_STORE}" --builddir="${MIN_BUILD}" build all -j"${JOBS}" --project-file=cabal.project

python3 scripts/audit-plan.py \
  --plan "${MIN_BUILD}/cache/plan.json" \
  --store-dir "${MIN_STORE}" \
  --json-out "${OUT_DIR}/audit-min.json"

# (b) Warm null rebuild (minimum starter)
run_timed "b-warm-null-min-starter" \
  cabal --store-dir="${MIN_STORE}" --builddir="${MIN_BUILD}" build all -j"${JOBS}" --project-file=cabal.project

# (c) Warm single-module rebuild in app/Http/Controllers/Posts.hs
printf '\n-- footprint-rebuild-probe\n' >> app/Http/Controllers/Posts.hs
sed -i.bak 's/"posts-ok"/"posts-ok-rebuilt"/' app/Http/Controllers/Posts.hs && rm -f app/Http/Controllers/Posts.hs.bak
run_timed "c-warm-edit-posts-controller" \
  cabal --store-dir="${MIN_STORE}" --builddir="${MIN_BUILD}" build all -j"${JOBS}" --project-file=cabal.project
cp "${BACKUP_DIR}/Posts.hs" app/Http/Controllers/Posts.hs

# (d) Cold starter + spike-driver-s3 build
run_timed "d-cold-with-s3-driver" \
  cabal --store-dir="${S3_STORE}" --builddir="${S3_BUILD}" build all -j"${JOBS}" --project-file=cabal.project.s3

python3 scripts/audit-plan.py \
  --plan "${S3_BUILD}/cache/plan.json" \
  --store-dir "${S3_STORE}" \
  --allow-cloud \
  --allow-mpl \
  --json-out "${OUT_DIR}/audit-s3.json"

# (e) Warm single-module rebuild in spike-driver-s3
sed -i.bak 's/"s3-driver-ready"/"s3-driver-rebuilt"/' spike-driver-s3/src/Spike/Driver/S3.hs && rm -f spike-driver-s3/src/Spike/Driver/S3.hs.bak
run_timed "e-warm-edit-s3-driver" \
  cabal --store-dir="${S3_STORE}" --builddir="${S3_BUILD}" build all -j"${JOBS}" --project-file=cabal.project.s3
