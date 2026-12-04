#!/usr/bin/env bash
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
SPIKE_DIR="$(cd "$SCRIPT_DIR/.." && pwd)"
cd "$SPIKE_DIR"

export PATH="$HOME/.ghcup/bin:$(brew --prefix libpq 2>/dev/null || echo /usr)/bin:$PATH"
if command -v brew >/dev/null 2>&1; then
  export PKG_CONFIG_PATH="$(brew --prefix libpq)/lib/pkgconfig:$(brew --prefix zlib)/lib/pkgconfig:$(brew --prefix openssl@3)/lib/pkgconfig${PKG_CONFIG_PATH:+:$PKG_CONFIG_PATH}"
fi

PORT="${PORT:-3102}"
DATABASE_URL="${DATABASE_URL:-postgresql://postgres:postgres@127.0.0.1:5432/laravel_hs_spike?application_name=spike-app-dev}"
DB_POOL_MAX_CONNECTIONS="${DB_POOL_MAX_CONNECTIONS:-4}"
OUT_DIR="${OUT_DIR:-$SPIKE_DIR/../../.notes/square-0-2/bench-logs}"
mkdir -p "$OUT_DIR"

TARGET_FILE="app/Http/Controllers/Posts.hs"
BACKUP_FILE="$(mktemp "$SPIKE_DIR/.Posts.hs.leakbak.XXXXXX")"
cp "$TARGET_FILE" "$BACKUP_FILE"

DEV_LOG="$OUT_DIR/leak-dev.log"
CSV_FILE="$OUT_DIR/reload-leaks.csv"
SUMMARY_FILE="$OUT_DIR/reload-leaks-summary.txt"
DEV_PID=""

cleanup() {
  if [[ -n "$DEV_PID" ]] && kill -0 "$DEV_PID" 2>/dev/null; then
    kill -INT "$DEV_PID" 2>/dev/null || true
    wait "$DEV_PID" 2>/dev/null || true
  fi
  if [[ -f "$BACKUP_FILE" ]]; then
    mv "$BACKUP_FILE" "$TARGET_FILE"
  fi
}
trap cleanup EXIT

SPIKE_DEV_BIN="$(cabal list-bin exe:spike-dev)"
echo "Using spike-dev binary: $SPIKE_DEV_BIN"

PORT="$PORT" \
DATABASE_URL="$DATABASE_URL" \
DB_POOL_MAX_CONNECTIONS="$DB_POOL_MAX_CONNECTIONS" \
DEV_ON_COMPILE_ERROR=pause \
  "$SPIKE_DEV_BIN" >"$DEV_LOG" 2>&1 &
DEV_PID=$!

wait_for_gen() {
  local want_gen="$1"
  local deadline=$(( $(date +%s) + 90 ))
  while true; do
    local json
    json="$(curl -sf "http://127.0.0.1:$PORT/__dev/reload-status" 2>/dev/null || true)"
    if [[ -n "$json" ]]; then
      local st gen
      st="$(python3 -c 'import json,sys; d=json.loads(sys.argv[1]); print(d.get("status",""))' "$json")"
      gen="$(python3 -c 'import json,sys; d=json.loads(sys.argv[1]); print(d.get("generation",0))' "$json")"
      if [[ "$st" == "ServingCurrent" && "$gen" -eq "$want_gen" ]]; then
        echo "$json"
        return 0
      fi
    fi
    if ! kill -0 "$DEV_PID" 2>/dev/null; then
      echo "ERROR: spike-dev exited prematurely. Log:" >&2
      cat "$DEV_LOG" >&2
      return 1
    fi
    if [[ "$(date +%s)" -ge "$deadline" ]]; then
      echo "ERROR: timed out waiting for gen $want_gen. Last status: ${json:-none}" >&2
      tail -n 30 "$DEV_LOG" >&2
      return 1
    fi
    sleep 0.05
  done
}

mutate_controller() {
  local marker="$1"
  local tmp_file="app/Http/Controllers/.Posts.hs.tmp.$$"
  python3 - "$BACKUP_FILE" "$tmp_file" "$marker" <<'PY'
import sys
src, dst, marker = sys.argv[1], sys.argv[2], sys.argv[3]
with open(src, "r", encoding="utf-8") as f:
    text = f.read()
assert 'editBannerCopy = "controller-banner-v1"' in text
with open(dst, "w", encoding="utf-8") as f:
    f.write(text.replace('editBannerCopy = "controller-banner-v1"', f'editBannerCopy = "{marker}"', 1))
PY
  mv "$tmp_file" "$TARGET_FILE"
}

pg_conn_count() {
  psql "$DATABASE_URL" -Atc "SELECT count(*) FROM pg_stat_activity WHERE application_name = 'spike-app-dev' AND pid <> pg_backend_pid();" | tr -d '[:space:]'
}

open_fd_count() {
  local pid="$1"
  lsof -p "$pid" 2>/dev/null | tail -n +2 | wc -l | tr -d '[:space:]'
}

rss_kb_for_pid() {
  local pid="$1"
  ps -o rss= -p "$pid" | tr -d '[:space:]'
}

echo "Waiting for initial boot (gen 1)..."
STATUS_JSON="$(wait_for_gen 1)"
GHCI_PID="$(python3 -c 'import json,sys; print(json.loads(sys.argv[1])["ghciPid"])' "$STATUS_JSON")"
echo "Booted gen 1 (spike-dev PID=$DEV_PID, ghciPid=$GHCI_PID)"

# Warm-up cycles (gen 2, gen 3)
for w in 1 2; do
  mutate_controller "controller-banner-warmup-$w"
  wait_for_gen $((1 + w)) >/dev/null
  curl -sf "http://127.0.0.1:$PORT/posts/1/edit" | grep -q "controller-banner-warmup-$w"
done
echo "Completed 2 warm-up reloads (now at gen 3)."

echo "cycle,generation,pool_revision,rss_kb,live_bytes,pg_conns,open_fds,active_workers" > "$CSV_FILE"

RSS_C5=0
LIVE_C5=0
RSS_C20=0
LIVE_C20=0
FDS_C3=0
FDS_C20=0
MAX_PG_CONNS=0

for i in $(seq 1 20); do
  want_gen=$((3 + i))
  marker="controller-banner-leak-cycle-$i"
  mutate_controller "$marker"
  STATUS_JSON="$(wait_for_gen "$want_gen")"

  RESP_HDR="$(mktemp)"
  RESP_BODY="$(mktemp)"
  HTTP_CODE="$(curl -sS -D "$RESP_HDR" -o "$RESP_BODY" -w "%{http_code}" "http://127.0.0.1:$PORT/posts/1/edit")"
  if [[ "$HTTP_CODE" != "200" ]]; then
    echo "ERROR: cycle $i returned HTTP $HTTP_CODE" >&2
    rm -f "$RESP_HDR" "$RESP_BODY"
    exit 1
  fi
  if ! grep -q "$marker" "$RESP_BODY"; then
    echo "ERROR: cycle $i body missing marker $marker" >&2
    rm -f "$RESP_HDR" "$RESP_BODY"
    exit 1
  fi
  if ! grep -iq "X-Laravel-Hs-Reload: current; gen=$want_gen; mode=compatible" "$RESP_HDR"; then
    echo "ERROR: cycle $i missing expected reload header" >&2
    cat "$RESP_HDR" >&2
    rm -f "$RESP_HDR" "$RESP_BODY"
    exit 1
  fi
  rm -f "$RESP_HDR" "$RESP_BODY"

  if [[ "$i" -eq 5 || "$i" -eq 20 ]]; then
    curl -sf -X POST "http://127.0.0.1:$PORT/__dev/gc" >/dev/null
    STATUS_JSON="$(curl -sf "http://127.0.0.1:$PORT/__dev/reload-status")"
  fi

  POOL_REV="$(python3 -c 'import json,sys; print(json.loads(sys.argv[1])["poolRevision"])' "$STATUS_JSON")"
  LIVE_BYTES="$(python3 -c 'import json,sys; print(json.loads(sys.argv[1])["ghcLiveBytes"])' "$STATUS_JSON")"
  WORKERS="$(python3 -c 'import json,sys; print(json.loads(sys.argv[1])["activeScopedWorkers"])' "$STATUS_JSON")"
  RSS_KB="$(rss_kb_for_pid "$GHCI_PID")"
  PG_CONNS="$(pg_conn_count)"
  OPEN_FDS="$(open_fd_count "$GHCI_PID")"

  echo "$i,$want_gen,$POOL_REV,$RSS_KB,$LIVE_BYTES,$PG_CONNS,$OPEN_FDS,$WORKERS" >> "$CSV_FILE"
  printf "Cycle %2d (gen %2d): rss=%s KiB, live=%s B, pg_conns=%s, fds=%s, workers=%s, poolRev=%s\n" \
    "$i" "$want_gen" "$RSS_KB" "$LIVE_BYTES" "$PG_CONNS" "$OPEN_FDS" "$WORKERS" "$POOL_REV"

  if [[ "$POOL_REV" -ne 1 ]]; then
    echo "FAIL: compatible reload changed poolRevision to $POOL_REV on cycle $i" >&2
    exit 1
  fi
  if [[ "$WORKERS" -ne 1 ]]; then
    echo "FAIL: activeScopedWorkers drifted to $WORKERS on cycle $i" >&2
    exit 1
  fi
  if [[ "$PG_CONNS" -gt "$DB_POOL_MAX_CONNECTIONS" ]]; then
    echo "FAIL: pg_conns ($PG_CONNS) exceeded poolMaxConnections ($DB_POOL_MAX_CONNECTIONS)" >&2
    exit 1
  fi
  if [[ "$PG_CONNS" -gt "$MAX_PG_CONNS" ]]; then
    MAX_PG_CONNS="$PG_CONNS"
  fi
  if [[ "$i" -eq 3 ]]; then FDS_C3="$OPEN_FDS"; fi
  if [[ "$i" -eq 5 ]]; then RSS_C5="$RSS_KB"; LIVE_C5="$LIVE_BYTES"; fi
  if [[ "$i" -eq 20 ]]; then RSS_C20="$RSS_KB"; LIVE_C20="$LIVE_BYTES"; FDS_C20="$OPEN_FDS"; fi
done

# Send SIGINT and verify clean process + PG teardown
echo "Sending SIGINT to spike-dev (PID=$DEV_PID)..."
kill -INT "$DEV_PID"
wait "$DEV_PID" || true
DEV_PID=""

sleep 1.5
ORPHAN_GHC=0
if kill -0 "$GHCI_PID" 2>/dev/null; then
  ORPHAN_GHC=1
fi
POST_SIGINT_PG="$(pg_conn_count)"

python3 - "$RSS_C5" "$RSS_C20" "$LIVE_C5" "$LIVE_C20" "$FDS_C3" "$FDS_C20" "$MAX_PG_CONNS" "$DB_POOL_MAX_CONNECTIONS" "$ORPHAN_GHC" "$POST_SIGINT_PG" "$SUMMARY_FILE" <<'PY'
import sys

rss5, rss20 = int(sys.argv[1]), int(sys.argv[2])
live5, live20 = int(sys.argv[3]), int(sys.argv[4])
fds3, fds20 = int(sys.argv[5]), int(sys.argv[6])
max_pg, pool_max = int(sys.argv[7]), int(sys.argv[8])
orphan_ghc, post_pg = int(sys.argv[9]), int(sys.argv[10])
summary_path = sys.argv[11]

rss_delta_kb = rss20 - rss5
rss_delta_mib = rss_delta_kb / 1024.0
live_delta_pct = ((live20 - live5) / live5 * 100.0) if live5 > 0 else 0.0
fd_delta = fds20 - fds3

checks = [
    ("pg_conns <= poolMaxConnections", max_pg <= pool_max, f"max={max_pg}, limit={pool_max}"),
    ("post-SIGINT pg_conns == 0", post_pg == 0, f"post_sigint_pg={post_pg}"),
    ("zero orphan ghc after SIGINT", orphan_ghc == 0, f"orphan_ghc={orphan_ghc}"),
    ("open_fds delta (cycle 3 -> 20) <= 4", fd_delta <= 4, f"fds3={fds3}, fds20={fds20}, delta={fd_delta:+d}"),
    ("live heap delta (cycle 5 -> 20) < 20%", live_delta_pct < 20.0, f"live5={live5}, live20={live20}, delta={live_delta_pct:+.2f}%"),
    ("RSS delta (cycle 5 -> 20) < 80 MiB", rss_delta_kb < 81920, f"rss5={rss5} KiB, rss20={rss20} KiB, delta={rss_delta_mib:+.2f} MiB"),
]

lines = ["=== 20-Reload Leak Audit Summary ==="]
all_ok = True
for name, ok, detail in checks:
    status = "PASS" if ok else "FAIL"
    if not ok:
        all_ok = False
    lines.append(f"[{status}] {name}: {detail}")

report = "\n".join(lines)
print(report)
with open(summary_path, "w", encoding="utf-8") as f:
    f.write(report + "\n")

if not all_ok:
    sys.exit(1)
PY
