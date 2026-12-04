#!/usr/bin/env bash
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
STAGE0_DIR="$(cd "$SCRIPT_DIR/.." && pwd)"
cd "$STAGE0_DIR"

export PATH="$HOME/.ghcup/bin:$(brew --prefix libpq 2>/dev/null || true)/bin:$PATH"
export PKG_CONFIG_PATH="$(brew --prefix libpq 2>/dev/null || true)/lib/pkgconfig:$(brew --prefix zlib 2>/dev/null || true)/lib/pkgconfig:$(brew --prefix openssl@3 2>/dev/null || true)/lib/pkgconfig:${PKG_CONFIG_PATH:-}"

BASE_DB_URL="${TEST_DATABASE_URL:-${DATABASE_URL:-postgresql://postgres:postgres@127.0.0.1:5432/laravel_hs_spike}}"
BASE_DB_NO_QUERY="${BASE_DB_URL%%\?*}"
SCHEMA="qualify_sq04_$$"
SCOPED_DB_URL="${BASE_DB_NO_QUERY}?options=-c%20search_path%3D${SCHEMA}%2Cpublic&application_name=spike-qualify-$$"

TMP_DIR="$(mktemp -d /tmp/laravel-hs-qualify-XXXXXX)"
W1_PID=""
W2_PID=""
W3_PID=""

cleanup() {
  for p in "$W1_PID" "$W2_PID" "$W3_PID"; do
    if [[ -n "$p" ]] && kill -0 "$p" 2>/dev/null; then
      kill -9 "$p" 2>/dev/null || true
    fi
  done
  psql "$BASE_DB_NO_QUERY" -v ON_ERROR_STOP=1 -q -c "DROP SCHEMA IF EXISTS ${SCHEMA} CASCADE;" >/dev/null 2>&1 || true
  rm -rf "$TMP_DIR"
}
trap cleanup EXIT

echo "=== 1. Isolated Queue Qualification Plan & MIT License Audit ==="
cabal build all --project-file=cabal.project.queue --builddir=dist-newstyle-queue --dry-run >/dev/null
python3 scripts/audit-plan.py --plan dist-newstyle-queue/cache/plan.json
echo "Default starter plan audit:"
cabal build all --dry-run >/dev/null
python3 scripts/audit-plan.py --plan dist-newstyle/cache/plan.json

echo ""
echo "=== 2. Building exe:spike-worker and setting up isolated schema ${SCHEMA} ==="
cabal build exe:spike-worker >/dev/null
WORKER_BIN="$(cabal list-bin exe:spike-worker)"

psql "$BASE_DB_NO_QUERY" -v ON_ERROR_STOP=1 -q -c "CREATE SCHEMA ${SCHEMA};"
for sql_file in database/migrations/0001_*.sql database/migrations/0002_*.sql database/migrations/0003_*.sql; do
  {
    echo "SET search_path TO ${SCHEMA}, public;"
    cat "$sql_file"
  } | psql "$BASE_DB_NO_QUERY" -v ON_ERROR_STOP=1 --single-transaction -q
done
{
  echo "SET search_path TO ${SCHEMA}, public;"
  cat database/migrations/0004_*.sql
} | psql "$BASE_DB_NO_QUERY" -v ON_ERROR_STOP=1 -q

echo ""
echo "=== 3. Probe Q-03b: OS SIGKILL (kill -9) mid-job crash takeover ==="
psql "$SCOPED_DB_URL" -v ON_ERROR_STOP=1 -q -c \
  "INSERT INTO job_queue (queue_name, job_type, payload_version, payload, max_attempts)
   VALUES ('q03b', 'probe.sleep', 1, '{\"probeName\":\"sigkill-takeover\",\"sleepMs\":30000}'::jsonb, 5);"

READY_Q03B="$TMP_DIR/q03b.ready"
DATABASE_URL="$SCOPED_DB_URL" \
WORKER_QUEUE="q03b" \
WORKER_ID="worker-crash-1" \
WORKER_CONCURRENCY="1" \
WORKER_LEASE_SECONDS="2.0" \
WORKER_HEARTBEAT_SECONDS="10.0" \
WORKER_POLL_MS="25" \
WORKER_JOB_SLEEP_MS="30000" \
WORKER_READY_MARKER_FILE="$READY_Q03B" \
  "$WORKER_BIN" >"$TMP_DIR/w1.log" 2>&1 &
W1_PID=$!

for _ in $(seq 1 120); do
  [[ -f "$READY_Q03B" ]] && break
  sleep 0.05
done
if [[ ! -f "$READY_Q03B" ]]; then
  echo "FAIL: worker-crash-1 did not claim Q-03b job" >&2
  cat "$TMP_DIR/w1.log" >&2
  exit 1
fi

echo "State right before SIGKILL (kill -9 ${W1_PID}):"
psql "$SCOPED_DB_URL" -c "SELECT id, queue_name, status, attempts, locked_by, lease_expires_at FROM job_queue WHERE queue_name = 'q03b' ORDER BY id;"

KILL_EPOCH_MS="$(python3 -c 'import time; print(int(time.time()*1000))')"
kill -9 "$W1_PID"
wait "$W1_PID" 2>/dev/null || true
W1_PID=""

DATABASE_URL="$SCOPED_DB_URL" \
WORKER_QUEUE="q03b" \
WORKER_ID="worker-takeover-2" \
WORKER_CONCURRENCY="1" \
WORKER_LEASE_SECONDS="5.0" \
WORKER_HEARTBEAT_SECONDS="2.0" \
WORKER_POLL_MS="25" \
WORKER_JOB_SLEEP_MS="50" \
  "$WORKER_BIN" >"$TMP_DIR/w2.log" 2>&1 &
W2_PID=$!

RECLAIMED=0
for _ in $(seq 1 100); do
  ST="$(psql "$SCOPED_DB_URL" -Atc "SELECT status || ':' || attempts FROM job_queue WHERE queue_name = 'q03b' LIMIT 1;")"
  if [[ "$ST" == "completed:2" ]]; then
    RECLAIMED=1
    break
  fi
  sleep 0.05
done
DONE_EPOCH_MS="$(python3 -c 'import time; print(int(time.time()*1000))')"
ELAPSED_Q03B_MS=$((DONE_EPOCH_MS - KILL_EPOCH_MS))

kill -TERM "$W2_PID" 2>/dev/null || true
wait "$W2_PID" 2>/dev/null || true
W2_PID=""

if [[ "$RECLAIMED" -ne 1 ]]; then
  echo "FAIL: Q-03b job was not reclaimed and completed by worker-takeover-2" >&2
  cat "$TMP_DIR/w2.log" >&2
  exit 1
fi
echo "PASS Q-03b: worker-takeover-2 reclaimed and completed SIGKILLed job in ${ELAPSED_Q03B_MS} ms (attempts = 2)"
cat "$TMP_DIR/w2.log"

echo ""
echo "=== 4. Probe Q-06: OS SIGTERM graceful drain ==="
psql "$SCOPED_DB_URL" -v ON_ERROR_STOP=1 -q -c \
  "INSERT INTO job_queue (queue_name, job_type, payload_version, payload, max_attempts) VALUES
    ('q06', 'probe.sleep', 1, '{\"probeName\":\"drain-1\",\"sleepMs\":400}'::jsonb, 5),
    ('q06', 'probe.sleep', 1, '{\"probeName\":\"drain-2\",\"sleepMs\":400}'::jsonb, 5),
    ('q06', 'probe.sleep', 1, '{\"probeName\":\"drain-3\",\"sleepMs\":400}'::jsonb, 5);"

READY_Q06="$TMP_DIR/q06.ready"
DATABASE_URL="$SCOPED_DB_URL" \
WORKER_QUEUE="q06" \
WORKER_ID="worker-drain-1" \
WORKER_CONCURRENCY="1" \
WORKER_LEASE_SECONDS="10.0" \
WORKER_HEARTBEAT_SECONDS="3.0" \
WORKER_POLL_MS="25" \
WORKER_DRAIN_SECONDS="5.0" \
WORKER_JOB_SLEEP_MS="400" \
WORKER_READY_MARKER_FILE="$READY_Q06" \
  "$WORKER_BIN" >"$TMP_DIR/w3.log" 2>&1 &
W3_PID=$!

for _ in $(seq 1 120); do
  [[ -f "$READY_Q06" ]] && break
  sleep 0.05
done
if [[ ! -f "$READY_Q06" ]]; then
  echo "FAIL: worker-drain-1 did not start Job #1" >&2
  cat "$TMP_DIR/w3.log" >&2
  exit 1
fi

TERM_EPOCH_MS="$(python3 -c 'import time; print(int(time.time()*1000))')"
kill -TERM "$W3_PID"
set +e
wait "$W3_PID"
W3_EXIT=$?
set -e
W3_PID=""
TERM_DONE_MS="$(python3 -c 'import time; print(int(time.time()*1000))')"
ELAPSED_Q06_MS=$((TERM_DONE_MS - TERM_EPOCH_MS))

echo "worker-drain-1 exited with status ${W3_EXIT} after ${ELAPSED_Q06_MS} ms"
cat "$TMP_DIR/w3.log"
if [[ "$W3_EXIT" -ne 0 ]]; then
  echo "FAIL: expected exit code 0 on SIGTERM graceful drain, got ${W3_EXIT}" >&2
  exit 1
fi

Q06_STATES="$(psql "$SCOPED_DB_URL" -Atc "SELECT string_agg(status || ':' || attempts, ',' ORDER BY id) FROM job_queue WHERE queue_name = 'q06';")"
if [[ "$Q06_STATES" != "completed:1,queued:0,queued:0" ]]; then
  echo "FAIL: expected completed:1,queued:0,queued:0 but got ${Q06_STATES}" >&2
  exit 1
fi
echo "PASS Q-06: graceful SIGTERM drain observed exact states (${Q06_STATES})"

echo ""
echo "=== 5. Final job_queue snapshot across Q-03b and Q-06 ==="
psql "$SCOPED_DB_URL" -c "SELECT id, queue_name, status, attempts, locked_by, failed_at FROM job_queue ORDER BY id;"
