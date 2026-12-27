#!/usr/bin/env bash
set -euo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$REPO_ROOT"

PROJECT_FILE="cabal.project.drivers"
BUILDDIR="dist-newstyle-drivers"
VALKEY_IMAGE="${VALKEY_IMAGE:-valkey/valkey:8-alpine}"
JSON_OUT=""

while [[ $# -gt 0 ]]; do
  case "$1" in
    --project-file) PROJECT_FILE="$2"; shift 2 ;;
    --builddir) BUILDDIR="$2"; shift 2 ;;
    --valkey-image) VALKEY_IMAGE="$2"; shift 2 ;;
    --json-out) JSON_OUT="$2"; shift 2 ;;
    *) echo "Unknown argument: $1" >&2; exit 2 ;;
  esac
done

TMP_DIR="$(mktemp -d "${TMPDIR:-/tmp}/haskavel-valkey-verify-XXXXXX")"
RUN_ID="$(basename "$TMP_DIR" | tr -cd 'A-Za-z0-9' | tail -c 10)"
PLAIN_CTR="haskavel-valkey-plain-${RUN_ID}"
TLS_CTR="haskavel-valkey-tls-${RUN_ID}"
CLUSTER_CTR="haskavel-valkey-cluster-${RUN_ID}"
APP_PID=""
VALKEY_PASS="HaskavelValkeySecret991"

cleanup() {
  if [[ -n "$APP_PID" ]]; then
    kill "$APP_PID" >/dev/null 2>&1 || true
    wait "$APP_PID" >/dev/null 2>&1 || true
  fi
  docker rm -f "$PLAIN_CTR" "$TLS_CTR" "$CLUSTER_CTR" >/dev/null 2>&1 || true
  rm -rf "$TMP_DIR"
}
trap cleanup EXIT

echo "==> [1/9] Checking TLS hygiene (0 onServerCertificate overrides) and Compose valkey profile"
if grep -rn 'onServerCertificate' packages/haskavel-driver-redis/src/; then
  echo "FAIL: Forbidden onServerCertificate override found in packages/haskavel-driver-redis/src/" >&2
  exit 1
fi
DEFAULT_SERVICES="$(POSTGRES_PASSWORD=test SESSION_SECRET=0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef docker compose -f deploy/docker-compose.yml config --services)"
if echo "$DEFAULT_SERVICES" | grep -qx 'valkey'; then
  echo "FAIL: valkey service must NOT be active in default docker compose profile" >&2
  exit 1
fi
VALKEY_SERVICES="$(POSTGRES_PASSWORD=test SESSION_SECRET=0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef docker compose -f deploy/docker-compose.yml --profile valkey config --services)"
if ! echo "$VALKEY_SERVICES" | grep -qx 'valkey'; then
  echo "FAIL: valkey service missing from --profile valkey" >&2
  exit 1
fi
echo "Hygiene & Compose profile OK"

echo "==> [2/9] Allocating loopback ports and generating ephemeral test CA + localhost TLS certificate"
read -r PLAIN_PORT TLS_PORT CLUSTER_PORT APP_PORT <<<"$(python3 - <<'PY'
import socket
socks = []
ports = []
for _ in range(4):
    s = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
    s.bind(("127.0.0.1", 0))
    ports.append(s.getsockname()[1])
    socks.append(s)
for s in socks:
    s.close()
print(*ports)
PY
)"

TLS_DIR="${TMP_DIR}/tls"
mkdir -p "$TLS_DIR"
openssl genrsa -out "${TLS_DIR}/ca.key" 2048 >/dev/null 2>&1
openssl req -x509 -new -nodes -key "${TLS_DIR}/ca.key" -sha256 -days 2 \
  -subj "/CN=Haskavel Test Root CA" \
  -out "${TLS_DIR}/ca.crt" >/dev/null 2>&1
openssl genrsa -out "${TLS_DIR}/server.key" 2048 >/dev/null 2>&1
openssl req -new -key "${TLS_DIR}/server.key" \
  -subj "/CN=localhost" \
  -out "${TLS_DIR}/server.csr" >/dev/null 2>&1
cat > "${TLS_DIR}/server.ext" <<'EOF'
authorityKeyIdentifier=keyid,issuer
basicConstraints=CA:FALSE
keyUsage=digitalSignature,keyEncipherment
extendedKeyUsage=serverAuth
subjectAltName=DNS:localhost
EOF
openssl x509 -req -in "${TLS_DIR}/server.csr" -CA "${TLS_DIR}/ca.crt" -CAkey "${TLS_DIR}/ca.key" \
  -CAcreateserial -out "${TLS_DIR}/server.crt" -days 2 -sha256 -extfile "${TLS_DIR}/server.ext" >/dev/null 2>&1
chmod 644 "${TLS_DIR}/ca.crt" "${TLS_DIR}/server.crt" "${TLS_DIR}/server.key"

echo "==> [3/9] Starting plaintext, TLS (rediss://), and cluster-enabled containers using $VALKEY_IMAGE"
docker run -d --name "$PLAIN_CTR" -p "127.0.0.1:${PLAIN_PORT}:6379" "$VALKEY_IMAGE" \
  valkey-server --requirepass "$VALKEY_PASS" --save "" --appendonly no >/dev/null

docker run -d --name "$TLS_CTR" -p "127.0.0.1:${TLS_PORT}:6380" \
  -v "${TLS_DIR}:/tls:ro" "$VALKEY_IMAGE" \
  valkey-server --port 0 --tls-port 6380 \
    --tls-cert-file /tls/server.crt \
    --tls-key-file /tls/server.key \
    --tls-ca-cert-file /tls/ca.crt \
    --tls-auth-clients no \
    --requirepass "$VALKEY_PASS" --save "" --appendonly no >/dev/null

docker run -d --name "$CLUSTER_CTR" -p "127.0.0.1:${CLUSTER_PORT}:6379" "$VALKEY_IMAGE" \
  valkey-server --cluster-enabled yes --requirepass "$VALKEY_PASS" --save "" --appendonly no >/dev/null

wait_valkey() {
  local ctr="$1"
  shift
  for _ in $(seq 1 60); do
    if docker exec "$ctr" valkey-cli "$@" ping 2>/dev/null | grep -q PONG; then
      return 0
    fi
    sleep 0.25
  done
  echo "FAIL: Valkey container $ctr did not become ready" >&2
  docker logs "$ctr" >&2 || true
  return 1
}

wait_valkey "$PLAIN_CTR" -a "$VALKEY_PASS"
wait_valkey "$TLS_CTR" --tls --cacert /tls/ca.crt -p 6380 -a "$VALKEY_PASS"
wait_valkey "$CLUSTER_CTR" -a "$VALKEY_PASS"
echo "All 3 Valkey containers ready (plain=${PLAIN_PORT}, tls=${TLS_PORT}, cluster=${CLUSTER_PORT})"

PLAIN_URL="redis://:${VALKEY_PASS}@127.0.0.1:${PLAIN_PORT}/0"
TLS_URL="rediss://:${VALKEY_PASS}@localhost:${TLS_PORT}/0"
TLS_MISMATCH_URL="rediss://:${VALKEY_PASS}@127.0.0.1:${TLS_PORT}/0"
CLUSTER_URL="redis://:${VALKEY_PASS}@127.0.0.1:${CLUSTER_PORT}/0"

echo "==> [4/9] Running full live haskavel-driver-redis-test suite (cache, sessions, CAS flash, ZSET, rate-limit, Pub/Sub, pool, TLS, cluster)"
VALKEY_URL="$PLAIN_URL" \
VALKEY_TLS_URL="$TLS_URL" \
VALKEY_CA_FILE="${TLS_DIR}/ca.crt" \
VALKEY_TLS_MISMATCH_URL="$TLS_MISMATCH_URL" \
VALKEY_CLUSTER_URL="$CLUSTER_URL" \
  cabal test haskavel-driver-redis-test \
    --project-file="$PROJECT_FILE" \
    --builddir="$BUILDDIR" \
    --test-show-details=direct

echo "==> [5/9] Running starter DriverWiringSpec live Valkey account-deletion session revocation test"
VALKEY_URL="$PLAIN_URL" \
  cabal test application-test \
    --project-file="$PROJECT_FILE" \
    --builddir="$BUILDDIR" \
    --test-option='--match=DriverWiringSpec' \
    --test-show-details=direct

APP_BIN="$(cabal list-bin --project-file="$PROJECT_FILE" --builddir="$BUILDDIR" -v0 exe:application | tail -n 1)"
CLI_BIN="$(cabal list-bin --project-file="$PROJECT_FILE" --builddir="$BUILDDIR" -v0 exe:starter-cli | tail -n 1)"

echo "==> [6/9] Verifying starter-cli redis:status --json and redis:check --json (plaintext + rediss:// TLS, 0 credential leaks)"
check_cli_json() {
  local label="$1"
  local url="$2"
  local ca_file="$3"
  local status_file="${TMP_DIR}/cli-status-${label}.out"
  local check_file="${TMP_DIR}/cli-check-${label}.out"

  if [[ -n "$ca_file" ]]; then
    APP_ENV=production REDIS_URL="$url" REDIS_CA_FILE="$ca_file" REDIS_KEY_PREFIX="verify:" \
      "$CLI_BIN" redis:status --json >"$status_file" 2>&1
    APP_ENV=production REDIS_URL="$url" REDIS_CA_FILE="$ca_file" REDIS_KEY_PREFIX="verify:" \
      "$CLI_BIN" redis:check --json >"$check_file" 2>&1
  else
    APP_ENV=development REDIS_URL="$url" REDIS_KEY_PREFIX="verify:" \
      "$CLI_BIN" redis:status --json >"$status_file" 2>&1
    APP_ENV=development REDIS_URL="$url" REDIS_KEY_PREFIX="verify:" \
      "$CLI_BIN" redis:check --json >"$check_file" 2>&1
  fi

  if grep -q "$VALKEY_PASS" "$status_file" "$check_file"; then
    echo "FAIL: Valkey password leaked in CLI output ($label)" >&2
    exit 1
  fi

  python3 - "$status_file" "$check_file" "$label" <<'PY'
import json, sys
status = json.loads(open(sys.argv[1], encoding="utf-8").read())
check = json.loads(open(sys.argv[2], encoding="utf-8").read())
assert status["schemaVersion"] == 1, status
assert status["compiledWithRedis"] is True, status
assert status["hasAuth"] is True, status
assert "<REDACTED>" in status["url"], status
assert check["schemaVersion"] == 1, check
assert check["ok"] is True, check
assert check["pingOk"] is True, check
assert check["roundTripOk"] is True, check
print(f"CLI probes OK ({sys.argv[3]}): latencyMs={check['latencyMs']:.2f}")
PY
}

check_cli_json "plain" "$PLAIN_URL" ""
check_cli_json "tls" "$TLS_URL" "${TLS_DIR}/ca.crt"

echo "==> [7/9] Verifying +with-redis binary exits 2 cleanly against cluster-enabled Valkey"
CLUSTER_DB="${TMP_DIR}/cluster-check.sqlite"
set +e
CLUSTER_ERR="$(
  APP_ENV=development \
  DATABASE_URL="sqlite:${CLUSTER_DB}" \
  SESSION_SECRET="0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef" \
  CACHE_DRIVER=redis \
  SESSION_DRIVER=redis \
  RATE_LIMIT_DRIVER=redis \
  REDIS_URL="$CLUSTER_URL" \
  REDIS_KEY_PREFIX="cluster_exit:" \
  VITE_DEV_SERVER_URL="http://127.0.0.1:5173" \
    "$APP_BIN" 2>&1
)"
CLUSTER_RC=$?
set -e
if [[ "$CLUSTER_RC" -ne 2 ]]; then
  echo "FAIL: Expected exit code 2 on cluster-enabled Valkey, got $CLUSTER_RC" >&2
  echo "$CLUSTER_ERR" >&2
  exit 1
fi
if ! echo "$CLUSTER_ERR" | grep -qi 'cluster'; then
  echo "FAIL: Expected actionable cluster diagnostic on stderr" >&2
  echo "$CLUSTER_ERR" >&2
  exit 1
fi
echo "Cluster guard OK: exited with code 2"

echo "==> [8/9] Running live mid-test Valkey stop/restart outage & recovery drill against exe:application"
OUTAGE_DB="${TMP_DIR}/outage-drill.sqlite"
DATABASE_URL="sqlite:${OUTAGE_DB}" \
  "$CLI_BIN" migrate --json >/dev/null

APP_LOG="${TMP_DIR}/app-outage.log"
APP_ENV=development \
HTTP_HOST=127.0.0.1 \
PORT="$APP_PORT" \
DATABASE_URL="sqlite:${OUTAGE_DB}" \
SESSION_SECRET="0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef" \
CACHE_DRIVER=redis \
SESSION_DRIVER=redis \
RATE_LIMIT_DRIVER=redis \
RATE_LIMIT_FAIL_CLOSED=false \
REDIS_URL="$PLAIN_URL" \
REDIS_KEY_PREFIX="outage_drill:" \
REDIS_CONNECT_TIMEOUT_MS=500 \
REDIS_COMMAND_TIMEOUT_MS=500 \
OBS_READINESS_TIMEOUT_MS=800 \
VITE_DEV_SERVER_URL="http://127.0.0.1:5173" \
  "$APP_BIN" >"$APP_LOG" 2>&1 &
APP_PID=$!

APP_BASE="http://127.0.0.1:${APP_PORT}"
READY_OK=0
for _ in $(seq 1 60); do
  if curl -fsS "${APP_BASE}/readyz" > "${TMP_DIR}/readyz-before.json" 2>/dev/null; then
    READY_OK=1
    break
  fi
  sleep 0.25
done
if [[ "$READY_OK" -ne 1 ]]; then
  echo "FAIL: Starter server did not become ready" >&2
  cat "$APP_LOG" >&2 || true
  exit 1
fi

python3 - "${TMP_DIR}/readyz-before.json" <<'PY'
import json, sys
body = json.loads(open(sys.argv[1], encoding="utf-8").read())
assert body["status"] == "ready", body
assert body["checks"]["database"] == "ok", body
assert body["checks"]["redis"] == "ok", body
print("Pre-outage /readyz OK:", body["checks"])
PY

# Capture a live Redis-backed session cookie via GET /login
COOKIE_JAR="${TMP_DIR}/cookies.txt"
LOGIN_STATUS="$(curl -sS -c "$COOKIE_JAR" -o /dev/null -w '%{http_code}' "${APP_BASE}/login")"
if [[ "$LOGIN_STATUS" -ne 200 ]]; then
  echo "FAIL: Expected GET /login HTTP 200 before outage, got $LOGIN_STATUS" >&2
  exit 1
fi

# Stop Valkey container mid-test!
docker stop "$PLAIN_CTR" >/dev/null

HEALTHZ_DURING="$(curl -sS -o /dev/null -w '%{http_code}' "${APP_BASE}/healthz")"
READYZ_DURING_CODE="$(curl -sS -o "${TMP_DIR}/readyz-during.json" -w '%{http_code}' "${APP_BASE}/readyz")"
SESSION_DURING_CODE="$(curl -sS -b "$COOKIE_JAR" -o "${TMP_DIR}/sess-during.body" -w '%{http_code}' "${APP_BASE}/login")"

if [[ "$HEALTHZ_DURING" -ne 200 ]]; then
  echo "FAIL: Expected /healthz 200 during Valkey outage, got $HEALTHZ_DURING" >&2
  exit 1
fi
if [[ "$READYZ_DURING_CODE" -ne 503 ]]; then
  echo "FAIL: Expected /readyz 503 during Valkey outage, got $READYZ_DURING_CODE" >&2
  cat "${TMP_DIR}/readyz-during.json" >&2 || true
  exit 1
fi
if [[ "$SESSION_DURING_CODE" -ne 503 ]]; then
  echo "FAIL: Expected session-backed request to return 503 during Valkey outage, got $SESSION_DURING_CODE" >&2
  cat "${TMP_DIR}/sess-during.body" >&2 || true
  exit 1
fi

python3 - "${TMP_DIR}/readyz-during.json" <<'PY'
import json, sys
body = json.loads(open(sys.argv[1], encoding="utf-8").read())
assert body["status"] == "not_ready", body
assert body["checks"]["database"] == "ok", body
assert body["checks"]["redis"] == "unreachable", body
print("During-outage /readyz 503 OK:", body["checks"])
PY

# Restart Valkey container and assert recovery within 5 seconds!
docker start "$PLAIN_CTR" >/dev/null
RECOVER_START="$(python3 -c 'import time; print(time.monotonic())')"
RECOVERED=0
for _ in $(seq 1 25); do
  if curl -fsS "${APP_BASE}/readyz" > "${TMP_DIR}/readyz-after.json" 2>/dev/null; then
    RECOVERED=1
    break
  fi
  sleep 0.2
done
RECOVER_ELAPSED="$(python3 -c "import time; print(f'{time.monotonic() - float(${RECOVER_START}):.2f}')")"
if [[ "$RECOVERED" -ne 1 ]]; then
  echo "FAIL: /readyz did not recover within 5s after Valkey restart" >&2
  cat "$APP_LOG" >&2 || true
  exit 1
fi
python3 - "${TMP_DIR}/readyz-after.json" "$RECOVER_ELAPSED" <<'PY'
import json, sys
body = json.loads(open(sys.argv[1], encoding="utf-8").read())
elapsed = float(sys.argv[2])
assert body["status"] == "ready", body
assert body["checks"]["redis"] == "ok", body
assert elapsed <= 5.0, f"Recovery took {elapsed}s (> 5.0s)"
print(f"Post-restart /readyz recovery OK in {elapsed:.2f}s:", body["checks"])
PY

echo "==> [9/9] Writing summary report"
if [[ -n "$JSON_OUT" ]]; then
  python3 - "$JSON_OUT" "$RECOVER_ELAPSED" "$VALKEY_IMAGE" <<'PY'
import json, sys
report = {
    "schemaVersion": 1,
    "valkeyImage": sys.argv[3],
    "tlsVerified": True,
    "clusterRejectedExit2": True,
    "outageRecoverySeconds": float(sys.argv[2]),
    "passed": True,
}
with open(sys.argv[1], "w", encoding="utf-8") as fh:
    json.dump(report, fh, indent=2)
    fh.write("\n")
PY
fi

echo "Valkey driver verification with $VALKEY_IMAGE: ALL 9 STAGES PASSED"
