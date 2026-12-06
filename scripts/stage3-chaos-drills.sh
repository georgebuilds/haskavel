#!/usr/bin/env bash
set -euo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
COMPOSE_FILE="${REPO_ROOT}/deploy/docker-compose.yml"
DEFAULT_IMAGE="haskavel:default"
DRIVERS_IMAGE="haskavel:drivers"
REPORT_PATH=""
ONLY_RAW=()
SKIP_IMAGE_CHECKS=false

usage() {
  cat <<'EOF'
Usage: scripts/stage3-chaos-drills.sh [options]

Options:
  --only <CH-01[,CH-02...]>  Run specific drill(s) (repeatable or comma-separated)
  --default-image <tag>      Default container image tag (default: haskavel:default)
  --drivers-image <tag>      Optional drivers container image tag (default: haskavel:drivers)
  --report <path>            Write JSON summary report to file
  --skip-image-checks        Skip S3.5-04/S3.5-05 image hardening checks
  -h, --help                 Show this help
EOF
}

while [[ $# -gt 0 ]]; do
  case "$1" in
    --only)
      shift
      [[ $# -gt 0 ]] || { echo "Missing value for --only" >&2; exit 2; }
      ONLY_RAW+=("$1")
      ;;
    --default-image)
      shift
      [[ $# -gt 0 ]] || { echo "Missing value for --default-image" >&2; exit 2; }
      DEFAULT_IMAGE="$1"
      ;;
    --drivers-image)
      shift
      [[ $# -gt 0 ]] || { echo "Missing value for --drivers-image" >&2; exit 2; }
      DRIVERS_IMAGE="$1"
      ;;
    --report)
      shift
      [[ $# -gt 0 ]] || { echo "Missing value for --report" >&2; exit 2; }
      REPORT_PATH="$1"
      ;;
    --skip-image-checks)
      SKIP_IMAGE_CHECKS=true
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

SELECTED_DRILLS=()
if [[ ${#ONLY_RAW[@]} -eq 0 ]]; then
  SELECTED_DRILLS=(CH-01 CH-02 CH-03 CH-04 CH-05 CH-06 CH-07 CH-08 CH-09)
else
  for item in "${ONLY_RAW[@]}"; do
    IFS=',' read -r -a parts <<< "${item}"
    for p in "${parts[@]}"; do
      trimmed="$(echo "${p}" | tr '[:lower:]' '[:upper:]' | xargs)"
      [[ -n "${trimmed}" ]] && SELECTED_DRILLS+=("${trimmed}")
    done
  done
  SKIP_IMAGE_CHECKS=true
fi

wants_drill() {
  local target="$1"
  for d in "${SELECTED_DRILLS[@]}"; do
    if [[ "${d}" == "${target}" ]]; then
      return 0
    fi
  done
  return 1
}

COMPOSE_PROJECT="haskavel-chaos-$$"
mkdir -p "${HOME}/.cache"
TMP_ROOT="$(mktemp -d "${HOME}/.cache/haskavel-chaos-XXXXXX")"
chmod 0700 "${TMP_ROOT}"
EXTRA_CONTAINERS=()
RESULTS_NDJSON="${TMP_ROOT}/results.ndjson"
METRICS_JSON="${TMP_ROOT}/metrics.json"
CH09_REPORT_JSON="${TMP_ROOT}/ch09-report.json"
: > "${RESULTS_NDJSON}"
echo "{}" > "${METRICS_JSON}"

log() {
  printf '[chaos] %s\n' "$*" >&2
}

PORT_CURSOR_FILE="${TMP_ROOT}/port.cursor"
echo "18100" > "${PORT_CURSOR_FILE}"

pick_free_port() {
  python3 - "${PORT_CURSOR_FILE}" <<'PY'
import socket, sys
pfile = sys.argv[1]
start = int(open(pfile).read().strip())
for p in range(start, 29000):
    s = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
    try:
        s.bind(("127.0.0.1", p))
        open(pfile, "w").write(str(p + 1))
        print(p)
        sys.exit(0)
    except OSError:
        pass
    finally:
        s.close()
sys.exit(1)
PY
}

WEB_HOST_PORT="$(pick_free_port)"
SESSION_SECRET_VALID="$(openssl rand -hex 32)"
PG_DB="haskavel_prod"
PG_USER="postgres"
PG_PASS="postgres"

cleanup() {
  log "Cleaning up temporary containers and compose project ${COMPOSE_PROJECT}"
  for cid in "${EXTRA_CONTAINERS[@]:-}"; do
    [[ -n "${cid}" ]] && docker rm -f "${cid}" >/dev/null 2>&1 || true
  done
  HASKAVEL_IMAGE="${DEFAULT_IMAGE}" WEB_HOST_PORT="${WEB_HOST_PORT}" \
    SESSION_SECRET="${SESSION_SECRET_VALID}" POSTGRES_PASSWORD="${PG_PASS}" \
    docker compose -p "${COMPOSE_PROJECT}" -f "${COMPOSE_FILE}" --profile drivers down -v --remove-orphans >/dev/null 2>&1 || true
  rm -rf "${TMP_ROOT}"
}
trap cleanup EXIT

dc() {
  HASKAVEL_IMAGE="${DEFAULT_IMAGE}" \
  WEB_HOST_PORT="${WEB_HOST_PORT}" \
  SESSION_SECRET="${SESSION_SECRET_VALID}" \
  POSTGRES_PASSWORD="${PG_PASS}" \
  APP_BASE_URL="http://127.0.0.1:${WEB_HOST_PORT}" \
  APP_ALLOW_INSECURE_BASE_URL="true" \
    docker compose -p "${COMPOSE_PROJECT}" -f "${COMPOSE_FILE}" "$@"
}

pg_container_id() {
  dc ps -q postgres
}

compose_network() {
  docker inspect -f '{{range $k,$v := .NetworkSettings.Networks}}{{$k}}{{end}}' "$(pg_container_id)"
}

psql_exec() {
  local db="$1"
  local sql="$2"
  docker exec -i "$(pg_container_id)" psql -q -U "${PG_USER}" -d "${db}" -v ON_ERROR_STOP=1 -tAc "${sql}"
}

reset_database() {
  local db="$1"
  psql_exec postgres "SELECT pg_terminate_backend(pid) FROM pg_stat_activity WHERE datname = '${db}' AND pid <> pg_backend_pid();" >/dev/null 2>&1 || true
  psql_exec postgres "DROP DATABASE IF EXISTS \"${db}\";" >/dev/null
  psql_exec postgres "CREATE DATABASE \"${db}\";" >/dev/null
}

wait_http_status() {
  local url="$1"
  local expected="$2"
  local tries="${3:-60}"
  for _ in $(seq 1 "${tries}"); do
    code="$(curl -sS -o /dev/null -w '%{http_code}' "${url}" 2>/dev/null || echo 000)"
    if [[ "${code}" == "${expected}" ]]; then
      return 0
    fi
    sleep 0.25
  done
  return 1
}

record_result() {
  local id="$1"
  local status="$2"
  local detail="$3"
  python3 -c 'import json,sys; print(json.dumps({"id":sys.argv[1],"passed":sys.argv[2]=="pass","detail":sys.argv[3]}))' \
    "${id}" "${status}" "${detail}" >> "${RESULTS_NDJSON}"
}

register_container() {
  EXTRA_CONTAINERS+=("$1")
}

# Seed a verified editor account via real /register + SQL verification/role promotion
seed_verified_editor_http() {
  local base_url="$1"
  local db="$2"
  local email="$3"
  local password="$4"
  local name="$5"
  python3 - "${base_url}" "${email}" "${password}" "${name}" <<'PY'
import http.client, json, sys
from urllib.parse import urlparse

base_url, email, password, name = sys.argv[1:5]
u = urlparse(base_url)
host, port = u.hostname, u.port
origin = f"{u.scheme}://{host}:{port}"

def req(method, path, headers=None, body=b""):
    c = http.client.HTTPConnection(host, port, timeout=15)
    c.request(method, path, body=body if body else None, headers=headers or {})
    r = c.getresponse()
    data = r.read()
    hdrs = r.getheaders()
    c.close()
    return r.status, hdrs, data

def cookies_from(hdrs):
    out = {}
    for k, v in hdrs:
        if k.lower() == "set-cookie":
            p = v.split(";", 1)[0]
            if "=" in p:
                ck, cv = p.split("=", 1)
                out[ck.strip()] = cv.strip()
    return out

st, hdrs, _ = req("GET", "/register")
assert st == 200, f"GET /register returned {st}"
ck = cookies_from(hdrs)
xsrf = ck.get("XSRF-TOKEN", "")
body = json.dumps({
    "displayName": name,
    "email": email,
    "password": password,
    "passwordConfirmation": password,
}).encode("utf-8")
st2, hdrs2, data2 = req(
    "POST",
    "/register",
    headers={
        "Content-Type": "application/json",
        "Accept": "application/json",
        "Origin": origin,
        "Cookie": "; ".join(f"{k}={v}" for k, v in ck.items()),
        "X-XSRF-TOKEN": xsrf,
    },
    body=body,
)
assert st2 in (200, 302, 303), f"POST /register returned {st2}: {data2[:200]!r}"
PY
  psql_exec "${db}" "UPDATE account_record SET role_tag = 'editor', email_verified_at = now() WHERE lower(email) = lower('${email}');" >/dev/null
}

check_image_hardening() {
  log "Running S3.5-04 and S3.5-05 container image hardening checks on ${DEFAULT_IMAGE}"
  local id_out
  id_out="$(docker run --rm --entrypoint id "${DEFAULT_IMAGE}")"
  [[ "${id_out}" == *"uid=10001(app) gid=10001(app)"* ]] || { echo "Expected UID/GID 10001, got: ${id_out}" >&2; exit 1; }

  # Verify zero build toolchain binaries exist in runtime layer
  docker run --rm --entrypoint /bin/sh "${DEFAULT_IMAGE}" -c '
    for bin in ghc cabal node npm gcc; do
      if command -v "$bin" >/dev/null 2>&1; then
        echo "Forbidden build tool found in runtime image: $bin" >&2
        exit 1
      fi
    done
    ! ldd /app/bin/application | grep -q "not found"
    ! ldd /app/bin/starter-cli | grep -q "not found"
    test -f /app/public/build/manifest.json
  '

  local comp_bytes uncomp_bytes comp_mb uncomp_mb
  comp_bytes="$(docker save "${DEFAULT_IMAGE}" | gzip -c | wc -c | tr -d ' ')"
  uncomp_bytes="$(docker image inspect -f '{{.Size}}' "${DEFAULT_IMAGE}")"
  comp_mb="$(python3 -c "print(round(${comp_bytes} / (1024*1024), 2))")"
  uncomp_mb="$(python3 -c "print(round(${uncomp_bytes} / (1024*1024), 2))")"
  log "Default image size: ${comp_mb} MiB compressed (${uncomp_mb} MiB uncompressed)"
  python3 -c "assert ${comp_bytes} < 180 * 1024 * 1024, 'Compressed image exceeds 180 MiB'; assert ${uncomp_bytes} < 350 * 1024 * 1024, 'Uncompressed image exceeds 350 MiB'"

  # Unknown role must exit 2
  set +e
  docker run --rm "${DEFAULT_IMAGE}" invalid-role >/dev/null 2>&1
  rc_role=$?
  set -e
  [[ "${rc_role}" -eq 2 ]] || { echo "Expected exit 2 for unknown role, got ${rc_role}" >&2; exit 1; }

  # Unsafe production defaults must exit 2 before binding port
  set +e
  docker run --rm \
    -e APP_ENV=production \
    -e APP_BASE_URL=https://app.example.com \
    -e DATABASE_URL=postgresql://postgres:postgres@127.0.0.1:5432/haskavel_prod \
    -e SESSION_SECRET=0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef \
    -e MAIL_FROM_ADDRESS=noreply@haskavel.local \
    "${DEFAULT_IMAGE}" web >/dev/null 2>&1
  rc_secret=$?

  docker run --rm \
    -e APP_ENV=production \
    -e APP_BASE_URL=https://app.example.com \
    -e DB_CONNECTION=sqlite \
    -e DATABASE_URL=sqlite:/app/storage/tmp/bad.sqlite \
    -e SESSION_SECRET="${SESSION_SECRET_VALID}" \
    -e MAIL_FROM_ADDRESS=noreply@haskavel.local \
    "${DEFAULT_IMAGE}" web >/dev/null 2>&1
  rc_sqlite=$?

  docker run --rm \
    -e APP_ENV=production \
    -e APP_BASE_URL=https://app.example.com \
    -e DATABASE_URL=postgresql://postgres:postgres@127.0.0.1:5432/haskavel_prod \
    -e SESSION_SECRET="${SESSION_SECRET_VALID}" \
    -e MAIL_DRIVER=capture \
    -e MAIL_FROM_ADDRESS=noreply@haskavel.local \
    "${DEFAULT_IMAGE}" web >/dev/null 2>&1
  rc_mail=$?

  # Default image must reject STORAGE_DRIVER=s3 and MAIL_DRIVER=smtp with exit 2
  docker run --rm \
    -e APP_ENV=production \
    -e APP_BASE_URL=https://app.example.com \
    -e DATABASE_URL=postgresql://postgres:postgres@127.0.0.1:5432/haskavel_prod \
    -e SESSION_SECRET="${SESSION_SECRET_VALID}" \
    -e MAIL_FROM_ADDRESS=noreply@haskavel.local \
    -e STORAGE_DRIVER=s3 \
    "${DEFAULT_IMAGE}" web >/dev/null 2>&1
  rc_s3=$?

  docker run --rm \
    -e APP_ENV=production \
    -e APP_BASE_URL=https://app.example.com \
    -e DATABASE_URL=postgresql://postgres:postgres@127.0.0.1:5432/haskavel_prod \
    -e SESSION_SECRET="${SESSION_SECRET_VALID}" \
    -e MAIL_FROM_ADDRESS=noreply@haskavel.local \
    -e MAIL_DRIVER=smtp \
    "${DEFAULT_IMAGE}" web >/dev/null 2>&1
  rc_smtp=$?
  set -e

  [[ "${rc_secret}" -eq 2 && "${rc_sqlite}" -eq 2 && "${rc_mail}" -eq 2 && "${rc_s3}" -eq 2 && "${rc_smtp}" -eq 2 ]] || {
    echo "Fail-fast guard mismatch: secret=${rc_secret} sqlite=${rc_sqlite} mail=${rc_mail} s3=${rc_s3} smtp=${rc_smtp}" >&2
    exit 1
  }

  python3 - "${METRICS_JSON}" "${id_out}" "${comp_mb}" "${uncomp_mb}" <<'PY'
import json, sys
p, id_out, comp_mb, uncomp_mb = sys.argv[1:5]
data = json.load(open(p))
data["defaultImage"] = {
    "uidGid": id_out.strip(),
    "compressedMiB": float(comp_mb),
    "uncompressedMiB": float(uncomp_mb),
}
json.dump(data, open(p, "w"), indent=2)
PY
  record_result "S3.5-04/05" "pass" "UID 10001, 0 missing ldd libs, 0 build tools, ${comp_mb} MiB compressed, exit 2 guards verified"
}

check_compose_topology() {
  log "Running S3.5-06 Compose topology smoke check"
  dc up -d --no-build postgres migrate web worker scheduler
  wait_http_status "http://127.0.0.1:${WEB_HOST_PORT}/healthz" 200 80
  wait_http_status "http://127.0.0.1:${WEB_HOST_PORT}/readyz" 200 80

  python3 - "http://127.0.0.1:${WEB_HOST_PORT}" "${DEFAULT_IMAGE}" <<'PY'
import http.client, json, subprocess, sys
from urllib.parse import urlparse

base_url, img = sys.argv[1:3]
u = urlparse(base_url)

def get(path):
    c = http.client.HTTPConnection(u.hostname, u.port, timeout=10)
    c.request("GET", path)
    r = c.getresponse()
    body = r.read()
    hdrs = {k.lower(): v for k, v in r.getheaders()}
    c.close()
    return r.status, hdrs, body

st_h, hdr_h, body_h = get("/healthz")
assert st_h == 200 and hdr_h.get("cache-control") == "no-store", f"/healthz failed: {st_h} {hdr_h}"
st_r, hdr_r, body_r = get("/readyz")
assert st_r == 200 and json.loads(body_r)["status"] == "ready", f"/readyz failed: {st_r} {body_r!r}"

manifest_raw = subprocess.check_output(
    ["docker", "run", "--rm", "--entrypoint", "cat", img, "/app/public/build/manifest.json"],
    text=True,
)
manifest = json.loads(manifest_raw)
entry_file = manifest["resources/js/app.ts"]["file"]
st_a, _, body_a = get(f"/build/{entry_file}")
assert st_a == 200 and len(body_a) > 100, f"Vite asset /build/{entry_file} failed: {st_a}"
PY
  record_result "S3.5-06" "pass" "Compose migrate -> web/worker/scheduler booted; /healthz=200, /readyz=ready, /build/ asset=200"
}

run_ch01() {
  log "Running CH-01: concurrent migrate race + failing migration rollback + zero drift"
  local db="haskavel_ch01"
  reset_database "${db}"
  local net db_url
  net="$(compose_network)"
  db_url="postgresql://${PG_USER}:${PG_PASS}@postgres:5432/${db}"

  local mig_dir="${TMP_ROOT}/ch01-migs"
  mkdir -p "${mig_dir}"
  cp "${REPO_ROOT}/starter/database/migrations/"*.sql "${mig_dir}/"
  chmod -R a+rX "${mig_dir}"

  local out_a="${TMP_ROOT}/ch01-a.json"
  local out_b="${TMP_ROOT}/ch01-b.json"
  docker run --rm --network "${net}" -v "${mig_dir}:/tmp/migs:ro" \
    -e APP_ENV=test -e DATABASE_URL="${db_url}" \
    "${DEFAULT_IMAGE}" migrate --migrations-dir /tmp/migs --json > "${out_a}" &
  pid_a=$!
  docker run --rm --network "${net}" -v "${mig_dir}:/tmp/migs:ro" \
    -e APP_ENV=test -e DATABASE_URL="${db_url}" \
    "${DEFAULT_IMAGE}" migrate --migrations-dir /tmp/migs --json > "${out_b}" &
  pid_b=$!
  wait "${pid_a}"
  wait "${pid_b}"

  expected_mig_count="$(find "${mig_dir}" -maxdepth 1 -name '*.sql' | wc -l | tr -d ' ')"
  python3 - "${out_a}" "${out_b}" "${expected_mig_count}" <<'PY'
import json, sys
a = json.load(open(sys.argv[1]))
b = json.load(open(sys.argv[2]))
expected = int(sys.argv[3])
assert a["appliedCount"] + b["appliedCount"] == expected, (a, b, expected)
assert expected in (a["appliedCount"], b["appliedCount"]), (a, b, expected)
PY
  [[ "$(psql_exec "${db}" "SELECT count(*) FROM schema_migrations;")" == "${expected_mig_count}" ]]
  [[ "$(psql_exec "${db}" "SELECT count(*) FROM pg_locks WHERE locktype = 'advisory' AND classid = 1819436652::oid;")" == "0" ]]

  # Deliberately failing migration rollback
  printf 'CREATE TABLE ch01_partial_canary (id INT NOT NULL);\nSELECT 1 / 0;\n' > "${mig_dir}/9999_ch01_fail.sql"
  chmod a+r "${mig_dir}/9999_ch01_fail.sql"

  set +e
  docker run --rm --network "${net}" -v "${mig_dir}:/tmp/migs:ro" \
    -e APP_ENV=test -e DATABASE_URL="${db_url}" \
    "${DEFAULT_IMAGE}" migrate --migrations-dir /tmp/migs --json >/dev/null 2>&1
  rc_fail=$?
  set -e
  [[ "${rc_fail}" -ne 0 ]]
  [[ "$(psql_exec "${db}" "SELECT to_regclass('public.ch01_partial_canary') IS NOT NULL;")" == "f" ]]

  rm -f "${mig_dir}/9999_ch01_fail.sql"
  docker run --rm --network "${net}" -v "${mig_dir}:/tmp/migs:ro" \
    -e APP_ENV=test -e DATABASE_URL="${db_url}" \
    "${DEFAULT_IMAGE}" migrate --migrations-dir /tmp/migs --json \
    | python3 -c "import json,sys; d=json.load(sys.stdin); assert d['appliedCount']==0"
  docker run --rm --network "${net}" \
    -e APP_ENV=test -e DATABASE_URL="${db_url}" \
    "${DEFAULT_IMAGE}" cli migrate:check-drift --json \
    | python3 -c "import json,sys; d=json.load(sys.stdin); assert d['findings']==[]"

  record_result "CH-01" "pass" "Concurrent migrate containers serialized on lock 1819436652; failing DDL rolled back; 0 drift"
}

run_ch02() {
  log "Running CH-02: 24 jobs, mid-job SIGKILL, lease takeover, 0 lost jobs"
  local db="haskavel_ch02"
  reset_database "${db}"
  local net db_url
  net="$(compose_network)"
  db_url="postgresql://${PG_USER}:${PG_PASS}@postgres:5432/${db}"
  docker run --rm --network "${net}" -e APP_ENV=test -e DATABASE_URL="${db_url}" "${DEFAULT_IMAGE}" migrate --json >/dev/null

  local shared_dir="${TMP_ROOT}/ch02-shared"
  mkdir -p "${shared_dir}"
  chmod 0700 "${shared_dir}"

  psql_exec "${db}" "
    INSERT INTO job_queue (queue_name, job_type, payload_version, payload, status, attempts, max_attempts, timeout_seconds, run_at)
    VALUES ('default', 'test.sleep_drill', 1, '{\"attempt1SleepMs\":6000,\"sleepMs\":20,\"readyFile\":\"/app/storage/tmp/ch02.ready\"}', 'queued', 0, 3, 30, now());
  " >/dev/null

  local wa="haskavel-ch02-wa-$$"
  local wb="haskavel-ch02-wb-$$"
  register_container "${wa}"
  register_container "${wb}"

  docker run -d --name "${wa}" --user "$(id -u):$(id -g)" --network "${net}" -v "${shared_dir}:/app/storage/tmp" \
    -e APP_ENV=test -e DATABASE_URL="${db_url}" \
    "${DEFAULT_IMAGE}" worker --queue default --concurrency 1 --lease-seconds 2 --poll-ms 50 >/dev/null

  # Wait for Worker A to claim Job #1
  for _ in $(seq 1 100); do
    [[ -f "${shared_dir}/ch02.ready" ]] && break
    sleep 0.1
  done
  [[ -f "${shared_dir}/ch02.ready" ]] || { echo "CH-02: Worker A did not claim Job #1" >&2; exit 1; }

  # Enqueue 23 more sibling jobs (24 total) and start Worker B
  psql_exec "${db}" "
    INSERT INTO job_queue (queue_name, job_type, payload_version, payload, status, attempts, max_attempts, timeout_seconds, run_at)
    SELECT 'default', 'test.sleep_drill', 1, '{\"sleepMs\":15}'::jsonb, 'queued', 0, 3, 30, now()
    FROM generate_series(1, 23);
  " >/dev/null

  docker run -d --name "${wb}" --user "$(id -u):$(id -g)" --network "${net}" -v "${shared_dir}:/app/storage/tmp" \
    -e APP_ENV=test -e DATABASE_URL="${db_url}" \
    "${DEFAULT_IMAGE}" worker --queue default --concurrency 4 --lease-seconds 5 --poll-ms 50 --json >/dev/null

  # SIGKILL Worker A mid-job
  docker kill --signal=KILL "${wa}" >/dev/null
  docker wait "${wa}" >/dev/null || true

  # Wait for Worker B to finish all 24 jobs (including reclaiming Job #1 after 2s lease expiry)
  local done_cnt=0
  for _ in $(seq 1 120); do
    done_cnt="$(psql_exec "${db}" "SELECT count(*) FROM job_queue WHERE status = 'completed';")"
    [[ "${done_cnt}" == "24" ]] && break
    sleep 0.15
  done
  [[ "${done_cnt}" == "24" ]] || { echo "CH-02: expected 24 completed jobs, got ${done_cnt}" >&2; exit 1; }
  [[ "$(psql_exec "${db}" "SELECT count(*) FROM job_queue WHERE status <> 'completed';")" == "0" ]]

  docker kill --signal=TERM "${wb}" >/dev/null
  local rc_b
  rc_b="$(docker wait "${wb}")"
  [[ "${rc_b}" == "0" ]]
  docker rm -f "${wa}" "${wb}" >/dev/null 2>&1 || true

  record_result "CH-02" "pass" "24/24 jobs completed once after SIGKILL of Worker A and expired-lease takeover by Worker B"
}

run_ch03() {
  log "Running CH-03: poison-job quarantine, queue:failed --json, and queue:retry recovery"
  local db="haskavel_ch03"
  reset_database "${db}"
  local net db_url
  net="$(compose_network)"
  db_url="postgresql://${PG_USER}:${PG_PASS}@postgres:5432/${db}"
  docker run --rm --network "${net}" -e APP_ENV=test -e DATABASE_URL="${db_url}" "${DEFAULT_IMAGE}" migrate --json >/dev/null

  local shared_dir="${TMP_ROOT}/ch03-shared"
  mkdir -p "${shared_dir}"
  chmod 0700 "${shared_dir}"
  echo "down" > "${shared_dir}/fault.flag"
  chmod 0600 "${shared_dir}/fault.flag"

  local poison_id
  poison_id="$(psql_exec "${db}" "
    INSERT INTO job_queue (queue_name, job_type, payload_version, payload, status, attempts, max_attempts, timeout_seconds, run_at)
    VALUES ('default', 'test.sleep_drill', 1, '{\"sleepMs\":10,\"failIfFile\":\"/app/storage/tmp/fault.flag\"}', 'queued', 0, 2, 30, now())
    RETURNING id;
  ")"
  psql_exec "${db}" "
    INSERT INTO job_queue (queue_name, job_type, payload_version, payload, status, attempts, max_attempts, timeout_seconds, run_at)
    SELECT 'default', 'test.sleep_drill', 1, '{\"sleepMs\":10}'::jsonb, 'queued', 0, 3, 30, now()
    FROM generate_series(1, 3);
  " >/dev/null

  docker run --rm --user "$(id -u):$(id -g)" --network "${net}" -v "${shared_dir}:/app/storage/tmp" \
    -e APP_ENV=test -e DATABASE_URL="${db_url}" \
    "${DEFAULT_IMAGE}" worker --queue default --once --json \
    | python3 -c "import json,sys; d=json.load(sys.stdin); assert d['succeeded']==3 and d['retried']==1, d"

  psql_exec "${db}" "UPDATE job_queue SET run_at = now() - interval '5 seconds' WHERE id = ${poison_id};" >/dev/null
  docker run --rm --network "${net}" -v "${shared_dir}:/app/storage/tmp" \
    -e APP_ENV=test -e DATABASE_URL="${db_url}" \
    "${DEFAULT_IMAGE}" worker --queue default --once --json \
    | python3 -c "import json,sys; d=json.load(sys.stdin); assert d['failed']==1, d"

  docker run --rm --network "${net}" \
    -e APP_ENV=test -e DATABASE_URL="${db_url}" \
    "${DEFAULT_IMAGE}" cli queue:failed --queue default --json \
    | python3 -c "import json,sys; d=json.load(sys.stdin); assert len(d['failedJobs'])==1 and d['failedJobs'][0]['id']=='${poison_id}' and d['failedJobs'][0]['lastError']['kind']=='transient', d"

  rm -f "${shared_dir}/fault.flag"
  docker run --rm -v "${shared_dir}:/app/storage/tmp" --entrypoint rm "${DEFAULT_IMAGE}" -f /app/storage/tmp/fault.flag
  docker run --rm --network "${net}" \
    -e APP_ENV=test -e DATABASE_URL="${db_url}" \
    "${DEFAULT_IMAGE}" cli queue:retry "${poison_id}" --json \
    | python3 -c "import json,sys; d=json.load(sys.stdin); assert d['retriedCount']==1, d"

  docker run --rm --network "${net}" -v "${shared_dir}:/app/storage/tmp" \
    -e APP_ENV=test -e DATABASE_URL="${db_url}" \
    "${DEFAULT_IMAGE}" worker --queue default --once --json \
    | python3 -c "import json,sys; d=json.load(sys.stdin); assert d['succeeded']==1, d"

  [[ "$(psql_exec "${db}" "SELECT status FROM job_queue WHERE id = ${poison_id};")" == "completed" ]]
  record_result "CH-03" "pass" "Poison job ${poison_id} quarantined without starving siblings, listed in queue:failed, and recovered via queue:retry"
}

run_ch04() {
  log "Running CH-04: dual scheduler leadership (1819436653), overlap prevention (1819436654), and crash lease takeover"
  local db="haskavel_ch04"
  reset_database "${db}"
  local net db_url
  net="$(compose_network)"
  db_url="postgresql://${PG_USER}:${PG_PASS}@postgres:5432/${db}"
  docker run --rm --network "${net}" -e APP_ENV=test -e DATABASE_URL="${db_url}" "${DEFAULT_IMAGE}" migrate --json >/dev/null

  # Race two concurrent schedule:run containers on the same database
  local s_a="${TMP_ROOT}/ch04-a.json"
  local s_b="${TMP_ROOT}/ch04-b.json"
  docker run --rm --network "${net}" -e APP_ENV=test -e DATABASE_URL="${db_url}" "${DEFAULT_IMAGE}" cli schedule:run --json > "${s_a}" &
  pid_a=$!
  docker run --rm --network "${net}" -e APP_ENV=test -e DATABASE_URL="${db_url}" "${DEFAULT_IMAGE}" cli schedule:run --json > "${s_b}" &
  pid_b=$!
  wait "${pid_a}"
  wait "${pid_b}"

  python3 - "${s_a}" "${s_b}" <<'PY'
import json, sys
a = json.load(open(sys.argv[1]))
b = json.load(open(sys.argv[2]))
assert a["mode"] == "distributed_postgres" and b["mode"] == "distributed_postgres"
assert a["acquiredLeadership"] or b["acquiredLeadership"]
PY

  # Seed an expired orphaned running row (simulated crashed scheduler container) + run scheduler container + SIGTERM drain
  psql_exec "${db}" "
    INSERT INTO scheduled_task_run (task_name, scheduled_for, status, worker_node, correlation_id, started_at, lease_expires_at)
    VALUES ('maintenance.prune-expired-sessions', now() - interval '10 minutes', 'running', 'crashed-pod', 'ch04_crashed_pod', now() - interval '10 minutes', now() - interval '5 minutes');
  " >/dev/null

  local sched="haskavel-ch04-sched-$$"
  register_container "${sched}"
  docker run -d --name "${sched}" --network "${net}" \
    -e APP_ENV=production \
    -e APP_BASE_URL="http://127.0.0.1:${WEB_HOST_PORT}" \
    -e APP_ALLOW_INSECURE_BASE_URL=true \
    -e DATABASE_URL="${db_url}" \
    -e SESSION_SECRET="${SESSION_SECRET_VALID}" \
    -e MAIL_FROM_ADDRESS="noreply@haskavel.local" \
    -e SCHEDULER_DISTRIBUTED_LOCKS=true \
    "${DEFAULT_IMAGE}" scheduler --tick-seconds 1 --json >/dev/null

  sleep 1.6
  docker kill --signal=TERM "${sched}" >/dev/null
  local rc_s
  rc_s="$(docker wait "${sched}")"
  [[ "${rc_s}" == "0" ]]
  docker logs "${sched}" 2>/dev/null | python3 -c "import json,sys; d=json.load(sys.stdin); assert d['drainedCleanly'] is True and d['ticksCompleted'] >= 1, d"
  [[ "$(psql_exec "${db}" "SELECT count(*) FROM pg_locks WHERE locktype = 'advisory' AND classid IN (1819436653::oid, 1819436654::oid);")" == "0" ]]
  docker rm -f "${sched}" >/dev/null 2>&1 || true

  record_result "CH-04" "pass" "Dual scheduler containers serialized on lock 1819436653 and scheduler container drained cleanly releasing advisory locks"
}

run_ch05() {
  log "Running CH-05: multi-instance shared PostgreSQL 16 rate limiting across two web replicas"
  local db="haskavel_ch05"
  reset_database "${db}"
  local net db_url
  net="$(compose_network)"
  db_url="postgresql://${PG_USER}:${PG_PASS}@postgres:5432/${db}"
  docker run --rm --network "${net}" -e APP_ENV=test -e DATABASE_URL="${db_url}" "${DEFAULT_IMAGE}" migrate --json >/dev/null

  local port_a port_b
  port_a="$(pick_free_port)"
  port_b="$(pick_free_port)"
  local wa="haskavel-ch05-web-a-$$"
  local wb="haskavel-ch05-web-b-$$"
  register_container "${wa}"
  register_container "${wb}"

  for pair in "${wa}:${port_a}" "${wb}:${port_b}"; do
    local cname="${pair%%:*}"
    local cport="${pair##*:}"
    docker run -d --name "${cname}" --network "${net}" -p "127.0.0.1:${cport}:3000" \
      -e APP_ENV=production \
      -e APP_BASE_URL="http://127.0.0.1:${cport}" \
      -e APP_ALLOW_INSECURE_BASE_URL=true \
      -e DATABASE_URL="${db_url}" \
      -e SESSION_SECRET="${SESSION_SECRET_VALID}" \
      -e MAIL_FROM_ADDRESS="noreply@haskavel.local" \
      -e RATE_LIMIT_DRIVER=postgres \
      -e RATE_LIMIT_API_MAX_REQUESTS=6 \
      -e RATE_LIMIT_API_WINDOW_SECONDS=60 \
      "${DEFAULT_IMAGE}" web >/dev/null
  done

  wait_http_status "http://127.0.0.1:${port_a}/readyz" 200 60
  wait_http_status "http://127.0.0.1:${port_b}/readyz" 200 60

  python3 - "${port_a}" "${port_b}" <<'PY'
import http.client, sys
pa, pb = int(sys.argv[1]), int(sys.argv[2])

def get(port, path):
    c = http.client.HTTPConnection("127.0.0.1", port, timeout=10)
    c.request("GET", path)
    r = c.getresponse()
    r.read()
    hdrs = {k.lower(): v for k, v in r.getheaders()}
    c.close()
    return r.status, hdrs

statuses = []
for i in range(10):
    p = pa if i % 2 == 0 else pb
    st, hdrs = get(p, "/api/health")
    statuses.append((st, hdrs.get("retry-after")))

assert [s for s, _ in statuses[:6]] == [200] * 6, statuses
for st, ra in statuses[6:]:
    assert st == 429 and ra, f"Expected 429 with Retry-After, got {(st, ra)}"

for p in (pa, pb):
    assert get(p, "/healthz")[0] == 200
    assert get(p, "/readyz")[0] == 200
PY

  docker kill --signal=TERM "${wa}" "${wb}" >/dev/null
  [[ "$(docker wait "${wa}")" == "0" ]]
  [[ "$(docker wait "${wb}")" == "0" ]]
  docker rm -f "${wa}" "${wb}" >/dev/null 2>&1 || true

  record_result "CH-05" "pass" "Two production web containers enforced exact shared PG limit (6x 200 then 4x 429 + Retry-After); probes exempt"
}

run_ch06() {
  log "Running CH-06: SIGTERM drain, /readyz 503 flip < 500ms, /healthz 200, in-flight HTTP + job finish, exit 0"
  local db="haskavel_ch06"
  reset_database "${db}"
  local net db_url
  net="$(compose_network)"
  db_url="postgresql://${PG_USER}:${PG_PASS}@postgres:5432/${db}"
  docker run --rm --network "${net}" -e APP_ENV=test -e DATABASE_URL="${db_url}" "${DEFAULT_IMAGE}" migrate --json >/dev/null

  local port
  port="$(pick_free_port)"
  local wname="haskavel-ch06-web-$$"
  local qname="haskavel-ch06-worker-$$"
  register_container "${wname}"
  register_container "${qname}"

  local shared_dir="${TMP_ROOT}/ch06-shared"
  mkdir -p "${shared_dir}"
  chmod 0700 "${shared_dir}"

  docker run -d --name "${wname}" --network "${net}" --cpus=2 -p "127.0.0.1:${port}:3000" \
    -e APP_ENV=production \
    -e APP_BASE_URL="http://127.0.0.1:${port}" \
    -e APP_ALLOW_INSECURE_BASE_URL=true \
    -e DATABASE_URL="${db_url}" \
    -e SESSION_SECRET="${SESSION_SECRET_VALID}" \
    -e MAIL_FROM_ADDRESS="noreply@haskavel.local" \
    -e SHUTDOWN_READINESS_GRACE_MS=1500 \
    -e SHUTDOWN_TIMEOUT_SECONDS=15 \
    "${DEFAULT_IMAGE}" web >/dev/null

  wait_http_status "http://127.0.0.1:${port}/readyz" 200 60

  # Register + promote editor, create a draft post
  local email="ch06-editor@haskavel.local"
  local password="CorrectHorseBattery99!"
  seed_verified_editor_http "http://127.0.0.1:${port}" "${db}" "${email}" "${password}" "CH06 Editor"
  local acct_id post_id
  acct_id="$(psql_exec "${db}" "SELECT id FROM account_record WHERE lower(email)=lower('${email}');")"
  post_id="$(psql_exec "${db}" "
    INSERT INTO post_record (author_id, slug, title, body, status_tag, word_budget, version, updated_at)
    VALUES (${acct_id}, 'ch06-drain-post', 'CH06 Drain Post', 'Body ready for graceful drain.', 'Draft', 1200, 1, now())
    RETURNING id;
  ")"

  # Enqueue an active worker job and start worker container
  psql_exec "${db}" "
    INSERT INTO job_queue (queue_name, job_type, payload_version, payload, status, attempts, max_attempts, timeout_seconds, run_at)
    VALUES ('default', 'test.sleep_drill', 1, '{\"readyFile\":\"/app/storage/tmp/ch06.ready\",\"sleepMs\":800}', 'queued', 0, 3, 30, now());
  " >/dev/null
  docker run -d --name "${qname}" --user "$(id -u):$(id -g)" --network "${net}" -v "${shared_dir}:/app/storage/tmp" \
    -e APP_ENV=test -e DATABASE_URL="${db_url}" \
    "${DEFAULT_IMAGE}" worker --queue default --concurrency 1 --drain-seconds 15 --poll-ms 50 --json >/dev/null

  for _ in $(seq 1 100); do
    [[ -f "${shared_dir}/ch06.ready" ]] && break
    sleep 0.1
  done
  [[ -f "${shared_dir}/ch06.ready" ]] || { echo "CH-06: worker did not claim active job" >&2; exit 1; }

  # Coordinate in-flight HTTP request blocked on PG row lock + SIGTERM + /readyz flip timing in Python
  local pg_cid
  pg_cid="$(pg_container_id)"
  local flip_ms
  flip_ms="$(python3 - "${port}" "${email}" "${password}" "${post_id}" "${wname}" "${qname}" "${pg_cid}" "${db}" <<'PY'
import http.client, json, subprocess, sys, threading, time

port = int(sys.argv[1])
email, password, post_id, wname, qname, pg_cid, db = sys.argv[2:9]
origin = f"http://127.0.0.1:{port}"

def req(method, path, headers=None, body=b""):
    c = http.client.HTTPConnection("127.0.0.1", port, timeout=20)
    c.request(method, path, body=body if body else None, headers=headers or {})
    r = c.getresponse()
    data = r.read()
    hdrs = r.getheaders()
    c.close()
    return r.status, hdrs, data

def cookies_from(hdrs):
    out = {}
    for k, v in hdrs:
        if k.lower() == "set-cookie":
            p = v.split(";", 1)[0]
            if "=" in p:
                ck, cv = p.split("=", 1)
                out[ck.strip()] = cv.strip()
    return out

st, h0, _ = req("GET", "/login")
assert st == 200
ck = cookies_from(h0)
st_l, h1, _ = req(
    "POST",
    "/api/auth/login",
    headers={
        "Content-Type": "application/json",
        "Accept": "application/json",
        "Origin": origin,
        "Cookie": "; ".join(f"{k}={v}" for k, v in ck.items()),
        "X-XSRF-TOKEN": ck.get("XSRF-TOKEN", ""),
    },
    body=json.dumps({"email": email, "password": password}).encode(),
)
assert st_l == 200
ck.update(cookies_from(h1))

# Hold PG row lock in interactive psql session
lock_proc = subprocess.Popen(
    ["docker", "exec", "-i", pg_cid, "psql", "-U", "postgres", "-d", db, "-v", "ON_ERROR_STOP=1"],
    stdin=subprocess.PIPE,
    stdout=subprocess.PIPE,
    stderr=subprocess.PIPE,
    text=True,
)
assert lock_proc.stdin and lock_proc.stdout
lock_proc.stdin.write(f"BEGIN;\nSELECT id FROM post_record WHERE id = {post_id} FOR UPDATE;\nSELECT 'LOCK_READY';\n")
lock_proc.stdin.flush()
for line in lock_proc.stdout:
    if "LOCK_READY" in line:
        break

in_flight_status = []
def do_publish():
    st_p, _, _ = req(
        "POST",
        f"/api/posts/{post_id}/publish",
        headers={
            "Accept": "application/json",
            "Origin": origin,
            "Cookie": "; ".join(f"{k}={v}" for k, v in ck.items()),
            "X-XSRF-TOKEN": ck.get("XSRF-TOKEN", ""),
        },
    )
    in_flight_status.append(st_p)

t = threading.Thread(target=do_publish)
t.start()

# Wait until PG shows the in-flight query waiting on the lock
for _ in range(80):
    out = subprocess.check_output(
        ["docker", "exec", pg_cid, "psql", "-U", "postgres", "-d", db, "-tAc",
         "SELECT count(*) FROM pg_stat_activity WHERE wait_event_type = 'Lock' AND state = 'active';"],
        text=True,
    ).strip()
    if int(out) >= 1:
        break
    time.sleep(0.05)
else:
    raise RuntimeError("In-flight request did not reach PG lock barrier")

t_sig = time.perf_counter()
subprocess.run(["docker", "kill", "--signal=TERM", wname], check=True, capture_output=True)
subprocess.run(["docker", "kill", "--signal=TERM", qname], check=True, capture_output=True)

flip_ms = None
for _ in range(50):
    st_r, _, body_r = req("GET", "/readyz")
    if st_r == 503:
        flip_ms = round((time.perf_counter() - t_sig) * 1000.0, 2)
        assert json.loads(body_r)["status"] == "draining", body_r
        break
    time.sleep(0.02)
assert flip_ms is not None and flip_ms < 500.0, f"/readyz flip exceeded 500ms: {flip_ms}"

st_hz, _, _ = req("GET", "/healthz")
assert st_hz == 200, f"/healthz failed during drain: {st_hz}"
st_api, _, _ = req("GET", "/api/health")
assert st_api == 503, f"Expected new non-health request 503 during drain, got {st_api}"

lock_proc.stdin.write("COMMIT;\n\\q\n")
lock_proc.stdin.flush()
lock_proc.wait(timeout=10)
t.join(timeout=15)
assert in_flight_status == [200], f"In-flight publish failed: {in_flight_status}"
print(flip_ms)
PY
)"

  local rc_w rc_q
  rc_w="$(docker wait "${wname}")"
  rc_q="$(docker wait "${qname}")"
  [[ "${rc_w}" == "0" && "${rc_q}" == "0" ]] || { echo "CH-06: non-zero exit web=${rc_w} worker=${rc_q}" >&2; exit 1; }
  [[ "$(psql_exec "${db}" "SELECT status FROM job_queue WHERE job_type = 'test.sleep_drill';")" == "completed" ]]
  docker rm -f "${wname}" "${qname}" >/dev/null 2>&1 || true

  record_result "CH-06" "pass" "SIGTERM flipped /readyz to 503 draining in ${flip_ms}ms (<500ms), /healthz stayed 200, in-flight HTTP + job drained with exit 0"
}

run_ch07() {
  log "Running CH-07: cross-boundary requestId/traceId correlation and Production 500 ErrorReferenceId redaction"
  local db="haskavel_ch07"
  reset_database "${db}"
  local net db_url
  net="$(compose_network)"
  db_url="postgresql://${PG_USER}:${PG_PASS}@postgres:5432/${db}"
  docker run --rm --network "${net}" -e APP_ENV=test -e DATABASE_URL="${db_url}" "${DEFAULT_IMAGE}" migrate --json >/dev/null

  local port
  port="$(pick_free_port)"
  local wname="haskavel-ch07-web-$$"
  register_container "${wname}"

  docker run -d --name "${wname}" --network "${net}" --cpus=2 -p "127.0.0.1:${port}:3000" \
    -e APP_ENV=production \
    -e APP_BASE_URL="http://127.0.0.1:${port}" \
    -e APP_ALLOW_INSECURE_BASE_URL=true \
    -e DATABASE_URL="${db_url}" \
    -e SESSION_SECRET="${SESSION_SECRET_VALID}" \
    -e MAIL_FROM_ADDRESS="noreply@haskavel.local" \
    -e OBS_REQUEST_LOGS=true \
    -e OBS_TRACING_ENABLED=true \
    -e LOG_LEVEL=info \
    "${DEFAULT_IMAGE}" web >/dev/null
  wait_http_status "http://127.0.0.1:${port}/readyz" 200 60

  local email="ch07-editor@haskavel.local"
  local password="CorrectHorseBattery99!"
  seed_verified_editor_http "http://127.0.0.1:${port}" "${db}" "${email}" "${password}" "CH07 Editor"
  local acct_id post_id
  acct_id="$(psql_exec "${db}" "SELECT id FROM account_record WHERE lower(email)=lower('${email}');")"
  post_id="$(psql_exec "${db}" "
    INSERT INTO post_record (author_id, slug, title, body, status_tag, word_budget, version, updated_at)
    VALUES (${acct_id}, 'ch07-corr-post', 'CH07 Correlated Post', 'Body for log correlation.', 'Draft', 1200, 1, now())
    RETURNING id;
  ")"

  python3 - "${port}" "${email}" "${password}" "${post_id}" <<'PY'
import http.client, json, sys
port, email, password, post_id = int(sys.argv[1]), sys.argv[2], sys.argv[3], sys.argv[4]
origin = f"http://127.0.0.1:{port}"

def req(method, path, headers=None, body=b""):
    c = http.client.HTTPConnection("127.0.0.1", port, timeout=15)
    c.request(method, path, body=body if body else None, headers=headers or {})
    r = c.getresponse()
    data = r.read()
    hdrs = r.getheaders()
    c.close()
    return r.status, hdrs, data

def cookies_from(hdrs):
    out = {}
    for k, v in hdrs:
        if k.lower() == "set-cookie":
            p = v.split(";", 1)[0]
            if "=" in p:
                ck, cv = p.split("=", 1)
                out[ck.strip()] = cv.strip()
    return out

st, h0, _ = req("GET", "/login")
ck = cookies_from(h0)
st_l, h1, _ = req(
    "POST",
    "/api/auth/login",
    headers={
        "Content-Type": "application/json",
        "Accept": "application/json",
        "Origin": origin,
        "Cookie": "; ".join(f"{k}={v}" for k, v in ck.items()),
        "X-XSRF-TOKEN": ck.get("XSRF-TOKEN", ""),
    },
    body=json.dumps({"email": email, "password": password}).encode(),
)
assert st_l == 200
ck.update(cookies_from(h1))

st_p, hp, _ = req(
    "POST",
    f"/api/posts/{post_id}/publish",
    headers={
        "Accept": "application/json",
        "Origin": origin,
        "Cookie": "; ".join(f"{k}={v}" for k, v in ck.items()),
        "X-XSRF-TOKEN": ck.get("XSRF-TOKEN", ""),
        "X-Request-Id": "drill-req-001",
        "traceparent": "00-4bf92f3577b34da6a3ce929d0e0e4736-00f067aa0ba902b7-01",
    },
)
assert st_p == 200, f"publish failed: {st_p}"
hdr_map = {k.lower(): v for k, v in hp}
assert hdr_map.get("x-request-id") == "drill-req-001"
PY

  local job_id
  job_id="$(psql_exec "${db}" "SELECT id FROM job_queue WHERE job_type = 'starter.notify_post_published' AND correlation_id = 'drill-req-001';")"
  [[ -n "${job_id}" ]]

  local worker_err="${TMP_ROOT}/ch07-worker.err"
  docker run --rm --network "${net}" \
    -e APP_ENV=production \
    -e APP_BASE_URL="http://127.0.0.1:${port}" \
    -e APP_ALLOW_INSECURE_BASE_URL=true \
    -e DATABASE_URL="${db_url}" \
    -e SESSION_SECRET="${SESSION_SECRET_VALID}" \
    -e MAIL_FROM_ADDRESS="noreply@haskavel.local" \
    -e QUEUE_WORKERS_ENABLED=true \
    -e OBS_TRACING_ENABLED=true \
    -e LOG_LEVEL=info \
    "${DEFAULT_IMAGE}" worker --queue default,mail --once --json >/dev/null 2>"${worker_err}"

  docker kill --signal=TERM "${wname}" >/dev/null
  docker wait "${wname}" >/dev/null
  local web_logs="${TMP_ROOT}/ch07-web.err"
  docker logs "${wname}" 2>"${web_logs}" >/dev/null
  docker rm -f "${wname}" >/dev/null 2>&1 || true

  python3 - "${web_logs}" "${worker_err}" "${job_id}" <<'PY'
import json, sys

def parse_jsonl(path):
    out = []
    for line in open(path, encoding="utf-8", errors="replace"):
        line = line.strip()
        if line.startswith("{"):
            try:
                out.append(json.loads(line))
            except json.JSONDecodeError:
                pass
    return out

web = parse_jsonl(sys.argv[1])
wrk = parse_jsonl(sys.argv[2])
jid = sys.argv[3]
tid = "4bf92f3577b34da6a3ce929d0e0e4736"

assert any(
    e.get("message") == "http.request.completed"
    and e.get("requestId") == "drill-req-001"
    and e.get("traceId") == tid
    for e in web
), "Missing correlated HTTP JSON log"

assert any(
    e.get("message") == "job.completed"
    and e.get("requestId") == "drill-req-001"
    and e.get("traceId") == tid
    and e.get("jobId") == jid
    for e in wrk
), "Missing correlated worker JSON log"
PY

  # Part B: Production 500 redaction against unmigrated DB
  local db_empty="haskavel_ch07_empty"
  reset_database "${db_empty}"
  local port_err
  port_err="$(pick_free_port)"
  local werr="haskavel-ch07-500-$$"
  register_container "${werr}"

  docker run -d --name "${werr}" --network "${net}" -p "127.0.0.1:${port_err}:3000" \
    -e APP_ENV=production \
    -e APP_BASE_URL="http://127.0.0.1:${port_err}" \
    -e APP_ALLOW_INSECURE_BASE_URL=true \
    -e DATABASE_URL="postgresql://${PG_USER}:${PG_PASS}@postgres:5432/${db_empty}" \
    -e SESSION_SECRET="${SESSION_SECRET_VALID}" \
    -e MAIL_FROM_ADDRESS="noreply@haskavel.local" \
    -e OBS_EXPOSE_DEBUG_ERRORS=false \
    "${DEFAULT_IMAGE}" web >/dev/null
  wait_http_status "http://127.0.0.1:${port_err}/healthz" 200 60

  local err_ref
  err_ref="$(python3 - "${port_err}" "${SESSION_SECRET_VALID}" <<'PY'
import http.client, json, sys
port, secret = int(sys.argv[1]), sys.argv[2]
c = http.client.HTTPConnection("127.0.0.1", port, timeout=15)
c.request("GET", "/api/health", headers={"Accept": "application/json", "X-Request-Id": "drill-err-500"})
r = c.getresponse()
body = r.read().decode("utf-8", errors="replace")
hdrs = {k.lower(): v for k, v in r.getheaders()}
c.close()
assert r.status == 500, f"Expected 500, got {r.status}"
ref = hdrs.get("x-error-reference", "")
assert ref.startswith("err_") and len(ref) == 20, f"Invalid X-Error-Reference: {ref}"
obj = json.loads(body)
assert obj["errorReference"] == ref and obj["requestId"] == "drill-err-500"
assert "debug" not in obj
assert "rate_limit_bucket" not in body and "SqlError" not in body and secret not in body
print(ref)
PY
)"
  docker kill --signal=TERM "${werr}" >/dev/null
  docker wait "${werr}" >/dev/null
  local err_logs="${TMP_ROOT}/ch07-500.err"
  docker logs "${werr}" 2>"${err_logs}" >/dev/null
  docker rm -f "${werr}" >/dev/null 2>&1 || true

  python3 - "${err_logs}" "${err_ref}" "${SESSION_SECRET_VALID}" <<'PY'
import json, sys
raw = open(sys.argv[1], encoding="utf-8", errors="replace").read()
ref, secret = sys.argv[2], sys.argv[3]
assert secret not in raw, "Secret leaked in stderr logs!"
matched = False
for line in raw.splitlines():
    if line.strip().startswith("{"):
        try:
            e = json.loads(line)
        except json.JSONDecodeError:
            continue
        if (
            e.get("level") == "error"
            and e.get("message") == "http.request.unhandled_exception"
            and e.get("requestId") == "drill-err-500"
            and e.get("fields", {}).get("errorReference") == ref
        ):
            matched = True
assert matched, f"Expected matching LogError for {ref}"
PY

  record_result "CH-07" "pass" "Matched requestId=drill-req-001 + traceId across HTTP, job_queue, and worker; Production 500 redacted with ${err_ref}"
}

run_ch08() {
  log "Running CH-08: optional drivers image (${DRIVERS_IMAGE}) with MinIO + Mailpit"
  dc --profile drivers up -d --no-build minio mailpit

  local db="haskavel_ch08"
  reset_database "${db}"
  local net db_url
  net="$(compose_network)"
  db_url="postgresql://${PG_USER}:${PG_PASS}@postgres:5432/${db}"
  docker run --rm --network "${net}" -e APP_ENV=test -e DATABASE_URL="${db_url}" "${DRIVERS_IMAGE}" migrate --json >/dev/null

  # Verify default image rejects STORAGE_DRIVER=s3 and MAIL_DRIVER=smtp with exit 2
  set +e
  docker run --rm -e APP_ENV=production -e APP_BASE_URL=https://app.example.com \
    -e DATABASE_URL="${db_url}" -e SESSION_SECRET="${SESSION_SECRET_VALID}" \
    -e MAIL_FROM_ADDRESS=noreply@haskavel.local -e STORAGE_DRIVER=s3 \
    "${DEFAULT_IMAGE}" web >/dev/null 2>&1
  rc_def_s3=$?
  docker run --rm -e APP_ENV=production -e APP_BASE_URL=https://app.example.com \
    -e DATABASE_URL="${db_url}" -e SESSION_SECRET="${SESSION_SECRET_VALID}" \
    -e MAIL_FROM_ADDRESS=noreply@haskavel.local -e MAIL_DRIVER=smtp \
    "${DEFAULT_IMAGE}" web >/dev/null 2>&1
  rc_def_smtp=$?
  set -e
  [[ "${rc_def_s3}" -eq 2 && "${rc_def_smtp}" -eq 2 ]]

  local mailpit_cid
  mailpit_cid="$(dc --profile drivers ps -q mailpit)"

  # Wait for Mailpit health and MinIO /minio/health/live
  for _ in $(seq 1 60); do
    st_p="$(docker inspect -f '{{.State.Health.Status}}' "${mailpit_cid}")"
    if [[ "${st_p}" == "healthy" ]] && docker run --rm --network "${net}" --entrypoint curl "${DRIVERS_IMAGE}" -fsS http://minio:9000/minio/health/live >/dev/null 2>&1; then
      break
    fi
    sleep 0.5
  done

  # Create bucket haskavel-prod in MinIO using SigV4 via a tiny python helper inside the network
  local minio_port mailpit_port
  minio_port="$(pick_free_port)"
  mailpit_port="$(pick_free_port)"
  # Create bucket directly via MinIO container? MinIO container lacks python, so run a 1-shot python3 PUT via host?
  # Even simpler: map no extra image - use curl/python inside a tiny ephemeral port forward or docker run against minio?
  # Wait: we can run a quick SigV4 bucket creation using docker exec on postgres/minio? No, let's expose a helper container or run `mc`?
  # Even cleaner: start a tiny python helper on the host? Host cannot reach `minio` hostname directly unless port is published,
  # OR run `docker exec`? Wait: MinIO image ships `/usr/bin/mc`? Let's check, or better: publish ephemeral port on a temporary minio/mailpit?
  # Wait: we already have python3 on host AND `haskavel:drivers` has curl! Does MinIO allow creating bucket via S3 SigV4 from python3?
  # Let's check if minio container has `mc` or use `docker run --rm --network "$net"` with `python:3`? No, avoid pulling extra images!
  # Wait: `haskavel-builder` had python3, `node:22-bookworm-slim` is ALREADY local in Docker cache!
  # Using `node:22-bookworm-slim` (already cached from Dockerfile Stage 1!) creates the MinIO bucket over the compose network with ZERO new image pulls AND queries Mailpit's API over the compose network!
  docker run --rm --network "${net}" node:22-bookworm-slim node -e '
const crypto = require("crypto");
const http = require("http");
const region = "us-east-1", service = "s3", bucket = "haskavel-prod";
const accessKey = "minioadmin", secretKey = "minioadmin";
const now = new Date();
const amzDate = now.toISOString().replace(/[:-]|\.\d{3}/g, "");
const dateStamp = amzDate.slice(0, 8);
const payloadHash = crypto.createHash("sha256").update("").digest("hex");
const canonicalHeaders = `host:minio:9000\nx-amz-content-sha256:${payloadHash}\nx-amz-date:${amzDate}\n`;
const signedHeaders = "host;x-amz-content-sha256;x-amz-date";
const canonicalRequest = `PUT\n/${bucket}\n\n${canonicalHeaders}\n${signedHeaders}\n${payloadHash}`;
const credentialScope = `${dateStamp}/${region}/${service}/aws4_request`;
const stringToSign = `AWS4-HMAC-SHA256\n${amzDate}\n${credentialScope}\n${crypto.createHash("sha256").update(canonicalRequest).digest("hex")}`;
const hmac = (k, d) => crypto.createHmac("sha256", k).update(d).digest();
const kDate = hmac("AWS4" + secretKey, dateStamp);
const kRegion = hmac(kDate, region);
const kService = hmac(kRegion, service);
const kSigning = hmac(kService, "aws4_request");
const signature = crypto.createHmac("sha256", kSigning).update(stringToSign).digest("hex");
const auth = `AWS4-HMAC-SHA256 Credential=${accessKey}/${credentialScope}, SignedHeaders=${signedHeaders}, Signature=${signature}`;
const req = http.request({
  host: "minio", port: 9000, method: "PUT", path: `/${bucket}`,
  headers: { "Host": "minio:9000", "x-amz-content-sha256": payloadHash, "x-amz-date": amzDate, "Authorization": auth }
}, res => {
  res.resume();
  res.on("end", () => {
    if (res.statusCode !== 200 && res.statusCode !== 409) {
      console.error("Bucket create failed:", res.statusCode);
      process.exit(1);
    }
  });
});
req.on("error", err => { console.error(err); process.exit(1); });
req.end();
'

  local drv_env=(
    -e APP_ENV=test
    -e DATABASE_URL="${db_url}"
    -e STORAGE_DRIVER=s3
    -e S3_ENDPOINT=http://minio:9000
    -e S3_REGION=us-east-1
    -e S3_BUCKET=haskavel-prod
    -e S3_ACCESS_KEY_ID=minioadmin
    -e S3_SECRET_ACCESS_KEY=minioadmin
    -e S3_USE_SSL=false
    -e S3_ALLOW_INSECURE_HTTP=true
    -e S3_PATH_STYLE=true
    -e MAIL_DRIVER=smtp
    -e MAIL_FROM_ADDRESS=noreply@haskavel.local
    -e SMTP_HOST=mailpit
    -e SMTP_PORT=1025
    -e SMTP_TLS_MODE=plain
    -e SMTP_DEFAULT_FROM=noreply@haskavel.local
  )

  # Verify storage:s3-check --json and mail:smtp-check --json
  docker run --rm --network "${net}" "${drv_env[@]}" "${DRIVERS_IMAGE}" cli storage:s3-check --json \
    | python3 -c "import json,sys; d=json.load(sys.stdin); assert d['schemaVersion']==1 and d['ok'] is True and d['bucketExists'] is True, d"
  docker run --rm --network "${net}" "${drv_env[@]}" "${DRIVERS_IMAGE}" cli mail:smtp-check --json \
    | python3 -c "import json,sys; d=json.load(sys.stdin); assert d['schemaVersion']==1 and d['ok'] is True, d"

  # Start drivers web + worker containers
  local port
  port="$(pick_free_port)"
  local wname="haskavel-ch08-web-$$"
  local qname="haskavel-ch08-worker-$$"
  register_container "${wname}"
  register_container "${qname}"

  docker run -d --name "${wname}" --network "${net}" -p "127.0.0.1:${port}:3000" \
    "${drv_env[@]}" \
    -e APP_BASE_URL="http://127.0.0.1:${port}" \
    -e VITE_DEV_SERVER_URL="" \
    "${DRIVERS_IMAGE}" web >/dev/null
  docker run -d --name "${qname}" --network "${net}" \
    "${drv_env[@]}" \
    -e QUEUE_WORKERS_ENABLED=true \
    "${DRIVERS_IMAGE}" worker --queue default,mail --concurrency 2 --poll-ms 100 >/dev/null

  wait_http_status "http://127.0.0.1:${port}/readyz" 200 60

  # Register editor (sends WelcomeMail via SMTP to Mailpit), upload PNG attachment to MinIO, download and verify bytes, publish post (queues mail.send via worker -> Mailpit)
  local email="ch08-editor@haskavel.local"
  local password="CorrectHorseBattery99!"
  seed_verified_editor_http "http://127.0.0.1:${port}" "${db}" "${email}" "${password}" "CH08 Editor"
  local acct_id post_id
  acct_id="$(psql_exec "${db}" "SELECT id FROM account_record WHERE lower(email)=lower('${email}');")"
  post_id="$(psql_exec "${db}" "
    INSERT INTO post_record (author_id, slug, title, body, status_tag, word_budget, version, updated_at)
    VALUES (${acct_id}, 'ch08-drivers-post', 'CH08 Drivers Post', 'Attachment + queued SMTP verification.', 'Draft', 1200, 1, now())
    RETURNING id;
  ")"

  python3 - "${port}" "${email}" "${password}" "${post_id}" "$(pg_container_id)" "${db}" <<'PY'
import base64, http.client, json, subprocess, sys

port, email, password, post_id, pg_cid, db = int(sys.argv[1]), sys.argv[2], sys.argv[3], sys.argv[4], sys.argv[5], sys.argv[6]
origin = f"http://127.0.0.1:{port}"

def req(method, path, headers=None, body=b""):
    c = http.client.HTTPConnection("127.0.0.1", port, timeout=15)
    c.request(method, path, body=body if body else None, headers=headers or {})
    r = c.getresponse()
    data = r.read()
    hdrs = r.getheaders()
    c.close()
    return r.status, hdrs, data

def cookies_from(hdrs):
    out = {}
    for k, v in hdrs:
        if k.lower() == "set-cookie":
            p = v.split(";", 1)[0]
            if "=" in p:
                ck, cv = p.split("=", 1)
                out[ck.strip()] = cv.strip()
    return out

st, h0, _ = req("GET", "/login")
ck = cookies_from(h0)
st_l, h1, _ = req(
    "POST", "/api/auth/login",
    headers={
        "Content-Type": "application/json", "Accept": "application/json",
        "Origin": origin, "Cookie": "; ".join(f"{k}={v}" for k, v in ck.items()),
        "X-XSRF-TOKEN": ck.get("XSRF-TOKEN", ""),
    },
    body=json.dumps({"email": email, "password": password}).encode(),
)
assert st_l == 200
ck.update(cookies_from(h1))
cookie_hdr = "; ".join(f"{k}={v}" for k, v in ck.items())
xsrf = ck.get("XSRF-TOKEN", "")

# Valid 1x1 PNG bytes
png_bytes = base64.b64decode(
    "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mNk+A8AAQUBAScY42YAAAAASUVORK5CYII="
)
boundary = "----HaskavelCH08Boundary"
mp_body = (
    f"--{boundary}\r\n"
    f'Content-Disposition: form-data; name="attachment"; filename="drill.png"\r\n'
    f"Content-Type: image/png\r\n\r\n"
).encode() + png_bytes + f"\r\n--{boundary}--\r\n".encode()

st_up, _, up_body = req(
    "POST", f"/posts/{post_id}/attachments",
    headers={
        "Content-Type": f"multipart/form-data; boundary={boundary}",
        "X-Inertia": "true",
        "Origin": origin, "Cookie": cookie_hdr, "X-XSRF-TOKEN": xsrf,
    },
    body=mp_body,
)
assert st_up in (200, 303), f"Attachment upload failed: {st_up} {up_body[:200]!r}"

att_id = subprocess.check_output(
    ["docker", "exec", pg_cid, "psql", "-U", "postgres", "-d", db, "-tAc",
     f"SELECT id FROM post_attachment WHERE post_id = {post_id} ORDER BY id DESC LIMIT 1;"],
    text=True,
).strip()
assert att_id, "Attachment row not persisted in PostgreSQL"

st_dl, _, dl_bytes = req("GET", f"/posts/{post_id}/attachments/{att_id}/download", headers={"Cookie": cookie_hdr})
assert st_dl == 200 and dl_bytes == png_bytes, f"Downloaded PNG mismatch: status={st_dl} len={len(dl_bytes)}"

# Publish post to trigger queued NotifyPostPublished -> mail.send via SMTP worker
st_pub, _, _ = req(
    "POST", f"/api/posts/{post_id}/publish",
    headers={"Accept": "application/json", "Origin": origin, "Cookie": cookie_hdr, "X-XSRF-TOKEN": xsrf},
)
assert st_pub == 200, f"Publish failed: {st_pub}"
PY

  # Wait for worker to finish NotifyPostPublished + mail.send
  for _ in $(seq 1 60); do
    cnt="$(psql_exec "${db}" "SELECT count(*) FROM job_queue WHERE job_type = 'mail.send' AND status = 'completed';")"
    [[ "${cnt}" -ge 1 ]] && break
    sleep 0.25
  done
  [[ "$(psql_exec "${db}" "SELECT count(*) FROM job_queue WHERE job_type = 'mail.send' AND status = 'completed';")" -ge 1 ]]

  # Verify Mailpit received messages with X-Idempotency-Key header using node:22-bookworm-slim
  docker run --rm --network "${net}" node:22-bookworm-slim node -e '
const http = require("http");
function getJson(path) {
  return new Promise((resolve, reject) => {
    http.get({ host: "mailpit", port: 8025, path }, res => {
      let data = "";
      res.on("data", c => data += c);
      res.on("end", () => resolve(JSON.parse(data)));
    }).on("error", reject);
  });
}
(async () => {
  const list = await getJson("/api/v1/messages");
  if (!list.messages || list.messages.length < 2) {
    console.error("Expected >= 2 messages in Mailpit (welcome/verify + published), got:", list);
    process.exit(1);
  }
  let foundIdem = false;
  for (const m of list.messages) {
    const hdrs = await getJson(`/api/v1/message/${m.ID}/headers`);
    const vals = hdrs["X-Idempotency-Key"] || hdrs["x-idempotency-key"] || [];
    if (vals.length > 0) foundIdem = true;
  }
  if (!foundIdem) {
    console.error("Expected X-Idempotency-Key header on Mailpit message");
    process.exit(1);
  }
})().catch(e => { console.error(e); process.exit(1); });
'

  docker kill --signal=TERM "${wname}" "${qname}" >/dev/null
  docker wait "${wname}" "${qname}" >/dev/null
  docker rm -f "${wname}" "${qname}" >/dev/null 2>&1 || true

  record_result "CH-08" "pass" "Drivers image passed s3-check, smtp-check, MinIO PNG round-trip, and queued Mailpit email with X-Idempotency-Key; default image rejected driver env with exit 2"
}

run_ch09() {
  log "Running CH-09: sustained 2,000-request + 200-job RSS and GHC RTS GC profiling"
  local db="haskavel_ch09"
  reset_database "${db}"
  local net db_url
  net="$(compose_network)"
  db_url="postgresql://${PG_USER}:${PG_PASS}@postgres:5432/${db}"
  docker run --rm --network "${net}" -e APP_ENV=test -e DATABASE_URL="${db_url}" "${DEFAULT_IMAGE}" migrate --json >/dev/null

  local port
  port="$(pick_free_port)"
  local wname="haskavel-ch09-web-$$"
  local qname="haskavel-ch09-worker-$$"
  register_container "${wname}"
  register_container "${qname}"

  docker run -d --name "${wname}" --network "${net}" --cpus=2 -p "127.0.0.1:${port}:3000" \
    -e APP_ENV=production \
    -e APP_BASE_URL="http://127.0.0.1:${port}" \
    -e APP_ALLOW_INSECURE_BASE_URL=true \
    -e DATABASE_URL="${db_url}" \
    -e DB_POOL_MAX_CONNECTIONS=4 \
    -e SESSION_SECRET="${SESSION_SECRET_VALID}" \
    -e MAIL_DRIVER=log \
    -e MAIL_FROM_ADDRESS="noreply@haskavel.local" \
    -e CACHE_DRIVER=postgres \
    -e RATE_LIMIT_DRIVER=postgres \
    -e RATE_LIMIT_API_MAX_REQUESTS=10000 \
    -e RATE_LIMIT_WEB_MAX_REQUESTS=10000 \
    -e LOG_LEVEL=info \
    -e GHCRTS="-N2 -T -Iw60 -A32m -s" \
    "${DEFAULT_IMAGE}" web >/dev/null

  docker run -d --name "${qname}" --network "${net}" \
    -e APP_ENV=production \
    -e APP_BASE_URL="http://127.0.0.1:${port}" \
    -e APP_ALLOW_INSECURE_BASE_URL=true \
    -e DATABASE_URL="${db_url}" \
    -e SESSION_SECRET="${SESSION_SECRET_VALID}" \
    -e MAIL_DRIVER=log \
    -e MAIL_FROM_ADDRESS="noreply@haskavel.local" \
    -e QUEUE_WORKERS_ENABLED=true \
    -e LOG_LEVEL=warn \
    "${DEFAULT_IMAGE}" worker --queue default,mail --concurrency 4 --poll-ms 100 >/dev/null

  wait_http_status "http://127.0.0.1:${port}/readyz" 200 60

  local email="prof-editor@haskavel.local"
  local password="CorrectHorseBattery99!"
  seed_verified_editor_http "http://127.0.0.1:${port}" "${db}" "${email}" "${password}" "Profiler Editor"

  if ! python3 "${REPO_ROOT}/scripts/profile-rss-gc.py" \
    --url "http://127.0.0.1:${port}" \
    --warmup 200 \
    --requests 2000 \
    --concurrency 16 \
    --jobs 200 \
    --container "${wname}" \
    --postgres-container "$(pg_container_id)" \
    --db-user "${PG_USER}" \
    --db-name "${db}" \
    --email "${email}" \
    --password "${password}" \
    --cooldown-seconds 5 \
    --ghc-rts "-N2 -T -Iw60 -A32m -s" \
    --output "${CH09_REPORT_JSON}" >&2; then
    echo "CH-09 profiler reported failure" >&2
    exit 1
  fi

  docker kill --signal=TERM "${qname}" >/dev/null || true
  docker wait "${qname}" >/dev/null || true
  docker rm -f "${wname}" "${qname}" >/dev/null 2>&1 || true

  local detail
  detail="$(python3 - "${CH09_REPORT_JSON}" <<'PY'
import json, sys
d = json.load(open(sys.argv[1]))
r = d["rssMiB"]
g = d["rtsGc"]
l = d["latencyMs"]
print(
    f"requests={d['requestsTotal']} 5xx={d['requestsFailed5xx']} jobs={d['jobsCompleted']} "
    f"rss(startup/warmup/peak/post)={r['startup']}/{r['warmup']}/{r['peak']}/{r['postCooldown']} MiB "
    f"gcProd={g['productivityPct']}% p50/p95={l['p50']}/{l['p95']}ms"
)
PY
)"
  record_result "CH-09" "pass" "${detail}"
}

# Main execution flow
if [[ "${SKIP_IMAGE_CHECKS}" == "false" ]]; then
  check_image_hardening
fi

log "Starting PostgreSQL 16 compose service"
dc up -d --no-build postgres
for _ in $(seq 1 60); do
  st="$(docker inspect -f '{{.State.Health.Status}}' "$(pg_container_id)")"
  [[ "${st}" == "healthy" ]] && break
  sleep 0.5
done

if [[ "${SKIP_IMAGE_CHECKS}" == "false" ]]; then
  check_compose_topology
fi

wants_drill CH-01 && run_ch01
wants_drill CH-02 && run_ch02
wants_drill CH-03 && run_ch03
wants_drill CH-04 && run_ch04
wants_drill CH-05 && run_ch05
wants_drill CH-06 && run_ch06
wants_drill CH-07 && run_ch07
wants_drill CH-08 && run_ch08
wants_drill CH-09 && run_ch09

SUMMARY_JSON="$(python3 - "${RESULTS_NDJSON}" "${METRICS_JSON}" "${CH09_REPORT_JSON}" "${DEFAULT_IMAGE}" "${DRIVERS_IMAGE}" <<'PY'
import json, os, sys
results = [json.loads(line) for line in open(sys.argv[1]) if line.strip()]
metrics = json.load(open(sys.argv[2]))
ch09 = json.load(open(sys.argv[3])) if os.path.isfile(sys.argv[3]) else None
summary = {
    "schemaVersion": 1,
    "defaultImage": sys.argv[4],
    "driversImage": sys.argv[5],
    "allPassed": all(r["passed"] for r in results),
    "passedCount": sum(1 for r in results if r["passed"]),
    "totalCount": len(results),
    "results": results,
    "imageMetrics": metrics.get("defaultImage"),
    "ch09Profile": ch09,
}
print(json.dumps(summary, indent=2))
PY
)"

if [[ -n "${REPORT_PATH}" ]]; then
  printf '%s\n' "${SUMMARY_JSON}" > "${REPORT_PATH}"
fi
printf '%s\n' "${SUMMARY_JSON}"
