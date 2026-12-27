#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "$0")/.."
cli=${HASKAVEL_STARTER_CLI:-$(cabal list-bin -v0 exe:starter-cli)}
cli=$(realpath "$cli")
test -x "$cli"
cd starter

work=$(mktemp -d)
source_db=
target_db=
rejected_db=
source_volume=
target_volume=

cleanup() {
  local result=$?
  trap - EXIT
  for container in "$rejected_db" "$target_db" "$source_db"; do
    if [[ -n "$container" ]]; then
      if (( result != 0 )); then docker logs "$container" >&2 || true; fi
      docker rm -fv "$container" >/dev/null || result=1
    fi
  done
  for volume in "$target_volume" "$source_volume"; do
    if [[ -n "$volume" ]]; then
      docker volume rm "$volume" >/dev/null || result=1
    fi
  done
  rm -rf "$work"
  exit "$result"
}
trap cleanup EXIT
trap 'exit 130' INT
trap 'exit 143' TERM

create_database() {
  local image=$1 volume=$2 mount=$3
  shift 3
  docker create "$@" --mount "type=volume,src=$volume,dst=$mount" \
    -e POSTGRES_PASSWORD=haskavel-rehearsal -e POSTGRES_DB=haskavel_rehearsal "$image"
}

wait_for_database() {
  local container=$1
  for (( attempt=0; attempt<60; attempt++ )); do
    if docker exec "$container" pg_isready -h 127.0.0.1 -U postgres -d haskavel_rehearsal >/dev/null 2>&1; then
      return
    fi
    [[ $(docker inspect -f '{{.State.Running}}' "$container") == true ]] || return 1
    sleep 1
  done
  return 1
}

haskavel_db() {
  local container=$1 address
  shift
  address=$(docker port "$container" 5432/tcp)
  DATABASE_URL="postgresql://postgres:haskavel-rehearsal@$address/haskavel_rehearsal" "$cli" "$@"
}

sql() {
  local container=$1
  shift
  docker exec -i "$container" psql -X -v ON_ERROR_STOP=1 -U postgres -d haskavel_rehearsal "$@"
}

restore() {
  docker exec -i "$target_db" pg_restore -U postgres -d haskavel_rehearsal --single-transaction --exit-on-error
}

source_volume=$(docker volume create --label haskavel=upgrade-rehearsal)
target_volume=$(docker volume create --label haskavel=upgrade-rehearsal)
source_db=$(create_database postgres:16-bookworm "$source_volume" /var/lib/postgresql/data --publish 127.0.0.1::5432)
target_db=$(create_database postgres:19 "$target_volume" /var/lib/postgresql --publish 127.0.0.1::5432)
docker start "$source_db" >/dev/null
wait_for_database "$source_db"
haskavel_db "$source_db" migrate --json
sql "$source_db" <<'SQL'
WITH account AS (
  INSERT INTO account_record (email, display_name) VALUES ('upgrade@example.test', 'Upgrade fixture') RETURNING id
)
INSERT INTO auth_session (session_hash, account_id, csrf_token, flash_json, expires_at)
SELECT 'upgrade-session', id, 'fixture', '{"stage":"before"}', now() + interval '1 day' FROM account;
INSERT INTO job_queue (job_type, payload, idempotency_key, status, attempts, locked_at, locked_by, lease_expires_at)
VALUES ('rehearsal.fixture', '{}', 'upgrade-lease', 'locked', 1, now(), 'old-worker', now() - interval '1 minute');
SQL
fixture="SELECT email || ':' || (flash_json->>'stage') FROM account_record JOIN auth_session ON account_id = id WHERE session_hash = 'upgrade-session';"
lease="SELECT status || ':' || locked_by || ':' || (lease_expires_at < now())::text FROM job_queue WHERE idempotency_key = 'upgrade-lease';"
test "$(sql "$source_db" -Atc "$fixture")" = upgrade@example.test:before
test "$(sql "$source_db" -Atc "$lease")" = locked:old-worker:true
docker exec "$source_db" pg_dump -U postgres -d haskavel_rehearsal --format=custom > "$work/haskavel.dump"
test -s "$work/haskavel.dump"
docker stop "$source_db" >/dev/null

# The new parent mount must reject the old PostgreSQL 16 volume.
rejected_db=$(create_database postgres:19 "$source_volume" /var/lib/postgresql)
docker start "$rejected_db" >/dev/null
test "$(timeout 30 docker wait "$rejected_db")" = 1
docker logs "$rejected_db" > "$work/wrong-volume.log" 2>&1
grep -F 'PostgreSQL data in:' "$work/wrong-volume.log"
grep -E '^[[:space:]]+/var/lib/postgresql$' "$work/wrong-volume.log"

docker start "$target_db" >/dev/null
wait_for_database "$target_db"
test "$(sql "$target_db" -Atc 'SHOW data_directory')" = /var/lib/postgresql/19/docker

head -c 128 "$work/haskavel.dump" > "$work/truncated.dump"
if restore < "$work/truncated.dump"; then
  echo 'pg_restore accepted a truncated archive' >&2
  exit 1
fi
test "$(sql "$target_db" -Atc "SELECT to_regclass('public.account_record') IS NULL")" = t

# A conflict after earlier DDL must roll back the restore.
sql "$target_db" -qc 'CREATE TABLE post_record (sentinel text);'
if restore < "$work/haskavel.dump" > "$work/conflict.log" 2>&1; then
  echo 'pg_restore accepted a target with a conflicting post_record table' >&2
  exit 1
fi
grep -F 'relation "post_record" already exists' "$work/conflict.log"
test "$(sql "$target_db" -Atc "SELECT to_regclass('public.account_record') IS NULL AND to_regclass('public.job_queue') IS NULL")" = t
sql "$target_db" -qc 'DROP TABLE post_record;'

restore < "$work/haskavel.dump"
haskavel_db "$target_db" migrate --json | python3 -c 'import json,sys; assert json.load(sys.stdin)["appliedCount"] == 0'
haskavel_db "$target_db" migrate:check-drift --json | python3 -c 'import json,sys; assert json.load(sys.stdin)["findings"] == []'
test "$(sql "$target_db" -Atc "$fixture")" = upgrade@example.test:before
test "$(sql "$target_db" -Atc "$lease")" = locked:old-worker:true
sql "$target_db" -qc "UPDATE auth_session SET flash_json = '{\"stage\":\"after\"}' WHERE session_hash = 'upgrade-session';"

docker rm -fv "$target_db" >/dev/null
target_db=
target_db=$(create_database postgres:19 "$target_volume" /var/lib/postgresql)
docker start "$target_db" >/dev/null
wait_for_database "$target_db"
test "$(sql "$target_db" -Atc "$fixture")" = upgrade@example.test:after
test "$(sql "$target_db" -Atc "$lease")" = locked:old-worker:true

docker start "$source_db" >/dev/null
wait_for_database "$source_db"
test "$(sql "$source_db" -Atc "$fixture")" = upgrade@example.test:before
test "$(sql "$source_db" -Atc "$lease")" = locked:old-worker:true
echo 'PostgreSQL 16 to 19 backup, restore, and rollback rehearsal passed.'
