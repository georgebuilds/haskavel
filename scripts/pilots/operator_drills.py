#!/usr/bin/env python3
"""Automated operator failure-diagnosis drills (OD-01 through OD-05) against live PostgreSQL 16.

Faults are injected by the test harness; every diagnostic inspection and recovery
step executes strictly through shipped CLI commands, /healthz + /readyz probes,
and 7-field JSON logs on stderr.
"""

from __future__ import annotations

import argparse
import json
import os
import re
import secrets
import signal
import socket
import subprocess
import sys
import tempfile
import threading
import time
import urllib.error
import urllib.request
from pathlib import Path
from typing import Any
from urllib.parse import urlparse, urlunparse

from common import (
    REPO_ROOT,
    build_env,
    create_temp_pg_database,
    default_pg_admin_url,
    drop_temp_pg_database,
    parse_json_stdout,
    pg_exec_sql,
    pick_free_port,
    run_cmd,
    write_json,
)


ALL_DRILLS = ("OD-01", "OD-02", "OD-03", "OD-04", "OD-05")
ERROR_REF_RE = re.compile(r"^err_[0-9a-f]{16}$")


def resolve_starter_binaries(repo_root: Path) -> tuple[Path, Path]:
    app_res = run_cmd(["cabal", "list-bin", "-v0", "exe:application"], cwd=repo_root, check=False)
    cli_res = run_cmd(["cabal", "list-bin", "-v0", "exe:starter-cli"], cwd=repo_root, check=False)
    app_path = Path(app_res.stdout.strip().splitlines()[-1]) if app_res.returncode == 0 and app_res.stdout.strip() else None
    cli_path = Path(cli_res.stdout.strip().splitlines()[-1]) if cli_res.returncode == 0 and cli_res.stdout.strip() else None
    if not (app_path and app_path.is_file() and cli_path and cli_path.is_file()):
        run_cmd(["cabal", "build", "exe:application", "exe:starter-cli"], cwd=repo_root, check=True)
        app_path = Path(run_cmd(["cabal", "list-bin", "-v0", "exe:application"], cwd=repo_root).stdout.strip().splitlines()[-1])
        cli_path = Path(run_cmd(["cabal", "list-bin", "-v0", "exe:starter-cli"], cwd=repo_root).stdout.strip().splitlines()[-1])
    return app_path, cli_path


def http_request(
    url: str,
    *,
    method: str = "GET",
    headers: dict[str, str] | None = None,
    timeout: float = 3.0,
) -> tuple[int, dict[str, str], str]:
    req = urllib.request.Request(url, method=method, headers=headers or {})
    try:
        with urllib.request.urlopen(req, timeout=timeout) as resp:
            hdrs = {k.lower(): v for k, v in resp.headers.items()}
            return resp.status, hdrs, resp.read().decode("utf-8", errors="replace")
    except urllib.error.HTTPError as err:
        hdrs = {k.lower(): v for k, v in err.headers.items()}
        body = err.read().decode("utf-8", errors="replace")
        return err.code, hdrs, body


def parse_json_logs(raw_stderr: str) -> list[dict[str, Any]]:
    entries: list[dict[str, Any]] = []
    for line in raw_stderr.splitlines():
        s = line.strip()
        if not s.startswith("{"):
            continue
        try:
            obj = json.loads(s)
        except json.JSONDecodeError:
            continue
        if isinstance(obj, dict):
            entries.append(obj)
    return entries


def wait_until_ready(port: int, proc: subprocess.Popen[str], stderr_path: Path, timeout_s: float = 15.0) -> None:
    deadline = time.monotonic() + timeout_s
    while time.monotonic() < deadline:
        if proc.poll() is not None:
            logs = stderr_path.read_text(encoding="utf-8", errors="replace") if stderr_path.is_file() else ""
            raise RuntimeError(f"Server exited early (code={proc.returncode}):\n{logs[-3000:]}")
        try:
            code, _, body = http_request(f"http://127.0.0.1:{port}/readyz", timeout=0.6)
            if code == 200 and json.loads(body).get("status") == "ready":
                return
        except Exception:
            pass
        time.sleep(0.15)
    logs = stderr_path.read_text(encoding="utf-8", errors="replace") if stderr_path.is_file() else ""
    raise RuntimeError(f"Server did not become ready on port {port}:\n{logs[-3000:]}")


def base_starter_env(
    repo_root: Path,
    pg_url: str,
    *,
    port: int,
    app_env: str = "production",
    session_secret: str | None = None,
    extra: dict[str, str] | None = None,
) -> dict[str, str]:
    manifest = repo_root / "starter" / "public" / "build" / "manifest.json"
    if not manifest.is_file():
        raise RuntimeError(f"Missing starter Vite manifest ({manifest}); run npm --prefix starter run build first.")
    env = {
        "APP_ENV": app_env,
        "APP_BASE_URL": f"http://127.0.0.1:{port}",
        "APP_ALLOW_INSECURE_BASE_URL": "true",
        "HTTP_HOST": "127.0.0.1",
        "PORT": str(port),
        "DB_CONNECTION": "postgres",
        "DATABASE_URL": pg_url,
        "SESSION_SECRET": session_secret or secrets.token_hex(32),
        "MAIL_DRIVER": "log",
        "MAIL_FROM_ADDRESS": "ops@haskavel.example",
        "CACHE_DRIVER": "postgres",
        "RATE_LIMIT_DRIVER": "postgres",
        "OBS_TRACING_ENABLED": "true",
        "VITE_DEV_SERVER_URL": "",
        "VITE_MANIFEST_PATH": str(manifest),
        "VITE_BUILD_DIR": str(manifest.parent),
        "SHUTDOWN_READINESS_GRACE_MS": "1500",
    }
    if extra:
        env.update(extra)
    return env


class ToggleableTcpProxy:
    """In-process TCP proxy used to inject and recover a clean DB outage in OD-04."""

    def __init__(self, target_host: str, target_port: int) -> None:
        self.target_host = target_host
        self.target_port = target_port
        self.listen_port = pick_free_port(19100, 28900)
        self._lock = threading.Lock()
        self._open = False
        self._stop = False
        self._server_sock: socket.socket | None = None
        self._active_sockets: list[socket.socket] = []
        self._accept_thread: threading.Thread | None = None

    def start(self) -> None:
        self._stop = False
        srv = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
        srv.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
        srv.bind(("127.0.0.1", self.listen_port))
        srv.listen(64)
        srv.settimeout(0.1)
        self._server_sock = srv
        self._open = True
        t = threading.Thread(target=self._accept_loop, args=(srv,), daemon=True)
        self._accept_thread = t
        t.start()

    def reopen(self) -> None:
        with self._lock:
            self._open = True

    def cut(self) -> None:
        with self._lock:
            self._open = False
            for s in list(self._active_sockets):
                try:
                    s.shutdown(socket.SHUT_RDWR)
                except OSError:
                    pass
                try:
                    s.close()
                except OSError:
                    pass
            self._active_sockets.clear()

    def stop(self) -> None:
        self._stop = True
        self.cut()
        with self._lock:
            if self._server_sock is not None:
                try:
                    self._server_sock.close()
                except OSError:
                    pass
                self._server_sock = None

    def _accept_loop(self, srv: socket.socket) -> None:
        while not self._stop:
            try:
                client, _ = srv.accept()
            except socket.timeout:
                continue
            except OSError:
                return
            with self._lock:
                is_open = self._open
            if not is_open:
                try:
                    client.close()
                except OSError:
                    pass
                continue
            try:
                upstream = socket.create_connection((self.target_host, self.target_port), timeout=2.0)
            except OSError:
                client.close()
                continue
            with self._lock:
                if not self._open:
                    client.close()
                    upstream.close()
                    continue
                self._active_sockets.extend([client, upstream])
            threading.Thread(target=self._pipe, args=(client, upstream), daemon=True).start()
            threading.Thread(target=self._pipe, args=(upstream, client), daemon=True).start()

    def _pipe(self, src: socket.socket, dst: socket.socket) -> None:
        try:
            while True:
                data = src.recv(16384)
                if not data:
                    break
                dst.sendall(data)
        except OSError:
            pass
        finally:
            for s in (src, dst):
                try:
                    s.close()
                except OSError:
                    pass


def run_od_01(repo_root: Path, starter_cli: Path, pg_admin_url: str) -> dict[str, Any]:
    """OD-01: Schema drift and unapplied migration recovery."""
    t0 = time.monotonic()
    db_name, pg_url = create_temp_pg_database(pg_admin_url, prefix="od01_drift")
    starter_dir = repo_root / "starter"
    try:
        cli_env = {"DB_CONNECTION": "postgres", "DATABASE_URL": pg_url, "APP_ENV": "test"}

        # Baseline apply all starter migrations, then inject fault by rolling back 0007..0010
        # (simulates a new release image arriving before migrations have run).
        expected_baseline = len(list((starter_dir / "database" / "migrations").glob("*.sql")))
        init_res = run_cmd([str(starter_cli), "migrate", "--json"], cwd=starter_dir, env=cli_env)
        init_json = parse_json_stdout(init_res, "OD-01 baseline migrate")
        if init_json.get("appliedCount") != expected_baseline:
            raise RuntimeError(f"OD-01 expected {expected_baseline} baseline migrations, got {init_json}")

        rolled_back_count = expected_baseline - 6
        pg_exec_sql(
            pg_url,
            "DROP TABLE IF EXISTS workflow_signal, workflow_patch_marker, workflow_step_log, workflow_execution, oauth_login_attempt, oauth_identity, notification_record, scheduled_task_run, app_cache_entry, rate_limit_bucket, post_attachment CASCADE; "
            "DROP INDEX IF EXISTS idx_job_queue_expired_leases; "
            "ALTER TABLE job_queue DROP COLUMN IF EXISTS correlation_id, DROP COLUMN IF EXISTS timeout_seconds; "
            "DELETE FROM schema_migrations WHERE version >= '0007';",
        )

        # Operator diagnosis: migrate:status --json + migrate:check-drift --json (must exit 4)
        st_before = parse_json_stdout(
            run_cmd([str(starter_cli), "migrate:status", "--json"], cwd=starter_dir, env=cli_env),
            "OD-01 migrate:status (before)",
        )
        expected_applied_before = 6
        if (
            st_before["summary"]["pendingCount"] != rolled_back_count
            or st_before["summary"]["appliedCount"] != expected_applied_before
        ):
            raise RuntimeError(
                f"OD-01 expected {expected_applied_before} applied / {rolled_back_count} pending before fix, got {st_before}"
            )

        drift_before_res = run_cmd(
            [str(starter_cli), "migrate:check-drift", "--json"],
            cwd=starter_dir,
            env=cli_env,
            check=False,
        )
        if drift_before_res.returncode != 4:
            raise RuntimeError(
                f"OD-01 expected migrate:check-drift exit code 4, got {drift_before_res.returncode}: {drift_before_res.stdout}"
            )
        drift_before_json = parse_json_stdout(drift_before_res, "OD-01 migrate:check-drift (before)")
        if not drift_before_json.get("findings"):
            raise RuntimeError(f"OD-01 expected non-empty drift findings: {drift_before_json}")

        # Operator recovery: run migrate, re-check status and drift
        fix_json = parse_json_stdout(
            run_cmd([str(starter_cli), "migrate", "--json"], cwd=starter_dir, env=cli_env),
            "OD-01 recovery migrate",
        )
        if fix_json.get("appliedCount") != rolled_back_count:
            raise RuntimeError(
                f"OD-01 expected {rolled_back_count} migrations applied on recovery, got {fix_json}"
            )

        st_after = parse_json_stdout(
            run_cmd([str(starter_cli), "migrate:status", "--json"], cwd=starter_dir, env=cli_env),
            "OD-01 migrate:status (after)",
        )
        drift_after = parse_json_stdout(
            run_cmd([str(starter_cli), "migrate:check-drift", "--json"], cwd=starter_dir, env=cli_env),
            "OD-01 migrate:check-drift (after)",
        )
        if st_after["summary"]["pendingCount"] != 0 or drift_after["findings"] != []:
            raise RuntimeError(f"OD-01 recovery incomplete: status={st_after}, drift={drift_after}")

        return {
            "id": "OD-01",
            "passed": True,
            "elapsedSeconds": round(time.monotonic() - t0, 2),
            "pendingBefore": st_before["summary"]["pendingCount"],
            "driftExitCodeBefore": drift_before_res.returncode,
            "driftFindingsBefore": len(drift_before_json["findings"]),
            "appliedOnRecovery": fix_json["appliedCount"],
            "pendingAfter": st_after["summary"]["pendingCount"],
            "driftFindingsAfter": len(drift_after["findings"]),
        }
    finally:
        drop_temp_pg_database(pg_admin_url, db_name)


def run_od_02(repo_root: Path, app_bin: Path, starter_cli: Path, pg_admin_url: str) -> dict[str, Any]:
    """OD-02: Poison job quarantine trace from HTTP X-Request-Id and queue:retry replay."""
    t0 = time.monotonic()
    db_name, pg_url = create_temp_pg_database(pg_admin_url, prefix="od02_poison")
    starter_dir = repo_root / "starter"
    with tempfile.TemporaryDirectory(prefix="od02-mail-") as tmp_raw:
        tmp_dir = Path(tmp_raw)
        valid_capture_dir = tmp_dir / "capture"
        valid_capture_dir.mkdir(parents=True, exist_ok=True)
        stderr_file = tmp_dir / "web-stderr.log"
        port = pick_free_port(19200, 28900)
        try:
            cli_base_env = {
                "APP_ENV": "development",
                "DB_CONNECTION": "postgres",
                "DATABASE_URL": pg_url,
                "SESSION_SECRET": secrets.token_hex(32),
                "MAIL_DRIVER": "capture",
                "MAIL_FROM_ADDRESS": "ops@haskavel.example",
                "OBS_TRACING_ENABLED": "true",
            }
            parse_json_stdout(
                run_cmd([str(starter_cli), "migrate", "--json"], cwd=starter_dir, env=cli_base_env),
                "OD-02 migrate",
            )

            # Boot web server briefly to capture an authentic HTTP X-Request-Id
            web_env = build_env(
                base_starter_env(repo_root, pg_url, port=port, app_env="development", extra={"MAIL_DRIVER": "capture", "MAIL_CAPTURE_DIR": str(valid_capture_dir)})
            )
            with open(stderr_file, "w", encoding="utf-8") as log_fh:
                proc = subprocess.Popen([str(app_bin)], cwd=str(starter_dir), env=web_env, stdout=subprocess.DEVNULL, stderr=log_fh)
                try:
                    wait_until_ready(port, proc, stderr_file)
                    code, hdrs, _ = http_request(f"http://127.0.0.1:{port}/api/health")
                    if code != 200:
                        raise RuntimeError(f"OD-02 /api/health returned {code}")
                    origin_req_id = hdrs.get("x-request-id") or ""
                    if not origin_req_id:
                        raise RuntimeError(f"OD-02 missing X-Request-Id header: {hdrs}")
                finally:
                    proc.send_signal(signal.SIGTERM)
                    proc.wait(timeout=10)

            # Inject valid mail.send job with correlation_id = origin_req_id and max_attempts = 1
            payload_json = json.dumps(
                {
                    "idempotencyKey": f"od02:{origin_req_id}",
                    "jobType": "mail.send",
                    "mailFrom": "ops@haskavel.example",
                    "mailHtmlBodyUtf8": "<p>Poison recovery check</p>",
                    "mailSubject": "OD-02 Quarantine Drill",
                    "mailTextBody": "Poison recovery check",
                    "mailTo": ["oncall@haskavel.example"],
                    "payloadVersion": 1,
                }
            ).replace("'", "''")
            pg_exec_sql(
                pg_url,
                f"INSERT INTO job_queue (queue_name, job_type, payload_version, payload, status, attempts, max_attempts, run_at, correlation_id) "
                f"VALUES ('mail', 'mail.send', 1, '{payload_json}'::jsonb, 'queued', 0, 1, now(), '{origin_req_id}')",
            )

            # Fault condition: point MAIL_CAPTURE_DIR to an unwritable path so mail.send fails and quarantines
            broken_file = tmp_dir / "not-a-directory"
            broken_file.write_text("blocker", encoding="utf-8")
            broken_env = {**cli_base_env, "MAIL_CAPTURE_DIR": str(broken_file)}
            fail_work_res = run_cmd(
                [str(starter_cli), "queue:work", "--queue", "mail,default", "--once", "--json"],
                cwd=starter_dir,
                env=broken_env,
            )
            fail_work_json = parse_json_stdout(fail_work_res, "OD-02 failing queue:work")
            if fail_work_json.get("failed") != 1:
                raise RuntimeError(f"OD-02 expected 1 failed job during fault injection, got {fail_work_json}")

            # Operator diagnosis: filter stderr JSON logs by requestId -> extract jobId & traceId on job.failed
            worker_logs = parse_json_logs(fail_work_res.stderr)
            failed_log = next(
                (
                    e
                    for e in worker_logs
                    if e.get("message") == "job.failed" and e.get("requestId") == origin_req_id
                ),
                None,
            )
            if not failed_log or not failed_log.get("jobId") or not failed_log.get("traceId"):
                raise RuntimeError(
                    f"OD-02 missing correlated job.failed log with requestId={origin_req_id}, traceId, jobId.\n"
                    f"Logs: {worker_logs}"
                )
            job_id = str(failed_log["jobId"])
            trace_id = str(failed_log["traceId"])

            # Inspect via queue:failed --json
            failed_list = parse_json_stdout(
                run_cmd([str(starter_cli), "queue:failed", "--json"], cwd=starter_dir, env=broken_env),
                "OD-02 queue:failed",
            )
            matching_failed = [j for j in failed_list.get("failedJobs", []) if str(j.get("id")) == job_id]
            if len(matching_failed) != 1 or not matching_failed[0].get("lastError"):
                raise RuntimeError(f"OD-02 queue:failed missing job {job_id} or lastError: {failed_list}")

            # Operator recovery: repair MAIL_CAPTURE_DIR, replay via queue:retry, process via queue:work --once
            fixed_env = {**cli_base_env, "MAIL_CAPTURE_DIR": str(valid_capture_dir)}
            retry_json = parse_json_stdout(
                run_cmd([str(starter_cli), "queue:retry", job_id, "--json"], cwd=starter_dir, env=fixed_env),
                "OD-02 queue:retry",
            )
            if retry_json.get("retriedCount") != 1:
                raise RuntimeError(f"OD-02 expected retriedCount == 1, got {retry_json}")

            replay_json = parse_json_stdout(
                run_cmd([str(starter_cli), "queue:work", "--queue", "mail,default", "--once", "--json"], cwd=starter_dir, env=fixed_env),
                "OD-02 recovery queue:work",
            )
            if replay_json.get("succeeded") != 1 or replay_json.get("failed") != 0:
                raise RuntimeError(f"OD-02 recovery queue:work expected succeeded=1, failed=0, got {replay_json}")

            after_failed = parse_json_stdout(
                run_cmd([str(starter_cli), "queue:failed", "--json"], cwd=starter_dir, env=fixed_env),
                "OD-02 queue:failed (after)",
            )
            if after_failed.get("failedJobs") != []:
                raise RuntimeError(f"OD-02 expected 0 failed jobs after replay, got {after_failed}")

            return {
                "id": "OD-02",
                "passed": True,
                "elapsedSeconds": round(time.monotonic() - t0, 2),
                "originRequestId": origin_req_id,
                "tracedJobId": job_id,
                "tracedTraceId": trace_id,
                "retriedCount": retry_json["retriedCount"],
                "replayedSucceeded": replay_json["succeeded"],
                "remainingFailedJobs": len(after_failed["failedJobs"]),
            }
        finally:
            drop_temp_pg_database(pg_admin_url, db_name)


def run_od_03(repo_root: Path, app_bin: Path, starter_cli: Path, pg_admin_url: str) -> dict[str, Any]:
    """OD-03: Unhandled Production 500 correlation and zero secret leakage."""
    t0 = time.monotonic()
    db_name, pg_url = create_temp_pg_database(pg_admin_url, prefix="od03_prod500")
    starter_dir = repo_root / "starter"
    session_canary = "cafebabe0123456789abcdef0123456789abcdef0123456789abcdefdeadbeef"
    with tempfile.TemporaryDirectory(prefix="od03-logs-") as tmp_raw:
        stderr_file = Path(tmp_raw) / "prod-stderr.log"
        port = pick_free_port(19300, 28900)
        try:
            parse_json_stdout(
                run_cmd(
                    [str(starter_cli), "migrate", "--json"],
                    cwd=starter_dir,
                    env={"DB_CONNECTION": "postgres", "DATABASE_URL": pg_url, "APP_ENV": "test"},
                ),
                "OD-03 migrate",
            )
            # Inject fault: drop rate_limit_bucket so postgresRateLimiter raises an unhandled PostgreSQL SqlError inside withRequestObservabilityMiddleware in Production
            pg_exec_sql(pg_url, "DROP TABLE rate_limit_bucket CASCADE;")

            srv_env = build_env(
                base_starter_env(repo_root, pg_url, port=port, app_env="production", session_secret=session_canary)
            )
            with open(stderr_file, "w", encoding="utf-8") as log_fh:
                proc = subprocess.Popen([str(app_bin)], cwd=str(starter_dir), env=srv_env, stdout=subprocess.DEVNULL, stderr=log_fh)
                try:
                    wait_until_ready(port, proc, stderr_file)
                    status, hdrs, body = http_request(
                        f"http://127.0.0.1:{port}/api/health",
                        headers={"Accept": "application/json"},
                    )
                finally:
                    proc.send_signal(signal.SIGTERM)
                    proc.wait(timeout=10)

            if status != 500:
                raise RuntimeError(f"OD-03 expected HTTP 500, got {status}: {body[:400]}")
            err_ref = hdrs.get("x-error-reference", "")
            req_id = hdrs.get("x-request-id", "")
            if not ERROR_REF_RE.match(err_ref):
                raise RuntimeError(f"OD-03 invalid or missing X-Error-Reference: {err_ref!r}")
            if not req_id:
                raise RuntimeError(f"OD-03 missing X-Request-Id header: {hdrs}")

            # Verify zero stack traces, SQL snippets, or secret canaries in HTTP response
            combined_http = body + "\n" + json.dumps(hdrs)
            for forbidden in (session_canary, pg_url, "postgres:postgres", "SqlError", "CallStack", "SELECT ", "rate_limit_bucket"):
                if forbidden in combined_http:
                    raise RuntimeError(f"OD-03 leaked forbidden token {forbidden!r} in HTTP 500 response!")

            raw_logs = stderr_file.read_text(encoding="utf-8", errors="replace")
            for secret_canary in (session_canary, pg_url, "postgres:postgres"):
                if secret_canary in raw_logs:
                    raise RuntimeError(f"OD-03 leaked secret canary {secret_canary!r} in stderr JSON logs!")

            entries = parse_json_logs(raw_logs)
            matched = next(
                (
                    e
                    for e in entries
                    if e.get("message") == "http.request.unhandled_exception"
                    and e.get("level") == "error"
                    and e.get("requestId") == req_id
                    and isinstance(e.get("fields"), dict)
                    and e["fields"].get("errorReference") == err_ref
                ),
                None,
            )
            if not matched or not matched.get("traceId"):
                raise RuntimeError(
                    f"OD-03 did not find correlated http.request.unhandled_exception LogError for "
                    f"requestId={req_id}, errorReference={err_ref}.\nLogs: {entries[-10:]}"
                )

            return {
                "id": "OD-03",
                "passed": True,
                "elapsedSeconds": round(time.monotonic() - t0, 2),
                "httpStatus": status,
                "errorReference": err_ref,
                "requestId": req_id,
                "traceId": matched["traceId"],
                "leakedSecretsCount": 0,
            }
        finally:
            drop_temp_pg_database(pg_admin_url, db_name)


def run_od_04(repo_root: Path, app_bin: Path, starter_cli: Path, pg_admin_url: str) -> dict[str, Any]:
    """OD-04: DB outage vs. graceful SIGTERM pod rollout drain probes."""
    t0 = time.monotonic()
    db_name, pg_url = create_temp_pg_database(pg_admin_url, prefix="od04_probes")
    starter_dir = repo_root / "starter"
    parsed_pg = urlparse(pg_url)
    pg_host = parsed_pg.hostname or "127.0.0.1"
    pg_port = parsed_pg.port or 5432

    proxy = ToggleableTcpProxy(pg_host, pg_port)
    proxy.start()
    proxied_netloc = parsed_pg.netloc.replace(f"{pg_host}:{pg_port}", f"127.0.0.1:{proxy.listen_port}")
    proxied_pg_url = urlunparse(parsed_pg._replace(netloc=proxied_netloc))

    with tempfile.TemporaryDirectory(prefix="od04-logs-") as tmp_raw:
        stderr_file = Path(tmp_raw) / "od04-stderr.log"
        port = pick_free_port(19400, 28900)
        try:
            parse_json_stdout(
                run_cmd(
                    [str(starter_cli), "migrate", "--json"],
                    cwd=starter_dir,
                    env={"DB_CONNECTION": "postgres", "DATABASE_URL": pg_url, "APP_ENV": "test"},
                ),
                "OD-04 migrate",
            )

            srv_env = build_env(
                base_starter_env(
                    repo_root,
                    proxied_pg_url,
                    port=port,
                    app_env="production",
                    extra={
                        "OBS_READINESS_TIMEOUT_MS": "500",
                        "SHUTDOWN_READINESS_GRACE_MS": "1500",
                    },
                )
            )
            with open(stderr_file, "w", encoding="utf-8") as log_fh:
                proc = subprocess.Popen([str(app_bin)], cwd=str(starter_dir), env=srv_env, stdout=subprocess.DEVNULL, stderr=log_fh)
                try:
                    wait_until_ready(port, proc, stderr_file)

                    # 1. Inject DB outage by cutting the TCP proxy
                    proxy.cut()
                    outage_seen = False
                    outage_body: dict[str, Any] = {}
                    for _ in range(15):
                        rz_code, _, rz_raw = http_request(f"http://127.0.0.1:{port}/readyz", timeout=2.0)
                        rz_json = json.loads(rz_raw)
                        if (
                            rz_code == 503
                            and rz_json.get("status") == "not_ready"
                            and rz_json.get("checks", {}).get("database") == "unreachable"
                        ):
                            outage_seen = True
                            outage_body = rz_json
                            break
                        time.sleep(0.1)
                    if not outage_seen:
                        raise RuntimeError(f"OD-04 /readyz did not report 503 not_ready/unreachable during DB outage: {outage_body}")

                    hz_out_code, _, hz_out_raw = http_request(f"http://127.0.0.1:{port}/healthz", timeout=1.0)
                    if hz_out_code != 200 or json.loads(hz_out_raw).get("status") != "ok":
                        raise RuntimeError(f"OD-04 /healthz did not stay 200 during DB outage: {hz_out_code} {hz_out_raw}")

                    # 2. Restore DB connectivity and confirm /readyz recovers to 200 ready
                    proxy.reopen()
                    recovered = False
                    for _ in range(25):
                        rz_code, _, rz_raw = http_request(f"http://127.0.0.1:{port}/readyz", timeout=1.5)
                        if rz_code == 200 and json.loads(rz_raw).get("status") == "ready":
                            recovered = True
                            break
                        time.sleep(0.15)
                    if not recovered:
                        raise RuntimeError("OD-04 /readyz did not recover to 200 ready after DB restored")

                    # 3. Deliver SIGTERM and confirm /readyz flips to 503 draining + database:skipped within 500ms
                    t_term = time.monotonic()
                    proc.send_signal(signal.SIGTERM)
                    drain_ms = None
                    drain_body: dict[str, Any] = {}
                    while (time.monotonic() - t_term) < 1.0:
                        rz_code, _, rz_raw = http_request(f"http://127.0.0.1:{port}/readyz", timeout=0.5)
                        rz_json = json.loads(rz_raw)
                        if (
                            rz_code == 503
                            and rz_json.get("status") == "draining"
                            and rz_json.get("checks", {}).get("database") == "skipped"
                        ):
                            drain_ms = round((time.monotonic() - t_term) * 1000, 1)
                            drain_body = rz_json
                            break
                        time.sleep(0.02)
                    if drain_ms is None or drain_ms >= 500.0:
                        raise RuntimeError(
                            f"OD-04 /readyz did not flip to 503 draining within 500ms (got drain_ms={drain_ms}, body={drain_body})"
                        )

                    hz_drain_code, _, _ = http_request(f"http://127.0.0.1:{port}/healthz", timeout=0.5)
                    if hz_drain_code != 200:
                        raise RuntimeError(f"OD-04 /healthz did not stay 200 during SIGTERM drain: {hz_drain_code}")

                    exit_code = proc.wait(timeout=15)
                    if exit_code != 0:
                        raise RuntimeError(f"OD-04 server exited with {exit_code} after SIGTERM (expected 0)")

                    return {
                        "id": "OD-04",
                        "passed": True,
                        "elapsedSeconds": round(time.monotonic() - t0, 2),
                        "outageReadyz": outage_body,
                        "outageHealthzCode": hz_out_code,
                        "recoveredReady": recovered,
                        "sigtermDrainMs": drain_ms,
                        "sigtermReadyz": drain_body,
                        "sigtermHealthzCode": hz_drain_code,
                        "exitCode": exit_code,
                    }
                finally:
                    if proc.poll() is None:
                        proc.kill()
                        proc.wait()
        finally:
            proxy.stop()
            drop_temp_pg_database(pg_admin_url, db_name)


def run_od_05(repo_root: Path, app_bin: Path, starter_cli: Path, pg_admin_url: str) -> dict[str, Any]:
    """OD-05: Shared PostgreSQL 429 burst throttling and probe exemption."""
    t0 = time.monotonic()
    db_name, pg_url = create_temp_pg_database(pg_admin_url, prefix="od05_ratelimit")
    starter_dir = repo_root / "starter"
    with tempfile.TemporaryDirectory(prefix="od05-logs-") as tmp_raw:
        stderr_file = Path(tmp_raw) / "od05-stderr.log"
        port = pick_free_port(19500, 28900)
        try:
            cli_env = {"DB_CONNECTION": "postgres", "DATABASE_URL": pg_url, "APP_ENV": "test"}
            parse_json_stdout(
                run_cmd([str(starter_cli), "migrate", "--json"], cwd=starter_dir, env=cli_env),
                "OD-05 migrate",
            )

            # Verify route:list --json and schedule:list --json exit 0
            rl_json = parse_json_stdout(
                run_cmd([str(starter_cli), "route:list", "--json"], cwd=starter_dir, env=cli_env),
                "OD-05 route:list",
            )
            sl_json = parse_json_stdout(
                run_cmd([str(starter_cli), "schedule:list", "--json"], cwd=starter_dir, env=cli_env),
                "OD-05 schedule:list",
            )

            srv_env = build_env(
                base_starter_env(
                    repo_root,
                    pg_url,
                    port=port,
                    app_env="production",
                    extra={
                        "RATE_LIMIT_DRIVER": "postgres",
                        "RATE_LIMIT_API_MAX_REQUESTS": "3",
                        "RATE_LIMIT_API_WINDOW_SECONDS": "3",
                        "RATE_LIMIT_WEB_MAX_REQUESTS": "3",
                        "RATE_LIMIT_WEB_WINDOW_SECONDS": "3",
                    },
                )
            )
            with open(stderr_file, "w", encoding="utf-8") as log_fh:
                proc = subprocess.Popen([str(app_bin)], cwd=str(starter_dir), env=srv_env, stdout=subprocess.DEVNULL, stderr=log_fh)
                try:
                    wait_until_ready(port, proc, stderr_file)

                    # Fire burst of 5 requests to /api/health
                    statuses: list[int] = []
                    retry_after_val: int | None = None
                    rl_headers_present = False
                    for _ in range(5):
                        code, hdrs, _ = http_request(f"http://127.0.0.1:{port}/api/health")
                        statuses.append(code)
                        if code == 429:
                            ra_raw = hdrs.get("retry-after", "")
                            if ra_raw.isdigit() and int(ra_raw) >= 1:
                                retry_after_val = int(ra_raw)
                            if (
                                "x-ratelimit-limit" in hdrs
                                and "x-ratelimit-remaining" in hdrs
                                and "x-ratelimit-reset" in hdrs
                            ):
                                rl_headers_present = True

                    if statuses[:3] != [200, 200, 200] or 429 not in statuses[3:]:
                        raise RuntimeError(f"OD-05 unexpected burst status sequence: {statuses}")
                    if retry_after_val is None or not rl_headers_present:
                        raise RuntimeError(
                            f"OD-05 missing valid Retry-After ({retry_after_val}) or X-RateLimit-* headers ({rl_headers_present})"
                        )

                    # Probes must stay 200 during active rate-limit throttling
                    hz_code, _, _ = http_request(f"http://127.0.0.1:{port}/healthz")
                    rz_code, _, _ = http_request(f"http://127.0.0.1:{port}/readyz")
                    if hz_code != 200 or rz_code != 200:
                        raise RuntimeError(f"OD-05 probes throttled during burst: /healthz={hz_code}, /readyz={rz_code}")

                    # Wait for window reset and verify normal traffic resumes (200)
                    time.sleep(retry_after_val + 0.5)
                    resumed_code, _, _ = http_request(f"http://127.0.0.1:{port}/api/health")
                    if resumed_code != 200:
                        time.sleep(1.5)
                        resumed_code, _, _ = http_request(f"http://127.0.0.1:{port}/api/health")
                    if resumed_code != 200:
                        raise RuntimeError(f"OD-05 traffic did not resume after window reset (got {resumed_code})")
                finally:
                    proc.send_signal(signal.SIGTERM)
                    proc.wait(timeout=10)

            entries = parse_json_logs(stderr_file.read_text(encoding="utf-8", errors="replace"))
            rl_log_found = any(
                "rate_limit" in str(e.get("message", "")).lower() or e.get("fields", {}).get("status") == 429
                for e in entries
            )
            if not rl_log_found:
                raise RuntimeError(f"OD-05 missing rate-limit JSON log entry in stderr: {entries[-10:]}")

            return {
                "id": "OD-05",
                "passed": True,
                "elapsedSeconds": round(time.monotonic() - t0, 2),
                "routeCount": len(rl_json.get("routes", [])),
                "scheduledTaskCount": len(sl_json.get("tasks", [])),
                "burstStatuses": statuses,
                "retryAfterSeconds": retry_after_val,
                "rateLimitHeadersPresent": rl_headers_present,
                "healthzDuringBurst": hz_code,
                "readyzDuringBurst": rz_code,
                "resumedStatus": resumed_code,
                "rateLimitLogFound": rl_log_found,
            }
        finally:
            drop_temp_pg_database(pg_admin_url, db_name)


def main() -> int:
    parser = argparse.ArgumentParser(description="Run OD-01..OD-05 operator failure-diagnosis drills.")
    parser.add_argument("--only", action="append", default=[], help="Specific scenario(s) (repeatable or comma-separated)")
    parser.add_argument("--json-summary", default=None, help="Optional output path for JSON summary")
    parser.add_argument("--pg-admin-url", default=None, help="PostgreSQL 16 admin connection URL")
    args = parser.parse_args()

    selected: list[str] = []
    if not args.only:
        selected = list(ALL_DRILLS)
    else:
        for item in args.only:
            for part in item.split(","):
                code = part.strip().upper()
                if code not in ALL_DRILLS:
                    raise SystemExit(f"Unknown scenario ID: {code} (expected one of {', '.join(ALL_DRILLS)})")
                if code not in selected:
                    selected.append(code)

    pg_admin_url = args.pg_admin_url or default_pg_admin_url()
    app_bin, starter_cli = resolve_starter_binaries(REPO_ROOT)

    results: list[dict[str, Any]] = []
    for scenario in selected:
        print(f"[operator-drill] Running {scenario}...", file=sys.stderr)
        if scenario == "OD-01":
            res = run_od_01(REPO_ROOT, starter_cli, pg_admin_url)
        elif scenario == "OD-02":
            res = run_od_02(REPO_ROOT, app_bin, starter_cli, pg_admin_url)
        elif scenario == "OD-03":
            res = run_od_03(REPO_ROOT, app_bin, starter_cli, pg_admin_url)
        elif scenario == "OD-04":
            res = run_od_04(REPO_ROOT, app_bin, starter_cli, pg_admin_url)
        elif scenario == "OD-05":
            res = run_od_05(REPO_ROOT, app_bin, starter_cli, pg_admin_url)
        else:
            raise AssertionError(scenario)
        results.append(res)
        print(f"[operator-drill] {scenario}: PASS ({res['elapsedSeconds']}s)", file=sys.stderr)

    summary = {
        "schemaVersion": 1,
        "passed": all(r.get("passed") is True for r in results),
        "scenarios": results,
    }
    if args.json_summary:
        write_json(Path(args.json_summary), summary)
    print(json.dumps(summary, indent=2, sort_keys=True))
    return 0 if summary["passed"] else 1


if __name__ == "__main__":
    sys.exit(main())
