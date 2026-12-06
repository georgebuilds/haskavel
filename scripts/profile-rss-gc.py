#!/usr/bin/env python3
"""Sustained HTTP + worker load generator and RSS / GHC RTS GC profiler for Haskavel (CH-09)."""

from __future__ import annotations

import argparse
from concurrent.futures import ThreadPoolExecutor, as_completed
import html
import http.client
import json
import math
import platform
import re
import subprocess
import sys
import threading
import time
from urllib.parse import urlparse


MEM_RE = re.compile(r"([0-9]+(?:\.[0-9]+)?)\s*([KMG]?i?B)", re.IGNORECASE)
POST_EDIT_LOC_RE = re.compile(r"/posts/(\d+)/edit")
DATA_PAGE_RE = re.compile(r'data-page="([^"]+)"')
PRODUCTIVITY_RE = re.compile(r"Productivity\s+([0-9]+(?:\.[0-9]+)?)%\s+of\s+total\s+user")
MAX_RESIDENCY_RE = re.compile(r"([0-9,]+)\s+bytes\s+maximum\s+residency")
GEN_COLLS_RE = re.compile(r"Gen\s+[0-9]+\s+([0-9,]+)\s+colls")


def to_mib(val: float, unit: str) -> float:
    u = unit.lower()
    if u == "b":
        return val / (1024.0 * 1024.0)
    if u in ("kb", "kib"):
        return val / 1024.0
    if u in ("mb", "mib"):
        return val
    if u in ("gb", "gib"):
        return val * 1024.0
    return val


def sample_rss_mib(container: str | None, pid: int | None) -> float:
    if container:
        proc = subprocess.run(
            ["docker", "stats", "--no-stream", "--format", "{{.MemUsage}}", container],
            capture_output=True,
            text=True,
            check=False,
        )
        if proc.returncode == 0:
            first_part = proc.stdout.strip().split("/")[0].strip()
            m = MEM_RE.search(first_part)
            if m:
                return round(to_mib(float(m.group(1)), m.group(2)), 2)
    if pid is not None:
        proc = subprocess.run(
            ["ps", "-o", "rss=", "-p", str(pid)],
            capture_output=True,
            text=True,
            check=False,
        )
        if proc.returncode == 0 and proc.stdout.strip():
            return round(float(proc.stdout.strip()) / 1024.0, 2)
    return 0.0


def parse_set_cookies(headers: list[tuple[str, str]]) -> dict[str, str]:
    cookies: dict[str, str] = {}
    for k, v in headers:
        if k.lower() == "set-cookie":
            pair = v.split(";", 1)[0].strip()
            if "=" in pair:
                ck, cv = pair.split("=", 1)
                cookies[ck.strip()] = cv.strip()
    return cookies


def format_cookie_header(cookies: dict[str, str]) -> str:
    return "; ".join(f"{k}={v}" for k, v in cookies.items())


def http_call(
    host: str,
    port: int,
    method: str,
    path: str,
    headers: dict[str, str] | None = None,
    body: bytes = b"",
    timeout: float = 15.0,
) -> tuple[int, list[tuple[str, str]], bytes, float]:
    t0 = time.perf_counter()
    conn = http.client.HTTPConnection(host, port, timeout=timeout)
    try:
        req_headers = dict(headers or {})
        conn.request(method, path, body=body if body else None, headers=req_headers)
        resp = conn.getresponse()
        resp_body = resp.read()
        elapsed_ms = (time.perf_counter() - t0) * 1000.0
        return resp.status, resp.getheaders(), resp_body, elapsed_ms
    finally:
        conn.close()


def authenticate(host: str, port: int, base_origin: str, email: str, password: str) -> tuple[dict[str, str], str]:
    st, hdrs, _, _ = http_call(host, port, "GET", "/login")
    if st != 200:
        raise RuntimeError(f"GET /login failed with status {st}")
    cookies = parse_set_cookies(hdrs)
    xsrf = cookies.get("XSRF-TOKEN", "")
    login_body = json.dumps({"email": email, "password": password}).encode("utf-8")
    st2, hdrs2, body2, _ = http_call(
        host,
        port,
        "POST",
        "/api/auth/login",
        headers={
            "Content-Type": "application/json",
            "Accept": "application/json",
            "Origin": base_origin,
            "Cookie": format_cookie_header(cookies),
            "X-XSRF-TOKEN": xsrf,
        },
        body=login_body,
    )
    if st2 != 200:
        raise RuntimeError(f"POST /api/auth/login failed with status {st2}: {body2[:200]!r}")
    cookies.update(parse_set_cookies(hdrs2))

    # Fetch /posts once to read the Inertia asset version from data-page
    st3, _, body3, _ = http_call(
        host,
        port,
        "GET",
        "/posts",
        headers={"Cookie": format_cookie_header(cookies)},
    )
    inertia_version = ""
    if st3 == 200:
        m = DATA_PAGE_RE.search(body3.decode("utf-8", errors="replace"))
        if m:
            try:
                page_obj = json.loads(html.unescape(m.group(1)))
                inertia_version = str(page_obj.get("version", ""))
            except json.JSONDecodeError:
                inertia_version = ""
    return cookies, inertia_version


def query_job_counts(
    pg_container: str | None, db_url: str | None, db_user: str, db_name: str
) -> tuple[int, int]:
    sql = (
        "SELECT "
        "COALESCE(SUM(CASE WHEN status = 'completed' THEN 1 ELSE 0 END), 0), "
        "COALESCE(SUM(CASE WHEN status IN ('queued','locked','retry') THEN 1 ELSE 0 END), 0) "
        "FROM job_queue;"
    )
    if pg_container:
        cmd = ["docker", "exec", pg_container, "psql", "-U", db_user, "-d", db_name, "-tAF", ",", "-c", sql]
    elif db_url:
        cmd = ["psql", db_url, "-tAF", ",", "-c", sql]
    else:
        return (0, 0)
    proc = subprocess.run(cmd, capture_output=True, text=True, check=False)
    if proc.returncode != 0:
        return (0, 0)
    line = proc.stdout.strip().splitlines()[-1] if proc.stdout.strip() else "0,0"
    parts = [p.strip() for p in line.split(",")]
    if len(parts) >= 2:
        return int(parts[0]), int(parts[1])
    return (0, 0)


def parse_rts_stats(log_text: str) -> dict[str, float | int | None]:
    prod_match = PRODUCTIVITY_RE.search(log_text)
    res_match = MAX_RESIDENCY_RE.search(log_text)
    gen_matches = GEN_COLLS_RE.findall(log_text)
    productivity = float(prod_match.group(1)) if prod_match else None
    max_res_mib = (
        round(int(res_match.group(1).replace(",", "")) / (1024.0 * 1024.0), 2)
        if res_match
        else None
    )
    total_gcs = sum(int(x.replace(",", "")) for x in gen_matches) if gen_matches else None
    return {
        "productivityPct": productivity,
        "maxResidencyMiB": max_res_mib,
        "totalGcs": total_gcs,
    }


def percentile(sorted_vals: list[float], pct: float) -> float:
    if not sorted_vals:
        return 0.0
    idx = min(len(sorted_vals) - 1, max(0, int(math.ceil((pct / 100.0) * len(sorted_vals))) - 1))
    return round(sorted_vals[idx], 2)


def detect_reference_machine() -> str:
    return f"{platform.system()} ({platform.machine()})"


def main() -> int:
    parser = argparse.ArgumentParser(description="Profile Haskavel RSS, GHC RTS GC, and HTTP latency under load.")
    parser.add_argument("--url", default="http://127.0.0.1:3000")
    parser.add_argument("--warmup", type=int, default=200)
    parser.add_argument("--requests", type=int, default=2000)
    parser.add_argument("--concurrency", type=int, default=16)
    parser.add_argument("--jobs", type=int, default=200)
    parser.add_argument("--container", default=None)
    parser.add_argument("--pid", type=int, default=None)
    parser.add_argument("--postgres-container", default=None)
    parser.add_argument("--database-url", default=None)
    parser.add_argument("--db-user", default="postgres")
    parser.add_argument("--db-name", default="haskavel_prod")
    parser.add_argument("--email", default="prof-editor@haskavel.local")
    parser.add_argument("--password", default="CorrectHorseBattery99!")
    parser.add_argument("--cooldown-seconds", type=float, default=5.0)
    parser.add_argument("--no-stop-for-rts", action="store_true")
    parser.add_argument("--ghc-rts", default="-N -T -Iw60 -A32m -s")
    parser.add_argument("--reference-machine", default=None)
    parser.add_argument("--output", default=None)
    args = parser.parse_args()

    parsed = urlparse(args.url)
    host = parsed.hostname or "127.0.0.1"
    port = parsed.port or (443 if parsed.scheme == "https" else 80)
    origin = f"{parsed.scheme}://{host}:{port}"

    rss_startup = sample_rss_mib(args.container, args.pid)
    cookies, inertia_version = authenticate(host, port, origin, args.email, args.password)
    cookie_hdr = format_cookie_header(cookies)
    xsrf = cookies.get("XSRF-TOKEN", "")

    def run_read_op(kind: str) -> tuple[int, float]:
        if kind == "healthz":
            st, _, _, ms = http_call(host, port, "GET", "/healthz")
            return st, ms
        if kind == "readyz":
            st, _, _, ms = http_call(host, port, "GET", "/readyz")
            return st, ms
        if kind == "posts_html":
            st, _, _, ms = http_call(host, port, "GET", "/posts", headers={"Cookie": cookie_hdr})
            return st, ms
        hdrs = {
            "Cookie": cookie_hdr,
            "X-Inertia": "true",
            "Accept": "application/json",
        }
        if inertia_version:
            hdrs["X-Inertia-Version"] = inertia_version
        st, _, _, ms = http_call(host, port, "GET", "/posts", headers=hdrs)
        return st, ms

    def run_create_and_publish(seq_idx: int) -> list[tuple[int, float]]:
        out: list[tuple[int, float]] = []
        payload = json.dumps(
            {
                "title": f"Profile Post {seq_idx}",
                "subtitle": "CH-09 load profiling",
                "embargoDate": None,
                "body": f"Sustained load test post body number {seq_idx}.",
                "wordBudget": "1200",
            }
        ).encode("utf-8")
        st_c, hdrs_c, _, ms_c = http_call(
            host,
            port,
            "POST",
            "/posts",
            headers={
                "Content-Type": "application/json",
                "Accept": "application/json",
                "Origin": origin,
                "Cookie": cookie_hdr,
                "X-XSRF-TOKEN": xsrf,
            },
            body=payload,
        )
        out.append((st_c, ms_c))
        loc = ""
        for k, v in hdrs_c:
            if k.lower() == "location":
                loc = v
                break
        m = POST_EDIT_LOC_RE.search(loc)
        if m:
            post_id = m.group(1)
            st_p, _, _, ms_p = http_call(
                host,
                port,
                "POST",
                f"/api/posts/{post_id}/publish",
                headers={
                    "Accept": "application/json",
                    "Origin": origin,
                    "Cookie": cookie_hdr,
                    "X-XSRF-TOKEN": xsrf,
                },
            )
            out.append((st_p, ms_p))
        return out

    # 1. Warmup phase
    warmup_kinds = ["healthz", "readyz", "posts_html", "posts_inertia"]
    with ThreadPoolExecutor(max_workers=args.concurrency) as pool:
        futs = [pool.submit(run_read_op, warmup_kinds[i % len(warmup_kinds)]) for i in range(args.warmup)]
        for f in as_completed(futs):
            f.result()

    rss_warmup = sample_rss_mib(args.container, args.pid)
    rss_peak = rss_warmup

    # Background 1s RSS sampler during sustained load
    stop_sampler = threading.Event()
    rss_lock = threading.Lock()

    def sampler_loop() -> None:
        nonlocal rss_peak
        while not stop_sampler.is_set():
            cur = sample_rss_mib(args.container, args.pid)
            with rss_lock:
                if cur > rss_peak:
                    rss_peak = cur
            stop_sampler.wait(1.0)

    sampler_thread = threading.Thread(target=sampler_loop, daemon=True)
    sampler_thread.start()

    # 2. Sustained load phase
    # Each create+publish pair executes 2 HTTP requests and enqueues 2 jobs (NotifyPostPublished + mail.send)
    publish_pairs = max(1, (args.jobs + 1) // 2 + 5)
    pair_requests = publish_pairs * 2
    read_requests = max(0, args.requests - pair_requests)

    read_mix = [
        "healthz",
        "healthz",
        "readyz",
        "posts_html",
        "posts_html",
        "posts_html",
        "posts_inertia",
        "posts_inertia",
        "posts_inertia",
        "posts_inertia",
    ]

    latencies_ms: list[float] = []
    failed_5xx = 0
    non_ok = 0

    try:
        with ThreadPoolExecutor(max_workers=args.concurrency) as pool:
            futs = []
            for idx in range(publish_pairs):
                futs.append(("pair", pool.submit(run_create_and_publish, idx + 1)))
            for idx in range(read_requests):
                futs.append(("read", pool.submit(run_read_op, read_mix[idx % len(read_mix)])))
            for kind, fut in futs:
                if kind == "pair":
                    for st, ms in fut.result():
                        latencies_ms.append(ms)
                        if st >= 500:
                            failed_5xx += 1
                        elif st not in (200, 303):
                            non_ok += 1
                else:
                    st, ms = fut.result()
                    latencies_ms.append(ms)
                    if st >= 500:
                        failed_5xx += 1
                    elif st != 200:
                        non_ok += 1
    finally:
        stop_sampler.set()
        sampler_thread.join(timeout=3.0)

    # 3. Wait for background worker to drain queued jobs
    jobs_completed = 0
    if args.postgres_container or args.database_url:
        deadline = time.time() + 60.0
        while time.time() < deadline:
            comp, pending = query_job_counts(
                args.postgres_container, args.database_url, args.db_user, args.db_name
            )
            jobs_completed = comp
            if comp >= args.jobs and pending == 0:
                break
            time.sleep(0.5)

    # 4. Cooldown and post-cooldown RSS measurement
    time.sleep(args.cooldown_seconds)
    rss_post = sample_rss_mib(args.container, args.pid)
    if rss_post > rss_peak:
        rss_peak = rss_post

    # 5. Send SIGTERM to container to collect GHC +RTS -s statistics
    rts_gc: dict[str, float | int | None] = {
        "productivityPct": None,
        "maxResidencyMiB": None,
        "totalGcs": None,
    }
    if args.container and not args.no_stop_for_rts:
        subprocess.run(["docker", "kill", "--signal=TERM", args.container], check=False, capture_output=True)
        subprocess.run(["docker", "wait", args.container], check=False, capture_output=True)
        logs_proc = subprocess.run(
            ["docker", "logs", args.container],
            capture_output=True,
            text=True,
            check=False,
        )
        rts_gc = parse_rts_stats(logs_proc.stdout + "\n" + logs_proc.stderr)

    latencies_ms.sort()
    peak_ok = rss_peak <= 256.0
    post_ok = rss_post <= (rss_warmup * 1.25 + 16.0)
    jobs_ok = (jobs_completed >= args.jobs) if (args.postgres_container or args.database_url) else True
    gc_ok = True if rts_gc["productivityPct"] is None else (float(rts_gc["productivityPct"]) >= 80.0)
    overall_pass = (failed_5xx == 0) and peak_ok and post_ok and jobs_ok and gc_ok

    report = {
        "schemaVersion": 1,
        "referenceMachine": args.reference_machine or detect_reference_machine(),
        "ghcRts": args.ghc_rts,
        "requestsTotal": len(latencies_ms),
        "requestsFailed5xx": failed_5xx,
        "requestsUnexpectedStatus": non_ok,
        "jobsCompleted": jobs_completed,
        "latencyMs": {
            "p50": percentile(latencies_ms, 50.0),
            "p95": percentile(latencies_ms, 95.0),
            "max": round(latencies_ms[-1], 2) if latencies_ms else 0.0,
        },
        "rssMiB": {
            "startup": rss_startup,
            "warmup": rss_warmup,
            "peak": rss_peak,
            "postCooldown": rss_post,
        },
        "rtsGc": rts_gc,
        "boundedResidencyPass": overall_pass,
    }

    encoded = json.dumps(report, indent=2)
    if args.output:
        with open(args.output, "w", encoding="utf-8") as fh:
            fh.write(encoded + "\n")
    print(encoded)
    return 0 if overall_pass else 1


if __name__ == "__main__":
    sys.exit(main())
