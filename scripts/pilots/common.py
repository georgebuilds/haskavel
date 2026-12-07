#!/usr/bin/env python3
"""Shared stdlib helpers for Haskavel external pilot verification and onboarding benchmarks."""

from __future__ import annotations

import ctypes
import ctypes.util
import hashlib
import json
import os
import platform
import re
import secrets
import shutil
import socket
import subprocess
import sys
import time
from dataclasses import dataclass
from pathlib import Path
from typing import Any
from urllib.parse import urlparse, urlunparse


REPO_ROOT = Path(__file__).resolve().parents[2]

FORBIDDEN_STARTER_PATTERNS: tuple[tuple[str, re.Pattern[str]], ...] = (
    ("starter/ path reference", re.compile(r"(?:^|[\s\"'(/\\])starter/", re.MULTILINE)),
    ("application.cabal reference", re.compile(r"\bapplication\.cabal\b")),
    ("starter-cli reference", re.compile(r"\bstarter-cli\b")),
    ("exe:application reference", re.compile(r"\bexe:application\b")),
)

SCAN_EXTENSIONS = frozenset(
    {
        ".cabal",
        ".hs",
        ".ts",
        ".vue",
        ".hamlet",
        ".sql",
        ".json",
        ".yaml",
        ".yml",
        ".sh",
        ".txt",
    }
)

SCAN_FILENAMES = frozenset(
    {
        "cabal.project",
        "cabal.project.freeze",
        "Dockerfile",
        "package.json",
        "tsconfig.json",
        "vite.config.ts",
    }
)


@dataclass
class CmdResult:
    cmd: list[str]
    returncode: int
    stdout: str
    stderr: str
    elapsed_seconds: float


def build_env(extra: dict[str, str] | None = None) -> dict[str, str]:
    env = os.environ.copy()
    home = Path.home()
    path_parts = [p for p in env.get("PATH", "").split(os.pathsep) if p]
    for candidate in (
        str(home / ".cabal" / "bin"),
        str(home / ".ghcup" / "bin"),
        str(home / ".local" / "bin"),
    ):
        if Path(candidate).is_dir() and candidate not in path_parts:
            path_parts.insert(0, candidate)
    env["PATH"] = os.pathsep.join(path_parts)
    if extra:
        env.update(extra)
    return env


def run_cmd(
    cmd: list[str],
    *,
    cwd: Path | str | None = None,
    env: dict[str, str] | None = None,
    check: bool = True,
    timeout: float | None = None,
) -> CmdResult:
    full_env = build_env(env)
    start = time.monotonic()
    proc = subprocess.run(
        cmd,
        cwd=str(cwd) if cwd is not None else None,
        env=full_env,
        capture_output=True,
        text=True,
        timeout=timeout,
    )
    elapsed = round(time.monotonic() - start, 3)
    res = CmdResult(
        cmd=cmd,
        returncode=proc.returncode,
        stdout=proc.stdout,
        stderr=proc.stderr,
        elapsed_seconds=elapsed,
    )
    if check and res.returncode != 0:
        raise RuntimeError(
            f"Command failed (exit {res.returncode}, {elapsed:.2f}s): {' '.join(cmd)}\n"
            f"--- stdout ---\n{res.stdout[-4000:]}\n"
            f"--- stderr ---\n{res.stderr[-4000:]}"
        )
    return res


def parse_json_stdout(res: CmdResult, label: str, *, expect_schema_v1: bool = True) -> dict[str, Any]:
    raw = res.stdout.strip()
    try:
        data = json.loads(raw)
    except json.JSONDecodeError as exc:
        raise RuntimeError(
            f"{label}: invalid JSON on stdout: {exc}\n--- stdout ---\n{res.stdout[-2000:]}\n--- stderr ---\n{res.stderr[-2000:]}"
        ) from exc
    if not isinstance(data, dict):
        raise RuntimeError(f"{label}: expected JSON object, got {type(data).__name__}")
    if expect_schema_v1 and data.get("schemaVersion") != 1:
        raise RuntimeError(f"{label}: expected schemaVersion == 1, got {data.get('schemaVersion')!r}")
    return data


def resolve_cli_bin(repo_root: Path, explicit: str | None = None) -> Path:
    if explicit:
        p = Path(explicit).resolve()
        if not p.is_file():
            raise RuntimeError(f"Explicit --cli-bin does not exist: {p}")
        return p
    res = run_cmd(["cabal", "list-bin", "-v0", "exe:haskavel"], cwd=repo_root, check=False)
    if res.returncode == 0 and res.stdout.strip():
        candidate = Path(res.stdout.strip().splitlines()[-1].strip())
        if candidate.is_file():
            return candidate
    run_cmd(["cabal", "build", "exe:haskavel"], cwd=repo_root, check=True)
    res = run_cmd(["cabal", "list-bin", "-v0", "exe:haskavel"], cwd=repo_root, check=True)
    return Path(res.stdout.strip().splitlines()[-1].strip())


def parse_mem_bytes(raw: str | None) -> int | None:
    if not raw:
        return None
    s = raw.strip().upper()
    if s in ("", "MAX", "INFINITY", "UNLIMITED"):
        return None
    m = re.match(r"^(\d+)([KMGT])?I?B?$", s)
    if not m:
        return None
    num = int(m.group(1))
    unit = m.group(2) or ""
    mult = {"": 1, "K": 1024, "M": 1024**2, "G": 1024**3, "T": 1024**4}[unit]
    return num * mult


def write_pilot_cabal_local(pilot_dir: Path, pkg_name: str) -> Path:
    store_dir = os.environ.get("HASKAVEL_CABAL_STORE_DIR") or str(Path.home() / ".cabal" / "store")
    mem_bytes = parse_mem_bytes(os.environ.get("ORCA_TERMINAL_MEMORY_MAX"))
    explicit_jobs = os.environ.get("HASKAVEL_CABAL_JOBS")
    if explicit_jobs:
        jobs = explicit_jobs
        rts = "+RTS -A32m -n2m -RTS"
    elif mem_bytes is not None and mem_bytes <= 4 * 1024**3:
        jobs = "1"
        rts = "+RTS -A32m -n2m -RTS"
    elif mem_bytes is not None and mem_bytes <= 8 * 1024**3:
        jobs = "2"
        rts = "+RTS -A64m -n2m -RTS"
    else:
        jobs = "$ncpus"
        rts = "+RTS -A64m -n2m -RTS"

    lines = [
        "-- generated by scripts/pilots/common.py",
        f"store-dir: {store_dir}",
        f"jobs: {jobs}",
        "semaphore: True",
        "",
    ]
    for pkg in ("haskavel-contract", "haskavel-core", "haskavel-inertia", "haskavel-test", "haskavel-cli", pkg_name):
        lines.append(f"package {pkg}")
        lines.append(f"  ghc-options: -Werror {rts}")
    local_file = pilot_dir / "cabal.project.local"
    local_file.write_text("\n".join(lines) + "\n", encoding="utf-8")
    return local_file


def scan_no_starter_references(pilot_dir: Path) -> dict[str, Any]:
    scanned = 0
    hits: list[str] = []
    skip_dirs = {"dist-newstyle", "node_modules", ".git", "storage", "public"}
    for root, dirs, files in os.walk(pilot_dir):
        dirs[:] = [d for d in dirs if d not in skip_dirs and not d.startswith("dist-newstyle")]
        for fname in files:
            fpath = Path(root) / fname
            if fname not in SCAN_FILENAMES and fpath.suffix not in SCAN_EXTENSIONS:
                continue
            rel = str(fpath.relative_to(pilot_dir))
            if rel.startswith(".agents/"):
                continue
            scanned += 1
            text = fpath.read_text(encoding="utf-8", errors="replace")
            for lineno, line in enumerate(text.splitlines(), start=1):
                for desc, pat in FORBIDDEN_STARTER_PATTERNS:
                    if pat.search(line):
                        hits.append(f"{rel}:{lineno}: forbidden {desc}: {line.strip()[:120]}")
    if hits:
        raise RuntimeError(
            f"External pilot isolation check failed in {pilot_dir} ({len(hits)} hit(s)):\n"
            + "\n".join(f"  - {h}" for h in hits[:20])
        )
    return {"scannedFiles": scanned, "starterReferenceCount": 0}


def run_fourmolu_check(pilot_dir: Path) -> dict[str, Any]:
    hs_files: list[str] = []
    for sub in ("app", "cmd", "test", "database/seeders"):
        sub_dir = pilot_dir / sub
        if not sub_dir.is_dir():
            continue
        for path in sorted(sub_dir.rglob("*.hs")):
            if path.name.endswith(".draft.hs"):
                continue
            hs_files.append(str(path.relative_to(pilot_dir)))
    if not hs_files:
        raise RuntimeError(f"No Haskell source files found under {pilot_dir}")
    res = run_cmd(["fourmolu", "--mode", "check", *hs_files], cwd=pilot_dir, check=True)
    return {"checkedFiles": len(hs_files), "elapsedSeconds": res.elapsed_seconds}


def install_and_build_frontend(pilot_dir: Path, repo_root: Path) -> dict[str, Any]:
    default_npm_cache = Path(os.environ.get("XDG_CACHE_HOME", str(Path.home() / ".cache"))) / "haskavel" / "npm"
    npm_cache = Path(os.environ.get("HASKAVEL_NPM_CACHE_DIR", str(default_npm_cache)))
    npm_cache.mkdir(parents=True, exist_ok=True)
    starter_nm = repo_root / "starter" / "node_modules"
    pilot_nm = pilot_dir / "node_modules"
    hydrated_from = None
    if starter_nm.is_dir() and not pilot_nm.exists():
        # Hardlink starter/node_modules when package dependencies match to avoid
        # unnecessary network downloads while preserving independent node_modules.
        try:
            starter_pkg = json.loads((repo_root / "starter" / "package.json").read_text(encoding="utf-8"))
            pilot_pkg = json.loads((pilot_dir / "package.json").read_text(encoding="utf-8"))
            if (
                starter_pkg.get("dependencies") == pilot_pkg.get("dependencies")
                and starter_pkg.get("devDependencies") == pilot_pkg.get("devDependencies")
            ):
                cp_res = run_cmd(["cp", "-al", str(starter_nm), str(pilot_nm)], check=False)
                if cp_res.returncode == 0:
                    hydrated_from = "hardlink:starter/node_modules"
        except Exception:
            pass

    install_elapsed = 0.0
    if not pilot_nm.is_dir():
        res_install = run_cmd(
            ["npm", "install", "--no-audit", "--no-fund", "--prefer-offline", "--cache", str(npm_cache)],
            cwd=pilot_dir,
            check=True,
        )
        install_elapsed = res_install.elapsed_seconds
        hydrated_from = "npm-install"

    res_tc = run_cmd(["npm", "run", "typecheck"], cwd=pilot_dir, check=True)
    res_build = run_cmd(["npm", "run", "build"], cwd=pilot_dir, check=True)
    manifest_path = pilot_dir / "public" / "build" / "manifest.json"
    if not manifest_path.is_file():
        raise RuntimeError(f"Expected Vite manifest at {manifest_path}")
    manifest_json = json.loads(manifest_path.read_text(encoding="utf-8"))
    if not manifest_json:
        raise RuntimeError(f"Vite manifest at {manifest_path} is empty")
    return {
        "installMode": hydrated_from,
        "installElapsedSeconds": install_elapsed,
        "typecheckElapsedSeconds": res_tc.elapsed_seconds,
        "buildElapsedSeconds": res_build.elapsed_seconds,
        "manifestEntries": len(manifest_json),
    }


def pick_free_port(start: int = 18200, end: int = 29000) -> int:
    for port in range(start, end):
        with socket.socket(socket.AF_INET, socket.SOCK_STREAM) as s:
            try:
                s.bind(("127.0.0.1", port))
                return port
            except OSError:
                continue
    raise RuntimeError("No free localhost TCP port available")


def machine_summary() -> str:
    sys_name = platform.system()
    mach = platform.machine()
    cpus = os.cpu_count() or 1
    return f"{sys_name} {mach} ({cpus} vCPU)"


def default_pg_admin_url() -> str:
    return (
        os.environ.get("PILOT_PG_ADMIN_URL")
        or os.environ.get("TEST_DATABASE_URL")
        or os.environ.get("DATABASE_URL")
        or "postgresql://postgres:postgres@127.0.0.1:5432/postgres"
    )


def replace_pg_db_name(db_url: str, new_db: str) -> str:
    parsed = urlparse(db_url)
    return urlunparse(parsed._replace(path=f"/{new_db}"))


def _load_libpq() -> ctypes.CDLL:
    candidates = [
        "libpq.so.5",
        "libpq.so",
        "/usr/lib/x86_64-linux-gnu/libpq.so.5",
        "/usr/lib/aarch64-linux-gnu/libpq.so.5",
        "libpq.5.dylib",
        "/opt/homebrew/opt/libpq/lib/libpq.5.dylib",
    ]
    found = ctypes.util.find_library("pq")
    if found:
        candidates.insert(0, found)
    last_err: Exception | None = None
    for name in candidates:
        try:
            lib = ctypes.CDLL(name)
            lib.PQconnectdb.argtypes = [ctypes.c_char_p]
            lib.PQconnectdb.restype = ctypes.c_void_p
            lib.PQstatus.argtypes = [ctypes.c_void_p]
            lib.PQstatus.restype = ctypes.c_int
            lib.PQerrorMessage.argtypes = [ctypes.c_void_p]
            lib.PQerrorMessage.restype = ctypes.c_char_p
            lib.PQexec.argtypes = [ctypes.c_void_p, ctypes.c_char_p]
            lib.PQexec.restype = ctypes.c_void_p
            lib.PQresultStatus.argtypes = [ctypes.c_void_p]
            lib.PQresultStatus.restype = ctypes.c_int
            lib.PQresultErrorMessage.argtypes = [ctypes.c_void_p]
            lib.PQresultErrorMessage.restype = ctypes.c_char_p
            lib.PQntuples.argtypes = [ctypes.c_void_p]
            lib.PQntuples.restype = ctypes.c_int
            lib.PQnfields.argtypes = [ctypes.c_void_p]
            lib.PQnfields.restype = ctypes.c_int
            lib.PQgetvalue.argtypes = [ctypes.c_void_p, ctypes.c_int, ctypes.c_int]
            lib.PQgetvalue.restype = ctypes.c_char_p
            lib.PQclear.argtypes = [ctypes.c_void_p]
            lib.PQclear.restype = None
            lib.PQfinish.argtypes = [ctypes.c_void_p]
            lib.PQfinish.restype = None
            return lib
        except OSError as exc:
            last_err = exc
    raise RuntimeError(f"Could not load libpq shared library: {last_err}")


def pg_exec_sql(db_url: str, sql: str) -> list[list[str]]:
    """Execute SQL against PostgreSQL via psql if available, otherwise native libpq via ctypes."""
    psql_bin = shutil.which("psql")
    if psql_bin:
        res = run_cmd(
            [psql_bin, db_url, "-v", "ON_ERROR_STOP=1", "-At", "-F", "\t", "-c", sql],
            check=True,
        )
        rows: list[list[str]] = []
        for line in res.stdout.splitlines():
            if line:
                rows.append(line.split("\t"))
        return rows

    lib = _load_libpq()
    conn = lib.PQconnectdb(db_url.encode("utf-8"))
    if not conn:
        raise RuntimeError("PQconnectdb returned NULL")
    try:
        # CONNECTION_OK == 0
        if lib.PQstatus(conn) != 0:
            err = lib.PQerrorMessage(conn).decode("utf-8", errors="replace").strip()
            raise RuntimeError(f"PostgreSQL connection failed: {err}")
        res_ptr = lib.PQexec(conn, sql.encode("utf-8"))
        if not res_ptr:
            err = lib.PQerrorMessage(conn).decode("utf-8", errors="replace").strip()
            raise RuntimeError(f"PQexec returned NULL: {err}")
        try:
            # PGRES_EMPTY_QUERY=0, PGRES_COMMAND_OK=1, PGRES_TUPLES_OK=2
            status = lib.PQresultStatus(res_ptr)
            if status not in (0, 1, 2):
                err = lib.PQresultErrorMessage(res_ptr).decode("utf-8", errors="replace").strip()
                raise RuntimeError(f"PostgreSQL query failed (status={status}): {err}")
            rows = []
            if status == 2:
                ntuples = lib.PQntuples(res_ptr)
                nfields = lib.PQnfields(res_ptr)
                for r in range(ntuples):
                    row = []
                    for c in range(nfields):
                        val = lib.PQgetvalue(res_ptr, r, c)
                        row.append(val.decode("utf-8", errors="replace") if val is not None else "")
                    rows.append(row)
            return rows
        finally:
            lib.PQclear(res_ptr)
    finally:
        lib.PQfinish(conn)


def create_temp_pg_database(admin_url: str, prefix: str = "haskavel_pilot") -> tuple[str, str]:
    safe_prefix = re.sub(r"[^a-z0-9_]", "_", prefix.lower())[:28]
    db_name = f"{safe_prefix}_{secrets.token_hex(4)}"
    maint_url = replace_pg_db_name(admin_url, "postgres")
    pg_exec_sql(maint_url, f'CREATE DATABASE "{db_name}"')
    return db_name, replace_pg_db_name(admin_url, db_name)


def drop_temp_pg_database(admin_url: str, db_name: str) -> None:
    maint_url = replace_pg_db_name(admin_url, "postgres")
    try:
        pg_exec_sql(
            maint_url,
            f"SELECT pg_terminate_backend(pid) FROM pg_stat_activity "
            f"WHERE datname = '{db_name}' AND pid <> pg_backend_pid()",
        )
    except Exception:
        pass
    try:
        pg_exec_sql(maint_url, f'DROP DATABASE IF EXISTS "{db_name}"')
    except Exception:
        pass


def sha256_text(text: str) -> str:
    return hashlib.sha256(text.encode("utf-8")).hexdigest()


def write_file(path: Path, content: str) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(content, encoding="utf-8")


def write_json(path: Path, data: Any) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(json.dumps(data, indent=2, sort_keys=True) + "\n", encoding="utf-8")


if __name__ == "__main__":
    if len(sys.argv) >= 2 and sys.argv[1] == "--pg-check":
        url = sys.argv[2] if len(sys.argv) >= 3 else default_pg_admin_url()
        out = pg_exec_sql(url, "SELECT version()")
        print(json.dumps({"ok": True, "version": out[0][0] if out else ""}, indent=2))
