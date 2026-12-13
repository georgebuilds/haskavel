#!/usr/bin/env python3
"""Audit Cabal plan.json for S3/cloud SDK isolation, optional driver isolation, MIT-compatible licenses, and freeze parity."""

from __future__ import annotations

import argparse
import hashlib
import json
import mmap
import os
import re
import subprocess
import sys
import tarfile
from pathlib import Path

CLOUD_DENY_PREFIXES = (
    "amazonka",
    "aws",
    "minio-hs",
    "gogol",
    "azure-",
    "hedis",
    "sendgrid",
    "mailgun",
    "postmark",
    "smtp-mail",
    "mime-mail",
)

NETWORK_CLIENT_DENY_PREFIXES = (
    "http-client",
    "http-client-tls",
    "tls",
    "connection",
    "crypton-connection",
    "jose",
    "jwt",
    "websockets",
)

WASM_DENY_PREFIXES = (
    "miso",
    "jsaddle",
    "ghc-experimental",
)

OPTIONAL_DRIVER_PREFIX = "haskavel-driver-"

PERMISSIVE_TOKENS = {
    "MIT",
    "BSD-2-Clause",
    "BSD-3-Clause",
    "BSD-4-Clause",
    "BSD2",
    "BSD3",
    "ISC",
    "Apache-2.0",
    "Apache",
    "0BSD",
    "Zlib",
    "BSL-1.0",
    "PublicDomain",
    "LicenseRef-PublicDomain",
    "Unlicense",
    "CC0-1.0",
}

BLOCKED_SUBSTRINGS = ("AGPL", "GPL", "LGPL", "AllRightsReserved")
CABAL_NAME_RE = re.compile(r"^\s*name\s*:\s*(\S+)\s*$", re.IGNORECASE | re.MULTILINE)
CABAL_VERSION_RE = re.compile(r"^\s*version\s*:\s*(\S+)\s*$", re.IGNORECASE | re.MULTILINE)
LICENSE_RE = re.compile(r"^\s*license\s*:\s*(.+?)\s*$", re.IGNORECASE | re.MULTILINE)
SHA256_HEX_RE = re.compile(r"^[0-9a-f]{64}$")
FREEZE_PIN_RE = re.compile(r"(?:^|[\s,])(?:any\.)?([A-Za-z0-9-]+)\s*==\s*([0-9]+(?:\.[0-9]+)*)")
INDEX_STATE_RE = re.compile(r"^\s*index-state\s*:\s*(.+?)\s*$", re.IGNORECASE | re.MULTILINE)


def parse_cabal_license(text: str) -> str | None:
    match = LICENSE_RE.search(text)
    return match.group(1).strip() if match else None


def sha256_file(path: Path) -> str:
    digest = hashlib.sha256()
    with path.open("rb") as fh:
        while True:
            chunk = fh.read(65536)
            if not chunk:
                break
            digest.update(chunk)
    return digest.hexdigest()


def resolve_source_repo_archive_license(
    src_root: Path, name: str, ver: str, expected_sha256: object
) -> str | None:
    if not isinstance(expected_sha256, str):
        return None
    expected_hex = expected_sha256.strip().lower()
    if not SHA256_HEX_RE.fullmatch(expected_hex) or not src_root.is_dir():
        return None

    expected_member = f"{name}-{ver}/{name}.cabal"
    matched_archives = 0
    matched_licenses: set[str] = set()

    for archive_path in sorted(src_root.glob("*.tar.gz")):
        if not archive_path.is_file():
            continue
        try:
            if sha256_file(archive_path) != expected_hex:
                continue
        except OSError:
            return None

        matched_archives += 1
        try:
            with tarfile.open(archive_path, "r:gz") as tar:
                top_cabal_members = []
                target_members = []
                for member in tar.getmembers():
                    if not member.isfile():
                        continue
                    norm = member.name.lstrip("./")
                    parts = Path(norm).parts
                    if not parts or ".." in parts or norm.startswith("/"):
                        return None
                    if len(parts) == 2 and parts[1].endswith(".cabal"):
                        top_cabal_members.append(norm)
                    if norm == expected_member:
                        target_members.append(member)

                if len(target_members) != 1 or top_cabal_members != [expected_member]:
                    return None

                extracted = tar.extractfile(target_members[0])
                if extracted is None:
                    return None
                manifest_text = extracted.read().decode("utf-8")
        except (tarfile.TarError, OSError, UnicodeDecodeError):
            return None

        name_match = CABAL_NAME_RE.search(manifest_text)
        ver_match = CABAL_VERSION_RE.search(manifest_text)
        lic = parse_cabal_license(manifest_text)
        if (
            name_match is None
            or ver_match is None
            or name_match.group(1) != name
            or ver_match.group(1) != ver
            or not lic
        ):
            return None
        matched_licenses.add(lic)

    if matched_archives == 0 or len(matched_licenses) != 1:
        return None
    return next(iter(matched_licenses))


def parse_freeze_constraints(path: Path) -> tuple[dict[str, str], str | None]:
    text = path.read_text(encoding="utf-8")
    pins: dict[str, str] = {}
    for match in FREEZE_PIN_RE.finditer(text):
        pins[match.group(1)] = match.group(2)
    index_match = INDEX_STATE_RE.search(text)
    index_state = index_match.group(1).strip() if index_match else None
    return pins, index_state


def check_freeze_parity(file_a: Path, file_b: Path) -> int:
    pins_a, idx_a = parse_freeze_constraints(file_a)
    pins_b, idx_b = parse_freeze_constraints(file_b)

    shared_keys = sorted(set(pins_a) & set(pins_b))
    mismatches: list[tuple[str, str, str]] = []
    for pkg in shared_keys:
        if pins_a[pkg] != pins_b[pkg]:
            mismatches.append((pkg, pins_a[pkg], pins_b[pkg]))

    index_mismatch = idx_a is not None and idx_b is not None and idx_a != idx_b

    print(
        f"Freeze parity: {len(shared_keys)} shared constraints checked "
        f"({file_a} has {len(pins_a)}, {file_b} has {len(pins_b)})"
    )
    if index_mismatch:
        print(
            f"FAIL: index-state mismatch: {file_a} has '{idx_a}' vs {file_b} has '{idx_b}'",
            file=sys.stderr,
        )
    if mismatches:
        for pkg, ver_a, ver_b in mismatches:
            print(
                f"FAIL: version drift for '{pkg}': {file_a} pins {ver_a} vs {file_b} pins {ver_b}",
                file=sys.stderr,
            )
    if index_mismatch or mismatches:
        return 1
    print("Freeze parity: OK (0 mismatches)")
    return 0


def query_ghc_pkg_bulk(
    ghc_pkg: str, package_db: str | None, fields: tuple[str, ...]
) -> list[dict[str, str]]:
    cmd = [ghc_pkg]
    if package_db:
        cmd.extend(["--no-user-package-db", "--package-db", package_db])
    else:
        cmd.append("--global")
    cmd.extend(["field", "*", ",".join(fields)])
    try:
        proc = subprocess.run(cmd, capture_output=True, text=True, check=False)
    except FileNotFoundError:
        return []
    if proc.returncode != 0 or not proc.stdout.strip():
        return []

    records: list[dict[str, str]] = []
    current: dict[str, str] = {}
    last_field: str | None = None
    field_set = set(fields)

    for raw_line in proc.stdout.splitlines():
        if raw_line.strip() == "---":
            if current:
                records.append(current)
                current = {}
                last_field = None
            continue
        if raw_line[:1].isspace():
            if last_field is not None:
                cont = raw_line.strip()
                if cont:
                    prev = current.get(last_field, "")
                    current[last_field] = f"{prev} {cont}".strip()
            continue
        if ":" in raw_line:
            key, val = raw_line.split(":", 1)
            key = key.strip().lower()
            val = val.strip()
            if key in field_set:
                if key in current:
                    records.append(current)
                    current = {}
                current[key] = val
                last_field = key
            else:
                last_field = None

    if current:
        records.append(current)
    return records


def detect_store_dir() -> Path | None:
    env_store = os.environ.get("CABAL_STORE_DIR")
    if env_store:
        p = Path(env_store)
        if p.is_dir():
            return p

    try:
        proc = subprocess.run(
            ["cabal", "-v0", "path", "--store-dir"], capture_output=True, text=True, check=False
        )
    except FileNotFoundError:
        proc = None
    if proc is not None and proc.returncode == 0 and proc.stdout.strip():
        p = Path(proc.stdout.strip().splitlines()[-1].strip())
        if p.is_dir():
            return p

    xdg_state = Path(os.environ.get("XDG_STATE_HOME", Path.home() / ".local" / "state"))
    cabal_dir = Path(os.environ.get("CABAL_DIR", Path.home() / ".cabal"))
    for candidate in (xdg_state / "cabal" / "store", cabal_dir / "store"):
        if candidate.is_dir():
            return candidate
    return None


def load_hackage_licenses_mmap(
    index_tar: Path, needed: dict[tuple[str, str], str | None]
) -> dict[tuple[str, str], str]:
    resolved: dict[tuple[str, str], str] = {}
    if not needed or index_tar.suffix != ".tar" or not index_tar.is_file():
        return resolved
    file_size = index_tar.stat().st_size
    if file_size == 0:
        return resolved

    with index_tar.open("rb") as fh, mmap.mmap(fh.fileno(), 0, access=mmap.ACCESS_READ) as mm:
        for key, expected_sha in needed.items():
            name, ver = key
            member_path = f"{name}/{ver}/{name}.cabal".encode("utf-8")
            if len(member_path) >= 100:
                continue
            needle = member_path + b"\x00"
            search_end = file_size
            fallback_lic: str | None = None
            while search_end > 0:
                pos = mm.rfind(needle, 0, search_end)
                if pos == -1:
                    break
                search_end = pos
                if pos % 512 != 0 or pos + 512 > file_size:
                    continue
                size_field = mm[pos + 124 : pos + 136].rstrip(b"\x00 ").strip()
                if not size_field:
                    continue
                try:
                    entry_size = int(size_field, 8)
                except ValueError:
                    continue
                data_start = pos + 512
                data_end = data_start + entry_size
                if data_end > file_size:
                    continue
                data = mm[data_start:data_end]
                lic = parse_cabal_license(data.decode("utf-8", errors="replace"))
                if not lic:
                    continue
                if expected_sha is None or hashlib.sha256(data).hexdigest() == expected_sha:
                    resolved[key] = lic
                    break
                if fallback_lic is None:
                    fallback_lic = lic
            if key not in resolved and fallback_lic is not None:
                resolved[key] = fallback_lic
    return resolved


def load_hackage_licenses(
    index_tar: Path, needed: dict[tuple[str, str], str | None]
) -> dict[tuple[str, str], str]:
    resolved: dict[tuple[str, str], str] = {}
    if not needed or not index_tar.is_file():
        return resolved
    resolved.update(load_hackage_licenses_mmap(index_tar, needed))
    remaining = {k: v for k, v in needed.items() if k not in resolved}
    if not remaining:
        return resolved
    target_paths = {f"{name}/{ver}/{name}.cabal": (name, ver) for (name, ver) in remaining}
    mode = "r:gz" if index_tar.suffix == ".gz" else "r:*"
    with tarfile.open(index_tar, mode) as tar:
        for member in tar:
            key = target_paths.get(member.name)
            if key is None or not member.isfile():
                continue
            raw = tar.extractfile(member)
            if raw is None:
                continue
            data = raw.read()
            lic = parse_cabal_license(data.decode("utf-8", errors="replace"))
            if not lic:
                continue
            expected_sha = remaining[key]
            if expected_sha is None or hashlib.sha256(data).hexdigest() == expected_sha:
                resolved[key] = lic
            elif key not in resolved:
                resolved[key] = lic
    return resolved


def classify_license(expr: str, allow_mpl: bool) -> tuple[bool, str]:
    if not expr or expr.upper() in {"NONE", "UNKNOWN"}:
        return False, "missing or unknown license"
    for bad in BLOCKED_SUBSTRINGS:
        if bad.lower() in expr.lower():
            return False, f"copyleft or restricted token '{bad}'"
    if "MPL" in expr.upper() and not allow_mpl:
        return False, "MPL weak-copyleft disallowed in minimum starter"

    allowed = set(PERMISSIVE_TOKENS)
    if allow_mpl:
        allowed.add("MPL-2.0")

    # Strip SPDX WITH exception clauses only if base license is permissive
    cleaned = re.sub(r"\bWITH\s+[A-Za-z0-9._-]+", "", expr)
    or_branches = [part.strip(" ()") for part in re.split(r"\bOR\b", cleaned)]
    for branch in or_branches:
        and_tokens = [tok.strip(" ()") for tok in re.split(r"\bAND\b", branch) if tok.strip(" ()")]
        if and_tokens and all(tok in allowed for tok in and_tokens):
            return True, "permissive"
    return False, f"unrecognized license expression '{expr}'"


def find_index_tar() -> Path:
    xdg_cache = Path(os.environ.get("XDG_CACHE_HOME", Path.home() / ".cache")) / "cabal"
    cabal_dir = Path(os.environ.get("CABAL_DIR", Path.home() / ".cabal"))
    roots: list[Path] = [xdg_cache / "packages", cabal_dir / "packages"]
    proc = subprocess.run(
        ["cabal", "-v0", "path", "--remote-repo-cache"],
        capture_output=True,
        text=True,
        check=False,
    )
    if proc.returncode == 0 and proc.stdout.strip():
        remote_cache = Path(proc.stdout.strip().splitlines()[-1].strip())
        if remote_cache not in roots:
            roots.insert(0, remote_cache)
    for root in roots:
        for pattern in ("*/01-index.tar", "*/01-index.tar.gz"):
            candidates = sorted(root.glob(pattern))
            if candidates:
                return candidates[0]
    return xdg_cache / "packages/hackage.haskell.org/01-index.tar"


def audit_plan(args: argparse.Namespace) -> int:
    plan = json.loads(args.plan.read_text(encoding="utf-8"))
    compiler_id = plan["compiler-id"]
    units = plan.get("install-plan", [])

    store_dir = args.store_dir or detect_store_dir()
    store_pkg_db: str | None = None
    if store_dir:
        for candidate_db in (
            store_dir / compiler_id / "package.db",
            *sorted(store_dir.glob(f"*{compiler_id}*/package.db")),
        ):
            if candidate_db.exists():
                store_pkg_db = str(candidate_db)
                break

    global_by_id: dict[str, str] = {}
    global_by_name: dict[str, str] = {}
    for rec in query_ghc_pkg_bulk(args.ghc_pkg, None, ("id", "name", "license")):
        lic_val = rec.get("license")
        if not lic_val:
            continue
        if "id" in rec:
            global_by_id[rec["id"]] = lic_val
        if "name" in rec and rec["name"] not in global_by_name:
            global_by_name[rec["name"]] = lic_val

    store_by_id: dict[str, str] = {}
    store_by_nv: dict[tuple[str, str], str] = {}
    if store_pkg_db:
        for rec in query_ghc_pkg_bulk(
            args.ghc_pkg, store_pkg_db, ("id", "name", "version", "license")
        ):
            lic_val = rec.get("license")
            if not lic_val:
                continue
            if "id" in rec:
                store_by_id[rec["id"]] = lic_val
            if "name" in rec and "version" in rec:
                store_by_nv.setdefault((rec["name"], rec["version"]), lic_val)

    packages_in_order: list[dict[str, object]] = []
    packages_by_id: dict[str, dict[str, object]] = {}
    for unit in units:
        name = unit["pkg-name"]
        ver = unit["pkg-version"]
        pkg_id = f"{name}-{ver}"
        entry = packages_by_id.get(pkg_id)
        if entry is None:
            entry = {
                "pkg_id": pkg_id,
                "name": name,
                "ver": ver,
                "type": unit["type"],
                "pkg_src": unit.get("pkg-src", {}),
                "unit_ids": [unit["id"]],
                "pkg_cabal_sha256": unit.get("pkg-cabal-sha256"),
                "pkg_src_sha256": unit.get("pkg-src-sha256"),
                "ambiguous_source": False,
                "license": None,
            }
            packages_by_id[pkg_id] = entry
            packages_in_order.append(entry)
        else:
            unit_ids = entry["unit_ids"]
            assert isinstance(unit_ids, list)
            unit_ids.append(unit["id"])
            if (
                unit.get("pkg-src", {}) != entry["pkg_src"]
                or unit.get("pkg-src-sha256") != entry["pkg_src_sha256"]
            ):
                entry["ambiguous_source"] = True

    unresolved: dict[tuple[str, str], str | None] = {}
    for entry in packages_in_order:
        name = str(entry["name"])
        ver = str(entry["ver"])
        utype = str(entry["type"])
        pkg_src = entry["pkg_src"]
        assert isinstance(pkg_src, dict)
        unit_ids = entry["unit_ids"]
        assert isinstance(unit_ids, list)

        lic: str | None = None
        if utype == "pre-existing":
            for uid in unit_ids:
                lic = global_by_id.get(uid)
                if lic:
                    break
            if not lic:
                lic = global_by_name.get(name)
        elif pkg_src.get("type") == "local":
            raw_path = Path(pkg_src["path"])
            local_dir = (
                raw_path
                if raw_path.is_absolute()
                else (args.plan.parent.parent.parent / raw_path).resolve()
            )
            if not local_dir.exists():
                local_dir = raw_path.resolve()
            cabal_files = list(local_dir.glob("*.cabal"))
            if cabal_files:
                lic = parse_cabal_license(cabal_files[0].read_text(encoding="utf-8"))
        elif pkg_src.get("type") == "source-repo":
            if not entry["ambiguous_source"]:
                uid_licenses = {
                    resolved
                    for uid in unit_ids
                    for resolved in (store_by_id.get(uid) or global_by_id.get(uid),)
                    if resolved
                }
                if len(uid_licenses) == 1:
                    lic = next(iter(uid_licenses))
                elif len(uid_licenses) == 0:
                    lic = resolve_source_repo_archive_license(
                        src_root=args.plan.parent.parent / "src",
                        name=name,
                        ver=ver,
                        expected_sha256=entry["pkg_src_sha256"],
                    )
        else:
            for uid in unit_ids:
                lic = store_by_id.get(uid) or global_by_id.get(uid)
                if lic:
                    break
            if not lic:
                lic = store_by_nv.get((name, ver))

        entry["license"] = lic
        if not lic and pkg_src.get("type") == "repo-tar":
            sha = entry["pkg_cabal_sha256"]
            unresolved[(name, ver)] = str(sha) if sha is not None else None

    hackage_map = load_hackage_licenses(find_index_tar(), unresolved) if unresolved else {}

    cloud_hits: list[str] = []
    network_client_hits: list[str] = []
    wasm_hits: list[str] = []
    optional_driver_hits: list[str] = []
    license_failures: list[dict[str, str]] = []
    license_counts: dict[str, int] = {}
    seen_packages: dict[str, dict[str, str]] = {}

    for entry in packages_in_order:
        pkg_id = str(entry["pkg_id"])
        name = str(entry["name"])
        ver = str(entry["ver"])
        utype = str(entry["type"])

        if any(name.startswith(prefix) for prefix in CLOUD_DENY_PREFIXES):
            cloud_hits.append(pkg_id)

        if any(name == prefix or name.startswith(prefix + "-") for prefix in NETWORK_CLIENT_DENY_PREFIXES):
            network_client_hits.append(pkg_id)

        if any(name == prefix or name.startswith(prefix + "-") for prefix in WASM_DENY_PREFIXES):
            wasm_hits.append(pkg_id)

        if name.startswith(OPTIONAL_DRIVER_PREFIX):
            optional_driver_hits.append(pkg_id)

        lic = entry["license"]
        if not isinstance(lic, str) or not lic:
            lic = hackage_map.get((name, ver))

        lic_str = lic or "UNKNOWN"
        ok, reason = classify_license(lic_str, allow_mpl=args.allow_mpl)
        license_counts[lic_str] = license_counts.get(lic_str, 0) + 1
        seen_packages[pkg_id] = {
            "type": utype,
            "license": lic_str,
            "status": "ok" if ok else reason,
        }
        if not ok:
            license_failures.append({"package": pkg_id, "license": lic_str, "reason": reason})

    allow_wasm = getattr(args, "allow_wasm", False)
    passed = (
        (args.allow_cloud or (not cloud_hits and not network_client_hits and not optional_driver_hits))
        and (allow_wasm or not wasm_hits)
        and not license_failures
    )

    report = {
        "compiler_id": compiler_id,
        "os": plan.get("os"),
        "arch": plan.get("arch"),
        "distinct_packages": len(seen_packages),
        "pre_existing_packages": sum(
            1 for v in seen_packages.values() if v["type"] == "pre-existing"
        ),
        "configured_packages": sum(
            1 for v in seen_packages.values() if v["type"] != "pre-existing"
        ),
        "cloud_sdk_hits": sorted(cloud_hits),
        "network_client_hits": sorted(network_client_hits),
        "wasm_hits": sorted(wasm_hits),
        "optional_driver_hits": sorted(optional_driver_hits),
        "license_counts": dict(sorted(license_counts.items())),
        "license_failures": license_failures,
        "passed": passed,
    }

    if args.json_out:
        args.json_out.parent.mkdir(parents=True, exist_ok=True)
        args.json_out.write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")

    print(f"Compiler: {compiler_id} ({report['os']}/{report['arch']})")
    print(
        f"Packages: {report['distinct_packages']} total "
        f"({report['configured_packages']} configured, {report['pre_existing_packages']} boot)"
    )
    print(f"Cloud/S3 packages found: {len(cloud_hits)}")
    print(f"Network client packages found: {len(network_client_hits)}")
    print(f"WASM/Miso packages found: {len(wasm_hits)}")
    print(f"Optional driver packages found: {len(optional_driver_hits)}")
    print(f"License distribution: {json.dumps(report['license_counts'])}")
    if cloud_hits and not args.allow_cloud:
        print(f"FAIL: Cloud SDK packages entered plan: {', '.join(cloud_hits)}", file=sys.stderr)
    if network_client_hits and not args.allow_cloud:
        print(
            f"FAIL: Network client packages entered default plan: {', '.join(network_client_hits)}",
            file=sys.stderr,
        )
    if wasm_hits and not allow_wasm:
        print(
            f"FAIL: WASM/Miso packages entered plan: {', '.join(wasm_hits)}",
            file=sys.stderr,
        )
    if optional_driver_hits and not args.allow_cloud:
        print(
            f"FAIL: Optional driver packages entered plan: {', '.join(optional_driver_hits)}",
            file=sys.stderr,
        )
    if license_failures:
        for item in license_failures:
            print(
                f"FAIL: {item['package']} has {item['license']} ({item['reason']})",
                file=sys.stderr,
            )

    return 0 if report["passed"] else 1


def run_selftest() -> int:
    """Verify negative probes for network-client and WASM deny lists."""
    import tempfile

    failures: list[str] = []

    def probe(pkg_name: str, pkg_ver: str, allow_cloud: bool, allow_wasm: bool) -> int:
        with tempfile.TemporaryDirectory(prefix="haskavel-audit-selftest-") as tmp:
            tmp_path = Path(tmp)
            pkg_dir = tmp_path / pkg_name
            pkg_dir.mkdir(parents=True, exist_ok=True)
            (pkg_dir / f"{pkg_name}.cabal").write_text(
                f"cabal-version: 3.4\nname: {pkg_name}\nversion: {pkg_ver}\nlicense: BSD-3-Clause\n",
                encoding="utf-8",
            )
            plan_path = tmp_path / "plan.json"
            plan_doc = {
                "compiler-id": "ghc-9.10.3",
                "os": "linux",
                "arch": "x86_64",
                "install-plan": [
                    {
                        "id": f"{pkg_name}-{pkg_ver}-inplace",
                        "type": "configured",
                        "pkg-name": pkg_name,
                        "pkg-version": pkg_ver,
                        "pkg-src": {"type": "local", "path": str(pkg_dir)},
                    }
                ],
            }
            plan_path.write_text(json.dumps(plan_doc), encoding="utf-8")
            ns = argparse.Namespace(
                plan=plan_path,
                store_dir=None,
                ghc_pkg="ghc-pkg",
                forbid_cloud=True,
                allow_cloud=allow_cloud,
                allow_mpl=False,
                allow_wasm=allow_wasm,
                json_out=None,
            )
            return audit_plan(ns)

    for forbidden_default in ("http-client", "tls", "jose", "miso", "jsaddle"):
        if probe(forbidden_default, "1.0.0", allow_cloud=False, allow_wasm=False) == 0:
            failures.append(f"Default plan unexpectedly allowed forbidden package '{forbidden_default}'")

    if probe("miso", "1.15.0.0", allow_cloud=True, allow_wasm=False) == 0:
        failures.append("Drivers plan (--allow-cloud) unexpectedly allowed WASM package 'miso'")

    if probe("http-client", "0.7.19", allow_cloud=True, allow_wasm=False) != 0:
        failures.append("Drivers plan (--allow-cloud) unexpectedly rejected 'http-client'")

    if probe("miso", "1.15.0.0", allow_cloud=False, allow_wasm=True) != 0:
        failures.append("WASM plan (--allow-wasm) unexpectedly rejected 'miso'")

    def write_source_archive(
        archive_path: Path, pkg_name: str, pkg_ver: str, cabal_body: str
    ) -> str:
        import io

        member_name = f"{pkg_name}-{pkg_ver}/{pkg_name}.cabal"
        raw = cabal_body.encode("utf-8")
        with tarfile.open(archive_path, "w:gz") as tar:
            info = tarfile.TarInfo(name=member_name)
            info.size = len(raw)
            tar.addfile(info, io.BytesIO(raw))
        return sha256_file(archive_path)

    with tempfile.TemporaryDirectory(prefix="haskavel-audit-srcrepo-") as tmp:
        tmp_path = Path(tmp)
        build_dir = tmp_path / "dist-newstyle"
        cache_dir = build_dir / "cache"
        src_dir = build_dir / "src"
        empty_store = tmp_path / "empty-store"
        cache_dir.mkdir(parents=True)
        src_dir.mkdir(parents=True)
        empty_store.mkdir(parents=True)

        # Earlier-sorting checkout and archive carry GPL-3.0-only, while selected checkout is MIT.
        early_dir = src_dir / "auditlib-0000000000000000"
        early_dir.mkdir()
        (early_dir / "auditlib.cabal").write_text(
            "cabal-version: 3.0\nname: auditlib\nversion: 1.0.0\nlicense: GPL-3.0-only\n",
            encoding="utf-8",
        )
        early_sha = write_source_archive(
            src_dir / "auditlib-0000000000000000-auditlib-1.0.0.tar.gz",
            "auditlib",
            "1.0.0",
            "cabal-version: 3.0\nname: auditlib\nversion: 1.0.0\nlicense: BSD-3-Clause\n",
        )
        selected_dir = src_dir / "auditlib-ffffffffffffffff"
        selected_dir.mkdir()
        (selected_dir / "auditlib.cabal").write_text(
            "cabal-version: 3.0\nname: auditlib\nversion: 1.0.0\nlicense: MIT\n",
            encoding="utf-8",
        )
        selected_sha = write_source_archive(
            src_dir / "auditlib-ffffffffffffffff-auditlib-1.0.0.tar.gz",
            "auditlib",
            "1.0.0",
            "cabal-version: 3.0\nname: auditlib\nversion: 1.0.0\nlicense: MIT\n",
        )
        assert early_sha != selected_sha

        def run_srcrepo_audit(units_list: list[dict[str, object]]) -> tuple[int, dict[str, object]]:
            plan_path = cache_dir / "plan.json"
            report_path = tmp_path / "report.json"
            plan_path.write_text(
                json.dumps(
                    {
                        "compiler-id": "ghc-9.10.3",
                        "os": "linux",
                        "arch": "x86_64",
                        "install-plan": units_list,
                    }
                ),
                encoding="utf-8",
            )
            ns = argparse.Namespace(
                plan=plan_path,
                store_dir=empty_store,
                ghc_pkg="ghc-pkg",
                forbid_cloud=True,
                allow_cloud=False,
                allow_mpl=False,
                allow_wasm=False,
                json_out=report_path,
            )
            rc = audit_plan(ns)
            return rc, json.loads(report_path.read_text(encoding="utf-8"))

        base_src = {
            "type": "source-repo",
            "source-repo": {"type": "git", "location": "https://example.invalid/auditlib.git", "tag": "rev-b"},
        }
        rc_ok, rep_ok = run_srcrepo_audit(
            [
                {
                    "id": "auditlib-1.0.0-selected",
                    "type": "configured",
                    "pkg-name": "auditlib",
                    "pkg-version": "1.0.0",
                    "pkg-src": base_src,
                    "pkg-src-sha256": selected_sha,
                }
            ]
        )
        if rc_ok != 0 or rep_ok.get("license_counts") != {"MIT": 1}:
            failures.append(
                f"Two-checkout source-repo probe misattributed license: rc={rc_ok}, counts={rep_ok.get('license_counts')}"
            )

        # Missing pkg-src-sha256 must stay unresolved even when unpacked checkouts exist.
        rc_no_sha, rep_no_sha = run_srcrepo_audit(
            [
                {
                    "id": "auditlib-1.0.0-nosha",
                    "type": "configured",
                    "pkg-name": "auditlib",
                    "pkg-version": "1.0.0",
                    "pkg-src": base_src,
                }
            ]
        )
        if rc_no_sha == 0 or rep_no_sha.get("license_counts") != {"UNKNOWN": 1}:
            failures.append("Missing pkg-src-sha256 unexpectedly resolved a license")

        # Mismatched pkg-src-sha256 must fail closed without falling back to other archives or directories.
        rc_bad_sha, rep_bad_sha = run_srcrepo_audit(
            [
                {
                    "id": "auditlib-1.0.0-badsha",
                    "type": "configured",
                    "pkg-name": "auditlib",
                    "pkg-version": "1.0.0",
                    "pkg-src": base_src,
                    "pkg-src-sha256": "0" * 64,
                }
            ]
        )
        if rc_bad_sha == 0 or rep_bad_sha.get("license_counts") != {"UNKNOWN": 1}:
            failures.append("Mismatched pkg-src-sha256 unexpectedly resolved a license")

        # Conflicting pkg-src-sha256 across two units of the same package-version must fail closed.
        rc_ambig, rep_ambig = run_srcrepo_audit(
            [
                {
                    "id": "auditlib-1.0.0-u1",
                    "type": "configured",
                    "pkg-name": "auditlib",
                    "pkg-version": "1.0.0",
                    "pkg-src": base_src,
                    "pkg-src-sha256": selected_sha,
                },
                {
                    "id": "auditlib-1.0.0-u2",
                    "type": "configured",
                    "pkg-name": "auditlib",
                    "pkg-version": "1.0.0",
                    "pkg-src": base_src,
                    "pkg-src-sha256": early_sha,
                },
            ]
        )
        if rc_ambig == 0 or rep_ambig.get("license_counts") != {"UNKNOWN": 1}:
            failures.append("Ambiguous multi-unit source-repo digests unexpectedly resolved a license")

        # Mismatched version inside an otherwise hash-matched archive must fail closed.
        mismatch_ver_sha = write_source_archive(
            src_dir / "auditlib-badver-auditlib-1.0.0.tar.gz",
            "auditlib",
            "1.0.0",
            "cabal-version: 3.0\nname: auditlib\nversion: 2.0.0\nlicense: MIT\n",
        )
        rc_badver, rep_badver = run_srcrepo_audit(
            [
                {
                    "id": "auditlib-1.0.0-badver",
                    "type": "configured",
                    "pkg-name": "auditlib",
                    "pkg-version": "1.0.0",
                    "pkg-src": base_src,
                    "pkg-src-sha256": mismatch_ver_sha,
                }
            ]
        )
        if rc_badver == 0 or rep_badver.get("license_counts") != {"UNKNOWN": 1}:
            failures.append("Archive manifest version mismatch unexpectedly resolved a license")

    if failures:
        for err in failures:
            print(f"SELFTEST FAIL: {err}", file=sys.stderr)
        return 1
    print("audit-plan selftest passed: 13/13 isolation and source-identity probes verified")
    return 0


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--plan", type=Path, default=None, help="Path to dist-newstyle/cache/plan.json")
    ap.add_argument(
        "--store-dir", type=Path, default=None, help="Optional isolated Cabal store directory"
    )
    ap.add_argument("--ghc-pkg", default="ghc-pkg", help="ghc-pkg executable matching compiler-id")
    ap.add_argument(
        "--forbid-cloud", action="store_true", default=True, help="Fail if cloud/S3 SDKs appear"
    )
    ap.add_argument(
        "--allow-cloud",
        action="store_true",
        help="Allow cloud/S3 SDKs, network clients, and optional drivers (for cabal.project.drivers)",
    )
    ap.add_argument(
        "--allow-mpl", action="store_true", help="Allow MPL-2.0 (for optional S3 overlay only)"
    )
    ap.add_argument(
        "--allow-wasm",
        action="store_true",
        help="Allow WASM/Miso packages (for isolated WASM Cabal overlays only)",
    )
    ap.add_argument("--json-out", type=Path, default=None, help="Write structured audit report JSON")
    ap.add_argument(
        "--check-freeze-parity",
        nargs=2,
        metavar=("FILE_A", "FILE_B"),
        type=Path,
        default=None,
        help="Verify every shared constraint key pins the exact same version in both freeze files",
    )
    ap.add_argument(
        "--selftest",
        action="store_true",
        help="Run built-in negative probes verifying network-client and WASM deny lists",
    )
    args = ap.parse_args()

    if args.selftest:
        return run_selftest()

    if args.plan is None and args.check_freeze_parity is None:
        ap.error("Provide --plan, --check-freeze-parity, --selftest, or a combination.")

    rc = 0
    if args.plan is not None:
        rc = max(rc, audit_plan(args))
    if args.check_freeze_parity is not None:
        file_a, file_b = args.check_freeze_parity
        rc = max(rc, check_freeze_parity(file_a, file_b))
    return rc


if __name__ == "__main__":
    sys.exit(main())
