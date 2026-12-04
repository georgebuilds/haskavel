#!/usr/bin/env python3
"""Audit Cabal plan.json for S3/cloud SDK isolation, optional driver isolation, MIT-compatible licenses, and freeze parity."""

from __future__ import annotations

import argparse
import hashlib
import json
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
)

OPTIONAL_DRIVER_PREFIX = "laravel-hs-driver-"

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
    "Unlicense",
    "CC0-1.0",
}

BLOCKED_SUBSTRINGS = ("AGPL", "GPL", "LGPL", "AllRightsReserved")
LICENSE_RE = re.compile(r"^\s*license\s*:\s*(.+?)\s*$", re.IGNORECASE | re.MULTILINE)
FREEZE_PIN_RE = re.compile(r"(?:^|[\s,])(?:any\.)?([A-Za-z0-9-]+)\s*==\s*([0-9]+(?:\.[0-9]+)*)")
INDEX_STATE_RE = re.compile(r"^\s*index-state\s*:\s*(.+?)\s*$", re.IGNORECASE | re.MULTILINE)


def parse_cabal_license(text: str) -> str | None:
    match = LICENSE_RE.search(text)
    return match.group(1).strip() if match else None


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


def query_ghc_pkg(ghc_pkg: str, package_db: str | None, key: str) -> str | None:
    cmd = [ghc_pkg]
    if package_db:
        cmd.extend(["--package-db", package_db])
    else:
        cmd.append("--global")
    cmd.extend(["field", key, "license", "--simple-output"])
    proc = subprocess.run(cmd, capture_output=True, text=True, check=False)
    if proc.returncode == 0 and proc.stdout.strip():
        return proc.stdout.strip().splitlines()[0].strip()
    return None


def load_hackage_licenses(
    index_tar: Path, needed: dict[tuple[str, str], str | None]
) -> dict[tuple[str, str], str]:
    resolved: dict[tuple[str, str], str] = {}
    if not needed or not index_tar.is_file():
        return resolved
    target_paths = {f"{name}/{ver}/{name}.cabal": (name, ver) for (name, ver) in needed}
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
            expected_sha = needed[key]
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
    for root in (xdg_cache, cabal_dir):
        for pattern in ("packages/*/01-index.tar", "packages/*/01-index.tar.gz"):
            candidates = sorted(root.glob(pattern))
            if candidates:
                return candidates[0]
    return xdg_cache / "packages/hackage.haskell.org/01-index.tar"


def audit_plan(args: argparse.Namespace) -> int:
    plan = json.loads(args.plan.read_text(encoding="utf-8"))
    compiler_id = plan["compiler-id"]
    units = plan.get("install-plan", [])

    store_pkg_db: str | None = None
    if args.store_dir:
        for candidate_db in (
            args.store_dir / compiler_id / "package.db",
            *args.store_dir.glob(f"*{compiler_id}*/package.db"),
        ):
            if candidate_db.exists():
                store_pkg_db = str(candidate_db)
                break

    hackage_needed: dict[tuple[str, str], str | None] = {}
    for unit in units:
        if unit.get("type") == "configured" and unit.get("pkg-src", {}).get("type") == "repo-tar":
            key = (unit["pkg-name"], unit["pkg-version"])
            hackage_needed[key] = unit.get("pkg-cabal-sha256")

    hackage_map = load_hackage_licenses(find_index_tar(), hackage_needed)

    cloud_hits: list[str] = []
    optional_driver_hits: list[str] = []
    license_failures: list[dict[str, str]] = []
    license_counts: dict[str, int] = {}
    seen_packages: dict[str, dict[str, str]] = {}

    for unit in units:
        name = unit["pkg-name"]
        ver = unit["pkg-version"]
        utype = unit["type"]
        pkg_id = f"{name}-{ver}"
        if pkg_id in seen_packages:
            continue

        if any(name.startswith(prefix) for prefix in CLOUD_DENY_PREFIXES):
            cloud_hits.append(pkg_id)

        if name.startswith(OPTIONAL_DRIVER_PREFIX):
            optional_driver_hits.append(pkg_id)

        lic: str | None = None
        pkg_src = unit.get("pkg-src", {})
        if utype == "pre-existing":
            lic = query_ghc_pkg(args.ghc_pkg, None, name)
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
        else:
            if store_pkg_db:
                lic = query_ghc_pkg(args.ghc_pkg, store_pkg_db, unit["id"])
            if not lic:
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

    passed = (
        (args.allow_cloud or (not cloud_hits and not optional_driver_hits))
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
    print(f"Optional driver packages found: {len(optional_driver_hits)}")
    print(f"License distribution: {json.dumps(report['license_counts'])}")
    if cloud_hits and not args.allow_cloud:
        print(f"FAIL: Cloud SDK packages entered plan: {', '.join(cloud_hits)}", file=sys.stderr)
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
        help="Allow cloud/S3 SDKs and optional drivers (for cabal.project.drivers)",
    )
    ap.add_argument(
        "--allow-mpl", action="store_true", help="Allow MPL-2.0 (for optional S3 overlay only)"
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
    args = ap.parse_args()

    if args.plan is None and args.check_freeze_parity is None:
        ap.error("Provide --plan, --check-freeze-parity, or both.")

    rc = 0
    if args.plan is not None:
        rc = max(rc, audit_plan(args))
    if args.check_freeze_parity is not None:
        file_a, file_b = args.check_freeze_parity
        rc = max(rc, check_freeze_parity(file_a, file_b))
    return rc


if __name__ == "__main__":
    sys.exit(main())
