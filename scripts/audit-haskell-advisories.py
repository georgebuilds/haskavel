#!/usr/bin/env python3
"""Compare a resolved Cabal plan with the upstream Haskell package advisory ranges."""

import argparse
import json
from pathlib import Path
import subprocess
import tempfile
import tomllib

DATABASE = "https://github.com/haskell/security-advisories.git"
REVISION = "ac780f23aac45f0eb24ad06a3c3288b2220d00c3"


def version(text):
    return tuple(int(part) for part in text.split("."))


def audit(plan_path, database, profile):
    published = sorted((database / "advisories/published").glob("*/*.md"))
    if not published:
        raise SystemExit("The advisory database contains no published records")
    plan = json.loads(plan_path.read_text())
    packages = {(p["pkg-name"], p["pkg-version"]) for p in plan["install-plan"]}
    names = {p["id"]: p["pkg-name"] for p in plan["install-plan"]}
    dependents = {}
    for package in plan["install-plan"]:
        components = [package, *package.get("components", {}).values()]
        for component in components:
            for dep in component.get("depends", []):
                dependents.setdefault(names[dep], set()).add(package["pkg-name"])
    blocked = []
    for path in published:
        metadata = path.read_text().split("```toml", 1)[1].split("```", 1)[0]
        advisory = tomllib.loads(metadata)
        for affected in advisory.get("affected", []):
            for name, selected in sorted(packages):
                if name != affected.get("package"):
                    continue
                if not any(version(r["introduced"]) <= version(selected)
                           and ("fixed" not in r or version(selected) < version(r["fixed"]))
                           for r in affected["versions"]):
                    continue
                issue = advisory["advisory"]["id"]
                disposition = None
                if (issue, name) == ("HSEC-2023-0007", "base"):
                    disposition = "Pinned GHC runtime. No fixed base is listed. Numeric.readFloat reachability remains under review."
                if ((issue, name) == ("HSEC-2026-0006", "Cabal")
                    and dependents.get(name, set()) <= {"cabal-doctest", "xml-conduit"}):
                    disposition = "Build-time configure step. Use isolated build inputs and review the configured toolchain."
                if (profile == "source-drivers" and (issue, name) == ("HSEC-2025-0002", "cryptonite")
                    and dependents.get(name, set()) <= {"minio-hs", "cryptonite-conduit"}):
                    disposition = "Source-only MinIO hashing dependency. S3 uses HMAC/SHA. The advisory concerns Ed25519 signing."
                print(f"{issue} {name} {selected}: {disposition or 'unresolved package advisory'}")
                if disposition is None:
                    blocked.append(f"{issue}/{name}")
    legacy = {name for name, _ in packages} & {"connection", "x509", "x509-store", "x509-validation"}
    if profile == "registry-drivers":
        legacy |= {name for name, _ in packages} & {"minio-hs", "cryptonite", "smtp-mail"}
        for package in plan["install-plan"]:
            source = package.get("pkg-src", {}).get("type")
            if source == "source-repo" or (source == "local" and not package["pkg-name"].startswith("haskavel-")):
                blocked.append(f"external source override/{package['pkg-name']}")
    if legacy or blocked:
        raise SystemExit(f"Release hold: legacy certificate dependencies {sorted(legacy)}, unresolved advisories {blocked}")
    print(f"Checked {len(packages)} package versions against {len(published)} published advisories for {profile}.")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--plan", type=Path, required=True)
    parser.add_argument("--profile", choices=["native", "registry-drivers", "source-drivers", "wasm"], required=True)
    parser.add_argument("--database", type=Path, help="Existing upstream advisory database checkout")
    args = parser.parse_args()
    if args.database:
        audit(args.plan, args.database, args.profile)
        return
    with tempfile.TemporaryDirectory() as scratch:
        repo = Path(scratch)
        subprocess.run(["git", "init", "--quiet", str(repo)], check=True)
        subprocess.run(["git", "-C", str(repo), "fetch", "--quiet", "--depth=1", DATABASE, REVISION], check=True)
        subprocess.run(["git", "-C", str(repo), "checkout", "--quiet", "--detach", "FETCH_HEAD"], check=True)
        audit(args.plan, repo, args.profile)


if __name__ == "__main__":
    main()
