#!/usr/bin/env python3
"""Verify release-tag readiness, version parity, standalone haskavel new output, Dockerfile pins, and changelogs."""

from __future__ import annotations

import argparse
import json
import re
import subprocess
import sys
import tempfile
from pathlib import Path
from typing import Any

FRAMEWORK_PACKAGES: tuple[tuple[str, str], ...] = (
    ("haskavel-contract", "packages/haskavel-contract"),
    ("haskavel-core", "packages/haskavel-core"),
    ("haskavel-inertia", "packages/haskavel-inertia"),
    ("haskavel-test", "packages/haskavel-test"),
    ("haskavel-cli", "packages/haskavel-cli"),
    ("haskavel-driver-s3", "packages/haskavel-driver-s3"),
    ("haskavel-driver-smtp", "packages/haskavel-driver-smtp"),
    ("haskavel-driver-redis", "packages/haskavel-driver-redis"),
    ("haskavel-oauth", "packages/haskavel-oauth"),
    ("haskavel-miso", "packages/haskavel-miso"),
)

CORE_SUBDIRS: tuple[str, ...] = (
    "packages/haskavel-contract",
    "packages/haskavel-core",
    "packages/haskavel-inertia",
    "packages/haskavel-test",
    "packages/haskavel-cli",
)

EXPECTED_REPO_URL = "https://github.com/georgebuilds/haskavel.git"
FREEZE_PIN_RE = re.compile(r"(?:^|[\s,])(?:any\.)?([A-Za-z0-9-]+)\s*==\s*([0-9]+(?:\.[0-9]+)*)")
CHANGELOG_DATE_PLACEHOLDER = "YYYY-MM-DD"
PLANNING_LABEL_RE = re.compile(r"\b(?:Square|Squares|Gate|Gates|Batch|Batches)\s+`?\d", re.IGNORECASE)
AI_ATTRIBUTION_RE = re.compile(
    r"\b(?:(?:Generated|Written)\s+(?:by|with)\s+(?:AI|Claude|GPT|Gemini|Codex|Antigravity|Copilot)|Co-Authored-By:|Anthropic|OpenAI)\b",
    re.IGNORECASE,
)


def extract_or_fail(text: str, pattern: str, label: str) -> str:
    m = re.search(pattern, text, re.MULTILINE)
    if not m:
        raise RuntimeError(f"Could not extract {label}")
    return m.group(1).strip()


def parse_freeze(path: Path) -> tuple[dict[str, str], str | None]:
    text = path.read_text(encoding="utf-8")
    pins = {m.group(1): m.group(2) for m in FREEZE_PIN_RE.finditer(text)}
    idx_m = re.search(r"^\s*index-state\s*:\s*(.+?)\s*$", text, re.MULTILINE | re.IGNORECASE)
    if not idx_m:
        return pins, None
    raw_idx = idx_m.group(1).strip()
    ts_m = re.search(r"(\d{4}-\d{2}-\d{2}T\d{2}:\d{2}:\d{2}Z)", raw_idx)
    return pins, ts_m.group(1) if ts_m else raw_idx


def resolve_cli_bin(repo_root: Path, explicit: Path | None) -> Path:
    if explicit is not None:
        return explicit.resolve()
    proc = subprocess.run(
        ["cabal", "list-bin", "-v0", "exe:haskavel"],
        cwd=repo_root,
        capture_output=True,
        text=True,
        check=False,
    )
    if proc.returncode != 0 or not proc.stdout.strip():
        raise RuntimeError(
            "Unable to locate exe:haskavel via 'cabal list-bin -v0 exe:haskavel'; "
            "build exe:haskavel first or pass --cli-bin / --static-only"
        )
    return Path(proc.stdout.strip().splitlines()[-1].strip())


def check_changelog_hygiene(
    path: Path, release_version: str, errors: list[str], *, require_date: bool
) -> None:
    if not path.is_file() or path.is_symlink():
        errors.append(f"{path}: changelog must exist as a regular non-symlink file")
        return
    text = path.read_text(encoding="utf-8")
    if release_version not in text:
        errors.append(f"{path}: missing release version entry '{release_version}'")
    if CHANGELOG_DATE_PLACEHOLDER in text:
        message = f"{path}: replace the {CHANGELOG_DATE_PLACEHOLDER} placeholder with the release date"
        if require_date:
            errors.append(message)
        else:
            print(f"Before the release tag: {message}", file=sys.stderr)
    if "\u2014" in text or "\u2015" in text:
        errors.append(f"{path}: contains forbidden em-dash or horizontal bar")
    if PLANNING_LABEL_RE.search(text):
        errors.append(f"{path}: contains forbidden internal planning label")
    if AI_ATTRIBUTION_RE.search(text):
        errors.append(f"{path}: contains forbidden AI or agent attribution")


def verify_standalone_scaffold(
    repo_root: Path,
    cli_bin: Path | None,
    static_only: bool,
    compiler: str,
    index_state: str,
    release_tag: str,
    major_series: str,
    errors: list[str],
) -> dict[str, Any]:
    starter_pkg = json.loads((repo_root / "starter/package.json").read_text(encoding="utf-8"))
    maj_a, maj_b = (int(x) for x in major_series.split("."))
    expected_internal_bound = f">= {maj_a}.{maj_b}  && < {maj_a}.{maj_b + 1}"
    expected_internal_re = re.compile(rf">=\s*{maj_a}\.{maj_b}\s*&&\s*<\s*{maj_a}\.{maj_b + 1}")

    if static_only:
        new_hs = (repo_root / "packages/haskavel-cli/src/Haskavel/Cli/New.hs").read_text(
            encoding="utf-8"
        )
        for needle, label in (
            (f"with-compiler: {compiler}", "with-compiler"),
            (f"index-state: {index_state}", "index-state"),
            (f"location: {EXPECTED_REPO_URL}", "source-repository-package location"),
            (f"tag: {release_tag}", "source-repository-package tag"),
            ("base                  >= 4.18 && < 4.22", "library base PVP bound"),
            ("bytestring            >= 0.11 && < 0.13", "library bytestring PVP bound"),
        ):
            if needle not in new_hs:
                errors.append(f"Haskavel.Cli.New.hs: missing expected {label} ({needle!r})")
        for sub in CORE_SUBDIRS:
            if sub not in new_hs:
                errors.append(f"Haskavel.Cli.New.hs: missing subdir {sub!r}")
        if "< 5\"" in new_hs or "< 1.13\"" in new_hs:
            errors.append("Haskavel.Cli.New.hs: still contains stale '< 5' or '< 1.13' bound")
        return {"mode": "static-only", "checkedFile": "packages/haskavel-cli/src/Haskavel/Cli/New.hs"}

    resolved_bin = resolve_cli_bin(repo_root, cli_bin)
    with tempfile.TemporaryDirectory(prefix="haskavel-release-plan-") as tmp:
        app_dir = Path(tmp) / "release-probe"
        proc = subprocess.run(
            [str(resolved_bin), "new", str(app_dir), "--json"],
            cwd=repo_root,
            capture_output=True,
            text=True,
            check=False,
        )
        if proc.returncode != 0:
            errors.append(
                f"Standalone 'haskavel new' failed (rc={proc.returncode}): {proc.stderr.strip() or proc.stdout.strip()}"
            )
            return {"mode": "live-cli", "cliBin": str(resolved_bin), "passed": False}

        try:
            payload = json.loads(proc.stdout)
        except json.JSONDecodeError as exc:
            errors.append(f"Standalone 'haskavel new --json' emitted invalid JSON: {exc}")
            return {"mode": "live-cli", "cliBin": str(resolved_bin), "passed": False}

        if payload.get("schemaVersion") != 1 or payload.get("packageName") != "release-probe":
            errors.append(f"Unexpected standalone 'haskavel new --json' payload: {payload}")

        gen_proj = (app_dir / "cabal.project").read_text(encoding="utf-8")
        gen_cabal = (app_dir / "release-probe.cabal").read_text(encoding="utf-8")
        gen_pkg = json.loads((app_dir / "package.json").read_text(encoding="utf-8"))

        if f"with-compiler: {compiler}" not in gen_proj:
            errors.append(f"Standalone cabal.project missing 'with-compiler: {compiler}'")
        if f"index-state: {index_state}" not in gen_proj:
            errors.append(f"Standalone cabal.project missing 'index-state: {index_state}'")
        if f"location: {EXPECTED_REPO_URL}" not in gen_proj:
            errors.append(f"Standalone cabal.project missing 'location: {EXPECTED_REPO_URL}'")
        if f"tag: {release_tag}" not in gen_proj:
            errors.append(f"Standalone cabal.project missing 'tag: {release_tag}'")
        for sub in CORE_SUBDIRS:
            if not re.search(rf"^\s+{re.escape(sub)}\s*$", gen_proj, re.MULTILINE):
                errors.append(f"Standalone cabal.project missing subdir '{sub}'")

        if re.search(r"\bbase\s+>=.*<\s*5\b", gen_cabal):
            errors.append("Standalone generated .cabal still uses non-PVP 'base < 5'")
        if not re.search(r"\bbase\s+>=\s*4\.18\s*&&\s*<\s*4\.22\b", gen_cabal):
            errors.append("Standalone generated .cabal missing 'base >= 4.18 && < 4.22'")
        if re.search(r"\bbytestring\s+>=.*<\s*1\.13\b", gen_cabal):
            errors.append("Standalone generated .cabal still uses typo 'bytestring < 1.13'")
        if not re.search(r"\bbytestring\s+>=\s*0\.11\s*&&\s*<\s*0\.13\b", gen_cabal):
            errors.append("Standalone generated .cabal missing 'bytestring >= 0.11 && < 0.13'")

        for line in gen_cabal.splitlines():
            m = re.match(r"^\s*,\s*(haskavel-[a-z0-9-]+)\s*(.*)$", line)
            if m:
                dep_name, dep_bound = m.group(1), m.group(2).strip()
                if not expected_internal_re.search(dep_bound):
                    errors.append(
                        f"Standalone generated .cabal bound for {dep_name} is {dep_bound!r}, expected {expected_internal_bound!r}"
                    )

        for section in ("dependencies", "devDependencies"):
            if gen_pkg.get(section) != starter_pkg.get(section):
                errors.append(
                    f"Standalone generated package.json {section} differs from starter/package.json: "
                    f"{gen_pkg.get(section)} != {starter_pkg.get(section)}"
                )

        return {
            "mode": "live-cli",
            "cliBin": str(resolved_bin),
            "createdCount": payload.get("createdCount"),
            "database": payload.get("database"),
            "releaseTag": release_tag,
            "subdirsVerified": list(CORE_SUBDIRS),
            "packageJsonParity": gen_pkg.get("dependencies") == starter_pkg.get("dependencies")
            and gen_pkg.get("devDependencies") == starter_pkg.get("devDependencies"),
        }


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument(
        "--repo-root",
        type=Path,
        default=Path(__file__).resolve().parent.parent,
        help="Repository root directory",
    )
    ap.add_argument(
        "--cli-bin",
        type=Path,
        default=None,
        help="Path to compiled exe:haskavel binary",
    )
    ap.add_argument(
        "--static-only",
        action="store_true",
        help="Inspect Haskavel.Cli.New.hs statically instead of running haskavel new",
    )
    ap.add_argument(
        "--require-git-tag",
        action="store_true",
        help="Require git refs/tags/v<releaseVersion> to exist and to match the working files (used when cutting a release)",
    )
    ap.add_argument(
        "--json-out",
        type=Path,
        default=None,
        help="Write structured JSON release-plan report",
    )
    args = ap.parse_args()

    repo_root = args.repo_root.resolve()
    errors: list[str] = []

    # 1. Verify package versions across all framework packages and starter/application.cabal
    pkg_versions: dict[str, str] = {}
    for pkg_name, rel_dir in FRAMEWORK_PACKAGES:
        cabal_text = (repo_root / rel_dir / f"{pkg_name}.cabal").read_text(encoding="utf-8")
        pkg_versions[pkg_name] = extract_or_fail(cabal_text, r"^version:\s*(\S+)", f"{pkg_name} version")
    starter_cabal = (repo_root / "starter/application.cabal").read_text(encoding="utf-8")
    pkg_versions["application"] = extract_or_fail(
        starter_cabal, r"^version:\s*(\S+)", "application version"
    )

    unique_versions = sorted(set(pkg_versions.values()))
    if len(unique_versions) != 1:
        errors.append(f"Workspace package versions are not aligned: {pkg_versions}")
    release_version = pkg_versions["haskavel-core"]
    release_tag = f"v{release_version}"
    ver_parts = release_version.split(".")
    major_series = f"{ver_parts[0]}.{ver_parts[1]}"

    # 2. Verify driver version constants
    s3_hs = (repo_root / "packages/haskavel-driver-s3/src/Haskavel/Driver/S3.hs").read_text(
        encoding="utf-8"
    )
    smtp_hs = (repo_root / "packages/haskavel-driver-smtp/src/Haskavel/Driver/Smtp.hs").read_text(
        encoding="utf-8"
    )
    redis_hs = (
        repo_root / "packages/haskavel-driver-redis/src/Haskavel/Driver/Redis/Config.hs"
    ).read_text(encoding="utf-8")
    s3_ver = extract_or_fail(s3_hs, r'^s3DriverVersion\s*=\s*"([^"]+)"', "s3DriverVersion")
    smtp_ver = extract_or_fail(smtp_hs, r'^smtpDriverVersion\s*=\s*"([^"]+)"', "smtpDriverVersion")
    redis_ver = extract_or_fail(
        redis_hs, r'^redisDriverVersion\s*=\s*"([^"]+)"', "redisDriverVersion"
    )
    if s3_ver != f"haskavel-driver-s3/{release_version}":
        errors.append(
            f"s3DriverVersion is {s3_ver!r}, expected 'haskavel-driver-s3/{release_version}'"
        )
    if smtp_ver != f"haskavel-driver-smtp/{release_version}":
        errors.append(
            f"smtpDriverVersion is {smtp_ver!r}, expected 'haskavel-driver-smtp/{release_version}'"
        )
    if redis_ver != f"haskavel-driver-redis/{release_version}":
        errors.append(
            f"redisDriverVersion is {redis_ver!r}, expected 'haskavel-driver-redis/{release_version}'"
        )

    # 3. Verify toolchain pins across cabal.project, freeze files, CI, Dockerfile, pvp-manifest, getting-started
    cabal_proj = (repo_root / "cabal.project").read_text(encoding="utf-8")
    ci_yml = (repo_root / ".github/workflows/ci.yml").read_text(encoding="utf-8")
    dockerfile = (repo_root / "deploy/Dockerfile").read_text(encoding="utf-8")
    getting_started = (repo_root / "docs/guide/getting-started.md").read_text(encoding="utf-8")
    manifest = json.loads(
        (repo_root / "docs/reference/pvp-manifest.json").read_text(encoding="utf-8")
    )

    compiler = extract_or_fail(cabal_proj, r"^with-compiler:[ \t]*(\S+)", "with-compiler")
    ghc_ver = compiler.removeprefix("ghc-")
    index_state = extract_or_fail(cabal_proj, r"^index-state:[ \t]*(\S+)", "index-state")
    cabal_ver = extract_or_fail(ci_yml, r'cabal-version:[ \t]*["\']?([^"\'\s]+)["\']?', "ci cabal-version")
    node_ver = extract_or_fail(ci_yml, r'node-version:[ \t]*["\']?([^"\'\s]+)["\']?', "ci node-version")
    hls_ver = manifest.get("toolchain", {}).get("hls", "")

    default_pins, default_idx = parse_freeze(repo_root / "cabal.project.freeze")
    drivers_pins, drivers_idx = parse_freeze(repo_root / "cabal.project.drivers.freeze")
    shared_keys = sorted(set(default_pins) & set(drivers_pins))
    freeze_mismatches = [
        (k, default_pins[k], drivers_pins[k])
        for k in shared_keys
        if default_pins[k] != drivers_pins[k]
    ]
    if default_idx != index_state:
        errors.append(
            f"cabal.project.freeze index-state ({default_idx}) differs from cabal.project ({index_state})"
        )
    if drivers_idx != index_state:
        errors.append(
            f"cabal.project.drivers.freeze index-state ({drivers_idx}) differs from cabal.project ({index_state})"
        )
    if freeze_mismatches:
        errors.append(
            f"Freeze parity mismatches between default and drivers plans: {freeze_mismatches[:5]}"
        )

    docker_ghc = extract_or_fail(dockerfile, r"^ARG GHC_VERSION=(\S+)", "Dockerfile GHC_VERSION")
    docker_cabal = extract_or_fail(
        dockerfile, r"^ARG CABAL_VERSION=(\S+)", "Dockerfile CABAL_VERSION"
    )
    docker_node = extract_or_fail(
        dockerfile, r"^FROM node:(\d+)-trixie-slim", "Dockerfile node base image"
    )
    if docker_ghc != ghc_ver:
        errors.append(f"deploy/Dockerfile GHC_VERSION={docker_ghc} differs from cabal.project ({ghc_ver})")
    if docker_cabal != cabal_ver:
        errors.append(f"deploy/Dockerfile CABAL_VERSION={docker_cabal} differs from ci.yml ({cabal_ver})")
    if docker_node != node_ver:
        errors.append(f"deploy/Dockerfile node:{docker_node} differs from ci.yml ({node_ver})")

    for cmd_needle, label in (
        (f"ghcup install ghc {ghc_ver}", "getting-started.md ghc pin"),
        (f"ghcup install cabal {cabal_ver}", "getting-started.md cabal pin"),
        (f"ghcup install hls {hls_ver}", "getting-started.md hls pin"),
    ):
        if cmd_needle not in getting_started:
            errors.append(f"docs/guide/getting-started.md missing {label!r} ({cmd_needle!r})")

    # 4. Verify root and per-package changelogs
    check_changelog_hygiene(repo_root / "CHANGELOG.md", release_version, errors, require_date=args.require_git_tag)
    for _, rel_dir in FRAMEWORK_PACKAGES:
        check_changelog_hygiene(repo_root / rel_dir / "CHANGELOG.md", release_version, errors, require_date=args.require_git_tag)

    # 5. Verify standalone haskavel new scaffold
    scaffold_report = verify_standalone_scaffold(
        repo_root=repo_root,
        cli_bin=args.cli_bin,
        static_only=args.static_only,
        compiler=compiler,
        index_state=index_state,
        release_tag=release_tag,
        major_series=major_series,
        errors=errors,
    )

    # 6. Check git tag status
    tag_proc = subprocess.run(
        ["git", "rev-parse", "--verify", f"refs/tags/{release_tag}"],
        cwd=repo_root,
        capture_output=True,
        text=True,
        check=False,
    )
    tag_present = tag_proc.returncode == 0
    if args.require_git_tag and not tag_present:
        errors.append(
            f"Required release git tag '{release_tag}' is not present in repository"
        )
    elif args.require_git_tag:
        # The checks above read the working files, so these must be the tagged ones.
        diff = subprocess.run(
            ["git", "diff", "--name-only", f"refs/tags/{release_tag}", "--"],
            cwd=repo_root,
            capture_output=True,
            text=True,
            check=False,
        )
        if diff.returncode != 0 or diff.stdout.strip():
            errors.append(
                f"The working files differ from {release_tag}: {diff.stdout.split() or diff.stderr.strip()}"
            )

    passed = not errors
    report = {
        "schemaVersion": 1,
        "releaseVersion": release_version,
        "releaseTag": release_tag,
        "tagPresent": tag_present,
        "tagMode": "tagged" if tag_present else "pre-tag mode",
        "packageVersions": pkg_versions,
        "driverVersions": {"s3": s3_ver, "smtp": smtp_ver},
        "toolchain": {
            "ghc": ghc_ver,
            "cabal": cabal_ver,
            "hls": hls_ver,
            "node": node_ver,
            "indexState": index_state,
        },
        "freezeParity": {
            "defaultCount": len(default_pins),
            "driversCount": len(drivers_pins),
            "sharedCount": len(shared_keys),
            "mismatches": len(freeze_mismatches),
        },
        "scaffold": scaffold_report,
        "errors": errors,
        "passed": passed,
    }

    if args.json_out is not None:
        args.json_out.parent.mkdir(parents=True, exist_ok=True)
        args.json_out.write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")

    print(
        f"Release plan ({release_tag}): {len(pkg_versions)}/{len(FRAMEWORK_PACKAGES) + 1} packages aligned at {release_version}, "
        f"freeze parity {len(shared_keys)}/{len(default_pins)} ({len(freeze_mismatches)} mismatches), "
        f"tagPresent: {str(tag_present).lower()} ({report['tagMode']})"
    )
    if errors:
        for err in errors:
            print(f"FAIL: {err}", file=sys.stderr)
        return 1

    print("Release plan check: OK")
    return 0


if __name__ == "__main__":
    sys.exit(main())
