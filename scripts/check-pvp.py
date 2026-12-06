#!/usr/bin/env python3
"""Verify Hackage metadata, strict PVP bounds, API surface baseline, cabal check, and cabal sdist."""

from __future__ import annotations

import argparse
import hashlib
import json
import os
import re
import subprocess
import sys
import tarfile
import tempfile
from dataclasses import dataclass
from pathlib import Path
from typing import Any

FRAMEWORK_PACKAGES: tuple[dict[str, Any], ...] = (
    {"name": "haskavel-core", "dir": "packages/haskavel-core", "plan": "default"},
    {"name": "haskavel-inertia", "dir": "packages/haskavel-inertia", "plan": "default"},
    {"name": "haskavel-test", "dir": "packages/haskavel-test", "plan": "default"},
    {"name": "haskavel-cli", "dir": "packages/haskavel-cli", "plan": "default"},
    {"name": "haskavel-driver-s3", "dir": "packages/haskavel-driver-s3", "plan": "drivers"},
    {
        "name": "haskavel-driver-smtp",
        "dir": "packages/haskavel-driver-smtp",
        "plan": "drivers",
        "vendoredDependencies": ["vendor/smtp-mail-0.3.0.0"],
    },
)

ALL_CHECK_DIRS: tuple[str, ...] = (
    "packages/haskavel-core",
    "packages/haskavel-inertia",
    "packages/haskavel-test",
    "packages/haskavel-cli",
    "packages/haskavel-driver-s3",
    "packages/haskavel-driver-smtp",
    "starter",
)

EXPECTED_HOMEPAGE = "https://georgebuilds.github.io/haskavel/"
EXPECTED_BUG_REPORTS = "https://github.com/georgebuilds/haskavel/issues"
EXPECTED_REPO_URL = "https://github.com/georgebuilds/haskavel.git"

FOUR_PART_VERSION_RE = re.compile(r"^(\d+)\.(\d+)\.(\d+)\.(\d+)$")
VERSION_TUPLE_RE = re.compile(r"^\d+(?:\.\d+)*$")
FREEZE_PIN_RE = re.compile(r"(?:^|[\s,])(?:any\.)?([A-Za-z0-9-]+)\s*==\s*([0-9]+(?:\.[0-9]+)*)")
DEP_ENTRY_RE = re.compile(r"^([A-Za-z0-9-]+(?::[A-Za-z0-9-]+)?)\s*(.*)$")
SIMPLE_CLAUSE_RE = re.compile(r"^(>=|<=|\^>=|==|>|<)\s*([0-9]+(?:\.[0-9]+)*)$")

FORBIDDEN_SDIST_PARTS = frozenset({"dist-newstyle", ".env", ".git", ".notes"})


def parse_version(raw: str) -> tuple[int, ...]:
    if not VERSION_TUPLE_RE.match(raw):
        raise ValueError(f"Invalid version string: {raw!r}")
    return tuple(int(part) for part in raw.split("."))


def compare_versions(a: tuple[int, ...], b: tuple[int, ...]) -> int:
    max_len = max(len(a), len(b))
    pa = a + (0,) * (max_len - len(a))
    pb = b + (0,) * (max_len - len(b))
    if pa < pb:
        return -1
    if pa > pb:
        return 1
    return 0


def parse_freeze_pins(path: Path) -> dict[str, str]:
    text = path.read_text(encoding="utf-8")
    return {m.group(1): m.group(2) for m in FREEZE_PIN_RE.finditer(text)}


def extract_or_fail(text: str, pattern: str, label: str) -> str:
    match = re.search(pattern, text, re.MULTILINE)
    if not match:
        raise RuntimeError(f"Could not extract {label}")
    return match.group(1).strip()


def read_toolchain_pins(repo_root: Path) -> dict[str, str]:
    cabal_project = (repo_root / "cabal.project").read_text(encoding="utf-8")
    ci_yml = (repo_root / ".github/workflows/ci.yml").read_text(encoding="utf-8")
    getting_started = (repo_root / "docs/guide/getting-started.md").read_text(encoding="utf-8")

    compiler = extract_or_fail(cabal_project, r"^with-compiler:[ \t]*(\S+)", "with-compiler")
    ghc = compiler.removeprefix("ghc-")
    index_state = extract_or_fail(cabal_project, r"^index-state:[ \t]*(\S+)", "index-state")
    cabal_ver = extract_or_fail(ci_yml, r'cabal-version:[ \t]*["\']?([^"\'\s]+)["\']?', "cabal-version")
    fourmolu_ver = extract_or_fail(
        ci_yml, r"fourmolu/releases/download/v([0-9.]+)/", "fourmolu version"
    )
    hls_ver = extract_or_fail(getting_started, r"ghcup install hls ([0-9.]+)", "hls version")

    return {
        "ghc": ghc,
        "cabal": cabal_ver,
        "hls": hls_ver,
        "fourmolu": fourmolu_ver,
        "indexState": index_state,
    }


@dataclass
class ParsedCabal:
    path: Path
    top_fields: dict[str, str]
    source_repo_head: dict[str, str]
    exposed_modules: list[str]
    hs_source_dirs: list[str]
    stanza_depends: list[tuple[str, list[tuple[str, str]]]]


def strip_cabal_comment(line: str) -> str:
    idx = line.find("--")
    if idx != -1:
        return line[:idx]
    return line


def parse_cabal_file(path: Path) -> ParsedCabal:
    raw_lines = path.read_text(encoding="utf-8").splitlines()
    top_fields: dict[str, str] = {}
    source_repo_head: dict[str, str] = {}
    exposed_modules: list[str] = []
    hs_source_dirs: list[str] = []
    stanza_depends: list[tuple[str, list[tuple[str, str]]]] = []

    current_section = "top"
    current_stanza_name: str | None = None
    active_list_field: str | None = None
    active_list_indent: int = 0
    active_field_name: str | None = None
    active_field_indent: int = 0
    depends_buffer: list[str] = []

    def flush_depends() -> None:
        nonlocal depends_buffer
        if current_stanza_name is None or not depends_buffer:
            depends_buffer = []
            return
        combined = " ".join(part.strip() for part in depends_buffer if part.strip())
        entries: list[tuple[str, str]] = []
        for raw_item in combined.split(","):
            item = raw_item.strip()
            if not item:
                continue
            m = DEP_ENTRY_RE.match(item)
            if not m:
                raise ValueError(f"{path}: unable to parse build-depends entry {item!r}")
            dep_name = m.group(1).split(":", 1)[0]
            dep_bounds = m.group(2).strip()
            entries.append((dep_name, dep_bounds))
        if entries:
            stanza_depends.append((current_stanza_name, entries))
        depends_buffer = []

    for raw_line in raw_lines:
        clean = strip_cabal_comment(raw_line).rstrip()
        if not clean.strip():
            continue

        indent = len(clean) - len(clean.lstrip(" "))
        stripped = clean.strip()

        if indent == 0:
            flush_depends()
            active_list_field = None
            active_field_name = None

            if stripped.lower().startswith("source-repository "):
                repo_kind = stripped.split(None, 1)[1].strip().lower()
                current_section = f"source-repository:{repo_kind}"
                current_stanza_name = None
                continue

            if stripped.lower() == "library" or stripped.lower().startswith("library "):
                current_section = "stanza"
                current_stanza_name = stripped
                continue

            if re.match(r"^(executable|test-suite|benchmark)\s+\S+", stripped, re.IGNORECASE):
                current_section = "stanza"
                current_stanza_name = stripped
                continue

            if re.match(r"^(common|flag)\s+\S+", stripped, re.IGNORECASE):
                current_section = "other"
                current_stanza_name = None
                continue

            if ":" in stripped:
                key, val = stripped.split(":", 1)
                key_l = key.strip().lower()
                top_fields[key_l] = val.strip()
                active_field_name = key_l
                active_field_indent = 0
                current_section = "top"
            continue

        if current_section == "top" and active_field_name is not None and indent > active_field_indent:
            prev = top_fields.get(active_field_name, "")
            top_fields[active_field_name] = f"{prev} {stripped}".strip()
            continue

        if current_section == "source-repository:head":
            if ":" in stripped:
                key, val = stripped.split(":", 1)
                source_repo_head[key.strip().lower()] = val.strip()
            continue

        if current_section == "stanza":
            if active_list_field is not None and indent > active_list_indent:
                if active_list_field == "exposed-modules":
                    for mod in stripped.replace(",", " ").split():
                        if mod:
                            exposed_modules.append(mod)
                elif active_list_field == "build-depends":
                    depends_buffer.append(stripped)
                continue

            if active_list_field == "build-depends":
                flush_depends()
            active_list_field = None

            if ":" in stripped and not stripped.startswith(","):
                key, val = stripped.split(":", 1)
                key_l = key.strip().lower()
                val_s = val.strip()
                if key_l == "exposed-modules" and current_stanza_name and current_stanza_name.lower().startswith("library"):
                    active_list_field = "exposed-modules"
                    active_list_indent = indent
                    if val_s:
                        for mod in val_s.replace(",", " ").split():
                            if mod:
                                exposed_modules.append(mod)
                elif key_l == "hs-source-dirs" and current_stanza_name and current_stanza_name.lower().startswith("library"):
                    for d in val_s.replace(",", " ").split():
                        if d:
                            hs_source_dirs.append(d)
                elif key_l == "build-depends":
                    active_list_field = "build-depends"
                    active_list_indent = indent
                    if val_s:
                        depends_buffer.append(val_s)

    flush_depends()

    return ParsedCabal(
        path=path,
        top_fields=top_fields,
        source_repo_head=source_repo_head,
        exposed_modules=exposed_modules,
        hs_source_dirs=hs_source_dirs or ["src"],
        stanza_depends=stanza_depends,
    )


def evaluate_pvp_bounds(
    dep_name: str,
    expr: str,
    pinned_version: str | None,
    internal_major: tuple[int, int] | None,
) -> list[str]:
    """Validate strict PVP lower and upper bounds and optional pinned version membership."""
    errors: list[str] = []
    if not expr.strip():
        return [f"dependency '{dep_name}' is missing explicit PVP lower and upper bounds"]

    if "||" in expr:
        return [f"dependency '{dep_name}' uses '||' union bounds ({expr}); use a single PVP range"]

    clauses = [part.strip(" ()") for part in expr.split("&&") if part.strip(" ()")]
    if not clauses:
        return [f"dependency '{dep_name}' has empty version constraint"]

    has_lower = False
    has_upper = False
    parsed_clauses: list[tuple[str, tuple[int, ...], str]] = []

    for clause in clauses:
        m = SIMPLE_CLAUSE_RE.match(clause)
        if not m:
            errors.append(f"dependency '{dep_name}' has unsupported constraint clause {clause!r}")
            continue
        op, raw_ver = m.group(1), m.group(2)
        ver = parse_version(raw_ver)
        parsed_clauses.append((op, ver, raw_ver))
        if op in (">=", ">", "==", "^>="):
            has_lower = True
        if op in ("<", "<=", "==", "^>="):
            has_upper = True
            if op in ("<", "<=") and len(ver) < 2:
                errors.append(
                    f"dependency '{dep_name}' uses single-component wildcard upper bound '{op} {raw_ver}'"
                )

    if not has_lower:
        errors.append(f"dependency '{dep_name}' is missing a PVP lower bound in '{expr}'")
    if not has_upper:
        errors.append(f"dependency '{dep_name}' is missing a PVP upper bound in '{expr}'")

    if internal_major is not None and not errors:
        maj_a, maj_b = internal_major
        expected_lower = (maj_a, maj_b)
        expected_upper = (maj_a, maj_b + 1)
        lower_ok = any(
            op in (">=", "^>=") and compare_versions(ver, expected_lower) == 0
            for op, ver, _ in parsed_clauses
        )
        upper_ok = any(
            (op == "<" and compare_versions(ver, expected_upper) == 0)
            or (op == "^>=" and ver[:2] == expected_lower)
            for op, ver, _ in parsed_clauses
        )
        if not (lower_ok and upper_ok):
            errors.append(
                f"internal dependency '{dep_name}' has bounds '{expr}', expected '>= {maj_a}.{maj_b} && < {maj_a}.{maj_b + 1}'"
            )

    if pinned_version is not None and not errors:
        pin_v = parse_version(pinned_version)
        for op, ver, raw_ver in parsed_clauses:
            cmp_res = compare_versions(pin_v, ver)
            ok = True
            if op == ">=":
                ok = cmp_res >= 0
            elif op == ">":
                ok = cmp_res > 0
            elif op == "<":
                ok = cmp_res < 0
            elif op == "<=":
                ok = cmp_res <= 0
            elif op == "==":
                ok = cmp_res == 0
            elif op == "^>=":
                if len(ver) < 2:
                    ok = False
                else:
                    upper = (ver[0], ver[1] + 1)
                    ok = cmp_res >= 0 and compare_versions(pin_v, upper) < 0
            if not ok:
                errors.append(
                    f"dependency '{dep_name}' frozen version {pinned_version} violates bound '{op} {raw_ver}' (full: '{expr}')"
                )

    return errors


def strip_haskell_comments(src: str) -> str:
    """Strip Haskell -- line comments and nested {- ... -} block comments while preserving strings."""
    out: list[str] = []
    i = 0
    n = len(src)
    block_depth = 0
    in_string = False

    while i < n:
        ch = src[i]
        nxt = src[i + 1] if i + 1 < n else ""

        if block_depth > 0:
            if ch == "{" and nxt == "-":
                block_depth += 1
                i += 2
            elif ch == "-" and nxt == "}":
                block_depth -= 1
                i += 2
                out.append(" ")
            else:
                if ch == "\n":
                    out.append("\n")
                i += 1
            continue

        if in_string:
            out.append(ch)
            if ch == "\\" and i + 1 < n:
                out.append(src[i + 1])
                i += 2
                continue
            if ch == '"':
                in_string = False
            i += 1
            continue

        if ch == '"':
            in_string = True
            out.append(ch)
            i += 1
            continue

        if ch == "{" and nxt == "-":
            block_depth = 1
            i += 2
            continue

        if ch == "-" and nxt == "-":
            # Haskell line comment starts with two or more dashes followed by non-symbol
            j = i + 2
            while j < n and src[j] == "-":
                j += 1
            if j >= n or src[j] not in "!#$%&*+./<=>?@\\^|-~:":
                while i < n and src[i] != "\n":
                    i += 1
                continue

        out.append(ch)
        i += 1

    return "".join(out)


def extract_module_exports(hs_path: Path, expected_module: str) -> list[str]:
    """Extract canonical sorted export list from a Haskell module header."""
    raw = hs_path.read_text(encoding="utf-8")
    cleaned = strip_haskell_comments(raw)

    header_re = re.compile(r"\bmodule\s+([A-Z][A-Za-z0-9_.]*)\b")
    m = header_re.search(cleaned)
    if not m:
        raise ValueError(f"{hs_path}: missing module declaration")
    found_mod = m.group(1)
    if found_mod != expected_module:
        raise ValueError(
            f"{hs_path}: declared module '{found_mod}' does not match exposed-modules entry '{expected_module}'"
        )

    pos = m.end()
    n = len(cleaned)
    while pos < n and cleaned[pos].isspace():
        pos += 1

    if pos >= n or cleaned[pos] != "(":
        raise ValueError(
            f"{hs_path}: exposed module '{expected_module}' omits an explicit export list"
        )

    depth = 0
    start = pos + 1
    end = -1
    i = pos
    while i < n:
        ch = cleaned[i]
        if ch == "(":
            depth += 1
        elif ch == ")":
            depth -= 1
            if depth == 0:
                end = i
                break
        i += 1

    if end == -1:
        raise ValueError(f"{hs_path}: unterminated export list for '{expected_module}'")

    after = cleaned[end + 1 :].lstrip()
    if not re.match(r"^where\b", after):
        raise ValueError(f"{hs_path}: expected 'where' after export list in '{expected_module}'")

    body = cleaned[start:end]
    items: list[str] = []
    cur: list[str] = []
    pdepth = 0
    for ch in body:
        if ch == "(":
            pdepth += 1
            cur.append(ch)
        elif ch == ")":
            pdepth -= 1
            cur.append(ch)
        elif ch == "," and pdepth == 0:
            token = normalize_export_item("".join(cur))
            if token:
                items.append(token)
            cur = []
        else:
            cur.append(ch)

    last_token = normalize_export_item("".join(cur))
    if last_token:
        items.append(last_token)

    return sorted(items)


def normalize_export_item(raw: str) -> str:
    collapsed = " ".join(raw.split())
    if not collapsed:
        return ""
    collapsed = re.sub(r"\(\s+", "(", collapsed)
    collapsed = re.sub(r"\s+\)", ")", collapsed)
    collapsed = re.sub(r"\s+,", ",", collapsed)
    collapsed = re.sub(r",\s*", ", ", collapsed)
    collapsed = re.sub(r"(?<=[A-Za-z0-9_'])\(", " (", collapsed)
    return collapsed


def compute_surface_sha256(modules: dict[str, list[str]]) -> str:
    canonical = json.dumps(modules, sort_keys=True, separators=(",", ":"))
    return hashlib.sha256(canonical.encode("utf-8")).hexdigest()


def compare_api_surface(
    current_packages: dict[str, dict[str, Any]],
    baseline_packages: dict[str, dict[str, Any]],
) -> tuple[list[str], list[str]]:
    """Compare current module exports against baseline manifest.

    Returns (breaking_removals, surface_drifts).
    """
    breaking: list[str] = []
    drifts: list[str] = []

    for pkg_name, cur in sorted(current_packages.items()):
        base = baseline_packages.get(pkg_name)
        if base is None:
            drifts.append(
                f"PVP_SURFACE_DRIFT: package '{pkg_name}' is not recorded in pvp-manifest.json; run python3 scripts/check-pvp.py --write-baseline"
            )
            continue

        cur_major = parse_version(cur["majorSeries"])
        base_major = parse_version(base["majorSeries"])
        major_bumped = compare_versions(cur_major, base_major) > 0

        cur_mods: dict[str, list[str]] = cur["modules"]
        base_mods: dict[str, list[str]] = base["modules"]

        for mod_name, base_exports in sorted(base_mods.items()):
            if mod_name not in cur_mods:
                if not major_bumped:
                    breaking.append(
                        f"PVP_BREAKING_REMOVAL: {pkg_name}: exposed module '{mod_name}' was removed without bumping major series A.B (still {cur['majorSeries']})"
                    )
                else:
                    drifts.append(
                        f"PVP_SURFACE_DRIFT: {pkg_name}: exposed module '{mod_name}' removed under bumped major series {cur['majorSeries']}; regenerate baseline with --write-baseline"
                    )
                continue

            cur_set = set(cur_mods[mod_name])
            base_set = set(base_exports)

            for removed in sorted(base_set - cur_set):
                if not major_bumped:
                    breaking.append(
                        f"PVP_BREAKING_REMOVAL: {pkg_name}: {mod_name}: export '{removed}' was removed without bumping major series A.B (still {cur['majorSeries']})"
                    )
                else:
                    drifts.append(
                        f"PVP_SURFACE_DRIFT: {pkg_name}: {mod_name}: export '{removed}' removed under bumped major series {cur['majorSeries']}; regenerate baseline with --write-baseline"
                    )

            for added in sorted(cur_set - base_set):
                drifts.append(
                    f"PVP_SURFACE_DRIFT: {pkg_name}: {mod_name}: unrecorded export '{added}' added; bump PVP minor C (if releasing) and run python3 scripts/check-pvp.py --write-baseline"
                )

        for added_mod in sorted(set(cur_mods) - set(base_mods)):
            drifts.append(
                f"PVP_SURFACE_DRIFT: {pkg_name}: unrecorded exposed module '{added_mod}' added; bump PVP minor C (if releasing) and run python3 scripts/check-pvp.py --write-baseline"
            )

        if (
            cur["version"] != base["version"]
            or cur["surfaceSha256"] != base["surfaceSha256"]
        ) and not breaking and not drifts:
            drifts.append(
                f"PVP_SURFACE_DRIFT: {pkg_name}: manifest version or surfaceSha256 differs from baseline; run python3 scripts/check-pvp.py --write-baseline"
            )

    for removed_pkg in sorted(set(baseline_packages) - set(current_packages)):
        breaking.append(
            f"PVP_BREAKING_REMOVAL: package '{removed_pkg}' from baseline is missing from workspace"
        )

    return breaking, drifts


def run_cabal_checks(repo_root: Path) -> tuple[bool, list[dict[str, Any]]]:
    results: list[dict[str, Any]] = []
    all_ok = True
    for rel_dir in ALL_CHECK_DIRS:
        pkg_dir = repo_root / rel_dir
        proc = subprocess.run(
            ["cabal", "check"],
            cwd=pkg_dir,
            capture_output=True,
            text=True,
            check=False,
        )
        stdout = proc.stdout.strip()
        stderr = proc.stderr.strip()
        clean_msg = "No errors or warnings could be found in the package."
        ok = proc.returncode == 0 and clean_msg in stdout and not stderr
        if not ok:
            all_ok = False
        results.append(
            {
                "dir": rel_dir,
                "returncode": proc.returncode,
                "stdout": stdout,
                "stderr": stderr,
                "passed": ok,
            }
        )
    return all_ok, results


def run_sdist_checks(
    repo_root: Path, release_version: str
) -> tuple[bool, list[dict[str, Any]], list[str]]:
    errors: list[str] = []
    tarball_reports: list[dict[str, Any]] = []

    default_pkgs = [p["name"] for p in FRAMEWORK_PACKAGES if p["plan"] == "default"]
    driver_pkgs = [p["name"] for p in FRAMEWORK_PACKAGES if p["plan"] == "drivers"]

    with tempfile.TemporaryDirectory(prefix="haskavel-sdist-") as tmp:
        tmp_path = Path(tmp)
        runs = [
            ("cabal.project", default_pkgs),
            ("cabal.project.drivers", driver_pkgs),
        ]
        for proj_file, pkg_names in runs:
            cmd = ["cabal", "sdist", f"--project-file={proj_file}", "-o", str(tmp_path), *pkg_names]
            proc = subprocess.run(
                cmd,
                cwd=repo_root,
                capture_output=True,
                text=True,
                check=False,
            )
            if proc.returncode != 0:
                errors.append(
                    f"cabal sdist failed for {proj_file} ({', '.join(pkg_names)}): {proc.stderr.strip() or proc.stdout.strip()}"
                )
                continue

        for pkg in FRAMEWORK_PACKAGES:
            name = pkg["name"]
            tar_name = f"{name}-{release_version}.tar.gz"
            tar_path = tmp_path / tar_name
            if not tar_path.is_file():
                errors.append(f"Expected sdist tarball missing: {tar_name}")
                tarball_reports.append({"package": name, "tarball": tar_name, "passed": False})
                continue

            with tarfile.open(tar_path, "r:gz") as tf:
                members = tf.getnames()

            prefix = f"{name}-{release_version}"
            required = [
                f"{prefix}/{name}.cabal",
                f"{prefix}/LICENSE",
                f"{prefix}/CHANGELOG.md",
            ]
            missing = [req for req in required if req not in members]
            leaks: list[str] = []
            for member in members:
                parts = Path(member).parts
                if any(part in FORBIDDEN_SDIST_PARTS for part in parts):
                    leaks.append(member)

            pkg_ok = not missing and not leaks
            if missing:
                errors.append(f"{tar_name}: missing required files: {', '.join(missing)}")
            if leaks:
                errors.append(f"{tar_name}: leaked forbidden paths: {', '.join(leaks)}")

            tarball_reports.append(
                {
                    "package": name,
                    "tarball": tar_name,
                    "fileCount": len(members),
                    "sizeBytes": tar_path.stat().st_size,
                    "missing": missing,
                    "leaks": leaks,
                    "passed": pkg_ok,
                }
            )

    return not errors, tarball_reports, errors


def run_selftest() -> int:
    """Verify negative detection probes for broken PVP bounds and surface mutations."""
    failures: list[str] = []

    # Probe 1: Wildcard upper bound must fail
    errs_wild = evaluate_pvp_bounds("base", ">= 4.18 && < 5", "4.20.2.0", None)
    if not any("wildcard upper bound" in e for e in errs_wild):
        failures.append(f"Expected wildcard upper bound failure, got: {errs_wild}")

    # Probe 2: Missing bounds must fail
    errs_missing = evaluate_pvp_bounds("haskavel-core", "", None, (0, 1))
    if not errs_missing:
        failures.append("Expected missing bounds failure for unbounded internal dependency")

    # Probe 3: Frozen version outside range must fail
    errs_pin = evaluate_pvp_bounds("bytestring", ">= 0.11 && < 0.12", "0.12.2.0", None)
    if not any("violates bound" in e for e in errs_pin):
        failures.append(f"Expected frozen version violation failure, got: {errs_pin}")

    # Probe 4: Export removal without major bump -> PVP_BREAKING_REMOVAL
    base_pkgs = {
        "haskavel-core": {
            "version": "0.1.0.0",
            "majorSeries": "0.1",
            "surfaceSha256": "aaa",
            "modules": {"Haskavel.Auth": ["Principal (..)", "anonymousPrincipal"]},
        }
    }
    cur_removed = {
        "haskavel-core": {
            "version": "0.1.0.0",
            "majorSeries": "0.1",
            "surfaceSha256": "bbb",
            "modules": {"Haskavel.Auth": ["Principal (..)"]},
        }
    }
    br, dr = compare_api_surface(cur_removed, base_pkgs)
    if not any("PVP_BREAKING_REMOVAL" in msg for msg in br):
        failures.append(f"Expected PVP_BREAKING_REMOVAL, got breaking={br} drift={dr}")

    # Probe 5: Unrecorded export addition -> PVP_SURFACE_DRIFT
    cur_added = {
        "haskavel-core": {
            "version": "0.1.0.0",
            "majorSeries": "0.1",
            "surfaceSha256": "ccc",
            "modules": {
                "Haskavel.Auth": ["Principal (..)", "anonymousPrincipal", "newHelper"]
            },
        }
    }
    br2, dr2 = compare_api_surface(cur_added, base_pkgs)
    if br2 or not any("PVP_SURFACE_DRIFT" in msg for msg in dr2):
        failures.append(f"Expected PVP_SURFACE_DRIFT only, got breaking={br2} drift={dr2}")

    if failures:
        for f in failures:
            print(f"SELFTEST FAIL: {f}", file=sys.stderr)
        return 1

    print("PVP selftest passed: 5/5 negative probes caught cleanly")
    return 0


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument(
        "--repo-root",
        type=Path,
        default=Path(__file__).resolve().parent.parent,
        help="Repository root directory",
    )
    ap.add_argument(
        "--manifest",
        type=Path,
        default=None,
        help="Path to pvp-manifest.json (default: docs/reference/pvp-manifest.json)",
    )
    ap.add_argument(
        "--write-baseline",
        action="store_true",
        help="Generate/update docs/reference/pvp-manifest.json from current workspace",
    )
    ap.add_argument(
        "--skip-sdist",
        action="store_true",
        help="Skip Stage 5 cabal sdist tarball build and inspection",
    )
    ap.add_argument(
        "--skip-cabal-check",
        action="store_true",
        help="Skip Stage 4 cabal check execution",
    )
    ap.add_argument(
        "--json-out",
        type=Path,
        default=None,
        help="Write structured JSON verification report",
    )
    ap.add_argument(
        "--selftest",
        action="store_true",
        help="Run built-in negative probes verifying broken bounds and API regressions fail",
    )
    args = ap.parse_args()

    if args.selftest:
        return run_selftest()

    repo_root = args.repo_root.resolve()
    manifest_path = (
        args.manifest.resolve()
        if args.manifest is not None
        else repo_root / "docs/reference/pvp-manifest.json"
    )

    toolchain = read_toolchain_pins(repo_root)
    default_pins = parse_freeze_pins(repo_root / "cabal.project.freeze")
    drivers_pins = parse_freeze_pins(repo_root / "cabal.project.drivers.freeze")
    root_license_bytes = (repo_root / "LICENSE").read_bytes()

    errors: list[str] = []
    versions_seen: set[str] = set()
    framework_names = {p["name"] for p in FRAMEWORK_PACKAGES}
    manifest_packages: dict[str, dict[str, Any]] = {}
    total_exposed_modules = 0
    total_bounds_checked = 0

    for pkg_cfg in FRAMEWORK_PACKAGES:
        pkg_name = pkg_cfg["name"]
        pkg_dir = repo_root / pkg_cfg["dir"]
        cabal_path = pkg_dir / f"{pkg_name}.cabal"
        plan = pkg_cfg["plan"]
        freeze_pins = default_pins if plan == "default" else drivers_pins

        if not cabal_path.is_file():
            errors.append(f"{pkg_name}: missing {cabal_path}")
            continue

        parsed = parse_cabal_file(cabal_path)
        tf = parsed.top_fields

        # Stage 1: Metadata and version checks
        if tf.get("cabal-version") != "3.4":
            errors.append(f"{pkg_name}: cabal-version is {tf.get('cabal-version')!r}, expected '3.4'")

        version = tf.get("version", "")
        vm = FOUR_PART_VERSION_RE.match(version)
        if not vm:
            errors.append(f"{pkg_name}: version {version!r} is not a 4-component PVP version A.B.C.D")
            major_tuple = (0, 0)
            major_series = "0.0"
        else:
            versions_seen.add(version)
            major_tuple = (int(vm.group(1)), int(vm.group(2)))
            major_series = f"{major_tuple[0]}.{major_tuple[1]}"

        if tf.get("license") != "MIT":
            errors.append(f"{pkg_name}: license is {tf.get('license')!r}, expected 'MIT'")

        lic_file = pkg_dir / tf.get("license-file", "LICENSE")
        if not lic_file.is_file() or lic_file.is_symlink():
            errors.append(f"{pkg_name}: LICENSE must exist as a regular non-symlink file")
        elif lic_file.read_bytes() != root_license_bytes:
            errors.append(f"{pkg_name}: LICENSE does not match root LICENSE byte-for-byte")

        if tf.get("homepage") != EXPECTED_HOMEPAGE:
            errors.append(
                f"{pkg_name}: homepage is {tf.get('homepage')!r}, expected {EXPECTED_HOMEPAGE!r}"
            )
        if tf.get("bug-reports") != EXPECTED_BUG_REPORTS:
            errors.append(
                f"{pkg_name}: bug-reports is {tf.get('bug-reports')!r}, expected {EXPECTED_BUG_REPORTS!r}"
            )

        expected_tested = f"GHC == {toolchain['ghc']}"
        if tf.get("tested-with") != expected_tested:
            errors.append(
                f"{pkg_name}: tested-with is {tf.get('tested-with')!r}, expected {expected_tested!r}"
            )

        extra_docs = tf.get("extra-doc-files", "").split()
        if "CHANGELOG.md" not in extra_docs:
            errors.append(f"{pkg_name}: extra-doc-files must include CHANGELOG.md")
        changelog_path = pkg_dir / "CHANGELOG.md"
        if not changelog_path.is_file() or changelog_path.is_symlink():
            errors.append(f"{pkg_name}: CHANGELOG.md must exist as a regular non-symlink file")
        else:
            changelog_text = changelog_path.read_text(encoding="utf-8")
            if version and version not in changelog_text:
                errors.append(f"{pkg_name}: CHANGELOG.md does not mention current version {version}")

        sr = parsed.source_repo_head
        if sr.get("type") != "git":
            errors.append(f"{pkg_name}: source-repository head must declare 'type: git'")
        if sr.get("location") != EXPECTED_REPO_URL:
            errors.append(
                f"{pkg_name}: source-repository head location is {sr.get('location')!r}, expected {EXPECTED_REPO_URL!r}"
            )
        if sr.get("subdir") != pkg_cfg["dir"]:
            errors.append(
                f"{pkg_name}: source-repository head subdir is {sr.get('subdir')!r}, expected {pkg_cfg['dir']!r}"
            )

        # Stage 2: Strict PVP bounds & freeze coverage across all stanzas
        for stanza_name, deps in parsed.stanza_depends:
            for dep_name, dep_bounds in deps:
                total_bounds_checked += 1
                if dep_name in framework_names:
                    dep_errs = evaluate_pvp_bounds(
                        dep_name, dep_bounds, version if version else None, major_tuple
                    )
                else:
                    pin = freeze_pins.get(dep_name)
                    if pin is None:
                        dep_errs = [
                            f"dependency '{dep_name}' not found in {'cabal.project.freeze' if plan == 'default' else 'cabal.project.drivers.freeze'}"
                        ]
                    else:
                        dep_errs = evaluate_pvp_bounds(dep_name, dep_bounds, pin, None)
                for err in dep_errs:
                    errors.append(f"{pkg_name} ({stanza_name}): {err}")

        # Stage 3: Exposed module export-list extraction
        pkg_modules: dict[str, list[str]] = {}
        for mod in sorted(parsed.exposed_modules):
            mod_rel = Path(*mod.split(".")).with_suffix(".hs")
            hs_path: Path | None = None
            for src_dir in parsed.hs_source_dirs:
                cand = pkg_dir / src_dir / mod_rel
                if cand.is_file():
                    hs_path = cand
                    break
            if hs_path is None:
                errors.append(f"{pkg_name}: exposed module '{mod}' source file not found")
                continue
            try:
                exports = extract_module_exports(hs_path, mod)
                pkg_modules[mod] = exports
                total_exposed_modules += 1
            except ValueError as exc:
                errors.append(f"{pkg_name}: {exc}")

        pkg_entry: dict[str, Any] = {
            "version": version,
            "majorSeries": major_series,
            "license": tf.get("license", ""),
            "plan": plan,
        }
        if "vendoredDependencies" in pkg_cfg:
            pkg_entry["vendoredDependencies"] = pkg_cfg["vendoredDependencies"]
        pkg_entry["exposedModuleCount"] = len(pkg_modules)
        pkg_entry["surfaceSha256"] = compute_surface_sha256(pkg_modules)
        pkg_entry["modules"] = pkg_modules
        manifest_packages[pkg_name] = pkg_entry

    if len(versions_seen) != 1:
        errors.append(
            f"Framework packages must share one aligned version, found: {sorted(versions_seen)}"
        )
    release_version = next(iter(versions_seen)) if len(versions_seen) == 1 else "0.1.0.0"

    manifest_doc = {
        "schemaVersion": 1,
        "releaseVersion": release_version,
        "releaseTag": f"v{release_version}",
        "toolchain": toolchain,
        "packages": manifest_packages,
    }

    if args.write_baseline:
        if errors:
            for err in errors:
                print(f"FAIL: {err}", file=sys.stderr)
            return 1
        manifest_path.parent.mkdir(parents=True, exist_ok=True)
        manifest_path.write_text(
            json.dumps(manifest_doc, indent=2, sort_keys=False) + "\n", encoding="utf-8"
        )
        print(
            f"Wrote PVP API baseline to {manifest_path} "
            f"({len(manifest_packages)} packages, {total_exposed_modules} exposed modules, {total_bounds_checked} bounds verified)"
        )
        return 0

    # Compare against committed manifest
    breaking_errors: list[str] = []
    drift_errors: list[str] = []
    if not manifest_path.is_file():
        errors.append(
            f"Missing PVP manifest {manifest_path}; run python3 scripts/check-pvp.py --write-baseline"
        )
    else:
        baseline = json.loads(manifest_path.read_text(encoding="utf-8"))
        if baseline.get("schemaVersion") != 1:
            errors.append(f"{manifest_path}: expected schemaVersion == 1")
        if baseline.get("toolchain") != toolchain:
            errors.append(
                f"{manifest_path}: toolchain pins drift from repository sources; regenerate with --write-baseline"
            )
        breaking_errors, drift_errors = compare_api_surface(
            manifest_packages, baseline.get("packages", {})
        )
        errors.extend(breaking_errors)
        errors.extend(drift_errors)

    # Stage 4: cabal check across all 7 workspace packages
    cabal_check_ok = True
    cabal_check_results: list[dict[str, Any]] = []
    if not args.skip_cabal_check:
        cabal_check_ok, cabal_check_results = run_cabal_checks(repo_root)
        for item in cabal_check_results:
            if not item["passed"]:
                errors.append(
                    f"cabal check failed in {item['dir']} (rc={item['returncode']}): "
                    f"{item['stderr'] or item['stdout']}"
                )

    # Stage 5: cabal sdist verification
    sdist_ok = True
    sdist_results: list[dict[str, Any]] = []
    if not args.skip_sdist:
        sdist_ok, sdist_results, sdist_errs = run_sdist_checks(repo_root, release_version)
        errors.extend(sdist_errs)

    passed = not errors and cabal_check_ok and sdist_ok
    report = {
        "schemaVersion": 1,
        "releaseVersion": release_version,
        "releaseTag": f"v{release_version}",
        "packagesChecked": len(manifest_packages),
        "exposedModulesChecked": total_exposed_modules,
        "boundsChecked": total_bounds_checked,
        "cabalCheckSkipped": args.skip_cabal_check,
        "cabalChecks": cabal_check_results,
        "sdistSkipped": args.skip_sdist,
        "sdistTarballs": sdist_results,
        "breakingRemovals": breaking_errors,
        "surfaceDrifts": drift_errors,
        "errors": errors,
        "passed": passed,
    }

    if args.json_out is not None:
        args.json_out.parent.mkdir(parents=True, exist_ok=True)
        args.json_out.write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")

    print(
        f"PVP check: {len(manifest_packages)}/6 packages, {total_exposed_modules} exposed modules, "
        f"{total_bounds_checked} dependency bounds verified"
    )
    if not args.skip_cabal_check:
        passed_checks = sum(1 for r in cabal_check_results if r["passed"])
        print(f"cabal check: {passed_checks}/{len(cabal_check_results)} workspace packages clean")
    if not args.skip_sdist:
        passed_sdists = sum(1 for r in sdist_results if r["passed"])
        print(f"cabal sdist: {passed_sdists}/{len(sdist_results)} clean MIT tarballs built")

    if errors:
        for err in errors:
            print(f"FAIL: {err}", file=sys.stderr)
        return 1

    print("PVP check: OK")
    return 0


if __name__ == "__main__":
    sys.exit(main())
