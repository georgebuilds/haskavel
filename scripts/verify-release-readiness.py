#!/usr/bin/env python3
"""Verify Haskavel public distribution readiness, Inertia v3 matrix bijection, and six-package sdist integrity."""

from __future__ import annotations

import argparse
import json
import os
import re
import subprocess
import sys
import tarfile
import tempfile
from pathlib import Path
from typing import Any

FRAMEWORK_PACKAGES: tuple[dict[str, str], ...] = (
    {"name": "haskavel-contract", "dir": "packages/haskavel-contract", "plan": "default"},
    {"name": "haskavel-core", "dir": "packages/haskavel-core", "plan": "default"},
    {"name": "haskavel-inertia", "dir": "packages/haskavel-inertia", "plan": "default"},
    {"name": "haskavel-test", "dir": "packages/haskavel-test", "plan": "default"},
    {"name": "haskavel-cli", "dir": "packages/haskavel-cli", "plan": "default"},
    {"name": "haskavel-driver-s3", "dir": "packages/haskavel-driver-s3", "plan": "drivers"},
    {"name": "haskavel-driver-smtp", "dir": "packages/haskavel-driver-smtp", "plan": "drivers"},
    {"name": "haskavel-driver-redis", "dir": "packages/haskavel-driver-redis", "plan": "drivers"},
    {"name": "haskavel-oauth", "dir": "packages/haskavel-oauth", "plan": "drivers"},
)

EXPECTED_HOMEPAGE = "https://georgebuilds.github.io/haskavel/"
EXPECTED_BUG_REPORTS = "https://github.com/georgebuilds/haskavel/issues"
EXPECTED_REPO_URL = "https://github.com/georgebuilds/haskavel.git"
EXPECTED_REPO_HTTPS = "https://github.com/georgebuilds/haskavel"
EXPECTED_DOCS_BASE = "/haskavel/"
EXPECTED_SECURITY_ADVISORY_URL = "georgebuilds/haskavel/security/advisories/new"
EXPECTED_DISCLAIMER = "not affiliated with or endorsed by Laravel"
EXPECTED_BANNER_DISCLAIMER = "Independent Laravel-inspired framework for Haskell."

ARCHIVED_DOC_PATHS = frozenset(
    {
        "docs/guide/stage-0-walkthrough.md",
        "docs/reference/stage-0-benchmarks.md",
        "docs/reference/roadmap.md",
    }
)

FORBIDDEN_TARBALL_PARTS = frozenset(
    {
        ".notes",
        ".git",
        "dist-newstyle",
        "node_modules",
        ".env",
    }
)

FORBIDDEN_INERTIA_LIB_DEPS = frozenset(
    {
        "template-haskell",
        "yesod",
        "yesod-core",
        "shakespeare",
        "blaze-html",
    }
)

STALE_BRAND_PATTERNS: tuple[tuple[str, re.Pattern[str]], ...] = (
    ("laravel-hs", re.compile(r"\blaravel-hs\b", re.IGNORECASE)),
    ("Laravel Haskell", re.compile(r"\bLaravel Haskell\b")),
    ("src/Laravel/", re.compile(r"src/Laravel/")),
    ("Caravel", re.compile(r"\bCaravel\b", re.IGNORECASE)),
    ("GeorgeBuilds framework family", re.compile(r"\bGeorgeBuilds framework family\b", re.IGNORECASE)),
)

PLANNING_LABEL_RE = re.compile(r"\b(?:Square|Squares|Gate|Gates|Batch|Batches)\s+`?\d", re.IGNORECASE)
FIXTURE_ID_RE = re.compile(r"\bIC-(\d{2})\b")
FIXTURE_FILENAME_RE = re.compile(r"^ic-(\d{2})-[a-z0-9-]+\.json$")
SIMPLE_CLAUSE_RE = re.compile(r"^(>=|<=|\^>=|==|>|<)\s*([0-9]+(?:\.[0-9]+)*)$")
DEP_ENTRY_RE = re.compile(r"^([A-Za-z0-9-]+(?::[A-Za-z0-9-]+)?)\s*(.*)$")


def scan_stale_tokens(text: str, rel_label: str) -> list[str]:
    hits: list[str] = []
    for line_no, line in enumerate(text.splitlines(), start=1):
        for token_name, pat in STALE_BRAND_PATTERNS:
            if pat.search(line):
                hits.append(f"{rel_label}:{line_no}: stale brand token '{token_name}'")
    return hits


def scan_planning_labels(text: str, rel_label: str) -> list[str]:
    hits: list[str] = []
    for line_no, line in enumerate(text.splitlines(), start=1):
        m = PLANNING_LABEL_RE.search(line)
        if m:
            hits.append(f"{rel_label}:{line_no}: leaked internal planning label '{m.group(0)}'")
    return hits


def extract_haddock_comments(source: str) -> list[tuple[int, str]]:
    """Extract (line_no, comment_text) tuples for Haskell Haddock line and block comments."""
    comments: list[tuple[int, str]] = []
    n = len(source)
    i = 0
    line_no = 1
    in_string = False
    in_char = False

    while i < n:
        ch = source[i]
        nxt = source[i + 1] if i + 1 < n else ""

        if in_string:
            if ch == "\\" and i + 1 < n:
                if source[i + 1] == "\n":
                    line_no += 1
                i += 2
                continue
            if ch == '"':
                in_string = False
            elif ch == "\n":
                line_no += 1
            i += 1
            continue

        if in_char:
            if ch == "\\" and i + 1 < n:
                i += 2
                continue
            if ch == "'":
                in_char = False
            elif ch == "\n":
                line_no += 1
            i += 1
            continue

        if ch == '"':
            in_string = True
            i += 1
            continue

        if ch == "'" and i > 0 and not (source[i - 1].isalnum() or source[i - 1] == "_"):
            # Character literal (avoid treating prime identifiers like x' as char literals)
            if i + 2 < n and (source[i + 2] == "'" or source[i + 1] == "\\"):
                in_char = True
                i += 1
                continue

        # Block comment {- ... -}
        if ch == "{" and nxt == "-":
            start_line = line_no
            j = i + 2
            depth = 1
            buf: list[str] = []
            while j < n and depth > 0:
                c = source[j]
                cn = source[j + 1] if j + 1 < n else ""
                if c == "{" and cn == "-":
                    depth += 1
                    buf.append("{-")
                    j += 2
                elif c == "-" and cn == "}":
                    depth -= 1
                    if depth > 0:
                        buf.append("-}")
                    j += 2
                else:
                    if c == "\n":
                        line_no += 1
                    buf.append(c)
                    j += 1
            body = "".join(buf)
            stripped = body.lstrip()
            if stripped.startswith("|") or stripped.startswith("^") or stripped.startswith("*"):
                comments.append((start_line, body))
            i = j
            continue

        # Line comment -- ...
        if ch == "-" and nxt == "-":
            j = i + 2
            while j < n and source[j] == "-":
                j += 1
            if j >= n or source[j] not in "!#$%&*+./<=>?@\\^|-~:":
                start_line = line_no
                end = source.find("\n", i)
                if end == -1:
                    end = n
                body = source[j:end]
                stripped = body.lstrip()
                if stripped.startswith("|") or stripped.startswith("^") or stripped.startswith("*"):
                    comments.append((start_line, body))
                i = end
                continue

        if ch == "\n":
            line_no += 1
        i += 1

    return comments


def scan_haddock_planning_labels(source: str, rel_label: str) -> list[str]:
    hits: list[str] = []
    for start_line, body in extract_haddock_comments(source):
        for offset, subline in enumerate(body.splitlines()):
            m = PLANNING_LABEL_RE.search(subline)
            if m:
                hits.append(
                    f"{rel_label}:{start_line + offset}: leaked planning label in Haddock '{m.group(0)}'"
                )
    return hits


def check_trademark_disclaimer(text: str, required_phrase: str, rel_label: str) -> list[str]:
    if required_phrase not in text:
        return [f"{rel_label}: missing required trademark/non-affiliation phrase '{required_phrase}'"]
    return []


def parse_cabal_metadata(cabal_path: Path) -> dict[str, Any]:
    raw_lines = cabal_path.read_text(encoding="utf-8").splitlines()
    top_fields: dict[str, str] = {}
    source_repo_head: dict[str, str] = {}
    executables: list[str] = []
    library_deps: list[tuple[str, str]] = []

    section = "top"
    active_top_key: str | None = None
    in_lib_deps = False
    lib_deps_indent = 0
    dep_lines: list[str] = []

    def flush_lib_deps() -> None:
        nonlocal dep_lines
        if not dep_lines:
            return
        combined = " ".join(p.strip() for p in dep_lines if p.strip())
        for raw_item in combined.split(","):
            item = raw_item.strip()
            if not item:
                continue
            m = DEP_ENTRY_RE.match(item)
            if m:
                library_deps.append((m.group(1).split(":", 1)[0], m.group(2).strip()))
        dep_lines = []

    for raw_line in raw_lines:
        clean = raw_line.split("--", 1)[0].rstrip()
        if not clean.strip():
            continue
        indent = len(clean) - len(clean.lstrip(" "))
        stripped = clean.strip()

        if indent == 0:
            flush_lib_deps()
            in_lib_deps = False
            active_top_key = None
            low = stripped.lower()
            if low.startswith("source-repository "):
                kind = stripped.split(None, 1)[1].strip().lower()
                section = f"source-repository:{kind}"
                continue
            if low == "library" or low.startswith("library "):
                section = "library"
                continue
            exe_m = re.match(r"^executable\s+(\S+)", stripped, re.IGNORECASE)
            if exe_m:
                executables.append(exe_m.group(1))
                section = "other"
                continue
            if re.match(r"^(test-suite|benchmark|common|flag)\s+\S+", stripped, re.IGNORECASE):
                section = "other"
                continue
            if ":" in stripped:
                key, val = stripped.split(":", 1)
                k_l = key.strip().lower()
                top_fields[k_l] = val.strip()
                active_top_key = k_l
                section = "top"
            continue

        if section == "top" and active_top_key is not None:
            prev = top_fields.get(active_top_key, "")
            top_fields[active_top_key] = f"{prev} {stripped}".strip()
            continue

        if section == "source-repository:head":
            if ":" in stripped:
                key, val = stripped.split(":", 1)
                source_repo_head[key.strip().lower()] = val.strip()
            continue

        if section == "library":
            if in_lib_deps and indent > lib_deps_indent:
                dep_lines.append(stripped)
                continue
            if in_lib_deps:
                flush_lib_deps()
                in_lib_deps = False
            if ":" in stripped and not stripped.startswith(","):
                key, val = stripped.split(":", 1)
                if key.strip().lower() == "build-depends":
                    in_lib_deps = True
                    lib_deps_indent = indent
                    if val.strip():
                        dep_lines.append(val.strip())

    flush_lib_deps()
    return {
        "top": top_fields,
        "source_repo_head": source_repo_head,
        "executables": executables,
        "library_deps": library_deps,
    }


def validate_pvp_bound(dep_name: str, expr: str) -> list[str]:
    if not expr.strip():
        return [f"library dependency '{dep_name}' is missing explicit PVP lower and upper bounds"]
    if "||" in expr:
        return [f"library dependency '{dep_name}' uses '||' union bounds ({expr})"]
    clauses = [c.strip(" ()") for c in expr.split("&&") if c.strip(" ()")]
    has_lower = False
    has_upper = False
    errors: list[str] = []
    for clause in clauses:
        m = SIMPLE_CLAUSE_RE.match(clause)
        if not m:
            errors.append(f"library dependency '{dep_name}' has invalid PVP clause '{clause}'")
            continue
        op, ver = m.group(1), m.group(2)
        if op in (">=", ">", "==", "^>="):
            has_lower = True
        if op in ("<", "<=", "==", "^>="):
            has_upper = True
            if op in ("<", "<=") and len(ver.split(".")) < 2:
                errors.append(
                    f"library dependency '{dep_name}' uses single-component upper bound '{op} {ver}'"
                )
    if not has_lower:
        errors.append(f"library dependency '{dep_name}' is missing a PVP lower bound")
    if not has_upper:
        errors.append(f"library dependency '{dep_name}' is missing a PVP upper bound")
    return errors


def audit_inertia_matrix_texts(
    matrix_md: str,
    fixtures: dict[str, dict[str, Any]],
) -> tuple[dict[str, Any], list[str]]:
    errors: list[str] = []
    fixture_ids: set[str] = set()

    for fname, payload in sorted(fixtures.items()):
        m = FIXTURE_FILENAME_RE.match(fname)
        if not m:
            errors.append(f"Conformance fixture filename '{fname}' does not match ic-XX-<slug>.json")
            continue
        expected_id = f"IC-{m.group(1)}"
        schema_ver = payload.get("schemaVersion")
        fid = payload.get("id")
        if schema_ver != 1:
            errors.append(f"{fname}: expected schemaVersion 1, got {schema_ver!r}")
        if fid != expected_id:
            errors.append(f"{fname}: internal id {fid!r} does not match filename id {expected_id!r}")
        else:
            fixture_ids.add(fid)

    # Inspect Protocol coverage Markdown table rows (every Supported row must cite >= 1 IC-XX)
    # and Conformance fixture catalog table rows (dynamic expected fixture count and filename parity).
    in_coverage_table = False
    in_catalog_table = False
    supported_rows_checked = 0
    catalog_ids: set[str] = set()
    catalog_files: set[str] = set()
    for line_no, raw_line in enumerate(matrix_md.splitlines(), start=1):
        line = raw_line.strip()
        if line.startswith("| Inertia v3 capability |"):
            in_coverage_table = True
            in_catalog_table = False
            continue
        if line.startswith("| Fixture ID |"):
            in_catalog_table = True
            in_coverage_table = False
            continue
        if in_coverage_table:
            if not line.startswith("|"):
                in_coverage_table = False
                continue
            if set(line.replace("|", "").replace("-", "").replace(":", "").strip()) == set():
                continue
            cells = [c.strip() for c in line.strip("|").split("|")]
            if len(cells) >= 3:
                capability, status_cell, fixture_cell = cells[0], cells[1], cells[2]
                if status_cell.lower() == "supported":
                    supported_rows_checked += 1
                    row_refs = FIXTURE_ID_RE.findall(fixture_cell)
                    if not row_refs:
                        errors.append(
                            f"docs/reference/inertia-matrix.md:{line_no}: Supported row '{capability}' cites zero IC-XX fixture IDs"
                        )
        elif in_catalog_table:
            if not line.startswith("|"):
                in_catalog_table = False
                continue
            if set(line.replace("|", "").replace("-", "").replace(":", "").strip()) == set():
                continue
            cells = [c.strip() for c in line.strip("|").split("|")]
            if len(cells) >= 2:
                row_ids = FIXTURE_ID_RE.findall(cells[0])
                fname_cell = cells[1].strip("`").strip()
                if len(row_ids) == 1:
                    catalog_ids.add(f"IC-{row_ids[0]}")
                if fname_cell:
                    catalog_files.add(fname_cell)

    if supported_rows_checked == 0:
        errors.append("docs/reference/inertia-matrix.md: could not locate Supported rows in Protocol coverage table")

    matrix_ref_ids = {f"IC-{num}" for num in FIXTURE_ID_RE.findall(matrix_md)}
    orphan_fixtures = sorted(fixture_ids - matrix_ref_ids)
    missing_fixtures = sorted(matrix_ref_ids - fixture_ids)

    expected_count = len(catalog_ids) if catalog_ids else len(matrix_ref_ids)
    if len(fixture_ids) < 16:
        errors.append(f"Expected at least 16 conformance fixtures (IC-01..IC-16+), found {len(fixture_ids)}")
    if catalog_ids and fixture_ids != catalog_ids:
        errors.append(
            f"Conformance fixture catalog mismatch: catalog declares {len(catalog_ids)} IDs, Fixtures/Conformance/ has {len(fixture_ids)}"
        )
    if catalog_files and set(fixtures.keys()) != catalog_files:
        extra_files = sorted(set(fixtures.keys()) - catalog_files)
        missing_files = sorted(catalog_files - set(fixtures.keys()))
        errors.append(
            f"Conformance fixture catalog filename mismatch: extra={extra_files}, missing={missing_files}"
        )
    if fixture_ids:
        expected_seq = {f"IC-{n:02d}" for n in range(1, len(fixture_ids) + 1)}
        if fixture_ids != expected_seq:
            errors.append(
                f"Conformance fixture IDs must be sequential IC-01..IC-{len(fixture_ids):02d}, got {sorted(fixture_ids)}"
            )
    if orphan_fixtures:
        errors.append(
            f"Orphan conformance fixture(s) not referenced in docs/reference/inertia-matrix.md: {', '.join(orphan_fixtures)}"
        )
    if missing_fixtures:
        errors.append(
            f"Fixture ID(s) referenced in docs/reference/inertia-matrix.md missing from Fixtures/Conformance/: {', '.join(missing_fixtures)}"
        )

    report = {
        "fixtureCount": len(fixture_ids),
        "expectedCount": expected_count,
        "matrixRefs": len(matrix_ref_ids),
        "orphanFixtures": orphan_fixtures,
        "missingFixtures": missing_fixtures,
        "passed": len(errors) == 0,
    }
    return report, errors


def inspect_tarball_members(
    pkg_name: str,
    version: str,
    members: list[str],
    license_bytes: bytes | None,
    root_license_bytes: bytes,
    changelog_text: str | None,
    expected_inertia_fixtures: int = 16,
) -> tuple[int, list[str]]:
    """Inspect extracted metadata of a single sdist tarball; return (inertia_fixture_count, errors)."""
    errors: list[str] = []
    prefix = f"{pkg_name}-{version}"
    required = [
        f"{prefix}/{pkg_name}.cabal",
        f"{prefix}/LICENSE",
        f"{prefix}/CHANGELOG.md",
    ]
    for req in required:
        if req not in members:
            errors.append(f"{pkg_name}-{version}.tar.gz: missing required file '{req}'")

    if license_bytes is not None and license_bytes != root_license_bytes:
        errors.append(f"{pkg_name}-{version}.tar.gz: bundled LICENSE differs from root MIT LICENSE")

    if changelog_text is not None and f"## {version}" not in changelog_text:
        errors.append(
            f"{pkg_name}-{version}.tar.gz: bundled CHANGELOG.md does not contain '## {version}' heading"
        )

    for member in members:
        parts = Path(member).parts
        if any(part in FORBIDDEN_TARBALL_PARTS for part in parts):
            errors.append(f"{pkg_name}-{version}.tar.gz: leaked forbidden artifact '{member}'")

    inertia_fixtures_bundled = 0
    if pkg_name == "haskavel-inertia":
        fix_prefix = f"{prefix}/test/Fixtures/Conformance/"
        bundled = [
            Path(m).name
            for m in members
            if m.startswith(fix_prefix) and FIXTURE_FILENAME_RE.match(Path(m).name)
        ]
        inertia_fixtures_bundled = len(bundled)
        if inertia_fixtures_bundled != expected_inertia_fixtures:
            errors.append(
                f"{pkg_name}-{version}.tar.gz: expected {expected_inertia_fixtures} bundled conformance fixtures under test/Fixtures/Conformance/, found {inertia_fixtures_bundled}"
            )

    return inertia_fixtures_bundled, errors


def check_driver_isolation_texts(
    default_project_text: str,
    drivers_project_text: str,
    smtp_license_text: str | None,
    smtp_patch_present: bool,
    public_dist_doc_text: str | None,
) -> tuple[dict[str, Any], list[str]]:
    errors: list[str] = []
    vendor_in_default = "vendor/smtp-mail" in default_project_text
    if vendor_in_default:
        errors.append("cabal.project must not reference vendor/smtp-mail-0.3.0.0")
    if "vendor/smtp-mail-0.3.0.0" not in drivers_project_text:
        errors.append("cabal.project.drivers must reference vendor/smtp-mail-0.3.0.0")
    if smtp_license_text is None or "Redistribution and use in source and binary forms" not in smtp_license_text:
        errors.append("vendor/smtp-mail-0.3.0.0/LICENSE missing or not BSD-3-Clause")
    if not smtp_patch_present:
        errors.append("vendor/smtp-mail-0.3.0.0/PATCH.md is missing")
    if public_dist_doc_text is None or "vendor/smtp-mail-0.3.0.0" not in public_dist_doc_text:
        errors.append("docs/guide/public-distribution.md must document vendor/smtp-mail-0.3.0.0 overlay policy")

    report = {
        "vendorInDefaultProject": vendor_in_default,
        "smtpPatchDocPresent": smtp_patch_present,
        "passed": len(errors) == 0,
    }
    return report, errors


def run_selftest() -> int:
    failures: list[str] = []

    # Probe 1: Stale brand tokens must be caught
    stale_hits = scan_stale_tokens("Install laravel-hs from Caravel today!", "README.md")
    if len(stale_hits) < 2:
        failures.append(f"Expected >= 2 stale brand hits, got {stale_hits}")

    # Probe 2: Missing Laravel trademark disclaimer must be caught
    tm_hits = check_trademark_disclaimer("Just a readme.", EXPECTED_DISCLAIMER, "README.md")
    if not tm_hits:
        failures.append("Expected missing trademark disclaimer to fail")

    # Probe 3: Leaked internal planning labels in public docs and Haddock comments must be caught
    doc_label_hits = scan_planning_labels("Shipped in Square 4.3 with Gate 5 passing.", "docs/guide/example.md")
    if not doc_label_hits:
        failures.append("Expected planning label in public Markdown to fail")
    hs_sample = (
        'module Demo where\n'
        '-- | Helper added in Square 1.3.\n'
        'foo :: String\n'
        'foo = "-- Square 2.1 inside string literal is ignored"\n'
    )
    haddock_hits = scan_haddock_planning_labels(hs_sample, "packages/demo/src/Demo.hs")
    if len(haddock_hits) != 1:
        failures.append(f"Expected exactly 1 Haddock planning label hit, got {haddock_hits}")

    # Probe 4: Matrix-to-fixture drift (missing fixture, orphan fixture, uncited Supported row)
    bad_matrix = (
        "| Inertia v3 capability | Status | Fixture ID(s) | Behavior |\n"
        "| --- | --- | --- | --- |\n"
        "| Missing ref | Supported | - | No ref |\n"
        "| Good ref | Supported | `IC-01`, `IC-99` | Ref |\n"
    )
    bad_fixtures = {
        "ic-01-initial.json": {"schemaVersion": 1, "id": "IC-01"},
        "ic-02-orphan.json": {"schemaVersion": 1, "id": "IC-02"},
    }
    mat_rep, mat_errs = audit_inertia_matrix_texts(bad_matrix, bad_fixtures)
    if mat_rep["passed"] or "IC-02" not in mat_rep["orphanFixtures"] or "IC-99" not in mat_rep["missingFixtures"]:
        failures.append(f"Expected matrix bijection drift failure, got rep={mat_rep} errs={mat_errs}")

    # Probe 5: Tarball inspection catches missing CHANGELOG.md, leaked .notes/, and missing fixtures
    _, tar_errs = inspect_tarball_members(
        "haskavel-inertia",
        "0.1.0.0",
        [
            "haskavel-inertia-0.1.0.0/haskavel-inertia.cabal",
            "haskavel-inertia-0.1.0.0/LICENSE",
            "haskavel-inertia-0.1.0.0/.notes/secret.md",
        ],
        b"MIT",
        b"MIT",
        None,
    )
    if len(tar_errs) < 3:
        failures.append(f"Expected >= 3 tarball errors (missing CHANGELOG, leaked .notes, missing fixtures), got {tar_errs}")

    # Probe 6: Vendored smtp-mail leaking into default cabal.project must be caught
    drv_rep, drv_errs = check_driver_isolation_texts(
        "packages: packages/haskavel-core vendor/smtp-mail-0.3.0.0\n",
        "packages: vendor/smtp-mail-0.3.0.0\n",
        "Redistribution and use in source and binary forms",
        True,
        "Policy mentions vendor/smtp-mail-0.3.0.0",
    )
    if drv_rep["passed"] or not drv_rep["vendorInDefaultProject"]:
        failures.append(f"Expected driver isolation failure, got rep={drv_rep} errs={drv_errs}")

    if failures:
        for f in failures:
            print(f"SELFTEST FAIL: {f}", file=sys.stderr)
        return 1

    print("verify-release-readiness selftest passed: 6/6 negative probes caught cleanly")
    return 0


def collect_active_doc_markdown(repo_root: Path) -> list[Path]:
    docs_dir = repo_root / "docs"
    result: list[Path] = []
    for root, dirs, files in os.walk(docs_dir):
        dirs[:] = [d for d in sorted(dirs) if d not in {"node_modules", ".vitepress", "snippets"}]
        for fname in sorted(files):
            if fname.endswith(".md"):
                result.append(Path(root) / fname)
    return result


def run_audit(
    repo_root: Path,
    skip_cabal_check: bool = False,
    skip_sdist: bool = False,
    require_dist_llms: bool = False,
) -> dict[str, Any]:
    all_errors: list[str] = []

    # --- 1. Naming and brand hygiene ---
    naming_errors: list[str] = []
    naming_scan_files: list[Path] = [
        repo_root / "README.md",
        repo_root / "SECURITY.md",
        repo_root / "CONTRIBUTING.md",
        repo_root / "CHANGELOG.md",
        repo_root / "docs/.vitepress/config.ts",
        repo_root / "docs/.vitepress/theme/AlphaBanner.vue",
    ]
    for pkg in FRAMEWORK_PACKAGES:
        pkg_dir = repo_root / pkg["dir"]
        naming_scan_files.append(pkg_dir / f"{pkg['name']}.cabal")
        naming_scan_files.append(pkg_dir / "CHANGELOG.md")
    naming_scan_files.extend(collect_active_doc_markdown(repo_root))

    dist_llms = repo_root / "docs/.vitepress/dist/llms.txt"
    dist_llms_full = repo_root / "docs/.vitepress/dist/llms-full.txt"
    if dist_llms.is_file():
        naming_scan_files.append(dist_llms)
    if dist_llms_full.is_file():
        naming_scan_files.append(dist_llms_full)

    stale_hits: list[str] = []
    for path in naming_scan_files:
        if path.is_file():
            rel = path.relative_to(repo_root).as_posix()
            stale_hits.extend(scan_stale_tokens(path.read_text(encoding="utf-8"), rel))
    naming_errors.extend(stale_hits)

    cli_cabal = parse_cabal_metadata(repo_root / "packages/haskavel-cli/haskavel-cli.cabal")
    cli_executable = "haskavel" if "haskavel" in cli_cabal["executables"] else (
        cli_cabal["executables"][0] if cli_cabal["executables"] else ""
    )
    if cli_executable != "haskavel":
        naming_errors.append(
            f"packages/haskavel-cli/haskavel-cli.cabal: expected executable 'haskavel', found {cli_cabal['executables']!r}"
        )

    readme_text = (repo_root / "README.md").read_text(encoding="utf-8")
    if EXPECTED_REPO_HTTPS not in readme_text:
        naming_errors.append(f"README.md: missing repository URL '{EXPECTED_REPO_HTTPS}'")
    vp_config_text = (repo_root / "docs/.vitepress/config.ts").read_text(encoding="utf-8")
    if EXPECTED_DOCS_BASE not in vp_config_text:
        naming_errors.append(f"docs/.vitepress/config.ts: missing docs base '{EXPECTED_DOCS_BASE}'")
    if EXPECTED_REPO_HTTPS not in vp_config_text:
        naming_errors.append(f"docs/.vitepress/config.ts: missing repo URL '{EXPECTED_REPO_HTTPS}'")

    naming_audit = {
        "staleTokenHits": len(stale_hits),
        "cliExecutable": cli_executable,
        "passed": len(naming_errors) == 0,
    }
    all_errors.extend(naming_errors)

    # --- 2. Trademark disclaimer and community files ---
    legal_errors: list[str] = []
    root_license_path = repo_root / "LICENSE"
    root_license_bytes = root_license_path.read_bytes() if root_license_path.is_file() else b""
    root_license_text = root_license_bytes.decode("utf-8", errors="replace")
    license_mit = (
        "MIT License" in root_license_text
        and "Permission is hereby granted, free of charge" in root_license_text
    )
    if not license_mit:
        legal_errors.append("LICENSE: missing or invalid MIT License text")

    security_path = repo_root / "SECURITY.md"
    security_text = security_path.read_text(encoding="utf-8") if security_path.is_file() else ""
    security_ok = EXPECTED_SECURITY_ADVISORY_URL in security_text
    if not security_ok:
        legal_errors.append(f"SECURITY.md: missing GitHub Security Advisories URL '{EXPECTED_SECURITY_ADVISORY_URL}'")

    contributing_path = repo_root / "CONTRIBUTING.md"
    contributing_text = contributing_path.read_text(encoding="utf-8") if contributing_path.is_file() else ""
    contributing_ok = bool(contributing_text) and ("MIT" in contributing_text)
    if not contributing_ok:
        legal_errors.append("CONTRIBUTING.md: missing or does not reference MIT License")

    disclaimers_verified: list[str] = []
    alpha_banner_text = (repo_root / "docs/.vitepress/theme/AlphaBanner.vue").read_text(encoding="utf-8")

    disclaimer_targets: list[tuple[str, str, str]] = [
        ("README.md", readme_text, EXPECTED_DISCLAIMER),
        ("docs/.vitepress/config.ts", vp_config_text, EXPECTED_DISCLAIMER),
        ("AlphaBanner.vue", alpha_banner_text, EXPECTED_BANNER_DISCLAIMER),
    ]
    if dist_llms.is_file():
        disclaimer_targets.append(("llms.txt", dist_llms.read_text(encoding="utf-8"), EXPECTED_DISCLAIMER))
    elif require_dist_llms:
        legal_errors.append("docs/.vitepress/dist/llms.txt: missing built llms.txt (--require-dist-llms)")
    else:
        gen_llms_text = (repo_root / "docs/scripts/generate-llms.mjs").read_text(encoding="utf-8")
        disclaimer_targets.append(("llms.txt", gen_llms_text, EXPECTED_DISCLAIMER))

    for label, text, phrase in disclaimer_targets:
        errs = check_trademark_disclaimer(text, phrase, label)
        if errs:
            legal_errors.extend(errs)
        else:
            disclaimers_verified.append(label)

    trademark_and_legal = {
        "licenseMit": license_mit,
        "securityPolicyOk": security_ok,
        "contributingOk": contributing_ok,
        "disclaimersVerified": disclaimers_verified,
        "passed": len(legal_errors) == 0,
    }
    all_errors.extend(legal_errors)

    # --- 3. Zero leaked internal planning labels ---
    public_label_hits: list[str] = []
    public_label_files: list[Path] = [
        repo_root / "README.md",
        repo_root / "SECURITY.md",
        repo_root / "CONTRIBUTING.md",
        repo_root / "CHANGELOG.md",
    ]
    for pkg in FRAMEWORK_PACKAGES:
        pkg_dir = repo_root / pkg["dir"]
        public_label_files.append(pkg_dir / f"{pkg['name']}.cabal")
        public_label_files.append(pkg_dir / "CHANGELOG.md")
    for doc_path in collect_active_doc_markdown(repo_root):
        rel = doc_path.relative_to(repo_root).as_posix()
        if rel not in ARCHIVED_DOC_PATHS:
            public_label_files.append(doc_path)
    if dist_llms.is_file():
        public_label_files.append(dist_llms)
    if dist_llms_full.is_file():
        public_label_files.append(dist_llms_full)

    for path in public_label_files:
        if path.is_file():
            rel = path.relative_to(repo_root).as_posix()
            public_label_hits.extend(scan_planning_labels(path.read_text(encoding="utf-8"), rel))

    haddock_label_hits: list[str] = []
    for pkg in FRAMEWORK_PACKAGES:
        src_dir = repo_root / pkg["dir"] / "src"
        if src_dir.is_dir():
            for hs_path in sorted(src_dir.rglob("*.hs")):
                rel = hs_path.relative_to(repo_root).as_posix()
                haddock_label_hits.extend(
                    scan_haddock_planning_labels(hs_path.read_text(encoding="utf-8"), rel)
                )

    planning_label_audit = {
        "publicFileHits": len(public_label_hits),
        "haddockHeaderHits": len(haddock_label_hits),
        "passed": len(public_label_hits) == 0 and len(haddock_label_hits) == 0,
    }
    all_errors.extend(public_label_hits)
    all_errors.extend(haddock_label_hits)

    # --- 4. Inertia matrix bijection ---
    matrix_path = repo_root / "docs/reference/inertia-matrix.md"
    fixtures_dir = repo_root / "packages/haskavel-inertia/test/Fixtures/Conformance"
    fixtures_loaded: dict[str, dict[str, Any]] = {}
    matrix_errors: list[str] = []

    if not fixtures_dir.is_dir():
        matrix_errors.append("packages/haskavel-inertia/test/Fixtures/Conformance directory is missing")
    else:
        for fpath in sorted(fixtures_dir.glob("*.json")):
            try:
                fixtures_loaded[fpath.name] = json.loads(fpath.read_text(encoding="utf-8"))
            except json.JSONDecodeError as exc:
                matrix_errors.append(f"{fpath.name}: invalid JSON ({exc})")

    if not matrix_path.is_file():
        matrix_errors.append("docs/reference/inertia-matrix.md is missing")
        inertia_matrix_audit = {
            "fixtureCount": len(fixtures_loaded),
            "matrixRefs": 0,
            "orphanFixtures": [],
            "missingFixtures": [],
            "passed": False,
        }
    else:
        inertia_matrix_audit, bio_errors = audit_inertia_matrix_texts(
            matrix_path.read_text(encoding="utf-8"),
            fixtures_loaded,
        )
        matrix_errors.extend(bio_errors)
        if matrix_errors:
            inertia_matrix_audit["passed"] = False
    all_errors.extend(matrix_errors)

    # --- 5. Six-package metadata, cabal check, and cabal sdist tarball audit ---
    sdist_errors: list[str] = []
    cabal_check_failures = 0
    tarball_failures = 0
    inertia_fixtures_bundled = 0
    release_version = ""

    for pkg in FRAMEWORK_PACKAGES:
        name = pkg["name"]
        pkg_dir = repo_root / pkg["dir"]
        cabal_path = pkg_dir / f"{name}.cabal"
        parsed = parse_cabal_metadata(cabal_path)
        top = parsed["top"]
        repo_head = parsed["source_repo_head"]

        pkg_ver = top.get("version", "")
        if not release_version:
            release_version = pkg_ver
        elif pkg_ver != release_version:
            sdist_errors.append(f"{cabal_path.name}: version '{pkg_ver}' != '{release_version}'")

        if top.get("license") != "MIT":
            sdist_errors.append(f"{name}.cabal: expected license 'MIT', got {top.get('license')!r}")
        if top.get("license-file") != "LICENSE":
            sdist_errors.append(f"{name}.cabal: expected license-file 'LICENSE', got {top.get('license-file')!r}")
        if "CHANGELOG.md" not in top.get("extra-doc-files", "").split():
            sdist_errors.append(f"{name}.cabal: extra-doc-files must include CHANGELOG.md")
        if top.get("homepage") != EXPECTED_HOMEPAGE:
            sdist_errors.append(f"{name}.cabal: expected homepage '{EXPECTED_HOMEPAGE}', got {top.get('homepage')!r}")
        if top.get("bug-reports") != EXPECTED_BUG_REPORTS:
            sdist_errors.append(f"{name}.cabal: expected bug-reports '{EXPECTED_BUG_REPORTS}', got {top.get('bug-reports')!r}")
        if repo_head.get("type") != "git" or repo_head.get("location") != EXPECTED_REPO_URL or repo_head.get("subdir") != pkg["dir"]:
            sdist_errors.append(f"{name}.cabal: incomplete or mismatched source-repository head stanza: {repo_head!r}")

        for dep_name, bounds in parsed["library_deps"]:
            for err in validate_pvp_bound(dep_name, bounds):
                sdist_errors.append(f"{name}.cabal: {err}")
            if name == "haskavel-inertia" and dep_name in FORBIDDEN_INERTIA_LIB_DEPS:
                sdist_errors.append(
                    f"haskavel-inertia.cabal: library stanza must not depend on '{dep_name}'"
                )

        if name == "haskavel-inertia":
            extra_src = top.get("extra-source-files", "")
            if "test/Fixtures/Conformance/*.json" not in extra_src:
                sdist_errors.append(
                    "haskavel-inertia.cabal: extra-source-files must declare test/Fixtures/Conformance/*.json"
                )

        if not skip_cabal_check:
            proc = subprocess.run(
                ["cabal", "check"],
                cwd=pkg_dir,
                capture_output=True,
                text=True,
                check=False,
            )
            clean_msg = "No errors or warnings could be found in the package."
            if proc.returncode != 0 or clean_msg not in proc.stdout or proc.stderr.strip():
                cabal_check_failures += 1
                sdist_errors.append(
                    f"{name}: cabal check failed (rc={proc.returncode}): {proc.stdout.strip()} {proc.stderr.strip()}".strip()
                )

    if not skip_sdist and release_version:
        default_pkgs = [p["name"] for p in FRAMEWORK_PACKAGES if p["plan"] == "default"]
        driver_pkgs = [p["name"] for p in FRAMEWORK_PACKAGES if p["plan"] == "drivers"]
        with tempfile.TemporaryDirectory(prefix="haskavel-readiness-sdist-") as tmp:
            tmp_path = Path(tmp)
            for proj_file, pkg_names in (
                ("cabal.project", default_pkgs),
                ("cabal.project.drivers", driver_pkgs),
            ):
                proc = subprocess.run(
                    ["cabal", "sdist", f"--project-file={proj_file}", "-o", str(tmp_path), *pkg_names],
                    cwd=repo_root,
                    capture_output=True,
                    text=True,
                    check=False,
                )
                if proc.returncode != 0:
                    tarball_failures += len(pkg_names)
                    sdist_errors.append(
                        f"cabal sdist failed ({proj_file}): {proc.stderr.strip() or proc.stdout.strip()}"
                    )
                    continue

            for pkg in FRAMEWORK_PACKAGES:
                name = pkg["name"]
                tar_path = tmp_path / f"{name}-{release_version}.tar.gz"
                if not tar_path.is_file():
                    tarball_failures += 1
                    sdist_errors.append(f"Expected sdist tarball missing: {tar_path.name}")
                    continue

                with tarfile.open(tar_path, "r:gz") as tf:
                    members = tf.getnames()
                    prefix = f"{name}-{release_version}"
                    lic_member = f"{prefix}/LICENSE"
                    chg_member = f"{prefix}/CHANGELOG.md"
                    lic_bytes = tf.extractfile(lic_member).read() if lic_member in members else None
                    chg_text = (
                        tf.extractfile(chg_member).read().decode("utf-8", errors="replace")
                        if chg_member in members
                        else None
                    )

                bundled_count, pkg_tar_errors = inspect_tarball_members(
                    name,
                    release_version,
                    members,
                    lic_bytes,
                    root_license_bytes,
                    chg_text,
                    expected_inertia_fixtures=max(16, inertia_matrix_audit.get("fixtureCount", 16)),
                )
                if name == "haskavel-inertia":
                    inertia_fixtures_bundled = bundled_count
                if pkg_tar_errors:
                    tarball_failures += 1
                    sdist_errors.extend(pkg_tar_errors)
    elif skip_sdist:
        inertia_fixtures_bundled = inertia_matrix_audit["fixtureCount"]

    sdist_audit = {
        "packagesChecked": [p["name"] for p in FRAMEWORK_PACKAGES],
        "cabalCheckFailures": cabal_check_failures,
        "tarballFailures": tarball_failures,
        "inertiaFixturesBundled": inertia_fixtures_bundled,
        "passed": len(sdist_errors) == 0,
    }
    all_errors.extend(sdist_errors)

    # --- 6. Driver isolation audit ---
    default_proj_text = (repo_root / "cabal.project").read_text(encoding="utf-8")
    drivers_proj_text = (repo_root / "cabal.project.drivers").read_text(encoding="utf-8")
    smtp_lic_path = repo_root / "vendor/smtp-mail-0.3.0.0/LICENSE"
    smtp_patch_path = repo_root / "vendor/smtp-mail-0.3.0.0/PATCH.md"
    pub_dist_path = repo_root / "docs/guide/public-distribution.md"

    driver_isolation_audit, drv_errors = check_driver_isolation_texts(
        default_proj_text,
        drivers_proj_text,
        smtp_lic_path.read_text(encoding="utf-8") if smtp_lic_path.is_file() else None,
        smtp_patch_path.is_file(),
        pub_dist_path.read_text(encoding="utf-8") if pub_dist_path.is_file() else None,
    )
    all_errors.extend(drv_errors)

    overall_passed = len(all_errors) == 0
    return {
        "schemaVersion": 1,
        "passed": overall_passed,
        "namingAudit": naming_audit,
        "trademarkAndLegal": trademark_and_legal,
        "planningLabelAudit": planning_label_audit,
        "inertiaMatrixAudit": inertia_matrix_audit,
        "sdistAudit": sdist_audit,
        "driverIsolationAudit": driver_isolation_audit,
        "errors": all_errors,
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
        "--json-out",
        type=Path,
        default=None,
        help="Write structured schemaVersion 1 JSON audit report to this path",
    )
    ap.add_argument(
        "--skip-cabal-check",
        action="store_true",
        help="Skip running cabal check across the six MIT packages",
    )
    ap.add_argument(
        "--skip-sdist",
        action="store_true",
        help="Skip building and inspecting cabal sdist tarballs",
    )
    ap.add_argument(
        "--require-dist-llms",
        action="store_true",
        help="Require built docs/.vitepress/dist/llms.txt to exist on disk",
    )
    ap.add_argument(
        "--selftest",
        action="store_true",
        help="Run built-in negative probes verifying drift, stale brand, and tarball regressions fail",
    )
    args = ap.parse_args()

    if args.selftest:
        return run_selftest()

    report = run_audit(
        repo_root=args.repo_root.resolve(),
        skip_cabal_check=args.skip_cabal_check,
        skip_sdist=args.skip_sdist,
        require_dist_llms=args.require_dist_llms,
    )

    if args.json_out is not None:
        args.json_out.parent.mkdir(parents=True, exist_ok=True)
        args.json_out.write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")

    if report["passed"]:
        print(
            "verify-release-readiness passed: "
            f"naming=OK (stale={report['namingAudit']['staleTokenHits']}, cli={report['namingAudit']['cliExecutable']}), "
            f"legal=OK ({len(report['trademarkAndLegal']['disclaimersVerified'])} disclaimers), "
            f"planningLabels=OK (public={report['planningLabelAudit']['publicFileHits']}, haddock={report['planningLabelAudit']['haddockHeaderHits']}), "
            f"inertiaMatrix={report['inertiaMatrixAudit']['fixtureCount']}/{report['inertiaMatrixAudit']['matrixRefs']}, "
            f"sdist={len(report['sdistAudit']['packagesChecked'])}/{len(FRAMEWORK_PACKAGES)} (inertiaFixtures={report['sdistAudit']['inertiaFixturesBundled']}), "
            f"driverIsolation=OK"
        )
        return 0

    print(
        f"verify-release-readiness FAILED with {len(report['errors'])} error(s):",
        file=sys.stderr,
    )
    for err in report["errors"]:
        print(f"  - {err}", file=sys.stderr)
    return 1


if __name__ == "__main__":
    sys.exit(main())
