#!/usr/bin/env python3
"""Extract and compile curated Haskell and Vue/TypeScript snippets from docs/**/*.md."""

from __future__ import annotations

import argparse
import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
import time
from dataclasses import dataclass
from pathlib import Path
from typing import Any

FENCE_OPEN_RE = re.compile(r"^([ \t]*)(`{3,}|~{3,})([^\n]*)$")
SNIPPET_TAG_RE = re.compile(r"\bsnippet=([A-Za-z0-9_-]+)\b")
MARKER_PATTERNS = (
    re.compile(r"^([ \t]*)--\s*@SNIPPET_BODY@[ \t]*$", re.MULTILINE),
    re.compile(r"^([ \t]*)//\s*@SNIPPET_BODY@[ \t]*$", re.MULTILINE),
    re.compile(r"^([ \t]*)<!--\s*@SNIPPET_BODY@\s*-->[ \t]*$", re.MULTILINE),
)

GHC_FLAGS = [
    "-fno-code",
    "-Wall",
    "-Werror",
    "-hide-all-packages",
    "-XGHC2021",
    "-XDataKinds",
    "-XDerivingStrategies",
    "-XDerivingVia",
    "-XDuplicateRecordFields",
    "-XNoFieldSelectors",
    "-XOverloadedRecordDot",
    "-XOverloadedStrings",
    "-XStrictData",
    "-XTypeFamilies",
]

FRAMEWORK_LIBS = (
    "haskavel-contract",
    "haskavel-core",
    "haskavel-inertia",
    "haskavel-test",
    "haskavel-cli",
    "haskavel-driver-s3",
    "haskavel-driver-smtp",
    "haskavel-driver-redis",
    "haskavel-oauth",
)


def parse_pkg_conf_field(conf_text: str, field_name: str) -> list[str]:
    values: list[str] = []
    collecting = False
    prefix = f"{field_name}:"
    for line in conf_text.splitlines():
        if not collecting:
            if line.startswith(prefix):
                collecting = True
                rest = line[len(prefix) :].strip()
                if rest:
                    values.extend(rest.split())
        else:
            if line and not line[0].isspace():
                break
            values.extend(line.strip().split())
    return values


def resolve_packagedb_flags(repo_root: Path, builddir: str) -> list[str]:
    pkgdb_root = repo_root / builddir / "packagedb"
    ghc_dbs = sorted(p for p in pkgdb_root.glob("ghc-*") if p.is_dir())
    if not ghc_dbs:
        raise FileNotFoundError(
            f"Missing GHC packagedb under {pkgdb_root}. Build framework libraries first."
        )
    pkgdb = ghc_dbs[-1]
    ghc_subdir = pkgdb.name  # e.g. ghc-9.10.3

    store_proc = subprocess.run(
        ["cabal", "-v0", "path", "--store-dir"],
        cwd=repo_root,
        capture_output=True,
        text=True,
        check=True,
    )
    store_dir = Path(store_proc.stdout.strip().splitlines()[-1].strip())
    store_pkgdbs = sorted(
        p for p in store_dir.glob(f"{ghc_subdir}*/package.db") if p.is_dir()
    )

    unit_ids: list[str] = []
    seen: set[str] = set()

    def add_id(uid: str) -> None:
        if uid and uid not in seen:
            seen.add(uid)
            unit_ids.append(uid)

    core_cabal = (repo_root / "packages/haskavel-core/haskavel-core.cabal").read_text(encoding="utf-8")
    ver_match = re.search(r"^version:\s*(\S+)", core_cabal, re.MULTILINE)
    current_version = ver_match.group(1).strip() if ver_match else ""
    core_conf_path: Path | None = None
    missing: list[str] = []
    for pkg in FRAMEWORK_LIBS:
        exact_conf = pkgdb / f"{pkg}-{current_version}-inplace.conf" if current_version else None
        matches = (
            [exact_conf]
            if exact_conf is not None and exact_conf.is_file()
            else sorted(pkgdb.glob(f"{pkg}-*-inplace.conf"))
        )
        if not matches:
            missing.append(pkg)
            continue
        conf_path = matches[-1]
        if pkg == "haskavel-core":
            core_conf_path = conf_path
        conf_text = conf_path.read_text(encoding="utf-8")
        ids = parse_pkg_conf_field(conf_text, "id")
        if ids:
            add_id(ids[0])

    if missing or core_conf_path is None:
        raise RuntimeError(
            f"Missing registered framework library units in {pkgdb}: {', '.join(missing)}"
        )

    # Expose exact ABI-matched direct dependencies registered against haskavel-core
    core_text = core_conf_path.read_text(encoding="utf-8")
    for dep_id in parse_pkg_conf_field(core_text, "depends"):
        add_id(dep_id)

    flags: list[str] = [
        "-package-env",
        "-",
        "-clear-package-db",
        "-global-package-db",
    ]
    for db in store_pkgdbs:
        flags.extend(["-package-db", str(db)])
    flags.extend(["-package-db", str(pkgdb)])
    for uid in unit_ids:
        flags.extend(["-package-id", uid])
    return flags


@dataclass
class ExtractedSnippet:
    snippet_id: str
    lang: str
    source_rel: str
    start_line: int
    body: str


def extract_tagged_snippets(repo_root: Path) -> tuple[dict[str, ExtractedSnippet], list[str]]:
    docs_dir = repo_root / "docs"
    found: dict[str, ExtractedSnippet] = {}
    errors: list[str] = []

    for md_path in sorted(docs_dir.rglob("*.md")):
        rel = md_path.relative_to(repo_root).as_posix()
        if "/node_modules/" in f"/{rel}/" or "/.vitepress/" in f"/{rel}/":
            continue
        lines = md_path.read_text(encoding="utf-8").splitlines()
        in_fence = False
        fence_char = ""
        fence_len = 0
        current_id: str | None = None
        current_lang = ""
        current_start = 0
        body_lines: list[str] = []

        for idx, line in enumerate(lines, start=1):
            if not in_fence:
                m = FENCE_OPEN_RE.match(line)
                if not m:
                    continue
                fence = m.group(2)
                info = m.group(3).strip()
                in_fence = True
                fence_char = fence[0]
                fence_len = len(fence)
                tag_m = SNIPPET_TAG_RE.search(info)
                if tag_m:
                    current_id = tag_m.group(1)
                    current_lang = info.split()[0].lower() if info.split() else ""
                    current_start = idx
                    body_lines = []
                else:
                    current_id = None
            else:
                stripped = line.lstrip(" \t")
                if (
                    stripped.startswith(fence_char * fence_len)
                    and set(stripped.strip()) == {fence_char}
                    and len(stripped.strip()) >= fence_len
                ):
                    if current_id is not None:
                        if current_id in found:
                            prev = found[current_id]
                            errors.append(
                                f"Duplicate snippet={current_id} in {rel}:{current_start} (already declared in {prev.source_rel}:{prev.start_line})"
                            )
                        else:
                            found[current_id] = ExtractedSnippet(
                                snippet_id=current_id,
                                lang=current_lang,
                                source_rel=rel,
                                start_line=current_start,
                                body="\n".join(body_lines),
                            )
                    in_fence = False
                    current_id = None
                    body_lines = []
                elif current_id is not None:
                    body_lines.append(line)

        if in_fence and current_id is not None:
            errors.append(f"Unterminated fenced block for snippet={current_id} in {rel}:{current_start}")

    return found, errors


def splice_wrapper(wrapper_text: str, snippet_body: str, wrapper_rel: str) -> str:
    for pattern in MARKER_PATTERNS:
        m = pattern.search(wrapper_text)
        if m:
            indent = m.group(1)
            if indent:
                spliced = "\n".join(
                    (indent + ln) if ln.strip() else "" for ln in snippet_body.splitlines()
                )
            else:
                spliced = snippet_body
            return wrapper_text[: m.start()] + spliced + wrapper_text[m.end() :]
    raise ValueError(f"Wrapper {wrapper_rel} does not contain a @SNIPPET_BODY@ marker")


def validate_manifest(
    repo_root: Path,
    manifest_path: Path,
    extracted: dict[str, ExtractedSnippet],
) -> tuple[list[dict[str, Any]], list[str]]:
    errors: list[str] = []
    if not manifest_path.is_file():
        return [], [f"Missing snippet manifest: {manifest_path}"]

    raw = json.loads(manifest_path.read_text(encoding="utf-8"))
    if raw.get("schemaVersion") != 1:
        errors.append(f"Expected manifest schemaVersion 1, got {raw.get('schemaVersion')!r}")

    entries = raw.get("snippets")
    if not isinstance(entries, list) or not entries:
        errors.append("Manifest must contain a non-empty 'snippets' list")
        return [], errors

    support_files = set(raw.get("supportFiles", []))
    seen_ids: set[str] = set()
    referenced_wrappers: set[str] = set()

    hs_count = 0
    fe_count = 0

    for entry in entries:
        sid = entry.get("id", "")
        lang = entry.get("language", "")
        source = entry.get("source", "")
        wrapper = entry.get("wrapper", "")
        scope = entry.get("scope", "")

        if not sid or sid in seen_ids:
            errors.append(f"Invalid or duplicate manifest snippet id: {sid!r}")
            continue
        seen_ids.add(sid)

        if lang == "haskell":
            hs_count += 1
        elif lang in {"ts", "vue", "tsx"}:
            fe_count += 1
        else:
            errors.append(f"{sid}: unsupported language {lang!r}")

        if scope not in {"default", "drivers", "frontend"}:
            errors.append(f"{sid}: invalid scope {scope!r}")

        wrapper_path = repo_root / wrapper
        if not wrapper_path.is_file():
            errors.append(f"{sid}: missing wrapper file {wrapper}")
        else:
            referenced_wrappers.add(wrapper)

        if sid not in extracted:
            errors.append(f"{sid}: declared in manifest for {source} but not found in docs/**/*.md")
        else:
            ext = extracted[sid]
            if ext.source_rel != source:
                errors.append(
                    f"{sid}: manifest declares source {source}, but tag appears in {ext.source_rel}:{ext.start_line}"
                )
            if ext.lang != lang:
                errors.append(
                    f"{sid}: manifest declares language {lang}, but fence uses {ext.lang!r} in {ext.source_rel}:{ext.start_line}"
                )

    for sid, ext in sorted(extracted.items()):
        if sid not in seen_ids:
            errors.append(
                f"{sid}: tagged in {ext.source_rel}:{ext.start_line} but missing from docs/snippets/manifest.json"
            )

    snippets_dir = repo_root / "docs" / "snippets"
    for subdir in ("haskell", "frontend"):
        d = snippets_dir / subdir
        if not d.is_dir():
            continue
        for f in sorted(d.rglob("*")):
            if not f.is_file():
                continue
            rel = f.relative_to(repo_root).as_posix()
            if rel not in referenced_wrappers and rel not in support_files:
                errors.append(f"Orphaned file under docs/snippets/{subdir}: {rel}")

    if hs_count < 7:
        errors.append(f"Expected at least 7 Haskell snippets in manifest, found {hs_count}")
    if fe_count < 3:
        errors.append(f"Expected at least 3 Vue/TypeScript snippets in manifest, found {fe_count}")

    return entries, errors


def compile_haskell_snippets(
    repo_root: Path,
    entries: list[dict[str, Any]],
    extracted: dict[str, ExtractedSnippet],
    project_file: str,
    builddir: str,
    mutation: tuple[str, str] | None = None,
) -> tuple[bool, str, float]:
    hs_entries = [e for e in entries if e["language"] == "haskell"]
    if not hs_entries:
        return True, "", 0.0

    started = time.monotonic()
    with tempfile.TemporaryDirectory(prefix="haskavel-doc-hs-") as tmp:
        tmp_path = Path(tmp)
        hs_files: list[str] = []
        for entry in hs_entries:
            sid = entry["id"]
            wrapper_rel = entry["wrapper"]
            wrapper_text = (repo_root / wrapper_rel).read_text(encoding="utf-8")
            body = extracted[sid].body
            if mutation is not None and mutation[0] == sid:
                body = body + "\n" + mutation[1]
            rendered = splice_wrapper(wrapper_text, body, wrapper_rel)
            mod_name = "Snippet_" + sid.replace("-", "_")
            out_file = tmp_path / f"{mod_name}.hs"
            out_file.write_text(rendered + "\n", encoding="utf-8")
            hs_files.append(str(out_file))

        pkg_id_flags = resolve_packagedb_flags(repo_root, builddir)
        cmd = [
            "cabal",
            "exec",
            f"--project-file={project_file}",
            f"--builddir={builddir}",
            "--",
            "ghc",
            *GHC_FLAGS,
            *pkg_id_flags,
            f"-i{tmp_path}",
            *hs_files,
        ]
        proc = subprocess.run(
            cmd,
            cwd=repo_root,
            capture_output=True,
            text=True,
            check=False,
        )
        elapsed = round(time.monotonic() - started, 2)
        output = (proc.stdout + "\n" + proc.stderr).strip()
        return proc.returncode == 0, output, elapsed


def compile_frontend_snippets(
    repo_root: Path,
    entries: list[dict[str, Any]],
    extracted: dict[str, ExtractedSnippet],
    mutation: tuple[str, str] | None = None,
) -> tuple[bool, str, float]:
    vue_ts_entries = [e for e in entries if e["language"] in {"ts", "vue"}]
    tsx_entries = [e for e in entries if e["language"] == "tsx"]
    if not vue_ts_entries and not tsx_entries:
        return True, "", 0.0

    vue_tsc = repo_root / "starter" / "node_modules" / ".bin" / "vue-tsc"
    tsc_bin = repo_root / "starter" / "node_modules" / ".bin" / "tsc"
    if vue_ts_entries and not vue_tsc.is_file():
        return (
            False,
            f"Missing starter vue-tsc binary at {vue_tsc}. Run `npm --prefix starter ci` first.",
            0.0,
        )
    if tsx_entries and not tsc_bin.is_file():
        return (
            False,
            f"Missing starter tsc binary at {tsc_bin}. Run `npm --prefix starter ci` first.",
            0.0,
        )

    started = time.monotonic()
    tmp_root = repo_root / "docs" / "snippets" / ".tmp-frontend"
    shutil.rmtree(tmp_root, ignore_errors=True)
    docs_pages_dir = tmp_root / "pages" / "Docs"
    docs_pages_dir.mkdir(parents=True, exist_ok=True)
    docs_tsx_dir = tmp_root / "pages" / "DocsTsx"
    docs_tsx_dir.mkdir(parents=True, exist_ok=True)

    outputs: list[str] = []
    ok = True

    try:
        if vue_ts_entries:
            for entry in vue_ts_entries:
                sid = entry["id"]
                lang = entry["language"]
                wrapper_rel = entry["wrapper"]
                wrapper_text = (repo_root / wrapper_rel).read_text(encoding="utf-8")
                body = extracted[sid].body
                if mutation is not None and mutation[0] == sid:
                    if lang == "vue" and "</script>" in body:
                        body = body.replace("</script>", mutation[1] + "\n</script>", 1)
                    else:
                        body = body + "\n" + mutation[1]
                rendered = splice_wrapper(wrapper_text, body, wrapper_rel)
                ext = "vue" if lang == "vue" else "ts"
                (docs_pages_dir / f"{sid}.{ext}").write_text(rendered + "\n", encoding="utf-8")

            tsconfig = {
                "extends": "../../../starter/tsconfig.json",
                "compilerOptions": {
                    "baseUrl": ".",
                    "rootDirs": [".", "../../../starter/resources/js"],
                    "paths": {
                        "@/generated/scalars": ["../../../starter/resources/js/generated/scalars.ts"],
                        "@/generated/patch": ["../../../starter/resources/js/generated/patch.ts"],
                        "@/generated/types": ["../frontend/cookbook-types.ts"],
                        "@/generated/routes": ["../frontend/cookbook-routes.ts"],
                        "vue": ["../../../starter/node_modules/vue"],
                        "@inertiajs/vue3": ["../../../starter/node_modules/@inertiajs/vue3"],
                    },
                    "typeRoots": ["../../../starter/node_modules/@types"],
                },
                "include": [
                    "pages/Docs/**/*.ts",
                    "pages/Docs/**/*.vue",
                ],
                "exclude": [],
            }
            tsconfig_path = tmp_root / "tsconfig.snippets.json"
            tsconfig_path.write_text(json.dumps(tsconfig, indent=2) + "\n", encoding="utf-8")

            proc = subprocess.run(
                [str(vue_tsc), "--noEmit", "-p", str(tsconfig_path)],
                cwd=repo_root,
                capture_output=True,
                text=True,
                check=False,
            )
            if proc.returncode != 0:
                ok = False
            out_part = (proc.stdout + "\n" + proc.stderr).strip()
            if out_part:
                outputs.append(out_part)

        if tsx_entries:
            for entry in tsx_entries:
                sid = entry["id"]
                wrapper_rel = entry["wrapper"]
                wrapper_text = (repo_root / wrapper_rel).read_text(encoding="utf-8")
                body = extracted[sid].body
                if mutation is not None and mutation[0] == sid:
                    body = body + "\n" + mutation[1]
                rendered = splice_wrapper(wrapper_text, body, wrapper_rel)
                (docs_tsx_dir / f"{sid}.tsx").write_text(rendered + "\n", encoding="utf-8")

            tsx_tsconfig = {
                "compilerOptions": {
                    "target": "ES2022",
                    "module": "ESNext",
                    "moduleResolution": "Bundler",
                    "strict": True,
                    "noUncheckedIndexedAccess": True,
                    "exactOptionalPropertyTypes": True,
                    "jsx": "react-jsx",
                    "isolatedModules": True,
                    "skipLibCheck": True,
                    "noEmit": True,
                    "baseUrl": ".",
                    "paths": {
                        "@/generated/scalars": ["../../../starter/resources/js/generated/scalars.ts"],
                        "@/generated/patch": ["../../../starter/resources/js/generated/patch.ts"],
                        "@/generated/types": ["../frontend/cookbook-types.ts"],
                        "@/generated/routes": ["../frontend/cookbook-routes.ts"],
                    },
                },
                "include": [
                    "../frontend/react-inertia-snippet.d.ts",
                    "pages/DocsTsx/**/*.tsx",
                ],
                "exclude": [],
            }
            tsx_tsconfig_path = tmp_root / "tsconfig.tsx-snippets.json"
            tsx_tsconfig_path.write_text(json.dumps(tsx_tsconfig, indent=2) + "\n", encoding="utf-8")

            proc_tsx = subprocess.run(
                [str(tsc_bin), "--noEmit", "-p", str(tsx_tsconfig_path)],
                cwd=repo_root,
                capture_output=True,
                text=True,
                check=False,
            )
            if proc_tsx.returncode != 0:
                ok = False
            out_tsx = (proc_tsx.stdout + "\n" + proc_tsx.stderr).strip()
            if out_tsx:
                outputs.append(out_tsx)

        elapsed = round(time.monotonic() - started, 2)
        return ok, "\n".join(outputs).strip(), elapsed
    finally:
        shutil.rmtree(tmp_root, ignore_errors=True)


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument(
        "--repo-root",
        type=Path,
        default=Path(__file__).resolve().parent.parent,
        help="Repository root directory",
    )
    ap.add_argument(
        "--only",
        choices=("all", "haskell", "frontend"),
        default="all",
        help="Restrict compilation to a specific language group",
    )
    ap.add_argument(
        "--check-manifest-only",
        action="store_true",
        help="Validate 1:1 manifest and Markdown tag synchronization without invoking compilers",
    )
    ap.add_argument(
        "--project-file",
        default="cabal.project.drivers",
        help="Cabal project file used for Haskell snippet compilation",
    )
    ap.add_argument(
        "--builddir",
        default="dist-newstyle-drivers",
        help="Cabal build directory used for Haskell snippet compilation",
    )
    ap.add_argument(
        "--selftest",
        action="store_true",
        help="Run negative mutation probes proving broken Haskell and Vue/TS snippets fail non-zero",
    )
    ap.add_argument(
        "--json",
        action="store_true",
        help="Emit structured JSON summary to stdout",
    )
    args = ap.parse_args()

    repo_root = args.repo_root.resolve()
    manifest_path = repo_root / "docs" / "snippets" / "manifest.json"

    extracted, extract_errors = extract_tagged_snippets(repo_root)
    entries, manifest_errors = validate_manifest(repo_root, manifest_path, extracted)
    all_errors = [*extract_errors, *manifest_errors]

    hs_ids = [e["id"] for e in entries if e["language"] == "haskell"]
    fe_ids = [e["id"] for e in entries if e["language"] in {"ts", "vue", "tsx"}]

    report: dict[str, Any] = {
        "schemaVersion": 1,
        "manifestPath": "docs/snippets/manifest.json",
        "haskellCount": len(hs_ids),
        "frontendCount": len(fe_ids),
        "haskellSnippets": hs_ids,
        "frontendSnippets": fe_ids,
        "manifestOk": len(all_errors) == 0,
        "errors": list(all_errors),
    }

    if all_errors:
        if args.json:
            print(json.dumps(report, indent=2))
        else:
            print("Snippet manifest validation failed:", file=sys.stderr)
            for err in all_errors:
                print(f"  - {err}", file=sys.stderr)
        return 1

    if args.check_manifest_only:
        report["passed"] = True
        if args.json:
            print(json.dumps(report, indent=2))
        else:
            print(
                f"Snippet manifest OK: {len(hs_ids)} Haskell and {len(fe_ids)} Vue/TypeScript snippets matched 1:1 with 0 orphaned wrappers"
            )
        return 0

    ok = True
    if args.only in ("all", "haskell"):
        hs_ok, hs_out, hs_sec = compile_haskell_snippets(
            repo_root, entries, extracted, args.project_file, args.builddir
        )
        report["haskell"] = {"passed": hs_ok, "elapsedSeconds": hs_sec}
        if not hs_ok:
            ok = False
            report["haskell"]["output"] = hs_out
            report["errors"].append(f"Haskell snippet compilation failed:\n{hs_out}")

    if args.only in ("all", "frontend"):
        fe_ok, fe_out, fe_sec = compile_frontend_snippets(repo_root, entries, extracted)
        report["frontend"] = {"passed": fe_ok, "elapsedSeconds": fe_sec}
        if not fe_ok:
            ok = False
            report["frontend"]["output"] = fe_out
            report["errors"].append(f"Frontend snippet typecheck failed:\n{fe_out}")

    if args.selftest and ok:
        selftest_results: dict[str, Any] = {}
        if args.only in ("all", "haskell") and hs_ids:
            mut_ok, mut_out, _ = compile_haskell_snippets(
                repo_root,
                entries,
                extracted,
                args.project_file,
                args.builddir,
                mutation=(hs_ids[0], "\nbrokenTypeProbe :: Int\nbrokenTypeProbe = \"not-an-int\"\n"),
            )
            selftest_results["haskellRejectedBrokenSnippet"] = not mut_ok
            if mut_ok:
                ok = False
                report["errors"].append("Selftest failed: broken Haskell snippet unexpectedly compiled")
            else:
                err_line = next(
                    (ln.strip() for ln in mut_out.splitlines() if "error:" in ln),
                    mut_out.splitlines()[0] if mut_out else "",
                )
                selftest_results["haskellErrorSample"] = err_line

        if args.only in ("all", "frontend") and fe_ids:
            target_fe = next((e["id"] for e in entries if e["language"] == "vue"), fe_ids[0])
            mut_ok, mut_out, _ = compile_frontend_snippets(
                repo_root,
                entries,
                extracted,
                mutation=(target_fe, "\nconst brokenTypeProbe: number = 'not-a-number';\nvoid brokenTypeProbe;\n"),
            )
            selftest_results["frontendRejectedBrokenSnippet"] = not mut_ok
            if mut_ok:
                ok = False
                report["errors"].append("Selftest failed: broken Vue/TS snippet unexpectedly passed vue-tsc")
            else:
                selftest_results["frontendErrorSample"] = mut_out.splitlines()[0] if mut_out else ""

        report["selftest"] = selftest_results

    report["passed"] = ok
    if args.json:
        print(json.dumps(report, indent=2))
    else:
        if ok:
            print(
                f"Doc snippet verification passed: {len(hs_ids)} Haskell + {len(fe_ids)} Vue/TypeScript snippets compiled cleanly"
            )
        else:
            print("Doc snippet verification failed:", file=sys.stderr)
            for err in report["errors"]:
                print(err, file=sys.stderr)

    return 0 if ok else 1


if __name__ == "__main__":
    raise SystemExit(main())
