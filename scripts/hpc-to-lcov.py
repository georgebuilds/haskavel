#!/usr/bin/env python3
"""Convert Cabal / GHC HPC (.tix + .mix) coverage artifacts to LCOV format.

Reads `cache/plan.json`, `hpc/vanilla/mix/<unit-id>/*.mix`, and
`hpc/vanilla/tix/*.tix` under a Cabal build directory (for example
`dist-newstyle-coverage`) and emits a deterministic LCOV report with
repository-relative `SF:` paths suitable for uploading to Codecov.

Usage:
  python3 scripts/hpc-to-lcov.py --builddir dist-newstyle-coverage --output coverage.lcov
  python3 scripts/hpc-to-lcov.py --selftest
"""

from __future__ import annotations

import argparse
import json
import os
import re
import sys
import tempfile
from collections import defaultdict
from dataclasses import dataclass
from pathlib import Path
from typing import Dict, List, Optional, Sequence, Tuple


@dataclass(frozen=True)
class TixModule:
    module_key: str
    hash_val: int
    count: int
    ticks: Tuple[int, ...]


@dataclass(frozen=True)
class MixEntry:
    start_line: int
    start_col: int
    end_line: int
    end_col: int
    kind: str  # "ExpBox" | "TopLevelBox" | "LocalBox" | "BinBox"
    names: Tuple[str, ...] = ()
    cond_kind: str = ""
    flag: Optional[bool] = None


@dataclass(frozen=True)
class MixFile:
    source_path: str
    hash_val: int
    tabstop: int
    entries: Tuple[MixEntry, ...]


@dataclass(frozen=True)
class LocalUnit:
    unit_id: str
    pkg_name: str
    component_name: str
    pkg_src_path: Path


class ParseError(ValueError):
    """Raised when a .tix or .mix file cannot be parsed."""


class _Scanner:
    """Minimal cursor scanner for GHC Show-serialized .tix and .mix files."""

    def __init__(self, text: str) -> None:
        self.text = text
        self.pos = 0
        self.length = len(text)

    def skip_ws(self) -> None:
        text = self.text
        pos = self.pos
        length = self.length
        while pos < length and text[pos].isspace():
            pos += 1
        self.pos = pos

    def peek(self) -> str:
        self.skip_ws()
        if self.pos >= self.length:
            return ""
        return self.text[self.pos]

    def consume_literal(self, lit: str) -> None:
        self.skip_ws()
        if not self.text.startswith(lit, self.pos):
            snippet = self.text[self.pos : self.pos + 32]
            raise ParseError(f"Expected {lit!r} at offset {self.pos}, got {snippet!r}")
        self.pos += len(lit)

    def try_consume_literal(self, lit: str) -> bool:
        self.skip_ws()
        if self.text.startswith(lit, self.pos):
            self.pos += len(lit)
            return True
        return False

    def read_ident(self) -> str:
        self.skip_ws()
        start = self.pos
        while self.pos < self.length and (
            self.text[self.pos].isalnum() or self.text[self.pos] in "_'"
        ):
            self.pos += 1
        if self.pos == start:
            snippet = self.text[self.pos : self.pos + 32]
            raise ParseError(f"Expected identifier at offset {self.pos}, got {snippet!r}")
        return self.text[start : self.pos]

    def read_int(self) -> int:
        self.skip_ws()
        start = self.pos
        if self.pos < self.length and self.text[self.pos] == "-":
            self.pos += 1
        digits_start = self.pos
        while self.pos < self.length and self.text[self.pos].isdigit():
            self.pos += 1
        if self.pos == digits_start:
            snippet = self.text[start : start + 32]
            raise ParseError(f"Expected integer at offset {start}, got {snippet!r}")
        return int(self.text[start : self.pos])

    def read_bool(self) -> bool:
        tok = self.read_ident()
        if tok == "True":
            return True
        if tok == "False":
            return False
        raise ParseError(f"Expected True or False, got {tok!r}")

    def read_haskell_string(self) -> str:
        self.skip_ws()
        if self.pos >= self.length or self.text[self.pos] != '"':
            snippet = self.text[self.pos : self.pos + 32]
            raise ParseError(f"Expected string literal at offset {self.pos}, got {snippet!r}")
        self.pos += 1
        chars: List[str] = []
        while self.pos < self.length:
            ch = self.text[self.pos]
            self.pos += 1
            if ch == '"':
                return "".join(chars)
            if ch == "\\":
                if self.pos >= self.length:
                    raise ParseError("Unterminated escape in Haskell string literal")
                esc = self.text[self.pos]
                self.pos += 1
                if esc == "&":
                    # Haskell empty escape used to separate numeric escapes from digits.
                    continue
                if esc in ('"', "'", "\\"):
                    chars.append(esc)
                elif esc == "n":
                    chars.append("\n")
                elif esc == "r":
                    chars.append("\r")
                elif esc == "t":
                    chars.append("\t")
                elif esc.isdigit():
                    digits = [esc]
                    while self.pos < self.length and self.text[self.pos].isdigit():
                        digits.append(self.text[self.pos])
                        self.pos += 1
                    chars.append(chr(int("".join(digits))))
                elif esc == "x":
                    hex_digits: List[str] = []
                    while (
                        self.pos < self.length
                        and self.text[self.pos] in "0123456789abcdefABCDEF"
                    ):
                        hex_digits.append(self.text[self.pos])
                        self.pos += 1
                    chars.append(chr(int("".join(hex_digits), 16)))
                else:
                    chars.append(esc)
            else:
                chars.append(ch)
        raise ParseError("Unterminated Haskell string literal")

    def read_string_list(self) -> Tuple[str, ...]:
        self.consume_literal("[")
        items: List[str] = []
        if self.try_consume_literal("]"):
            return ()
        while True:
            items.append(self.read_haskell_string())
            if self.try_consume_literal(","):
                continue
            self.consume_literal("]")
            return tuple(items)


_TIX_MODULE_RE = re.compile(
    r'TixModule\s+"((?:[^"\\]|\\.)*)"\s+(\d+)\s+(\d+)\s+\[([^\]]*)\]'
)


def _unescape_haskell_string(raw: str) -> str:
    return _Scanner(f'"{raw}"').read_haskell_string()


def parse_tix(text: str) -> List[TixModule]:
    stripped = text.strip()
    if not stripped.startswith("Tix"):
        raise ParseError("Invalid .tix file: missing leading 'Tix'")
    modules: List[TixModule] = []
    for match in _TIX_MODULE_RE.finditer(text):
        mod_key = _unescape_haskell_string(match.group(1))
        hash_val = int(match.group(2))
        count = int(match.group(3))
        ticks_raw = match.group(4).strip()
        if ticks_raw:
            ticks = tuple(int(tok) for tok in ticks_raw.split(","))
        else:
            ticks = ()
        if len(ticks) != count:
            raise ParseError(
                f"Tick count mismatch for {mod_key}: declared {count}, found {len(ticks)}"
            )
        modules.append(
            TixModule(module_key=mod_key, hash_val=hash_val, count=count, ticks=ticks)
        )
    return modules


def merge_tix_modules(tix_sets: Sequence[Sequence[TixModule]]) -> Dict[str, TixModule]:
    merged: Dict[str, TixModule] = {}
    for tix_list in tix_sets:
        for mod in tix_list:
            existing = merged.get(mod.module_key)
            if existing is None:
                merged[mod.module_key] = mod
            else:
                if existing.hash_val != mod.hash_val:
                    raise ParseError(
                        f"Hash mismatch when merging {mod.module_key}: "
                        f"{existing.hash_val} vs {mod.hash_val}"
                    )
                if existing.count != mod.count:
                    raise ParseError(
                        f"Tick length mismatch when merging {mod.module_key}: "
                        f"{existing.count} vs {mod.count}"
                    )
                summed = tuple(a + b for a, b in zip(existing.ticks, mod.ticks))
                merged[mod.module_key] = TixModule(
                    module_key=mod.module_key,
                    hash_val=existing.hash_val,
                    count=existing.count,
                    ticks=summed,
                )
    return merged


def parse_mix(text: str) -> MixFile:
    scanner = _Scanner(text)
    scanner.consume_literal("Mix")
    source_path = scanner.read_haskell_string()

    # UTCTime prints as `YYYY-MM-DD HH:MM:SS(.frac)? UTC`.
    # Advance past the `UTC` token cleanly regardless of fractional seconds.
    while True:
        scanner.skip_ws()
        if scanner.pos >= scanner.length:
            raise ParseError(f"Missing UTC timestamp in .mix header for {source_path}")
        end = scanner.pos
        while end < scanner.length and not scanner.text[end].isspace():
            end += 1
        token = scanner.text[scanner.pos : end]
        scanner.pos = end
        if token == "UTC":
            break

    hash_val = scanner.read_int()
    tabstop = scanner.read_int()
    scanner.consume_literal("[")

    entries: List[MixEntry] = []
    if not scanner.try_consume_literal("]"):
        while True:
            scanner.consume_literal("(")
            start_line = scanner.read_int()
            scanner.consume_literal(":")
            start_col = scanner.read_int()
            scanner.consume_literal("-")
            end_line = scanner.read_int()
            scanner.consume_literal(":")
            end_col = scanner.read_int()
            scanner.consume_literal(",")

            kind = scanner.read_ident()
            if kind == "ExpBox":
                flag = scanner.read_bool()
                entry = MixEntry(start_line, start_col, end_line, end_col, kind, flag=flag)
            elif kind in ("TopLevelBox", "LocalBox"):
                names = scanner.read_string_list()
                entry = MixEntry(start_line, start_col, end_line, end_col, kind, names=names)
            elif kind == "BinBox":
                cond_kind = scanner.read_ident()
                flag = scanner.read_bool()
                entry = MixEntry(
                    start_line,
                    start_col,
                    end_line,
                    end_col,
                    kind,
                    cond_kind=cond_kind,
                    flag=flag,
                )
            else:
                raise ParseError(f"Unsupported BoxLabel constructor {kind!r} in {source_path}")

            scanner.consume_literal(")")
            entries.append(entry)
            if scanner.try_consume_literal(","):
                continue
            scanner.consume_literal("]")
            break

    return MixFile(
        source_path=source_path,
        hash_val=hash_val,
        tabstop=tabstop,
        entries=tuple(entries),
    )


def load_local_units(builddir: Path) -> Dict[str, LocalUnit]:
    plan_path = builddir / "cache" / "plan.json"
    if not plan_path.is_file():
        raise FileNotFoundError(f"Cabal plan.json not found at {plan_path}")
    plan = json.loads(plan_path.read_text(encoding="utf-8"))
    units: Dict[str, LocalUnit] = {}
    for item in plan.get("install-plan", []):
        if item.get("style") != "local":
            continue
        pkg_src = item.get("pkg-src") or {}
        src_path_raw = pkg_src.get("path")
        unit_id = item.get("id")
        if not unit_id or not src_path_raw:
            continue
        units[unit_id] = LocalUnit(
            unit_id=unit_id,
            pkg_name=str(item.get("pkg-name", "")),
            component_name=str(item.get("component-name", "")),
            pkg_src_path=Path(src_path_raw),
        )
    return units


def discover_mix_files(builddir: Path) -> Dict[str, Path]:
    """Return mapping `'<unit-id>/<ModuleName>' -> Path` preferring vanilla HPC mix files."""
    found: Dict[str, Path] = {}
    vanilla_candidates = sorted(builddir.glob("**/hpc/vanilla/mix/*/*.mix"))
    fallback_candidates = sorted(builddir.glob("**/hpc/dyn/mix/*/*.mix"))

    for path in vanilla_candidates:
        unit_id = path.parent.name
        mod_name = path.stem
        key = f"{unit_id}/{mod_name}"
        found.setdefault(key, path)

    for path in fallback_candidates:
        unit_id = path.parent.name
        mod_name = path.stem
        key = f"{unit_id}/{mod_name}"
        found.setdefault(key, path)

    return found


def discover_tix_files(builddir: Path) -> List[Path]:
    vanilla = sorted(builddir.glob("**/hpc/vanilla/tix/*.tix"))
    if vanilla:
        return vanilla
    return sorted(builddir.glob("**/*.tix"))


@dataclass
class FileCoverage:
    sf_path: str
    # function name -> (line, hits)
    functions: Dict[str, Tuple[int, int]]
    # line -> hits
    lines: Dict[int, int]
    # (start_line, start_col, end_line, end_col, cond_kind) -> [true_hits, false_hits]
    branches: Dict[Tuple[int, int, int, int, str], List[int]]


def accumulate_module_coverage(
    sf_path: str,
    mix: MixFile,
    ticks: Sequence[int],
    target: Optional[FileCoverage] = None,
) -> FileCoverage:
    if len(mix.entries) != len(ticks):
        raise ParseError(
            f"Mix/Tix entry length mismatch for {sf_path}: "
            f"{len(mix.entries)} mix entries vs {len(ticks)} ticks"
        )

    cov = target or FileCoverage(sf_path=sf_path, functions={}, lines={}, branches={})
    non_bin_lines: set[int] = set()
    bin_line_hits: Dict[int, int] = {}

    for entry, hits in zip(mix.entries, ticks):
        if entry.kind == "TopLevelBox":
            fn_name = ".".join(entry.names) if entry.names else f"fn_line_{entry.start_line}"
            if fn_name in cov.functions:
                prev_line, prev_hits = cov.functions[fn_name]
                cov.functions[fn_name] = (min(prev_line, entry.start_line), prev_hits + hits)
            else:
                cov.functions[fn_name] = (entry.start_line, hits)
            non_bin_lines.add(entry.start_line)
            cov.lines[entry.start_line] = max(cov.lines.get(entry.start_line, 0), hits)
        elif entry.kind in ("ExpBox", "LocalBox"):
            non_bin_lines.add(entry.start_line)
            cov.lines[entry.start_line] = max(cov.lines.get(entry.start_line, 0), hits)
        elif entry.kind == "BinBox":
            span_key = (
                entry.start_line,
                entry.start_col,
                entry.end_line,
                entry.end_col,
                entry.cond_kind,
            )
            pair = cov.branches.setdefault(span_key, [0, 0])
            if entry.flag is True:
                pair[0] += hits
            elif entry.flag is False:
                pair[1] += hits
            bin_line_hits[entry.start_line] = max(bin_line_hits.get(entry.start_line, 0), hits)

    # Ensure lines that somehow only have BinBox entries still have a DA record.
    for line, hits in bin_line_hits.items():
        if line not in non_bin_lines:
            cov.lines[line] = max(cov.lines.get(line, 0), hits)

    return cov


def render_lcov(file_coverages: Sequence[FileCoverage]) -> Tuple[str, Dict[str, int]]:
    out: List[str] = []
    totals = {
        "files": 0,
        "lines_found": 0,
        "lines_hit": 0,
        "functions_found": 0,
        "functions_hit": 0,
        "branches_found": 0,
        "branches_hit": 0,
    }

    for cov in sorted(file_coverages, key=lambda c: c.sf_path):
        if not cov.lines and not cov.functions and not cov.branches:
            continue
        totals["files"] += 1
        out.append("TN:")
        out.append(f"SF:{cov.sf_path}")

        fn_items = sorted(cov.functions.items(), key=lambda kv: (kv[1][0], kv[0]))
        for fn_name, (fn_line, _) in fn_items:
            out.append(f"FN:{fn_line},{fn_name}")
        fn_hit = 0
        for fn_name, (_, hits) in fn_items:
            out.append(f"FNDA:{hits},{fn_name}")
            if hits > 0:
                fn_hit += 1
        out.append(f"FNF:{len(fn_items)}")
        out.append(f"FNH:{fn_hit}")
        totals["functions_found"] += len(fn_items)
        totals["functions_hit"] += fn_hit

        block_counter: Dict[int, int] = defaultdict(int)
        br_found = 0
        br_hit = 0
        for span_key in sorted(cov.branches.keys()):
            start_line = span_key[0]
            true_hits, false_hits = cov.branches[span_key]
            block = block_counter[start_line]
            block_counter[start_line] = block + 1
            out.append(f"BRDA:{start_line},{block},0,{true_hits}")
            out.append(f"BRDA:{start_line},{block},1,{false_hits}")
            br_found += 2
            if true_hits > 0:
                br_hit += 1
            if false_hits > 0:
                br_hit += 1
        if br_found > 0:
            out.append(f"BRF:{br_found}")
            out.append(f"BRH:{br_hit}")
        totals["branches_found"] += br_found
        totals["branches_hit"] += br_hit

        line_hit = 0
        for line_no in sorted(cov.lines.keys()):
            hits = cov.lines[line_no]
            out.append(f"DA:{line_no},{hits}")
            if hits > 0:
                line_hit += 1
        out.append(f"LF:{len(cov.lines)}")
        out.append(f"LH:{line_hit}")
        totals["lines_found"] += len(cov.lines)
        totals["lines_hit"] += line_hit

        out.append("end_of_record")

    return ("\n".join(out) + ("\n" if out else "")), totals


def convert_builddir_to_lcov(
    builddir: Path,
    repo_root: Path,
    *,
    include_tests: bool = False,
) -> Tuple[str, Dict[str, int]]:
    repo_root_resolved = repo_root.resolve()
    units = load_local_units(builddir)
    mix_files = discover_mix_files(builddir)
    tix_paths = discover_tix_files(builddir)

    if not tix_paths:
        raise FileNotFoundError(f"No .tix coverage files found under {builddir}")
    if not mix_files:
        raise FileNotFoundError(f"No .mix coverage files found under {builddir}")

    tix_sets = [parse_tix(p.read_text(encoding="utf-8")) for p in tix_paths]
    merged_tix = merge_tix_modules(tix_sets)

    coverages_by_sf: Dict[str, FileCoverage] = {}

    for module_key, mix_path in sorted(mix_files.items()):
        unit_id, _ = module_key.split("/", 1)
        unit = units.get(unit_id)
        if unit is None:
            continue
        if not include_tests and unit.component_name.startswith("test:"):
            continue

        mix = parse_mix(mix_path.read_text(encoding="utf-8"))
        if not mix.entries:
            # Pure re-export / empty tick module.
            continue

        full_source = (unit.pkg_src_path / mix.source_path).resolve()
        if not full_source.is_file():
            continue
        try:
            rel_source = full_source.relative_to(repo_root_resolved).as_posix()
        except ValueError:
            # Generated or out-of-tree source file (e.g. Paths_* in dist-newstyle).
            continue

        tix_mod = merged_tix.get(module_key)
        if tix_mod is not None:
            if tix_mod.hash_val != mix.hash_val:
                raise ParseError(
                    f"Mix/Tix hash mismatch for {module_key}: "
                    f"mix={mix.hash_val} vs tix={tix_mod.hash_val}"
                )
            ticks: Sequence[int] = tix_mod.ticks
        else:
            ticks = [0] * len(mix.entries)

        existing = coverages_by_sf.get(rel_source)
        coverages_by_sf[rel_source] = accumulate_module_coverage(
            rel_source, mix, ticks, target=existing
        )

    return render_lcov(list(coverages_by_sf.values()))


def _run_selftest() -> None:
    # 1. Tix parsing and merging across multiple test suites.
    tix_a = parse_tix('Tix [ TixModule "pkg-0.1-inplace/Foo" 42 4 [1,0,2,0] ]')
    tix_b = parse_tix('Tix [ TixModule "pkg-0.1-inplace/Foo" 42 4 [0,3,1,0] ]')
    merged = merge_tix_modules([tix_a, tix_b])
    assert merged["pkg-0.1-inplace/Foo"].ticks == (1, 3, 3, 0)

    # 2. Hash mismatch must raise ParseError.
    try:
        merge_tix_modules(
            [
                parse_tix('Tix [ TixModule "pkg/Foo" 1 1 [1] ]'),
                parse_tix('Tix [ TixModule "pkg/Foo" 2 1 [1] ]'),
            ]
        )
        raise AssertionError("Expected hash mismatch to fail")
    except ParseError:
        pass

    # 3. Mix parsing and line/branch/function attribution.
    # Multi-line function spans lines 10..13; line 12 (then) hit, line 13 (else) missed.
    mix_text = (
        'Mix "src/Foo.hs" 2026-12-06 15:00:00.123456 UTC 42 8 ['
        '(10:1-13:20,TopLevelBox ["foo"]),'
        '(11:3-11:10,BinBox CondBinBox True),'
        '(11:3-11:10,BinBox CondBinBox False),'
        '(11:3-11:10,ExpBox False),'
        '(12:5-12:15,ExpBox True),'
        '(13:5-13:15,ExpBox True),'
        '(12:8-12:12,LocalBox ["helper"])'
        "]"
    )
    mix = parse_mix(mix_text)
    assert mix.source_path == "src/Foo.hs"
    assert mix.hash_val == 42
    assert len(mix.entries) == 7

    cov = accumulate_module_coverage("packages/pkg/src/Foo.hs", mix, [2, 2, 0, 2, 2, 0, 2])
    assert cov.lines[10] == 2
    assert cov.lines[11] == 2
    assert cov.lines[12] == 2
    assert cov.lines[13] == 0  # Uncovered else branch must NOT inherit TopLevelBox hits!
    assert cov.functions == {"foo": (10, 2)}
    lcov, totals = render_lcov([cov])
    assert "SF:packages/pkg/src/Foo.hs\n" in lcov
    assert "FN:10,foo\n" in lcov
    assert "FNDA:2,foo\n" in lcov
    assert "BRDA:11,0,0,2\n" in lcov
    assert "BRDA:11,0,1,0\n" in lcov
    assert "DA:13,0\n" in lcov
    assert totals == {
        "files": 1,
        "lines_found": 4,
        "lines_hit": 3,
        "functions_found": 1,
        "functions_hit": 1,
        "branches_found": 2,
        "branches_hit": 1,
    }

    # 4. End-to-end synthetic builddir conversion (including unexercised module & test exclusion).
    with tempfile.TemporaryDirectory() as tmp:
        root = Path(tmp)
        pkg_dir = root / "packages" / "demo"
        (pkg_dir / "src").mkdir(parents=True)
        (pkg_dir / "test").mkdir(parents=True)
        (pkg_dir / "src" / "Demo.hs").write_text("module Demo where\n", encoding="utf-8")
        (pkg_dir / "src" / "Unused.hs").write_text("module Unused where\n", encoding="utf-8")
        (pkg_dir / "src" / "Reexport.hs").write_text("module Reexport where\n", encoding="utf-8")
        (pkg_dir / "test" / "Main.hs").write_text("module Main where\n", encoding="utf-8")

        builddir = root / "dist-newstyle-coverage"
        (builddir / "cache").mkdir(parents=True)
        plan = {
            "install-plan": [
                {
                    "id": "demo-0.1-inplace",
                    "style": "local",
                    "pkg-name": "demo",
                    "component-name": "lib",
                    "pkg-src": {"type": "local", "path": str(pkg_dir)},
                },
                {
                    "id": "demo-0.1-inplace-demo-test",
                    "style": "local",
                    "pkg-name": "demo",
                    "component-name": "test:demo-test",
                    "pkg-src": {"type": "local", "path": str(pkg_dir)},
                },
            ]
        }
        (builddir / "cache" / "plan.json").write_text(json.dumps(plan), encoding="utf-8")

        lib_mix_dir = builddir / "build" / "hpc" / "vanilla" / "mix" / "demo-0.1-inplace"
        test_mix_dir = (
            builddir / "build" / "hpc" / "vanilla" / "mix" / "demo-0.1-inplace-demo-test"
        )
        tix_dir = builddir / "build" / "hpc" / "vanilla" / "tix"
        lib_mix_dir.mkdir(parents=True)
        test_mix_dir.mkdir(parents=True)
        tix_dir.mkdir(parents=True)

        (lib_mix_dir / "Demo.mix").write_text(
            'Mix "src/Demo.hs" 2026-12-06 00:00:00 UTC 100 8 [(1:1-1:10,TopLevelBox ["demo"])]',
            encoding="utf-8",
        )
        (lib_mix_dir / "Unused.mix").write_text(
            'Mix "src/Unused.hs" 2026-12-06 00:00:00 UTC 101 8 [(1:1-1:10,TopLevelBox ["unused"])]',
            encoding="utf-8",
        )
        (lib_mix_dir / "Reexport.mix").write_text(
            'Mix "src/Reexport.hs" 2026-12-06 00:00:00 UTC 102 8 []',
            encoding="utf-8",
        )
        (test_mix_dir / "Main.mix").write_text(
            'Mix "test/Main.hs" 2026-12-06 00:00:00 UTC 103 8 [(1:1-1:10,TopLevelBox ["main"])]',
            encoding="utf-8",
        )
        (tix_dir / "demo-test.tix").write_text(
            'Tix [ TixModule "demo-0.1-inplace/Demo" 100 1 [5],'
            ' TixModule "demo-0.1-inplace-demo-test/Main" 103 1 [1] ]',
            encoding="utf-8",
        )

        out_lcov, out_totals = convert_builddir_to_lcov(builddir, root)
        assert "SF:packages/demo/src/Demo.hs\n" in out_lcov
        assert "SF:packages/demo/src/Unused.hs\n" in out_lcov
        assert "Reexport.hs" not in out_lcov
        assert "test/Main.hs" not in out_lcov
        assert out_totals["files"] == 2
        assert out_totals["lines_found"] == 2
        assert out_totals["lines_hit"] == 1

    print("hpc-to-lcov.py selftest passed")


def _format_pct(hit: int, found: int) -> str:
    if found == 0:
        return "n/a"
    return f"{(100.0 * hit / found):.1f}%"


def main(argv: Optional[Sequence[str]] = None) -> int:
    parser = argparse.ArgumentParser(
        description="Convert Cabal / GHC HPC coverage files (.tix + .mix) into LCOV."
    )
    parser.add_argument(
        "--builddir",
        type=Path,
        default=Path("dist-newstyle-coverage"),
        help="Cabal build directory containing cache/plan.json and hpc artifacts.",
    )
    parser.add_argument(
        "--repo-root",
        type=Path,
        default=Path.cwd(),
        help="Repository root used to compute relative SF: source paths.",
    )
    parser.add_argument(
        "--output",
        type=Path,
        default=Path("coverage.lcov"),
        help="Output LCOV file path (use '-' for stdout).",
    )
    parser.add_argument(
        "--include-tests",
        action="store_true",
        help="Include Cabal test-suite components in the LCOV output (excluded by default).",
    )
    parser.add_argument(
        "--selftest",
        action="store_true",
        help="Run built-in unit tests and exit.",
    )
    args = parser.parse_args(argv)

    if args.selftest:
        _run_selftest()
        return 0

    lcov_text, totals = convert_builddir_to_lcov(
        args.builddir,
        args.repo_root,
        include_tests=args.include_tests,
    )
    if totals["files"] == 0 or totals["lines_found"] == 0:
        raise RuntimeError(f"Generated empty coverage report from {args.builddir}")

    if str(args.output) == "-":
        sys.stdout.write(lcov_text)
    else:
        args.output.parent.mkdir(parents=True, exist_ok=True)
        args.output.write_text(lcov_text, encoding="utf-8")

    summary = (
        f"HPC -> LCOV: {totals['files']} files, "
        f"lines {totals['lines_hit']}/{totals['lines_found']} "
        f"({_format_pct(totals['lines_hit'], totals['lines_found'])}), "
        f"functions {totals['functions_hit']}/{totals['functions_found']} "
        f"({_format_pct(totals['functions_hit'], totals['functions_found'])}), "
        f"branches {totals['branches_hit']}/{totals['branches_found']} "
        f"({_format_pct(totals['branches_hit'], totals['branches_found'])})"
    )
    print(summary, file=sys.stderr if str(args.output) == "-" else sys.stdout)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
