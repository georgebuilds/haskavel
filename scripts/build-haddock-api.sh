#!/usr/bin/env bash
set -euo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$REPO_ROOT"

OUT_DIR="${REPO_ROOT}/docs/.vitepress/dist/api"
BUILDDIR="dist-newstyle-drivers"
PROJECT_FILE="cabal.project.drivers"

while [[ $# -gt 0 ]]; do
  case "$1" in
    --output) OUT_DIR="$2"; shift 2 ;;
    --builddir) BUILDDIR="$2"; shift 2 ;;
    --project-file) PROJECT_FILE="$2"; shift 2 ;;
    *) echo "Unknown argument: $1" >&2; exit 2 ;;
  esac
done

VERSION="$(awk '/^version:[[:space:]]*/ {print $2; exit}' packages/haskavel-core/haskavel-core.cabal)"

# Ensure the 9 MIT framework libraries are registered in BUILDDIR/packagedb without rebuilding store deps for Haddock.
cabal build --project-file="$PROJECT_FILE" --builddir="$BUILDDIR" \
  lib:haskavel-contract lib:haskavel-core lib:haskavel-inertia lib:haskavel-test lib:haskavel-cli \
  lib:haskavel-driver-s3 lib:haskavel-driver-smtp lib:haskavel-driver-redis lib:haskavel-oauth >/dev/null

python3 - "$REPO_ROOT" "$BUILDDIR" "$OUT_DIR" "$VERSION" <<'PY'
import json
import pathlib
import re
import shutil
import subprocess
import sys
import tempfile
import time

repo_root = pathlib.Path(sys.argv[1]).resolve()
builddir = (repo_root / sys.argv[2]).resolve()
out_dir = pathlib.Path(sys.argv[3]).resolve()
version = sys.argv[4]

t0 = time.monotonic()

ghc_version = subprocess.check_output(["ghc", "--numeric-version"], text=True).strip()
ghc_subdir = f"ghc-{ghc_version}"
store_dir = pathlib.Path(
    subprocess.check_output(["cabal", "-v0", "path", "--store-dir"], text=True).strip().splitlines()[-1]
)
store_pkgdbs = sorted(p for p in store_dir.glob(f"{ghc_subdir}*/package.db") if p.is_dir())
local_pkgdb = builddir / "packagedb" / ghc_subdir
if not local_pkgdb.is_dir():
    raise RuntimeError(f"Expected local package database at {local_pkgdb}")

FRAMEWORK_WAVES = [
    [("haskavel-contract", "packages/haskavel-contract")],
    [("haskavel-core", "packages/haskavel-core")],
    [
        ("haskavel-inertia", "packages/haskavel-inertia"),
        ("haskavel-driver-s3", "packages/haskavel-driver-s3"),
        ("haskavel-driver-smtp", "packages/haskavel-driver-smtp"),
        ("haskavel-driver-redis", "packages/haskavel-driver-redis"),
        ("haskavel-oauth", "packages/haskavel-oauth"),
    ],
    [
        ("haskavel-test", "packages/haskavel-test"),
        ("haskavel-cli", "packages/haskavel-cli"),
    ],
]
ALL_PACKAGES = [pkg for wave in FRAMEWORK_WAVES for pkg, _ in wave]

SHARED_GHC_OPTS = [
    "-package-env=-",
    "-clear-package-db",
    "-global-package-db",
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
    "-hide-all-packages",
]


def parse_conf_field(conf_text: str, field: str) -> list[str]:
    m = re.search(rf"^{re.escape(field)}:\s*(.*?)(?=\n[a-z-]+:|\Z)", conf_text, re.M | re.S)
    if not m:
        return []
    return m.group(1).split()


def parse_exposed_modules_from_cabal(cabal_path: pathlib.Path) -> list[str]:
    text = cabal_path.read_text(encoding="utf-8")
    m = re.search(r"^library\b.*?(?=^(?:executable|test-suite|benchmark|flag|common)\b|\Z)", text, re.M | re.S)
    if not m:
        raise RuntimeError(f"No library stanza in {cabal_path}")
    lib = m.group(0)
    em = re.search(r"^[ \t]+exposed-modules:[ \t]*\n((?:[ \t]+[A-Z][\w.]*[ \t]*\n)+)", lib, re.M)
    if not em:
        raise RuntimeError(f"No exposed-modules in {cabal_path}")
    return [line.strip() for line in em.group(1).splitlines() if line.strip()]


def collect_external_interfaces_and_module_map() -> tuple[dict[str, tuple[str, str]], dict[str, str]]:
    """Map installed non-Haskavel plan unit IDs to (hackageUrl, haddockFile) and module HTML names to Hackage URLs."""
    plan_path = builddir / "cache" / "plan.json"
    plan_unit_ids: set[str] = set()
    if plan_path.is_file():
        plan = json.loads(plan_path.read_text(encoding="utf-8"))
        for entry in plan.get("install-plan", []):
            uid = entry.get("id")
            if isinstance(uid, str):
                plan_unit_ids.add(uid)

    ghc_pkg_cmd = ["ghc-pkg", "dump", "--global"]
    for db in store_pkgdbs:
        ghc_pkg_cmd.extend(["--package-db", str(db)])
    dump = subprocess.check_output(ghc_pkg_cmd, text=True, errors="replace")

    ext_interfaces: dict[str, tuple[str, str]] = {}
    mod_to_hackage: dict[str, str] = {}

    for block in dump.split("\n---\n"):
        name_vals = parse_conf_field(block, "name")
        ver_vals = parse_conf_field(block, "version")
        id_vals = parse_conf_field(block, "id")
        if not name_vals or not ver_vals or not id_vals:
            continue
        pkg_name = name_vals[0]
        pkg_ver = ver_vals[0]
        unit_id = id_vals[0]
        if pkg_name in ALL_PACKAGES:
            continue
        if plan_unit_ids and unit_id not in plan_unit_ids:
            continue

        hackage_url = f"https://hackage.haskell.org/package/{pkg_name}-{pkg_ver}/docs"
        ifaces = parse_conf_field(block, "haddock-interfaces")
        for iface in ifaces:
            if pathlib.Path(iface).is_file():
                ext_interfaces[unit_id] = (hackage_url, iface)
                break

        for field in ("exposed-modules", "hidden-modules"):
            for raw_mod in parse_conf_field(block, field):
                mod = raw_mod.rstrip(",")
                if mod == "from" or not re.match(r"^[A-Z][A-Za-z0-9_.']*$", mod):
                    continue
                html_name = mod.replace(".", "-") + ".html"
                # Prefer exposed modules over hidden modules if duplicate names exist
                if field == "exposed-modules" or html_name not in mod_to_hackage:
                    mod_to_hackage[html_name] = f"{hackage_url}/{html_name}"

    return ext_interfaces, mod_to_hackage


ext_interfaces, mod_to_hackage = collect_external_interfaces_and_module_map()

with tempfile.TemporaryDirectory(prefix="haskavel-haddock-") as tmp_str:
    tmp_dir = pathlib.Path(tmp_str)
    stage_html = tmp_dir / "html"
    stage_ifaces = tmp_dir / "interfaces"
    stage_html.mkdir()
    stage_ifaces.mkdir()

    built_ifaces: dict[str, pathlib.Path] = {}
    hygiene_errors: list[str] = []

    for wave_idx, wave in enumerate(FRAMEWORK_WAVES, start=1):
        for pkg, rel_dir in wave:
            pkg_dir = repo_root / rel_dir
            cabal_file = pkg_dir / f"{pkg}.cabal"
            exposed_mods = parse_exposed_modules_from_cabal(cabal_file)
            src_files = [str(pkg_dir / "src" / (m.replace(".", "/") + ".hs")) for m in exposed_mods]
            for sf in src_files:
                if not pathlib.Path(sf).is_file():
                    raise RuntimeError(f"Missing exposed module source {sf} for {pkg}")

            exact_conf = local_pkgdb / f"{pkg}-{version}-inplace.conf"
            conf_matches = (
                [exact_conf]
                if exact_conf.is_file()
                else sorted(local_pkgdb.glob(f"{pkg}-*-inplace.conf"))
            )
            if not conf_matches:
                raise RuntimeError(f"Missing registered conf for {pkg} in {local_pkgdb}")
            conf_text = conf_matches[0].read_text(encoding="utf-8")
            unit_ids = parse_conf_field(conf_text, "id")
            if not unit_ids:
                raise RuntimeError(f"Missing id field in {conf_matches[0]}")
            unit_id = unit_ids[0]
            deps = parse_conf_field(conf_text, "depends")

            pkg_out = stage_html / pkg
            pkg_out.mkdir(parents=True, exist_ok=True)
            iface_out = pkg_out / f"{pkg}.haddock"

            cmd = [
                "haddock",
                "--html",
                "--hyperlinked-source",
                "--quickjump",
                f"--odir={pkg_out}",
                f"--dump-interface={iface_out}",
                f"--package-name={pkg}",
                f"--package-version={version}",
                f"--title={pkg}-{version}",
            ]

            for prev_pkg, prev_iface in built_ifaces.items():
                cmd.append(f"--read-interface=../{prev_pkg},../{prev_pkg}/src,{prev_iface}")

            seen_ext: set[str] = set()
            for dep in deps:
                if dep in ext_interfaces and dep not in seen_ext:
                    seen_ext.add(dep)
                    hurl, hfile = ext_interfaces[dep]
                    cmd.append(f"--read-interface={hurl},{hfile}")

            for opt in SHARED_GHC_OPTS:
                cmd.append(f"--optghc={opt}")
            cmd.append(f"--optghc=-this-unit-id={unit_id}")
            for db in store_pkgdbs:
                cmd.append(f"--optghc=-package-db={db}")
            cmd.append(f"--optghc=-package-db={local_pkgdb}")
            cmd.append(f"--optghc=-i{pkg_dir / 'src'}")
            # Unexposed modules that a test suite also compiles live here.
            if (pkg_dir / "internal").is_dir():
                cmd.append(f"--optghc=-i{pkg_dir / 'internal'}")
            for dep in deps:
                cmd.append(f"--optghc=-package-id={dep}")
            cmd.extend(src_files)

            proc = subprocess.run(cmd, capture_output=True, text=True)
            combined = proc.stdout + "\n" + proc.stderr
            if proc.returncode != 0:
                print(combined, file=sys.stderr)
                raise RuntimeError(f"Wave {wave_idx} haddock failed for {pkg} (exit {proc.returncode})")

            for line in combined.splitlines():
                if re.search(r"haddock:.*parse error|Failed to build documentation", line, re.I):
                    hygiene_errors.append(f"{pkg}: {line.strip()}")
                if re.match(r"^\s+-\s+Haskavel\.", line):
                    hygiene_errors.append(f"{pkg}: unresolved cross-package symbol {line.strip()}")

            if not iface_out.is_file():
                raise RuntimeError(f"Expected {iface_out} after haddock for {pkg}")
            staged_iface = stage_ifaces / f"{pkg}.haddock"
            shutil.copy2(iface_out, staged_iface)
            built_ifaces[pkg] = staged_iface

    if hygiene_errors:
        print("Haddock hygiene check failed:", file=sys.stderr)
        for err in hygiene_errors:
            print(f"  - {err}", file=sys.stderr)
        sys.exit(1)

    # Wave 4: Assemble clean unified /api/ directory (strictly the 6 MIT packages)
    if out_dir.exists():
        shutil.rmtree(out_dir)
    out_dir.mkdir(parents=True, exist_ok=True)

    for pkg in ALL_PACKAGES:
        shutil.copytree(stage_html / pkg, out_dir / pkg)

    prologue = tmp_dir / "prologue.txt"
    prologue.write_text(
        f"Unified Haskell API reference for Haskavel {version} (MIT License).\n\n"
        "Covers all eight distributable framework packages: @haskavel-core@, @haskavel-inertia@,\n"
        "@haskavel-test@, @haskavel-cli@, and the optional packages @haskavel-driver-s3@,\n"
        "@haskavel-driver-smtp@, @haskavel-driver-redis@, and @haskavel-oauth@. Return to the main guide portal at\n"
        "<https://georgebuilds.github.io/haskavel/>.\n",
        encoding="utf-8",
    )

    root_cmd = [
        "haddock",
        "--gen-contents",
        "--gen-index",
        "--quickjump",
        f"--title=Haskavel {version} API Reference",
        f"--prologue={prologue}",
        f"--odir={out_dir}",
    ]
    for pkg in ALL_PACKAGES:
        root_cmd.append(f"--read-interface={pkg},{pkg}/src,{out_dir / pkg / (pkg + '.haddock')}")

    root_proc = subprocess.run(root_cmd, capture_output=True, text=True)
    if root_proc.returncode != 0:
        print(root_proc.stdout + "\n" + root_proc.stderr, file=sys.stderr)
        raise RuntimeError(f"Wave 4 unified haddock index failed (exit {root_proc.returncode})")

    # Remove binary .haddock interface files after root index generation
    for haddock_file in out_dir.rglob("*.haddock"):
        haddock_file.unlink()

PASSERBY_SNIPPET = (
    '<script defer src="https://analytics.georgebuilds.com/b.js" data-site="w2ee2v"></script>'
)

NAV_STYLE = (
    "<style>.lh-api-bar{display:flex;flex-wrap:wrap;align-items:center;"
    "justify-content:space-between;gap:8px 16px;padding:8px 16px;background:#f0ebf7;"
    "border-bottom:1px solid #d9cbc8;color:#251d20;"
    "font-family:-apple-system,BlinkMacSystemFont,'Segoe UI',sans-serif;font-size:13px}"
    ".lh-api-bar a{color:#ac2c13;font-weight:600;text-decoration:none}"
    ".lh-api-bar a:hover{text-decoration:underline}"
    ".lh-api-links{display:flex;flex-wrap:wrap;gap:14px}</style>"
)

NAV_BAR = (
    '<div class="lh-api-bar" role="navigation" aria-label="Haskavel documentation navigation">'
    f"<span><strong>Haskavel {version} API Reference</strong> · MIT License · "
    "Independent Laravel-inspired framework for Haskell.</span>"
    '<span class="lh-api-links">'
    '<a href="/haskavel/">Docs Home</a>'
    '<a href="/haskavel/reference/packages.html">Package Map</a>'
    '<a href="/haskavel/api/index.html">API Contents</a>'
    '<a href="/haskavel/api/doc-index.html">API Index</a>'
    "</span></div>"
)

HREF_RE = re.compile(r'href="([^"#]+)(#[^"]*)?"')

# Preserve backwards-compatible Haddock URL for Haskavel.Contract (re-exported by haskavel-core
# from haskavel-contract so v0.1 docs snapshots and existing bookmarks keep resolving cleanly).
reexport_stub = out_dir / "haskavel-core" / "Haskavel-Contract.html"
if (out_dir / "haskavel-contract" / "Haskavel-Contract.html").is_file() and not reexport_stub.exists():
    reexport_stub.write_text(
        '<!doctype html><html lang="en"><head><meta charset="utf-8">'
        '<meta http-equiv="refresh" content="0; url=../haskavel-contract/Haskavel-Contract.html">'
        '<link rel="canonical" href="/haskavel/api/haskavel-contract/Haskavel-Contract.html">'
        '<title>Haskavel.Contract (re-exported from haskavel-contract)</title></head><body>'
        '<p><code>Haskavel.Contract</code> is re-exported by <code>haskavel-core</code> from '
        '<a href="../haskavel-contract/Haskavel-Contract.html">haskavel-contract</a>.</p>'
        '</body></html>\n',
        encoding="utf-8",
    )

# Haddock links "Defined in" to the module that holds an instance, but an unexposed
# module does not have a page. Keep the module name and drop the link.
unexposed_pages = {
    ".".join(path.relative_to(internal).with_suffix("").parts).replace(".", "-") + ".html"
    for internal in repo_root.glob("packages/*/internal")
    for path in internal.rglob("*.hs")
}
UNEXPOSED_LINK_RE = re.compile(
    r'<a href="(?:' + "|".join(map(re.escape, sorted(unexposed_pages))) + r')(?:#[^"]*)?"[^>]*>(.*?)</a>'
)

rewritten_ext_links = 0
html_files = sorted(out_dir.rglob("*.html"))
for html_file in html_files:
    text = html_file.read_text(encoding="utf-8")

    # Resolve any bare external module HTML links (emitted when GHC/store .haddock files are pruned)
    def rewrite_href(match: re.Match[str]) -> str:
        global rewritten_ext_links
        target = match.group(1)
        frag = match.group(2) or ""
        if target.startswith(("http://", "https://", "/", "../", "src/", "mailto:")):
            return match.group(0)
        if target.endswith(".html") and not (html_file.parent / target).is_file():
            hackage_target = mod_to_hackage.get(target)
            if hackage_target:
                rewritten_ext_links += 1
                return f'href="{hackage_target}{frag}"'
        return match.group(0)

    if unexposed_pages:
        text = UNEXPOSED_LINK_RE.sub(r"\1", text)
    text = HREF_RE.sub(rewrite_href, text)
    text = re.sub(r'<meta\b[^>]*name=["\']keywords["\'][^>]*>', "", text, flags=re.I)
    if "analytics.georgebuilds.com/b.js" not in text and "</head>" in text:
        text = text.replace("</head>", f"{NAV_STYLE}{PASSERBY_SNIPPET}</head>", 1)
    if 'class="lh-api-bar"' not in text:
        text = re.sub(r"(<body\b[^>]*>)", lambda m: m.group(1) + NAV_BAR, text, count=1, flags=re.I)
    html_file.write_text(text, encoding="utf-8")

elapsed = time.monotonic() - t0
print(
    f"Assembled unified Haddock API reference ({version}) into {out_dir} "
    f"({len(html_files)} HTML files, {rewritten_ext_links} external Hackage links normalized, {elapsed:.2f}s)"
)
PY
