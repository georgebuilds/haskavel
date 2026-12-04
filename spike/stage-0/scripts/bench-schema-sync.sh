#!/usr/bin/env bash
set -euo pipefail

spike_dir="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$spike_dir"
export PATH="$HOME/.ghcup/bin:$PATH"
if command -v brew >/dev/null 2>&1; then
  export PATH="$(brew --prefix libpq)/bin:$PATH"
  export PKG_CONFIG_PATH="$(brew --prefix libpq)/lib/pkgconfig:$(brew --prefix zlib)/lib/pkgconfig:$(brew --prefix openssl@3)/lib/pkgconfig${PKG_CONFIG_PATH:+:$PKG_CONFIG_PATH}"
fi

export DATABASE_URL="${TEST_DATABASE_URL:-${DATABASE_URL:-postgresql://postgres:postgres@127.0.0.1:5432/laravel_hs_spike}}"
export OUT_DIR="${OUT_DIR:-$spike_dir/../../.notes/square-0-6/verification/schema-sync}"
mkdir -p "$OUT_DIR"
python3 - <<'PY'
import difflib
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import tempfile
import time

out = Path(os.environ["OUT_DIR"])
url = os.environ["DATABASE_URL"]
model = Path("app/Models/Publishing.hs")
canonical = Path("database/migrations")
original = model.read_text()
before = original.replace("  subtitle Text Maybe\n", "").replace(
    "  editorId AccountRecordId Maybe sql=editor_id OnDeleteSetNull\n", ""
).replace("subtitle = postRecordSubtitle rec", "subtitle = Nothing")
if before == original or "editorId AccountRecordId" in before or "postRecordSubtitle" in before:
    raise SystemExit("The baseline rewrite did not match the current Publishing model.")

def run(arguments, output, expected=0):
    start = time.monotonic()
    result = subprocess.run(arguments, capture_output=True)
    duration = time.monotonic() - start
    (out / output).write_bytes(result.stdout)
    (out / f"{output}.stderr").write_bytes(result.stderr)
    if result.returncode != expected:
        raise RuntimeError(
            f"{arguments[0]} returned {result.returncode}; expected {expected}. See {out / output}."
        )
    return duration

def build(output):
    return run(["cabal", "build", "exe:spike-migrate", "--ghc-options=-v1"], output)

def replace_model(content):
    sibling = model.with_suffix(f".hs.stage0-{os.getpid()}.tmp")
    try:
        sibling.write_text(content)
        sibling.chmod(model.stat().st_mode)
        sibling.replace(model)
    finally:
        if sibling.exists():
            sibling.unlink()

with tempfile.TemporaryDirectory(prefix="spike-schema-sync-") as temp:
    staging = Path(temp)
    schema = "bench_sq06_" + staging.name.rsplit("-", 1)[-1]
    psql = ["psql", "-X", url, "-v", "ON_ERROR_STOP=1", "-c"]
    run(psql + [f'CREATE SCHEMA "{schema}"'], "create-schema.log")
    try:
        for migration in sorted(canonical.glob("*.sql"))[:2]:
            shutil.copyfile(migration, staging / migration.name)

        replace_model(before)
        build("baseline-build.log")
        exe = subprocess.check_output(["cabal", "list-bin", "exe:spike-migrate"], text=True).strip()

        def call(command, output, expected=0):
            run([exe, command, "--schema", schema, "--migrations-dir", temp, "--json"], output, expected)
            return json.loads((out / output).read_text())

        first = call("migrate", "baseline-migrate.json")
        assert first["appliedCount"] == 2, first
        assert call("check-drift", "baseline-drift.json")["findings"] == []
        third = next(canonical.glob("0003_*.sql"))
        shutil.copyfile(third, staging / third.name)
        assert call("migrate", "sql-only-migrate.json")["appliedCount"] == 1
        drift = call("check-drift", "sql-only-drift.json", expected=4)["findings"]
        assert {(x["kind"], x["column"]) for x in drift} == {
            ("UnmappedDatabaseColumn", "subtitle"), ("UnmappedDatabaseColumn", "editor_id")
        }, drift

        started = time.monotonic()
        replace_model(original)
        build_seconds = build("model-sync-build.log")
        assert call("check-drift", "model-sync-drift.json")["findings"] == []
        sync_seconds = time.monotonic() - started

        fourth = next(canonical.glob("0004_*.sql"))
        shutil.copyfile(fourth, staging / fourth.name)
        assert call("migrate", "complete-migrate.json")["appliedCount"] == 1
        assert call("check-drift", "complete-drift.json")["findings"] == []
        call("status", "complete-status.json")

        build_log = (out / "model-sync-build.log").read_text() + (out / "model-sync-build.log.stderr").read_text()
        module_lines = [line for line in build_log.splitlines() if re.search(r"\[\s*\d+ of \d+\] Compiling", line)]
        modules = [re.search(r"Compiling\s+(\S+)", line)[1] for line in module_lines]
        forbidden = {
            "Models.Accounts", "Domain.Posts", "Http.Requests.StorePost",
            "Routes.Web", "Routes.Api", "Views.Posts", "Mail.PostPublished"
        }
        assert "Models.Publishing" in modules and not (set(modules) & forbidden), modules
        patch = list(difflib.unified_diff(before.splitlines(), original.splitlines(), fromfile="pre-0003", tofile="post-0003"))
        (out / "model-sync.diff").write_text("\n".join(patch) + "\n")
        result = {
            "modelFilesChanged": [str(model)],
            "insertedLines": sum(line.startswith("+") and not line.startswith("+++") for line in patch),
            "removedLines": sum(line.startswith("-") and not line.startswith("---") for line in patch),
            "editBuildCheckSeconds": round(sync_seconds, 3),
            "warmBuildSeconds": round(build_seconds, 3),
            "recompiledModules": modules,
            "compilerTrace": module_lines,
        }
        (out / "summary.json").write_text(json.dumps(result, indent=2) + "\n")
        print(json.dumps(result, indent=2))
    finally:
        try:
            if model.read_text() != original:
                replace_model(original)
        finally:
            run(psql + [f'DROP SCHEMA "{schema}" CASCADE'], "drop-schema.log")
PY
