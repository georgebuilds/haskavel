#!/usr/bin/env bash
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
SPIKE_DIR="$(cd "$SCRIPT_DIR/.." && pwd)"
cd "$SPIKE_DIR"

export PATH="$HOME/.ghcup/bin:$(brew --prefix libpq 2>/dev/null || echo /usr)/bin:$PATH"
if command -v brew >/dev/null 2>&1; then
  export PKG_CONFIG_PATH="$(brew --prefix libpq)/lib/pkgconfig:$(brew --prefix zlib)/lib/pkgconfig:$(brew --prefix openssl@3)/lib/pkgconfig${PKG_CONFIG_PATH:+:$PKG_CONFIG_PATH}"
fi

PORT="${PORT:-3103}"
DATABASE_URL="${DATABASE_URL:-postgresql://postgres:postgres@127.0.0.1:5432/laravel_hs_spike?application_name=spike-app-dev}"
OUT_DIR="${OUT_DIR:-$SPIKE_DIR/../../.notes/square-0-2/bench-logs}"
mkdir -p "$OUT_DIR"

CTRL_FILE="app/Http/Controllers/Posts.hs"
HAMLET_FILE="resources/views/posts/edit.hamlet"
RUNTIME_HAMLET_FILE="resources/views/posts/edit-runtime.hamlet"
MODEL_FILE="app/Models/Publishing.hs"

BAK_CTRL="$(mktemp "$SPIKE_DIR/.Posts.hs.3editbak.XXXXXX")"
BAK_HAMLET="$(mktemp "$SPIKE_DIR/.edit.hamlet.3editbak.XXXXXX")"
BAK_RUNTIME_HAMLET="$(mktemp "$SPIKE_DIR/.edit-runtime.hamlet.3editbak.XXXXXX")"
BAK_MODEL="$(mktemp "$SPIKE_DIR/.Publishing.hs.3editbak.XXXXXX")"
cp "$CTRL_FILE" "$BAK_CTRL"
cp "$HAMLET_FILE" "$BAK_HAMLET"
cp "$RUNTIME_HAMLET_FILE" "$BAK_RUNTIME_HAMLET"
cp "$MODEL_FILE" "$BAK_MODEL"

DEV_PID=""
cleanup() {
  if [[ -n "$DEV_PID" ]] && kill -0 "$DEV_PID" 2>/dev/null; then
    kill -INT "$DEV_PID" 2>/dev/null || true
    wait "$DEV_PID" 2>/dev/null || true
  fi
  [[ -f "$BAK_CTRL" ]] && mv "$BAK_CTRL" "$CTRL_FILE"
  [[ -f "$BAK_HAMLET" ]] && mv "$BAK_HAMLET" "$HAMLET_FILE"
  [[ -f "$BAK_RUNTIME_HAMLET" ]] && mv "$BAK_RUNTIME_HAMLET" "$RUNTIME_HAMLET_FILE"
  [[ -f "$BAK_MODEL" ]] && mv "$BAK_MODEL" "$MODEL_FILE"
}
trap cleanup EXIT

SPIKE_DEV_BIN="$(cabal list-bin exe:spike-dev)"
RESULTS_JSON="$OUT_DIR/three-edits-results.json"

start_dev() {
  local rt_mode="$1"
  local log_file="$2"
  PORT="$PORT" \
  DATABASE_URL="$DATABASE_URL" \
  DB_POOL_MAX_CONNECTIONS=4 \
  DEV_ON_COMPILE_ERROR=pause \
  DEV_RUNTIME_TEMPLATES="$rt_mode" \
    "$SPIKE_DEV_BIN" >"$log_file" 2>&1 &
  DEV_PID=$!

  local deadline=$(( $(date +%s) + 90 ))
  while true; do
    local json
    json="$(curl -sf "http://127.0.0.1:$PORT/__dev/reload-status" 2>/dev/null || true)"
    if [[ -n "$json" ]]; then
      local st gen
      st="$(python3 -c 'import json,sys; d=json.loads(sys.argv[1]); print(d.get("status",""))' "$json")"
      gen="$(python3 -c 'import json,sys; d=json.loads(sys.argv[1]); print(d.get("generation",0))' "$json")"
      if [[ "$st" == "ServingCurrent" && "$gen" -eq 1 ]]; then
        return 0
      fi
    fi
    if ! kill -0 "$DEV_PID" 2>/dev/null; then
      echo "ERROR: spike-dev exited during boot" >&2
      cat "$log_file" >&2
      return 1
    fi
    if [[ "$(date +%s)" -ge "$deadline" ]]; then
      echo "ERROR: timeout waiting for spike-dev boot" >&2
      tail -n 30 "$log_file" >&2
      return 1
    fi
    sleep 0.05
  done
}

stop_dev() {
  if [[ -n "$DEV_PID" ]] && kill -0 "$DEV_PID" 2>/dev/null; then
    kill -INT "$DEV_PID" 2>/dev/null || true
    wait "$DEV_PID" 2>/dev/null || true
  fi
  DEV_PID=""
}

echo "=== Starting spike-dev (compiled Hamlet TH mode) ==="
start_dev 0 "$OUT_DIR/three-edits-compiled.log"

python3 - "$PORT" "$CTRL_FILE" "$BAK_CTRL" "$HAMLET_FILE" "$BAK_HAMLET" "$MODEL_FILE" "$BAK_MODEL" "$OUT_DIR/compiled-runs.json" <<'PY'
import json
import os
import statistics
import sys
import time
import urllib.request

port = int(sys.argv[1])
ctrl_file, bak_ctrl = sys.argv[2], sys.argv[3]
hamlet_file, bak_hamlet = sys.argv[4], sys.argv[5]
model_file, bak_model = sys.argv[6], sys.argv[7]
out_path = sys.argv[8]

with open(bak_ctrl, "r", encoding="utf-8") as f:
    ctrl_orig = f.read()
with open(bak_hamlet, "r", encoding="utf-8") as f:
    hamlet_orig = f.read()
with open(bak_model, "r", encoding="utf-8") as f:
    model_orig = f.read()

def get_status():
    with urllib.request.urlopen(f"http://127.0.0.1:{port}/__dev/reload-status", timeout=5) as resp:
        return json.loads(resp.read().decode("utf-8"))

def get_edit_page():
    t0 = time.monotonic()
    with urllib.request.urlopen(f"http://127.0.0.1:{port}/posts/1/edit", timeout=10) as resp:
        body = resp.read().decode("utf-8")
        hdr = resp.headers.get("X-Laravel-Hs-Reload", "")
        code = resp.status
    t1 = time.monotonic()
    return code, hdr, body, (t1 - t0) * 1000.0

def atomic_write(target, content):
    tmp = f"{target}.tmp.{os.getpid()}"
    with open(tmp, "w", encoding="utf-8") as f:
        f.write(content)
        f.flush()
        os.fsync(f.fileno())
    t0 = time.monotonic()
    os.replace(tmp, target)
    return t0

def wait_next_gen(prev_gen):
    deadline = time.monotonic() + 30.0
    while time.monotonic() < deadline:
        st = get_status()
        if st["status"] == "ServingCurrent" and st["generation"] > prev_gen:
            return st, time.monotonic()
        if st["status"] in ("FailedPaused", "FailedServingStale", "BootFailed"):
            raise RuntimeError(f"Reload failed: {st}")
        time.sleep(0.015)
    raise TimeoutError(f"Timed out waiting for gen > {prev_gen}")

def run_case(name, iterations, mutate_fn, expected_mode, verify_body_fn, forbidden_mods):
    runs = []
    # Warm-up 1 edit before measuring if needed? No, 5 real iterations after initial warm boot
    for i in range(1, iterations + 1):
        before = get_status()
        prev_gen = before["generation"]
        prev_pool = before["poolRevision"]
        t0, marker = mutate_fn(i)
        st, t_ready = wait_next_gen(prev_gen)
        code, hdr, body, t_http = get_edit_page()
        t1 = time.monotonic()
        assert code == 200, f"{name} iter {i}: HTTP {code}"
        if not verify_body_fn(body, marker):
            response_path = os.path.join(os.path.dirname(out_path), "unexpected-edit-response.html")
            with open(response_path, "w", encoding="utf-8") as response:
                response.write(body)
            raise AssertionError(f"{name} iter {i}: marker {marker} missing in {response_path}")
        assert st["lastReloadMode"] == expected_mode, f"{name} iter {i}: expected mode {expected_mode}, got {st['lastReloadMode']}"
        if expected_mode == "rebuilt":
            assert st["poolRevision"] == prev_pool + 1, f"{name} iter {i}: expected poolRevision increment"
        else:
            assert st["poolRevision"] == prev_pool, f"{name} iter {i}: poolRevision changed unexpectedly"
        mods = st["recompiledModules"]
        for fm in forbidden_mods:
            assert fm not in mods, f"{name} iter {i}: forbidden module {fm} recompiled! mods={mods}"
        t_e2r = (t1 - t0) * 1000.0
        # Decompose T_detect as external detect time (ready - t0 - ghc - swap) clamped >= lastDetectMs
        t_ghc = float(st["lastGhcMs"])
        t_swap = float(st["lastSwapMs"])
        t_detect = max(0.0, (t_ready - t0) * 1000.0 - t_ghc - t_swap)
        runs.append({
            "iter": i,
            "generation": st["generation"],
            "mode": st["lastReloadMode"],
            "poolRevision": st["poolRevision"],
            "t_detect_ms": round(t_detect, 1),
            "t_ghc_ms": round(t_ghc, 1),
            "t_swap_ms": round(t_swap, 1),
            "t_http_ms": round(t_http, 1),
            "t_e2r_ms": round(t_e2r, 1),
            "recompiledModules": mods,
            "recompLines": st["recompLines"],
        })
        print(f"[{name} #{i}] e2r={t_e2r:.1f}ms (detect={t_detect:.1f}, ghc={t_ghc:.1f}, swap={t_swap:.1f}, http={t_http:.1f}) mode={st['lastReloadMode']} mods={mods}")
    return runs

# Warm up 1 edit on controller so GHCi interface/caches are steady
t0 = atomic_write(ctrl_file, ctrl_orig.replace('editBannerCopy = "controller-banner-v1"', 'editBannerCopy = "controller-warmup"', 1))
wait_next_gen(get_status()["generation"])
get_edit_page()

edit_a_runs = run_case(
    "Edit A",
    5,
    lambda i: (
        atomic_write(ctrl_file, ctrl_orig.replace('editBannerCopy = "controller-banner-v1"', f'editBannerCopy = "edit-a-iter-{i}"', 1)),
        f"edit-a-iter-{i}",
    ),
    "compatible",
    lambda body, marker: marker in body,
    ["BootStore", "Config", "Application.Monad", "Domain.Posts", "Framework.Contract", "Framework.Web.Inertia", "Framework.Web.Session", "Http.Requests.StorePost", "Routes.Web", "Routes.Api", "Models.Accounts", "Models.Publishing", "Policies.Post", "Views.Posts"],
)
# Restore controller cleanly
atomic_write(ctrl_file, ctrl_orig)
wait_next_gen(get_status()["generation"])

edit_b1_runs = run_case(
    "Edit B1",
    5,
    lambda i: (
        atomic_write(
            hamlet_file,
            hamlet_orig.replace(
                "<h1>Edit post:",
                f"<h1>Edit post B1-{i}:",
                1,
            ),
        ),
        f"Edit post B1-{i}: Welcome to Laravel Haskell",
    ),
    "compatible",
    lambda body, marker: marker in body,
    ["BootStore", "Config", "Application.Monad", "Domain.Posts", "Framework.Contract", "Framework.Web.Inertia", "Routes.Web", "Routes.Api", "Models.Accounts", "Models.Publishing", "Policies.Post", "Http.Controllers.Posts"],
)
# Restore hamlet cleanly
atomic_write(hamlet_file, hamlet_orig)
wait_next_gen(get_status()["generation"])

edit_c_runs = run_case(
    "Edit C",
    5,
    lambda i: (
        atomic_write(
            model_file,
            model_orig.replace(
                "  updatedAt UTCTime",
                f"  updatedAt UTCTime\n  wordNotes{i} Text Maybe",
                1,
            ),
        ),
        "Welcome to Laravel Haskell",
    ),
    "rebuilt",
    lambda body, marker: marker in body,
    ["Models.Accounts", "BootStore", "Config", "Application.Monad", "Domain.Posts", "Framework.Contract", "Framework.Web.Inertia", "Http.Requests.StorePost", "Routes.Web", "Routes.Api", "Views.Posts"],
)
# Restore model cleanly
atomic_write(model_file, model_orig)
wait_next_gen(get_status()["generation"])

with open(out_path, "w", encoding="utf-8") as f:
    json.dump({"edit_a": edit_a_runs, "edit_b1": edit_b1_runs, "edit_c": edit_c_runs}, f, indent=2)
PY

stop_dev

echo "=== Starting spike-dev (Edit B2 runtime template comparison mode) ==="
start_dev 1 "$OUT_DIR/three-edits-runtime.log"

python3 - "$PORT" "$RUNTIME_HAMLET_FILE" "$BAK_RUNTIME_HAMLET" "$OUT_DIR/runtime-runs.json" <<'PY'
import json
import os
import sys
import time
import urllib.request

port = int(sys.argv[1])
hamlet_file, bak_hamlet = sys.argv[2], sys.argv[3]
out_path = sys.argv[4]

with open(bak_hamlet, "r", encoding="utf-8") as f:
    hamlet_orig = f.read()

def get_status():
    with urllib.request.urlopen(f"http://127.0.0.1:{port}/__dev/reload-status", timeout=5) as resp:
        return json.loads(resp.read().decode("utf-8"))

def get_edit_page():
    t0 = time.monotonic()
    with urllib.request.urlopen(f"http://127.0.0.1:{port}/posts/1/edit", timeout=10) as resp:
        body = resp.read().decode("utf-8")
        code = resp.status
    t1 = time.monotonic()
    return code, body, (t1 - t0) * 1000.0

def atomic_write(target, content):
    tmp = f"{target}.tmp.{os.getpid()}"
    with open(tmp, "w", encoding="utf-8") as f:
        f.write(content)
        f.flush()
        os.fsync(f.fileno())
    t0 = time.monotonic()
    os.replace(tmp, target)
    return t0

def wait_next_gen(prev_gen):
    deadline = time.monotonic() + 15.0
    while time.monotonic() < deadline:
        st = get_status()
        if st["status"] == "ServingCurrent" and st["generation"] > prev_gen:
            return st, time.monotonic()
        time.sleep(0.015)
    raise TimeoutError(f"Timed out waiting for gen > {prev_gen}")

runs = []
for i in range(1, 6):
    prev_gen = get_status()["generation"]
    marker = f"hamlet-runtime-b2-{i}"
    t0 = atomic_write(hamlet_file, hamlet_orig.replace("hamlet-runtime-v1", marker, 1))
    st, t_ready = wait_next_gen(prev_gen)
    code, body, t_http = get_edit_page()
    t1 = time.monotonic()
    assert code == 200
    assert marker in body, f"Edit B2 #{i}: marker not found"
    assert st["recompiledModules"] == [], f"Edit B2 #{i}: expected 0 recompiled modules, got {st['recompiledModules']}"
    t_e2r = (t1 - t0) * 1000.0
    t_detect = max(0.0, (t_ready - t0) * 1000.0)
    runs.append({
        "iter": i,
        "generation": st["generation"],
        "mode": st["lastReloadMode"],
        "t_detect_ms": round(t_detect, 1),
        "t_ghc_ms": 0.0,
        "t_swap_ms": 0.0,
        "t_http_ms": round(t_http, 1),
        "t_e2r_ms": round(t_e2r, 1),
        "recompiledModules": st["recompiledModules"],
        "recompLines": st["recompLines"],
    })
    print(f"[Edit B2 #{i}] e2r={t_e2r:.1f}ms (detect={t_detect:.1f}, ghc=0.0, swap=0.0, http={t_http:.1f}) mods=[]")

atomic_write(hamlet_file, hamlet_orig)
with open(out_path, "w", encoding="utf-8") as f:
    json.dump({"edit_b2": runs}, f, indent=2)
PY

stop_dev

# Aggregate summary and compute Stage 1 budgets
python3 - "$OUT_DIR/compiled-runs.json" "$OUT_DIR/runtime-runs.json" "$RESULTS_JSON" <<'PY'
import json
import math
import statistics
import sys

with open(sys.argv[1], "r", encoding="utf-8") as f:
    comp = json.load(f)
with open(sys.argv[2], "r", encoding="utf-8") as f:
    rt = json.load(f)
out_path = sys.argv[3]

all_cases = {
    "edit_a": (comp["edit_a"], 400, 800, "Edit A: Controller (Posts.hs)"),
    "edit_b1": (comp["edit_b1"], 600, 1200, "Edit B1: Hamlet TH (edit.hamlet)"),
    "edit_b2": (rt["edit_b2"], None, None, "Edit B2: Runtime template mode"),
    "edit_c": (comp["edit_c"], 1500, 2500, "Edit C: Model (Models/Publishing.hs)"),
}

def round_up_50(val):
    return int(math.ceil(val / 50.0) * 50)

summary = {}
print("\n=== Three-Edit Summary ===")
for key, (runs, floor_ms, ceil_ms, label) in all_cases.items():
    p50_detect = round(statistics.median(r["t_detect_ms"] for r in runs), 1)
    p50_ghc = round(statistics.median(r["t_ghc_ms"] for r in runs), 1)
    p50_swap = round(statistics.median(r["t_swap_ms"] for r in runs), 1)
    p50_http = round(statistics.median(r["t_http_ms"] for r in runs), 1)
    p50_e2r = round(statistics.median(r["t_e2r_ms"] for r in runs), 1)
    max_e2r = round(max(r["t_e2r_ms"] for r in runs), 1)
    mods = runs[-1]["recompiledModules"]
    recomp_lines = runs[-1]["recompLines"]
    budget = None
    ceiling_pass = True
    if floor_ms is not None and ceil_ms is not None:
        budget = min(ceil_ms, max(floor_ms, round_up_50(1.35 * max_e2r)))
        ceiling_pass = p50_e2r <= ceil_ms
    summary[key] = {
        "label": label,
        "p50_detect_ms": p50_detect,
        "p50_ghc_ms": p50_ghc,
        "p50_swap_ms": p50_swap,
        "p50_http_ms": p50_http,
        "p50_e2r_ms": p50_e2r,
        "max_e2r_ms": max_e2r,
        "mode": runs[-1]["mode"],
        "recompiledModules": mods,
        "recompLines": recomp_lines,
        "stage1_budget_ms": budget,
        "ceiling_pass": ceiling_pass,
        "runs": runs,
    }
    print(f"{label}: p50_e2r={p50_e2r}ms, max_e2r={max_e2r}ms, mods={mods}, budget={budget}ms, pass={ceiling_pass}")

with open(out_path, "w", encoding="utf-8") as f:
    json.dump(summary, f, indent=2)

for key in ("edit_a", "edit_b1", "edit_c"):
    if not summary[key]["ceiling_pass"]:
        print(f"FAIL: {key} exceeded hard ceiling!", file=sys.stderr)
        sys.exit(1)
PY
