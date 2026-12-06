#!/usr/bin/env bash
set -euo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"

for bin_dir in "${HOME}/.cabal/bin" "${HOME}/.ghcup/bin" "${HOME}/.local/bin"; do
  if [ -d "$bin_dir" ] && [[ ":${PATH}:" != *":${bin_dir}:"* ]]; then
    PATH="${bin_dir}:${PATH}"
  fi
done
export PATH

exec python3 "${REPO_ROOT}/scripts/pilots/operator_drills.py" "$@"
