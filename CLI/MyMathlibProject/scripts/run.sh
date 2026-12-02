#!/usr/bin/env bash
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_ROOT="$(cd "${SCRIPT_DIR}/.." && pwd)"

if ! command -v lake >/dev/null 2>&1; then
  echo "Error: 'lake' was not found on PATH. Please install Lean 4 via elan." >&2
  exit 1
fi

cd "${PROJECT_ROOT}"

MATHLIB_OLEAN=".lake/packages/mathlib/.lake/build/lib/lean/Mathlib.olean"
if [ ! -f "${MATHLIB_OLEAN}" ]; then
  echo "==> [0/5] Fetching Mathlib cache..."
  lake exe cache get
fi

echo "==> [1/5] Formatting code..."
lake exe lean-fmt format

echo "==> [2/5] Linting code..."
lake exe lean-fmt check --fix
lake lint
lake exe batteries/runLinter MyMathlibProject

echo "==> [3/5] Building project..."
lake build

echo "==> [4/5] Running tests..."
lake test

echo "==> [5/5] Running application..."
lake exe mymathlibproject "$@"
