#!/usr/bin/env bash
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_ROOT="$(cd "${SCRIPT_DIR}/.." && pwd)"

if ! command -v lake >/dev/null 2>&1; then
  echo "Error: 'lake' was not found on PATH. Please install Lean 4 via elan." >&2
  exit 1
fi

cd "${PROJECT_ROOT}"

echo "==> [1/6] Formatting code..."
lake exe lean-fmt format

echo "==> [2/6] Linting code..."
lake exe lean-fmt check --fix
lake lint

echo "==> [3/6] Building project..."
lake build

echo "==> [4/6] Running tests..."
lake test

echo "==> [5/6] Checking coverage of the pure layers..."
lake exe coverage

echo "==> [6/6] Running application..."
lake exe leanjournal "$@"
