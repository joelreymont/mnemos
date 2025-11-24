#!/usr/bin/env bash
# run-lauri-app-dev.sh - Launch Hemis via Lauri host with verbose logging to stderr

set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_ROOT="$(cd "$SCRIPT_DIR/.." && pwd)"

cd "$PROJECT_ROOT/packages/lauri"

echo "[INFO] Starting Hemis (Lauri host, dev logging)..."
echo "[INFO]   UI: dev server http://localhost:5173 (fallback to dist)"
echo "[INFO]   Backend: auto-start unless /health already responding on configured port"
echo

exec sbcl --noinform --eval "(setf *debug-io* *error-output* *standard-output* *error-output*)" --load hemis-app.lisp
