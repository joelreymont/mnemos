#!/usr/bin/env bash
# run-lauri-app.sh - Launch Hemis using the Lauri (WKWebView) host

set -e

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_ROOT="$(cd "$SCRIPT_DIR/.." && pwd)"

cd "$PROJECT_ROOT/packages/lauri"

echo "Starting Hemis (Lauri host)..."
echo " - UI: tries dev server at http://localhost:5173, falls back to built dist"
echo " - Backend: launched automatically if not already running"
echo

sbcl --noinform --load hemis-app.lisp
