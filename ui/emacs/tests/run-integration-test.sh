#!/bin/bash
# run-integration-test.sh - Run the headless Hemis integration test

set -e  # Exit on error

# Determine the repository root
SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO_ROOT="$(cd "$SCRIPT_DIR/../../.." && pwd)"

echo "Repository root: $REPO_ROOT"
echo "Script directory: $SCRIPT_DIR"

# Check if backend binary exists
BACKEND_BINARY="$REPO_ROOT/target/release/hemis"
if [ ! -f "$BACKEND_BINARY" ]; then
    echo "Error: Backend binary not found at: $BACKEND_BINARY"
    echo "Please build it first with: cargo build --release -p backend"
    exit 1
fi

echo "Backend binary: $BACKEND_BINARY"
echo ""

# Set environment variables
export HEMIS_BACKEND="$BACKEND_BINARY"
export HEMIS_REPO_ROOT="$REPO_ROOT"
export HEMIS_AI_PROVIDER=claude  # Optional - only needed for AI features

# Run the test in batch mode
echo "=========================================="
echo "Running Hemis Integration Test"
echo "=========================================="
echo ""

# Use --batch for truly headless operation (no display required)
exec emacs --batch \
    -Q \
    -L "$REPO_ROOT/ui/emacs" \
    -l "$SCRIPT_DIR/hemis-integration-test.el"

# The test will run and exit with the appropriate exit code
