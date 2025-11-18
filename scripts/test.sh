#!/usr/bin/env bash
# test.sh - Test runner for Hemis
#
# Usage:
#   ./scripts/test.sh         # Run all tests
#   ./scripts/test.sh mcp     # Run MCP tests only
#   ./scripts/test.sh backend # Run backend tests (TODO)
#   ./scripts/test.sh ui      # Run UI tests (TODO)

set -e

# Colors for output
RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
BLUE='\033[0;34m'
NC='\033[0m' # No Color

# Script directory
SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_ROOT="$(dirname "$SCRIPT_DIR")"

print_usage() {
    echo "Usage: $0 [component]"
    echo ""
    echo "Components:"
    echo "  (none)   - Run all tests"
    echo "  mcp      - Run MCP server tests"
    echo "  backend  - Run backend tests (TODO)"
    echo "  ui       - Run UI tests (TODO)"
    echo ""
}

test_mcp() {
    echo -e "${BLUE}=== Testing MCP Server ===${NC}"
    echo ""

    cd "$PROJECT_ROOT/packages/mcp"

    if sbcl --load mcp-test-client.lisp \
            --eval '(mcp-test-client:test-all-tools)' \
            --quit; then
        echo ""
        echo -e "${GREEN}✓ MCP tests passed${NC}"
        return 0
    else
        echo ""
        echo -e "${RED}✗ MCP tests failed${NC}"
        return 1
    fi
}

test_backend() {
    echo -e "${YELLOW}Backend tests not yet implemented${NC}"
    echo "Coming in Phase 2!"
    return 0
}

test_ui() {
    echo -e "${YELLOW}UI tests not yet implemented${NC}"
    echo "Coming in Phase 4!"
    return 0
}

run_all_tests() {
    echo ""
    echo "╔════════════════════════════════════════════════╗"
    echo "║  Hemis Test Suite                              ║"
    echo "╚════════════════════════════════════════════════╝"
    echo ""

    local failures=0

    # Run MCP tests
    if ! test_mcp; then
        ((failures++))
    fi

    echo ""
    echo "────────────────────────────────────────────────"
    echo ""

    # Summary
    if [ $failures -eq 0 ]; then
        echo -e "${GREEN}All tests passed! ✓${NC}"
        return 0
    else
        echo -e "${RED}$failures test suite(s) failed ✗${NC}"
        return 1
    fi
}

# Main
COMPONENT="${1:-all}"

case "$COMPONENT" in
    all)
        run_all_tests
        ;;
    mcp)
        test_mcp
        ;;
    backend)
        test_backend
        ;;
    ui)
        test_ui
        ;;
    *)
        echo -e "${RED}Unknown component: $COMPONENT${NC}"
        echo ""
        print_usage
        exit 1
        ;;
esac
