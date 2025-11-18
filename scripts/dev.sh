#!/usr/bin/env bash
# dev.sh - Development server launcher for Hemis
#
# Usage:
#   ./scripts/dev.sh mcp      # Start MCP server
#   ./scripts/dev.sh backend  # Start backend server (TODO)
#   ./scripts/dev.sh ui       # Start UI dev server (TODO)

set -e

# Colors for output
RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
NC='\033[0m' # No Color

# Script directory
SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_ROOT="$(dirname "$SCRIPT_DIR")"

print_usage() {
    echo "Usage: $0 <component>"
    echo ""
    echo "Components:"
    echo "  mcp      - Start MCP server (AI integration)"
    echo "  backend  - Start Hemis backend server (TODO)"
    echo "  ui       - Start UI development server (TODO)"
    echo ""
}

start_mcp() {
    echo -e "${GREEN}Starting Hemis MCP Server...${NC}"
    echo ""
    echo "The MCP server allows AI assistants to interact with Hemis."
    echo ""
    echo "Slynk will start on port 4008 (connect with M-x sly-connect)"
    echo "MCP stdio interface will be available on stdin/stdout"
    echo ""
    echo "Press Ctrl+C to stop"
    echo ""

    cd "$PROJECT_ROOT/packages/mcp"
    sbcl --load mcp-server.lisp --eval '(mcp-lisp:main)'
}

start_backend() {
    echo -e "${YELLOW}Backend server not yet implemented${NC}"
    echo "Coming in Phase 2!"
    exit 1
}

start_ui() {
    echo -e "${YELLOW}UI server not yet implemented${NC}"
    echo "Coming in Phase 4!"
    exit 1
}

# Main
if [ $# -eq 0 ]; then
    print_usage
    exit 1
fi

COMPONENT="$1"

case "$COMPONENT" in
    mcp)
        start_mcp
        ;;
    backend)
        start_backend
        ;;
    ui)
        start_ui
        ;;
    *)
        echo -e "${RED}Unknown component: $COMPONENT${NC}"
        echo ""
        print_usage
        exit 1
        ;;
esac
