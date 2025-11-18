#!/usr/bin/env bash
# test-ui-headless.sh - Run headless UI tests for Hemis

set -e

# Colors for output
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
RED='\033[0;31m'
BLUE='\033[0;34m'
NC='\033[0m' # No Color

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
UI_TESTS_DIR="$SCRIPT_DIR/../packages/ui-tests"

log_info() {
    echo -e "${GREEN}[INFO]${NC} $1"
}

log_warn() {
    echo -e "${YELLOW}[WARN]${NC} $1"
}

log_error() {
    echo -e "${RED}[ERROR]${NC} $1"
}

log_test() {
    echo -e "${BLUE}[TEST]${NC} $1"
}

echo "╔════════════════════════════════════════════════════════════╗"
echo "║         Hemis Headless UI Test Runner                     ║"
echo "╚════════════════════════════════════════════════════════════╝"
echo

# Check if Node.js is installed
if ! command -v node &> /dev/null; then
    log_error "Node.js not found. Please install Node.js 18+ first."
    exit 1
fi

log_info "Node.js version: $(node --version)"
echo

# Check if npm is installed
if ! command -v npm &> /dev/null; then
    log_error "npm not found. Please install npm first."
    exit 1
fi

# Navigate to UI tests directory
if [ ! -d "$UI_TESTS_DIR" ]; then
    log_error "UI tests directory not found: $UI_TESTS_DIR"
    exit 1
fi

cd "$UI_TESTS_DIR"
log_info "Working directory: $(pwd)"
echo

# Check if dependencies are installed
if [ ! -d "node_modules" ]; then
    log_warn "Dependencies not installed. Installing now..."
    npm install

    log_info "Installing Playwright browsers..."
    npm run install:browsers
    echo
fi

# Run tests
log_test "Running headless UI tests..."
echo

# Check if --headed flag was passed
if [ "$1" = "--headed" ]; then
    log_info "Running in headed mode (browser visible)"
    npm run test:headed
elif [ "$1" = "--debug" ]; then
    log_info "Running in debug mode"
    npm run test:debug
elif [ "$1" = "--ui" ]; then
    log_info "Running in UI mode (interactive)"
    npm run test:ui
else
    log_info "Running in headless mode (no browser window)"
    npm test
fi

# Check exit code
if [ $? -eq 0 ]; then
    echo
    echo -e "${GREEN}╔════════════════════════════════════════════════════════════╗${NC}"
    echo -e "${GREEN}║         ✓ ALL UI TESTS PASSED!                            ║${NC}"
    echo -e "${GREEN}║         Hemis UI is Working Correctly                     ║${NC}"
    echo -e "${GREEN}╚════════════════════════════════════════════════════════════╝${NC}"
    echo
    log_info "View HTML report: cd $UI_TESTS_DIR && npm run test:report"
    exit 0
else
    echo
    echo -e "${RED}╔════════════════════════════════════════════════════════════╗${NC}"
    echo -e "${RED}║         ✗ SOME TESTS FAILED                               ║${NC}"
    echo -e "${RED}║         Check output above for details                    ║${NC}"
    echo -e "${RED}╚════════════════════════════════════════════════════════════╝${NC}"
    echo
    log_error "View HTML report: cd $UI_TESTS_DIR && npm run test:report"
    exit 1
fi
