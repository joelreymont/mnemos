#!/bin/bash
#
# Hemis System Verification Script
#
# This script performs comprehensive verification of the Hemis system:
# - Prerequisites check (SBCL, Node.js, dependencies)
# - Backend package verification
# - Frontend build verification
# - Test suite execution
# - Configuration validation
# - Basic functionality tests
#
# Usage:
#   ./scripts/verify-system.sh [--quick|--full]
#
# Options:
#   --quick   Run only essential checks (fast)
#   --full    Run complete verification including all tests (default)

set -e  # Exit on error

# Colors for output
RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
BLUE='\033[0;34m'
NC='\033[0m' # No Color

# Verification mode
MODE="${1:-full}"

# Counters
CHECKS_PASSED=0
CHECKS_FAILED=0
CHECKS_TOTAL=0

# Helper functions
log_info() {
    echo -e "${BLUE}[INFO]${NC} $1"
}

log_success() {
    echo -e "${GREEN}[✓]${NC} $1"
    ((CHECKS_PASSED++))
    ((CHECKS_TOTAL++))
}

log_error() {
    echo -e "${RED}[✗]${NC} $1"
    ((CHECKS_FAILED++))
    ((CHECKS_TOTAL++))
}

log_warn() {
    echo -e "${YELLOW}[!]${NC} $1"
}

section() {
    echo ""
    echo -e "${BLUE}━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━${NC}"
    echo -e "${BLUE}$1${NC}"
    echo -e "${BLUE}━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━${NC}"
}

check_command() {
    local cmd=$1
    local name=$2
    if command -v "$cmd" &> /dev/null; then
        local version=$($cmd --version 2>&1 | head -n1)
        log_success "$name found: $version"
        return 0
    else
        log_error "$name not found"
        return 1
    fi
}

check_file() {
    local file=$1
    local desc=$2
    if [ -f "$file" ]; then
        log_success "$desc exists: $file"
        return 0
    else
        log_error "$desc not found: $file"
        return 1
    fi
}

check_directory() {
    local dir=$1
    local desc=$2
    if [ -d "$dir" ]; then
        local count=$(find "$dir" -type f | wc -l)
        log_success "$desc exists: $dir ($count files)"
        return 0
    else
        log_error "$desc not found: $dir"
        return 1
    fi
}

# Get script directory
SCRIPT_DIR="$( cd "$( dirname "${BASH_SOURCE[0]}" )" && pwd )"
PROJECT_ROOT="$(dirname "$SCRIPT_DIR")"

cd "$PROJECT_ROOT"

# Header
echo ""
echo -e "${GREEN}╔════════════════════════════════════════════════════════╗${NC}"
echo -e "${GREEN}║         Hemis System Verification Script              ║${NC}"
echo -e "${GREEN}║                                                        ║${NC}"
echo -e "${GREEN}║  This will verify your Hemis installation             ║${NC}"
echo -e "${GREEN}╚════════════════════════════════════════════════════════╝${NC}"
echo ""
log_info "Mode: $MODE"
log_info "Project root: $PROJECT_ROOT"
echo ""

# ============================================================================
# 1. Prerequisites Check
# ============================================================================
section "1. Checking Prerequisites"

check_command "sbcl" "SBCL (Common Lisp)"
check_command "node" "Node.js"
check_command "npm" "npm"
check_command "git" "Git"

# Check Node.js version
NODE_VERSION=$(node -v | sed 's/v//' | cut -d. -f1)
if [ "$NODE_VERSION" -ge 18 ]; then
    log_success "Node.js version is 18+ (v$NODE_VERSION)"
else
    log_error "Node.js version is too old (v$NODE_VERSION). Requires 18+"
fi

# Check for Docker (optional)
if command -v docker &> /dev/null; then
    DOCKER_VERSION=$(docker --version)
    log_success "Docker found (optional): $DOCKER_VERSION"
fi

# ============================================================================
# 2. Repository Structure Check
# ============================================================================
section "2. Verifying Repository Structure"

check_directory "packages" "Packages directory"
check_directory "packages/mcp" "MCP server package"
check_directory "packages/backend" "Backend package"
check_directory "packages/ui" "UI package"
check_directory "packages/ui-tests" "UI tests package"
check_directory "packages/llm-runner" "LLM runner package"
check_directory "packages/router" "Router package"
check_directory "scripts" "Scripts directory"
check_directory "deployment" "Deployment directory"
check_directory "docs" "Documentation directory"

# ============================================================================
# 3. Backend Package Verification
# ============================================================================
section "3. Verifying Backend Packages"

check_file "packages/backend/hemis.asd" "Backend system definition"
check_file "packages/mcp/mcp.asd" "MCP system definition"
check_file "packages/llm-runner/llm-runner.asd" "LLM runner system definition"
check_file "packages/router/router.asd" "Router system definition"

# Check backend source files
check_directory "packages/backend/src/core" "Backend core package"
check_directory "packages/backend/src/config" "Backend config package"
check_directory "packages/backend/src/index" "Backend index package"
check_directory "packages/backend/src/tools" "Backend tools package"
check_directory "packages/backend/src/server" "Backend server package"
check_directory "packages/backend/src/parser" "Backend parser package"

# ============================================================================
# 4. Frontend Verification
# ============================================================================
section "4. Verifying Frontend"

check_file "packages/ui/package.json" "UI package.json"
check_file "packages/ui/public/demo.html" "Demo UI"
check_file "packages/ui-tests/package.json" "UI tests package.json"
check_file "packages/ui-tests/playwright.config.js" "Playwright config"

if [ -d "packages/ui/node_modules" ]; then
    log_success "UI dependencies installed"
else
    log_warn "UI dependencies not installed (run: cd packages/ui && npm install)"
fi

if [ -d "packages/ui-tests/node_modules" ]; then
    log_success "UI test dependencies installed"
else
    log_warn "UI test dependencies not installed (run: cd packages/ui-tests && npm install)"
fi

# ============================================================================
# 5. Test Files Verification
# ============================================================================
section "5. Verifying Test Files"

check_file "packages/backend/test-core.lisp" "Core tests"
check_file "packages/backend/test-integration-simple.lisp" "Integration tests"
check_file "packages/backend/test-parser.lisp" "Parser tests"
check_file "packages/backend/test-enhanced-indexing.lisp" "Enhanced indexing tests"
check_file "packages/backend/test-production-simple.lisp" "Production tests"
check_file "packages/backend/test-recovery.lisp" "Recovery tests"
check_file "packages/backend/test-performance.lisp" "Performance tests"
check_file "packages/backend/test-security.lisp" "Security tests"

check_file "packages/llm-runner/test-llm-runner.lisp" "LLM runner tests"
check_file "packages/router/test-router.lisp" "Router tests"

check_file "packages/ui-tests/tests/demo-ui.spec.js" "Demo UI tests"
check_file "packages/ui-tests/tests/integration.spec.js" "UI integration tests"

# ============================================================================
# 6. Documentation Verification
# ============================================================================
section "6. Verifying Documentation"

check_file "README.md" "Main README"
check_file "SESSION-STATE.md" "Session state"
check_file "SESSION-CONTEXT.md" "Session context"
check_file "PROJECT-COMPLETION.md" "Project completion doc"
check_file "QUICKSTART-UI-TESTING.md" "UI testing quick start"
check_file "IMPLEMENTATION-PLAN.md" "Implementation plan"

check_file "deployment/DEPLOYMENT.md" "Deployment guide"
check_file "docs/guides/HEADLESS-TESTING.md" "Headless testing guide"
check_file "packages/ui/README-DEMO.md" "Demo UI README"
check_file "packages/ui-tests/README.md" "UI tests README"
check_file "packages/ui-tests/TESTING-NOTES.md" "Testing notes"

# ============================================================================
# 7. Scripts Verification
# ============================================================================
section "7. Verifying Scripts"

check_file "scripts/hemis-start.sh" "Start script"
check_file "scripts/hemis-stop.sh" "Stop script"
check_file "scripts/hemis-status.sh" "Status script"
check_file "scripts/test-ui-headless.sh" "UI test script"
check_file "scripts/dev.sh" "Development script"
check_file "scripts/test.sh" "Test script"

# Check if scripts are executable
for script in hemis-start.sh hemis-stop.sh hemis-status.sh test-ui-headless.sh dev.sh test.sh; do
    if [ -x "scripts/$script" ]; then
        log_success "Script is executable: $script"
    else
        log_warn "Script is not executable: $script (run: chmod +x scripts/$script)"
    fi
done

# ============================================================================
# 8. Deployment Files Verification
# ============================================================================
section "8. Verifying Deployment Files"

check_file "Dockerfile" "Dockerfile"
check_file "docker-compose.yml" "Docker Compose config"
check_file ".dockerignore" "Docker ignore file"
check_file "deployment/hemis.service" "Systemd service file"
check_file "deployment/hemis.env.example" "Environment config example"

# ============================================================================
# 9. Backend Tests (if --full mode)
# ============================================================================
if [ "$MODE" = "full" ]; then
    section "9. Running Backend Tests"

    log_info "Running backend test suites..."

    TEST_FAILED=0

    # Run each test suite
    for test_file in packages/backend/test-*.lisp; do
        test_name=$(basename "$test_file")
        log_info "Running $test_name..."

        if sbcl --noinform --non-interactive --load "$test_file" > /tmp/test-output.log 2>&1; then
            log_success "$test_name passed"
        else
            log_error "$test_name failed (check /tmp/test-output.log)"
            TEST_FAILED=1
        fi
    done

    # Run LLM runner tests
    if [ -f "packages/llm-runner/test-llm-runner.lisp" ]; then
        log_info "Running LLM runner tests..."
        if sbcl --noinform --non-interactive --load "packages/llm-runner/test-llm-runner.lisp" > /tmp/test-output.log 2>&1; then
            log_success "LLM runner tests passed"
        else
            log_error "LLM runner tests failed"
            TEST_FAILED=1
        fi
    fi

    # Run router tests
    if [ -f "packages/router/test-router.lisp" ]; then
        log_info "Running router tests..."
        if sbcl --noinform --non-interactive --load "packages/router/test-router.lisp" > /tmp/test-output.log 2>&1; then
            log_success "Router tests passed"
        else
            log_error "Router tests failed"
            TEST_FAILED=1
        fi
    fi

    if [ $TEST_FAILED -eq 0 ]; then
        log_success "All backend tests passed!"
    fi
else
    section "9. Backend Tests"
    log_info "Skipped (use --full to run all tests)"
fi

# ============================================================================
# 10. Configuration Check
# ============================================================================
section "10. Checking Configuration"

# Check for example config files
if [ -f "deployment/hemis.env.example" ]; then
    log_success "Environment config example exists"

    # Check if user has created actual config
    if [ -f ".env" ] || [ -f "hemis.env" ]; then
        log_success "Local environment config found"
    else
        log_warn "No local environment config (copy deployment/hemis.env.example to .env)"
    fi
fi

# ============================================================================
# Summary
# ============================================================================
section "Verification Summary"

echo ""
echo -e "${BLUE}Results:${NC}"
echo -e "  ${GREEN}✓ Passed:${NC} $CHECKS_PASSED"
echo -e "  ${RED}✗ Failed:${NC} $CHECKS_FAILED"
echo -e "  ${BLUE}━ Total:${NC}  $CHECKS_TOTAL"
echo ""

if [ $CHECKS_FAILED -eq 0 ]; then
    echo -e "${GREEN}╔════════════════════════════════════════════════════════╗${NC}"
    echo -e "${GREEN}║                 ✓ ALL CHECKS PASSED!                   ║${NC}"
    echo -e "${GREEN}║                                                        ║${NC}"
    echo -e "${GREEN}║  Your Hemis installation is verified and ready!       ║${NC}"
    echo -e "${GREEN}╚════════════════════════════════════════════════════════╝${NC}"
    echo ""
    log_info "Next steps:"
    echo "  1. Start the server:  ./scripts/hemis-start.sh"
    echo "  2. Check status:      ./scripts/hemis-status.sh"
    echo "  3. View demo UI:      open http://localhost:7777/demo.html"
    echo "  4. Read docs:         cat deployment/DEPLOYMENT.md"
    echo ""
    exit 0
else
    echo -e "${RED}╔════════════════════════════════════════════════════════╗${NC}"
    echo -e "${RED}║              ✗ VERIFICATION FAILED                     ║${NC}"
    echo -e "${RED}║                                                        ║${NC}"
    echo -e "${RED}║  Please fix the issues above before proceeding        ║${NC}"
    echo -e "${RED}╚════════════════════════════════════════════════════════╝${NC}"
    echo ""
    log_info "Common fixes:"
    echo "  - Install SBCL:       https://www.sbcl.org/getting.html"
    echo "  - Install Node.js:    https://nodejs.org/"
    echo "  - Install UI deps:    cd packages/ui && npm install"
    echo "  - Install test deps:  cd packages/ui-tests && npm install"
    echo "  - Make scripts exec:  chmod +x scripts/*.sh"
    echo ""
    exit 1
fi
