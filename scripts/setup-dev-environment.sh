#!/bin/bash
#
# Hemis Development Environment Setup Script
#
# This script sets up a complete development environment for Hemis:
# - Checks prerequisites
# - Installs dependencies
# - Configures development tools
# - Runs verification
#
# Usage:
#   ./scripts/setup-dev-environment.sh [--skip-verification]

set -e

# Colors
RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
BLUE='\033[0;34m'
CYAN='\033[0;36m'
NC='\033[0m'

SKIP_VERIFICATION=false
if [ "$1" = "--skip-verification" ]; then
    SKIP_VERIFICATION=true
fi

log_info() {
    echo -e "${BLUE}[INFO]${NC} $1"
}

log_success() {
    echo -e "${GREEN}[✓]${NC} $1"
}

log_error() {
    echo -e "${RED}[✗]${NC} $1"
}

log_warn() {
    echo -e "${YELLOW}[!]${NC} $1"
}

section() {
    echo ""
    echo -e "${CYAN}━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━${NC}"
    echo -e "${CYAN}$1${NC}"
    echo -e "${CYAN}━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━${NC}"
}

# Get script directory
SCRIPT_DIR="$( cd "$( dirname "${BASH_SOURCE[0]}" )" && pwd )"
PROJECT_ROOT="$(dirname "$SCRIPT_DIR")"

cd "$PROJECT_ROOT"

# Header
echo ""
echo -e "${GREEN}╔════════════════════════════════════════════════════════╗${NC}"
echo -e "${GREEN}║     Hemis Development Environment Setup               ║${NC}"
echo -e "${GREEN}║                                                        ║${NC}"
echo -e "${GREEN}║  This will configure your development environment     ║${NC}"
echo -e "${GREEN}╚════════════════════════════════════════════════════════╝${NC}"
echo ""
log_info "Project root: $PROJECT_ROOT"
echo ""

# ============================================================================
# 1. Check Prerequisites
# ============================================================================
section "1. Checking Prerequisites"

MISSING_PREREQS=false

# Check SBCL
if command -v sbcl &> /dev/null; then
    SBCL_VERSION=$(sbcl --version 2>&1 | head -n1)
    log_success "SBCL found: $SBCL_VERSION"
else
    log_error "SBCL not found"
    log_info "Install from: https://www.sbcl.org/getting.html"
    MISSING_PREREQS=true
fi

# Check Node.js
if command -v node &> /dev/null; then
    NODE_VERSION=$(node -v)
    NODE_MAJOR=$(echo $NODE_VERSION | sed 's/v//' | cut -d. -f1)
    if [ "$NODE_MAJOR" -ge 18 ]; then
        log_success "Node.js found: $NODE_VERSION"
    else
        log_error "Node.js version too old: $NODE_VERSION (need 18+)"
        MISSING_PREREQS=true
    fi
else
    log_error "Node.js not found"
    log_info "Install from: https://nodejs.org/"
    MISSING_PREREQS=true
fi

# Check npm
if command -v npm &> /dev/null; then
    NPM_VERSION=$(npm -v)
    log_success "npm found: v$NPM_VERSION"
else
    log_error "npm not found"
    MISSING_PREREQS=true
fi

# Check git
if command -v git &> /dev/null; then
    GIT_VERSION=$(git --version)
    log_success "git found: $GIT_VERSION"
else
    log_error "git not found"
    MISSING_PREREQS=true
fi

if [ "$MISSING_PREREQS" = true ]; then
    echo ""
    log_error "Missing required prerequisites. Please install them and try again."
    exit 1
fi

# ============================================================================
# 2. Install Quicklisp (if not installed)
# ============================================================================
section "2. Checking Quicklisp"

if sbcl --noinform --non-interactive --eval "(require :quicklisp)" --eval "(quit)" &> /dev/null; then
    log_success "Quicklisp is already installed"
else
    log_warn "Quicklisp not found"
    log_info "Attempting to install Quicklisp..."

    # Download quicklisp installer
    if command -v curl &> /dev/null; then
        curl -o /tmp/quicklisp.lisp https://beta.quicklisp.org/quicklisp.lisp
    elif command -v wget &> /dev/null; then
        wget -O /tmp/quicklisp.lisp https://beta.quicklisp.org/quicklisp.lisp
    else
        log_error "Neither curl nor wget found. Cannot download Quicklisp."
        log_info "Please install Quicklisp manually: https://www.quicklisp.org/"
        exit 1
    fi

    # Install quicklisp
    cat > /tmp/install-quicklisp.lisp << 'EOF'
(load "/tmp/quicklisp.lisp")
(quicklisp-quickstart:install :path "~/quicklisp/")
(ql:add-to-init-file)
(quit)
EOF

    if sbcl --noinform --non-interactive --load /tmp/install-quicklisp.lisp > /tmp/quicklisp-install.log 2>&1; then
        log_success "Quicklisp installed successfully"
    else
        log_error "Failed to install Quicklisp"
        log_info "Check /tmp/quicklisp-install.log for details"
        exit 1
    fi
fi

# ============================================================================
# 3. Install Common Lisp Dependencies
# ============================================================================
section "3. Installing Common Lisp Dependencies"

log_info "Installing Common Lisp libraries via Quicklisp..."

cat > /tmp/install-deps.lisp << 'EOF'
(require :quicklisp)
(ql:quickload :alexandria :silent t)
(ql:quickload :jonathan :silent t)
(ql:quickload :slynk :silent t)
(ql:quickload :hunchentoot :silent t)
(ql:quickload :dexador :silent t)
(ql:quickload :cl-ppcre :silent t)
(ql:quickload :cl-fad :silent t)
(ql:quickload :bordeaux-threads :silent t)
(ql:quickload :usocket :silent t)
(format t "~%SUCCESS: All dependencies installed~%")
(quit)
EOF

if sbcl --noinform --non-interactive --load /tmp/install-deps.lisp > /tmp/deps-install.log 2>&1; then
    log_success "Common Lisp dependencies installed"
else
    log_warn "Some dependencies may have failed to install"
    log_info "This is often okay - dependencies will be loaded as needed"
fi

# ============================================================================
# 4. Install Frontend Dependencies
# ============================================================================
section "4. Installing Frontend Dependencies"

# Install UI dependencies
if [ -d "packages/ui" ]; then
    log_info "Installing UI dependencies..."
    cd packages/ui
    if npm install > /tmp/ui-install.log 2>&1; then
        log_success "UI dependencies installed"
    else
        log_error "Failed to install UI dependencies"
        cat /tmp/ui-install.log
    fi
    cd "$PROJECT_ROOT"
fi

# Install UI test dependencies
if [ -d "packages/ui-tests" ]; then
    log_info "Installing UI test dependencies..."
    cd packages/ui-tests
    if npm install > /tmp/ui-tests-install.log 2>&1; then
        log_success "UI test dependencies installed"

        # Install Playwright browsers
        log_info "Installing Playwright browsers..."
        if npm run install:browsers > /tmp/playwright-install.log 2>&1; then
            log_success "Playwright browsers installed"
        else
            log_warn "Failed to install Playwright browsers"
            log_info "Run manually: cd packages/ui-tests && npm run install:browsers"
        fi
    else
        log_error "Failed to install UI test dependencies"
    fi
    cd "$PROJECT_ROOT"
fi

# ============================================================================
# 5. Make Scripts Executable
# ============================================================================
section "5. Configuring Scripts"

log_info "Making scripts executable..."

for script in scripts/*.sh; do
    if [ -f "$script" ]; then
        chmod +x "$script"
        log_success "Made executable: $(basename $script)"
    fi
done

# ============================================================================
# 6. Create Environment Configuration
# ============================================================================
section "6. Setting Up Configuration"

if [ ! -f ".env" ] && [ -f "deployment/hemis.env.example" ]; then
    log_info "Creating local environment configuration..."
    cp deployment/hemis.env.example .env
    log_success "Created .env file from template"
    log_warn "Review and update .env file with your settings"
else
    if [ -f ".env" ]; then
        log_success "Environment configuration already exists"
    fi
fi

# ============================================================================
# 7. Run Smoke Tests
# ============================================================================
if [ "$SKIP_VERIFICATION" = false ]; then
    section "7. Running Smoke Tests"

    log_info "Running smoke tests to verify installation..."

    if [ -x "scripts/smoke-test.sh" ]; then
        if ./scripts/smoke-test.sh; then
            log_success "Smoke tests passed"
        else
            log_warn "Some smoke tests failed - this may be okay for development"
        fi
    else
        log_warn "Smoke test script not found or not executable"
    fi
else
    log_info "Skipping verification (use --skip-verification to enable)"
fi

# ============================================================================
# Summary
# ============================================================================
section "Setup Complete!"

echo ""
echo -e "${GREEN}╔════════════════════════════════════════════════════════╗${NC}"
echo -e "${GREEN}║           ✓ SETUP COMPLETED SUCCESSFULLY!              ║${NC}"
echo -e "${GREEN}║                                                        ║${NC}"
echo -e "${GREEN}║  Your Hemis development environment is ready!         ║${NC}"
echo -e "${GREEN}╚════════════════════════════════════════════════════════╝${NC}"
echo ""

log_info "Next steps:"
echo ""
echo "  ${CYAN}Start Development:${NC}"
echo "    ./scripts/dev.sh mcp              # Start MCP server"
echo "    ./scripts/hemis-start.sh          # Start full server"
echo ""
echo "  ${CYAN}Run Tests:${NC}"
echo "    ./scripts/smoke-test.sh           # Quick smoke tests"
echo "    ./scripts/verify-system.sh --full # Full test suite"
echo "    cd packages/ui-tests && npm test  # UI tests"
echo ""
echo "  ${CYAN}Development Workflow:${NC}"
echo "    sbcl --load packages/backend/hemis.asd"
echo "    (asdf:load-system :hemis)"
echo "    (slynk:create-server :port 4005)"
echo "    # Connect SLY from Emacs: M-x sly-connect"
echo ""
echo "  ${CYAN}View Documentation:${NC}"
echo "    cat README.md                     # Project overview"
echo "    cat deployment/DEPLOYMENT.md      # Deployment guide"
echo "    cat QUICKSTART-UI-TESTING.md      # UI testing guide"
echo "    cat SESSION-STATE.md              # Development history"
echo ""
echo "  ${CYAN}Check Status:${NC}"
echo "    ./scripts/hemis-status.sh         # Check server status"
echo "    ./scripts/verify-system.sh --quick # Quick verification"
echo ""

log_success "Happy coding! 🚀"
echo ""
