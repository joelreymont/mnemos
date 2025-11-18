#!/usr/bin/env bash
#
# dev-tools.sh - Development tools for code quality and linting
#
# Usage:
#   ./scripts/dev-tools.sh [command]
#
# Commands:
#   lint       - Run all linters
#   format     - Format code
#   check      - Type checking and static analysis
#   test       - Run test suite
#   coverage   - Generate test coverage report
#   docs       - Generate documentation
#   all        - Run all checks
#   watch      - Watch mode (run checks on file changes)

set -e

# Colors
RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
BLUE='\033[0;34m'
NC='\033[0m' # No Color

PROJECT_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$PROJECT_ROOT"

# Helper functions
info() {
    echo -e "${BLUE}ℹ${NC} $1"
}

success() {
    echo -e "${GREEN}✓${NC} $1"
}

error() {
    echo -e "${RED}✗${NC} $1"
}

warning() {
    echo -e "${YELLOW}⚠${NC} $1"
}

# Lint Common Lisp code
lint_lisp() {
    info "Linting Common Lisp code..."

    # Check for SBCL
    if ! command -v sbcl >/dev/null 2>&1; then
        error "SBCL not found"
        return 1
    fi

    # Compile all files and check for warnings
    local errors=0
    find packages/backend-v2/src -name "*.lisp" -type f | while read -r file; do
        info "Checking $file..."
        if ! sbcl --noinform --non-interactive \
             --eval "(require :asdf)" \
             --eval "(handler-case (compile-file \"$file\") (error (e) (format t \"~A\" e) (sb-ext:exit :code 1)))" \
             2>&1 | grep -v "^;"; then
            error "Compilation errors in $file"
            errors=$((errors + 1))
        fi
    done

    if [ $errors -eq 0 ]; then
        success "Lisp code lint passed"
        return 0
    else
        error "Lisp code lint failed with $errors errors"
        return 1
    fi
}

# Lint JavaScript/TypeScript
lint_js() {
    info "Linting JavaScript/TypeScript..."

    cd packages/ui-v2

    if [ ! -d "node_modules" ]; then
        warning "Node modules not found, installing..."
        npm install
    fi

    if npm run lint; then
        success "JavaScript lint passed"
        cd "$PROJECT_ROOT"
        return 0
    else
        error "JavaScript lint failed"
        cd "$PROJECT_ROOT"
        return 1
    fi
}

# Format code
format_code() {
    info "Formatting code..."

    # Format JavaScript/TypeScript
    cd packages/ui-v2
    if command -v prettier >/dev/null 2>&1; then
        info "Running Prettier..."
        npm run format || true
    else
        warning "Prettier not found, skipping JS formatting"
    fi
    cd "$PROJECT_ROOT"

    # Format Lisp (if cl-format is available)
    if command -v cl-format >/dev/null 2>&1; then
        info "Formatting Lisp code..."
        find packages/backend-v2/src -name "*.lisp" -type f -exec cl-format {} \;
        success "Lisp code formatted"
    else
        warning "cl-format not found, skipping Lisp formatting"
    fi

    success "Code formatting complete"
}

# Type checking
type_check() {
    info "Running type checks..."

    # TypeScript type checking
    cd packages/ui-v2
    if npm run type-check 2>/dev/null; then
        success "TypeScript type check passed"
    else
        error "TypeScript type check failed"
        cd "$PROJECT_ROOT"
        return 1
    fi
    cd "$PROJECT_ROOT"

    return 0
}

# Run tests
run_tests() {
    info "Running test suite..."

    # Backend tests
    info "Running backend tests..."
    if sbcl --non-interactive \
         --eval "(require :asdf)" \
         --eval "(asdf:test-system :hemis-v2)" \
         --eval "(sb-ext:exit)"; then
        success "Backend tests passed"
    else
        error "Backend tests failed"
        return 1
    fi

    # Frontend tests (if configured)
    if [ -f "packages/ui-v2/package.json" ] && grep -q "\"test\"" packages/ui-v2/package.json; then
        info "Running frontend tests..."
        cd packages/ui-v2
        if npm test; then
            success "Frontend tests passed"
            cd "$PROJECT_ROOT"
        else
            error "Frontend tests failed"
            cd "$PROJECT_ROOT"
            return 1
        fi
    fi

    return 0
}

# Generate test coverage
test_coverage() {
    info "Generating test coverage..."

    # SBCL with coverage
    sbcl --non-interactive \
         --eval "(require :asdf)" \
         --eval "(require :sb-cover)" \
         --eval "(declaim (optimize sb-cover:store-coverage-data))" \
         --eval "(asdf:test-system :hemis-v2)" \
         --eval "(sb-cover:report \"coverage/\")" \
         --eval "(sb-ext:exit)" || true

    if [ -d "coverage" ]; then
        success "Coverage report generated in coverage/"
        info "View coverage: open coverage/cover-index.html"
    else
        warning "Coverage generation may have failed"
    fi
}

# Generate documentation
generate_docs() {
    info "Generating documentation..."

    # Generate API docs
    sbcl --non-interactive \
         --eval "(require :asdf)" \
         --eval "(asdf:load-system :hemis-v2)" \
         --eval "(hemis-v2.dev.api-docs:generate-api-docs)" \
         --eval "(sb-ext:exit)" || warning "API docs generation failed"

    # Generate TypeDoc for frontend
    cd packages/ui-v2
    if command -v typedoc >/dev/null 2>&1; then
        typedoc --out ../../docs/ui || warning "TypeDoc generation failed"
    fi
    cd "$PROJECT_ROOT"

    success "Documentation generated"
}

# Watch mode
watch_mode() {
    info "Starting watch mode..."
    info "Press Ctrl+C to stop"

    # Use inotifywait if available (Linux)
    if command -v inotifywait >/dev/null 2>&1; then
        while true; do
            inotifywait -r -e modify,create packages/backend-v2/src packages/ui-v2/src 2>/dev/null
            echo ""
            info "Files changed, running checks..."
            lint_lisp
            lint_js
            echo ""
        done
    # Use fswatch if available (macOS)
    elif command -v fswatch >/dev/null 2>&1; then
        fswatch -o packages/backend-v2/src packages/ui-v2/src | while read -r num; do
            echo ""
            info "Files changed, running checks..."
            lint_lisp
            lint_js
            echo ""
        done
    else
        error "Watch mode requires inotifywait (Linux) or fswatch (macOS)"
        info "Install with:"
        info "  Ubuntu: sudo apt-get install inotify-tools"
        info "  macOS: brew install fswatch"
        return 1
    fi
}

# Run all checks
run_all() {
    info "Running all development checks..."
    echo ""

    local failed=0

    lint_lisp || failed=$((failed + 1))
    echo ""

    lint_js || failed=$((failed + 1))
    echo ""

    type_check || failed=$((failed + 1))
    echo ""

    run_tests || failed=$((failed + 1))
    echo ""

    if [ $failed -eq 0 ]; then
        success "All checks passed! ✨"
        return 0
    else
        error "$failed check(s) failed"
        return 1
    fi
}

# Display help
show_help() {
    cat <<EOF
Development Tools for Hemis

Usage: $0 [command]

Commands:
  lint        Run all linters (Lisp + JavaScript)
  format      Format code with Prettier and cl-format
  check       Run type checking and static analysis
  test        Run test suite (backend + frontend)
  coverage    Generate test coverage report
  docs        Generate API documentation
  all         Run all checks (lint + check + test)
  watch       Watch mode - run checks on file changes
  help        Show this help message

Examples:
  $0 lint          # Run linters
  $0 test          # Run tests
  $0 all           # Run everything
  $0 watch         # Watch for changes

Development Workflow:
  1. Start watch mode: $0 watch
  2. Make changes to code
  3. Checks run automatically on save
  4. Fix any issues reported
  5. Commit when all checks pass

Pre-commit Hook:
  Run '$0 all' before committing to ensure code quality
EOF
}

# Main command dispatcher
case "${1:-help}" in
    lint)
        lint_lisp && lint_js
        ;;
    lint-lisp)
        lint_lisp
        ;;
    lint-js)
        lint_js
        ;;
    format)
        format_code
        ;;
    check)
        type_check
        ;;
    test)
        run_tests
        ;;
    coverage)
        test_coverage
        ;;
    docs)
        generate_docs
        ;;
    watch)
        watch_mode
        ;;
    all)
        run_all
        ;;
    help|--help|-h)
        show_help
        ;;
    *)
        error "Unknown command: $1"
        echo ""
        show_help
        exit 1
        ;;
esac
