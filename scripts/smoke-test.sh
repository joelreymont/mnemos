#!/bin/bash
#
# Hemis Smoke Test Script
#
# Quick smoke tests to verify basic functionality works.
# This is faster than running the full test suite and is
# ideal for quick validation during development or in CI/CD.
#
# Usage:
#   ./scripts/smoke-test.sh

set -e

# Colors
RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
BLUE='\033[0;34m'
NC='\033[0m'

TESTS_PASSED=0
TESTS_FAILED=0

log_info() {
    echo -e "${BLUE}[INFO]${NC} $1"
}

log_success() {
    echo -e "${GREEN}[✓]${NC} $1"
    ((TESTS_PASSED++))
}

log_error() {
    echo -e "${RED}[✗]${NC} $1"
    ((TESTS_FAILED++))
}

test_case() {
    echo -e "${YELLOW}▶${NC} $1"
}

# Get project root
SCRIPT_DIR="$( cd "$( dirname "${BASH_SOURCE[0]}" )" && pwd )"
PROJECT_ROOT="$(dirname "$SCRIPT_DIR")"
cd "$PROJECT_ROOT"

echo ""
echo -e "${GREEN}╔════════════════════════════════════════════╗${NC}"
echo -e "${GREEN}║       Hemis Smoke Test Suite              ║${NC}"
echo -e "${GREEN}╚════════════════════════════════════════════╝${NC}"
echo ""

# ============================================================================
# Test 1: Backend Package Loading
# ============================================================================
test_case "Test 1: Loading backend packages"

cat > /tmp/hemis-smoke-test.lisp << 'EOF'
(require :asdf)
(push (truename "packages/backend/") asdf:*central-registry*)
(push (truename "packages/mcp/") asdf:*central-registry*)
(push (truename "packages/llm-runner/") asdf:*central-registry*)
(push (truename "packages/router/") asdf:*central-registry*)

;; Load systems
(handler-case
    (progn
      (asdf:load-system :hemis :verbose nil)
      (asdf:load-system :mcp :verbose nil)
      (asdf:load-system :llm-runner :verbose nil)
      (asdf:load-system :router :verbose nil)
      (format t "~%SUCCESS: All systems loaded~%")
      (sb-ext:exit :code 0))
  (error (e)
    (format t "~%ERROR: Failed to load systems: ~A~%" e)
    (sb-ext:exit :code 1)))
EOF

if sbcl --noinform --non-interactive --load /tmp/hemis-smoke-test.lisp > /tmp/smoke-output.log 2>&1; then
    log_success "All backend packages loaded successfully"
else
    log_error "Failed to load backend packages"
    cat /tmp/smoke-output.log
fi

# ============================================================================
# Test 2: Core Utilities
# ============================================================================
test_case "Test 2: Testing core utilities"

cat > /tmp/hemis-core-test.lisp << 'EOF'
(require :asdf)
(push (truename "packages/backend/") asdf:*central-registry*)

(handler-case
    (progn
      (asdf:load-system :hemis :verbose nil)

      ;; Test generate-id
      (let ((id (hemis.core:generate-id)))
        (assert (stringp id) () "generate-id should return a string")
        (assert (> (length id) 0) () "generate-id should not be empty"))

      ;; Test string utilities
      (assert (hemis.core:starts-with-p "hello" "hel") () "starts-with-p failed")
      (assert (hemis.core:ends-with-p "hello" "llo") () "ends-with-p failed")

      (format t "~%SUCCESS: Core utilities work~%")
      (sb-ext:exit :code 0))
  (error (e)
    (format t "~%ERROR: Core utilities test failed: ~A~%" e)
    (sb-ext:exit :code 1)))
EOF

if sbcl --noinform --non-interactive --load /tmp/hemis-core-test.lisp > /tmp/smoke-output.log 2>&1; then
    log_success "Core utilities working correctly"
else
    log_error "Core utilities test failed"
fi

# ============================================================================
# Test 3: Configuration Loading
# ============================================================================
test_case "Test 3: Testing configuration system"

cat > /tmp/hemis-config-test.lisp << 'EOF'
(require :asdf)
(push (truename "packages/backend/") asdf:*central-registry*)

(handler-case
    (progn
      (asdf:load-system :hemis :verbose nil)

      ;; Test default config creation
      (let ((config (hemis.config:make-default-config)))
        (assert config () "make-default-config should return a config")
        (assert (hemis.config:config-p config) () "Should be a config object"))

      (format t "~%SUCCESS: Configuration system works~%")
      (sb-ext:exit :code 0))
  (error (e)
    (format t "~%ERROR: Configuration test failed: ~A~%" e)
    (sb-ext:exit :code 1)))
EOF

if sbcl --noinform --non-interactive --load /tmp/hemis-config-test.lisp > /tmp/smoke-output.log 2>&1; then
    log_success "Configuration system working"
else
    log_error "Configuration test failed"
fi

# ============================================================================
# Test 4: Symbol Graph
# ============================================================================
test_case "Test 4: Testing symbol graph"

cat > /tmp/hemis-index-test.lisp << 'EOF'
(require :asdf)
(push (truename "packages/backend/") asdf:*central-registry*)

(handler-case
    (progn
      (asdf:load-system :hemis :verbose nil)

      ;; Test symbol graph creation
      (let ((graph (hemis.index:make-symbol-graph)))
        (assert graph () "make-symbol-graph should return a graph")

        ;; Test adding a symbol
        (hemis.index:add-symbol graph
          (hemis.core:make-symbol-info
            :name "test-function"
            :kind :function
            :location (hemis.core:make-location
                        :file "/tmp/test.lisp"
                        :range (hemis.core:make-source-range
                                 :start (hemis.core:make-source-position :line 1 :column 0)
                                 :end (hemis.core:make-source-position :line 5 :column 0)))))

        ;; Test finding symbol
        (let ((results (hemis.index:lookup-symbol graph "test-function")))
          (assert (= (length results) 1) () "Should find one symbol")))

      (format t "~%SUCCESS: Symbol graph works~%")
      (sb-ext:exit :code 0))
  (error (e)
    (format t "~%ERROR: Symbol graph test failed: ~A~%" e)
    (sb-ext:exit :code 1)))
EOF

if sbcl --noinform --non-interactive --load /tmp/hemis-index-test.lisp > /tmp/smoke-output.log 2>&1; then
    log_success "Symbol graph working"
else
    log_error "Symbol graph test failed"
fi

# ============================================================================
# Test 5: Tool Registry
# ============================================================================
test_case "Test 5: Testing tool registry"

cat > /tmp/hemis-tools-test.lisp << 'EOF'
(require :asdf)
(push (truename "packages/backend/") asdf:*central-registry*)

(handler-case
    (progn
      (asdf:load-system :hemis :verbose nil)

      ;; Test tool registry
      (let ((registry (hemis.tools:make-tool-registry)))
        (assert registry () "make-tool-registry should return a registry")

        ;; Register tools
        (hemis.tools:register-standard-tools registry)

        ;; Check tools are registered
        (let ((tools (hemis.tools:list-tools registry)))
          (assert (> (length tools) 0) () "Should have registered tools")))

      (format t "~%SUCCESS: Tool registry works~%")
      (sb-ext:exit :code 0))
  (error (e)
    (format t "~%ERROR: Tool registry test failed: ~A~%" e)
    (sb-ext:exit :code 1)))
EOF

if sbcl --noinform --non-interactive --load /tmp/hemis-tools-test.lisp > /tmp/smoke-output.log 2>&1; then
    log_success "Tool registry working"
else
    log_error "Tool registry test failed"
fi

# ============================================================================
# Test 6: Parser Module
# ============================================================================
test_case "Test 6: Testing parser module"

cat > /tmp/hemis-parser-test.lisp << 'EOF'
(require :asdf)
(push (truename "packages/backend/") asdf:*central-registry*)

(handler-case
    (progn
      (asdf:load-system :hemis :verbose nil)

      ;; Test language detection
      (assert (eq (hemis.parser:detect-language "/tmp/test.lisp") :lisp)
              () "Should detect Lisp")
      (assert (eq (hemis.parser:detect-language "/tmp/test.py") :python)
              () "Should detect Python")

      ;; Test parser registry
      (let ((registry (hemis.parser:make-parser-registry)))
        (assert registry () "make-parser-registry should return a registry"))

      (format t "~%SUCCESS: Parser module works~%")
      (sb-ext:exit :code 0))
  (error (e)
    (format t "~%ERROR: Parser test failed: ~A~%" e)
    (sb-ext:exit :code 1)))
EOF

if sbcl --noinform --non-interactive --load /tmp/hemis-parser-test.lisp > /tmp/smoke-output.log 2>&1; then
    log_success "Parser module working"
else
    log_error "Parser test failed"
fi

# ============================================================================
# Test 7: LLM Runner Module
# ============================================================================
test_case "Test 7: Testing LLM runner module"

cat > /tmp/hemis-llm-test.lisp << 'EOF'
(require :asdf)
(push (truename "packages/llm-runner/") asdf:*central-registry*)

(handler-case
    (progn
      (asdf:load-system :llm-runner :verbose nil)

      ;; Test conversation creation
      (let ((conv (hemis.llm:make-conversation)))
        (assert conv () "make-conversation should return a conversation")

        ;; Add messages
        (hemis.llm:add-message conv "user" "test message")
        (let ((messages (hemis.llm:get-messages conv)))
          (assert (= (length messages) 1) () "Should have one message")))

      (format t "~%SUCCESS: LLM runner works~%")
      (sb-ext:exit :code 0))
  (error (e)
    (format t "~%ERROR: LLM runner test failed: ~A~%" e)
    (sb-ext:exit :code 1)))
EOF

if sbcl --noinform --non-interactive --load /tmp/hemis-llm-test.lisp > /tmp/smoke-output.log 2>&1; then
    log_success "LLM runner module working"
else
    log_error "LLM runner test failed"
fi

# ============================================================================
# Test 8: Router Module
# ============================================================================
test_case "Test 8: Testing router module"

cat > /tmp/hemis-router-test.lisp << 'EOF'
(require :asdf)
(push (truename "packages/router/") asdf:*central-registry*)
(push (truename "packages/backend/") asdf:*central-registry*)

(handler-case
    (progn
      (asdf:load-system :router :verbose nil)

      ;; Test command parsing
      (let ((result (hemis.router:parse-command "search for parse-config")))
        (assert result () "parse-command should return a result"))

      ;; Test workflow creation
      (let ((workflow (hemis.router:make-workflow :name "test-workflow")))
        (assert workflow () "make-workflow should return a workflow"))

      (format t "~%SUCCESS: Router module works~%")
      (sb-ext:exit :code 0))
  (error (e)
    (format t "~%ERROR: Router test failed: ~A~%" e)
    (sb-ext:exit :code 1)))
EOF

if sbcl --noinform --non-interactive --load /tmp/hemis-router-test.lisp > /tmp/smoke-output.log 2>&1; then
    log_success "Router module working"
else
    log_error "Router test failed"
fi

# ============================================================================
# Test 9: MCP Server Module
# ============================================================================
test_case "Test 9: Testing MCP server module"

cat > /tmp/hemis-mcp-test.lisp << 'EOF'
(require :asdf)
(push (truename "packages/mcp/") asdf:*central-registry*)

(handler-case
    (progn
      (asdf:load-system :mcp :verbose nil)

      ;; Test tool listing
      (let ((tools (mcp:list-tools)))
        (assert (> (length tools) 0) () "Should have MCP tools registered"))

      (format t "~%SUCCESS: MCP server works~%")
      (sb-ext:exit :code 0))
  (error (e)
    (format t "~%ERROR: MCP server test failed: ~A~%" e)
    (sb-ext:exit :code 1)))
EOF

if sbcl --noinform --non-interactive --load /tmp/hemis-mcp-test.lisp > /tmp/smoke-output.log 2>&1; then
    log_success "MCP server module working"
else
    log_error "MCP server test failed"
fi

# ============================================================================
# Test 10: Demo UI File Exists
# ============================================================================
test_case "Test 10: Checking demo UI"

if [ -f "packages/ui/public/demo.html" ]; then
    # Check file size
    SIZE=$(wc -c < packages/ui/public/demo.html)
    if [ $SIZE -gt 1000 ]; then
        log_success "Demo UI file exists and has content ($SIZE bytes)"
    else
        log_error "Demo UI file is too small"
    fi
else
    log_error "Demo UI file not found"
fi

# ============================================================================
# Summary
# ============================================================================
echo ""
echo -e "${BLUE}━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━${NC}"
echo -e "${BLUE}Smoke Test Results${NC}"
echo -e "${BLUE}━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━${NC}"
echo ""
echo -e "  ${GREEN}✓ Passed:${NC} $TESTS_PASSED"
echo -e "  ${RED}✗ Failed:${NC} $TESTS_FAILED"
echo -e "  ${BLUE}━ Total:${NC}  $((TESTS_PASSED + TESTS_FAILED))"
echo ""

if [ $TESTS_FAILED -eq 0 ]; then
    echo -e "${GREEN}╔═══════════════════════════════════════════╗${NC}"
    echo -e "${GREEN}║     ✓ ALL SMOKE TESTS PASSED!            ║${NC}"
    echo -e "${GREEN}╚═══════════════════════════════════════════╝${NC}"
    echo ""
    log_info "Basic functionality verified!"
    log_info "Run full test suite: ./scripts/verify-system.sh --full"
    echo ""
    exit 0
else
    echo -e "${RED}╔═══════════════════════════════════════════╗${NC}"
    echo -e "${RED}║      ✗ SMOKE TESTS FAILED                ║${NC}"
    echo -e "${RED}╚═══════════════════════════════════════════╝${NC}"
    echo ""
    log_error "$TESTS_FAILED test(s) failed"
    log_info "Check logs in /tmp/smoke-output.log"
    echo ""
    exit 1
fi
