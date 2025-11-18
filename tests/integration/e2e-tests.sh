#!/usr/bin/env bash
#
# End-to-end tests for Hemis
#
# Tests the complete workflow:
# 1. Start backend server
# 2. Run API integration tests
# 3. Test frontend build
# 4. Test distribution packages
# 5. Cleanup

set -e

# Colors
RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
BLUE='\033[0;34m'
NC='\033[0m'

PROJECT_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
cd "$PROJECT_ROOT"

echo -e "${BLUE}═══════════════════════════════════════${NC}"
echo -e "${BLUE}  Hemis End-to-End Test Suite${NC}"
echo -e "${BLUE}═══════════════════════════════════════${NC}"
echo ""

# Track failures
FAILED_TESTS=()

# Test 1: Backend API Tests
echo -e "${BLUE}[1/5] Running API Integration Tests...${NC}"
if sbcl --noinform --non-interactive \
     --eval "(require :asdf)" \
     --eval "(asdf:load-system :hemis-v2/integration-tests)" \
     --eval "(hemis-v2/integration-tests:run-all-integration-tests)" \
     --eval "(sb-ext:exit)"; then
    echo -e "${GREEN}✓ API integration tests passed${NC}"
else
    echo -e "${RED}✗ API integration tests failed${NC}"
    FAILED_TESTS+=("API Integration")
fi
echo ""

# Test 2: Backend Compilation
echo -e "${BLUE}[2/5] Testing Backend Compilation...${NC}"
if sbcl --noinform --non-interactive \
     --eval "(require :asdf)" \
     --eval "(asdf:load-system :hemis-v2)" \
     --eval "(sb-ext:exit)"; then
    echo -e "${GREEN}✓ Backend compiles successfully${NC}"
else
    echo -e "${RED}✗ Backend compilation failed${NC}"
    FAILED_TESTS+=("Backend Compilation")
fi
echo ""

# Test 3: Frontend Build
echo -e "${BLUE}[3/5] Testing Frontend Build...${NC}"
cd packages/ui-v2
if npm run build > /dev/null 2>&1; then
    echo -e "${GREEN}✓ Frontend builds successfully${NC}"

    # Verify dist directory exists and has files
    if [ -d "dist" ] && [ "$(ls -A dist)" ]; then
        echo -e "${GREEN}✓ Frontend dist directory created${NC}"
    else
        echo -e "${RED}✗ Frontend dist directory missing or empty${NC}"
        FAILED_TESTS+=("Frontend Dist")
    fi
else
    echo -e "${RED}✗ Frontend build failed${NC}"
    FAILED_TESTS+=("Frontend Build")
fi
cd "$PROJECT_ROOT"
echo ""

# Test 4: Configuration Loading
echo -e "${BLUE}[4/5] Testing Configuration System...${NC}"
if sbcl --noinform --non-interactive \
     --eval "(require :asdf)" \
     --eval "(asdf:load-system :hemis-v2)" \
     --eval "(hemis-v2.config:load-configuration)" \
     --eval "(assert (hemis-v2.config:get-config :server :port))" \
     --eval "(sb-ext:exit)"; then
    echo -e "${GREEN}✓ Configuration loads correctly${NC}"
else
    echo -e "${RED}✗ Configuration loading failed${NC}"
    FAILED_TESTS+=("Configuration")
fi
echo ""

# Test 5: Cache System
echo -e "${BLUE}[5/5] Testing Cache System...${NC}"
if sbcl --noinform --non-interactive \
     --eval "(require :asdf)" \
     --eval "(asdf:load-system :hemis-v2)" \
     --eval "(hemis-v2.cache:initialize-caches)" \
     --eval "(hemis-v2.cache:cache-put hemis-v2.cache:*ast-cache* \"test-key\" \"test-value\")" \
     --eval "(assert (string= (hemis-v2.cache:cache-get hemis-v2.cache:*ast-cache* \"test-key\") \"test-value\"))" \
     --eval "(sb-ext:exit)"; then
    echo -e "${GREEN}✓ Cache system works correctly${NC}"
else
    echo -e "${RED}✗ Cache system failed${NC}"
    FAILED_TESTS+=("Cache System")
fi
echo ""

# Summary
echo -e "${BLUE}═══════════════════════════════════════${NC}"
echo -e "${BLUE}  Test Summary${NC}"
echo -e "${BLUE}═══════════════════════════════════════${NC}"

TOTAL_TESTS=5
FAILED_COUNT=${#FAILED_TESTS[@]}
PASSED_COUNT=$((TOTAL_TESTS - FAILED_COUNT))

echo ""
echo "Total Tests: $TOTAL_TESTS"
echo -e "${GREEN}Passed: $PASSED_COUNT${NC}"

if [ $FAILED_COUNT -gt 0 ]; then
    echo -e "${RED}Failed: $FAILED_COUNT${NC}"
    echo ""
    echo "Failed tests:"
    for test in "${FAILED_TESTS[@]}"; do
        echo -e "  ${RED}✗${NC} $test"
    done
    echo ""
    exit 1
else
    echo -e "${GREEN}Failed: 0${NC}"
    echo ""
    echo -e "${GREEN}✓ All end-to-end tests passed!${NC}"
    exit 0
fi
