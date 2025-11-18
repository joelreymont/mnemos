#!/bin/bash
# Hemis v2 Backend Structure Validation
# This script validates the backend code structure without requiring SBCL

set -e

echo "==================================="
echo "Hemis v2 Backend Structure Validation"
echo "==================================="
echo ""

cd "$(dirname "$0")"

# Colors for output
RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
NC='\033[0m' # No Color

errors=0
warnings=0

check_file() {
    if [ -f "$1" ]; then
        echo -e "${GREEN}✓${NC} $1"
        return 0
    else
        echo -e "${RED}✗${NC} $1 (missing)"
        ((errors++))
        return 1
    fi
}

check_syntax() {
    local file="$1"
    if [ ! -f "$file" ]; then
        return 1
    fi

    # Check for balanced parentheses
    local open=$(grep -o '(' "$file" | wc -l)
    local close=$(grep -o ')' "$file" | wc -l)

    if [ "$open" -ne "$close" ]; then
        echo -e "${YELLOW}⚠${NC} $file: Unbalanced parentheses (${open} open, ${close} close)"
        ((warnings++))
        return 1
    fi

    # Check for proper defun/defclass definitions
    if grep -q 'defun\|defclass\|defpackage' "$file"; then
        echo -e "${GREEN}  ↳${NC} Contains Lisp definitions"
    fi

    return 0
}

echo "1. Checking ASDF system definition..."
check_file "hemis-v2.asd"
if [ -f "hemis-v2.asd" ]; then
    grep -q ":depends-on" "hemis-v2.asd" && echo -e "${GREEN}  ↳${NC} Dependencies defined"
    grep -q "hunchentoot" "hemis-v2.asd" && echo -e "${GREEN}  ↳${NC} Hunchentoot dependency found"
    grep -q "cl-sqlite" "hemis-v2.asd" && echo -e "${GREEN}  ↳${NC} SQLite dependency found"
fi
echo ""

echo "2. Checking package structure..."
check_file "src/notes/package.lisp"
check_file "src/ast/package.lisp"
check_file "src/tags/package.lisp"
check_file "src/api/package.lisp"
echo ""

echo "3. Checking notes module..."
check_file "src/notes/database.lisp" && check_syntax "src/notes/database.lisp"
check_file "src/notes/storage.lisp" && check_syntax "src/notes/storage.lisp"
check_file "src/notes/linking.lisp" && check_syntax "src/notes/linking.lisp"
check_file "src/notes/search.lisp" && check_syntax "src/notes/search.lisp"
echo ""

echo "4. Checking AST module..."
check_file "src/ast/parser.lisp" && check_syntax "src/ast/parser.lisp"
check_file "src/ast/tracking.lisp" && check_syntax "src/ast/tracking.lisp"
check_file "src/ast/attachment.lisp" && check_syntax "src/ast/attachment.lisp"
echo ""

echo "5. Checking tags module..."
check_file "src/tags/hierarchy.lisp" && check_syntax "src/tags/hierarchy.lisp"
check_file "src/tags/queries.lisp" && check_syntax "src/tags/queries.lisp"
echo ""

echo "6. Checking API module..."
check_file "src/api/notes-api.lisp" && check_syntax "src/api/notes-api.lisp"
check_file "src/api/ast-api.lisp" && check_syntax "src/api/ast-api.lisp"
check_file "src/api/tags-api.lisp" && check_syntax "src/api/tags-api.lisp"
check_file "src/api/search-api.lisp" && check_syntax "src/api/search-api.lisp"
check_file "src/api/server.lisp" && check_syntax "src/api/server.lisp"
check_file "src/api/http-server.lisp" && check_syntax "src/api/http-server.lisp"
echo ""

echo "7. Checking HTTP server..."
check_file "start-server.lisp"
if [ -f "start-server.lisp" ]; then
    [ -x "start-server.lisp" ] && echo -e "${GREEN}  ↳${NC} Executable" || echo -e "${YELLOW}  ↳${NC} Not executable (run: chmod +x start-server.lisp)"
    grep -q "HEMIS_PORT" "start-server.lisp" && echo -e "${GREEN}  ↳${NC} Port configuration found"
    grep -q "HEMIS_DB" "start-server.lisp" && echo -e "${GREEN}  ↳${NC} Database configuration found"
    grep -q "start-http-server" "start-server.lisp" && echo -e "${GREEN}  ↳${NC} Server startup found"
fi
echo ""

echo "8. Checking test suite..."
check_file "tests/package.lisp"
check_file "tests/test-database.lisp"
check_file "tests/test-notes.lisp"
check_file "tests/test-linking.lisp"
check_file "tests/test-tags.lisp"
check_file "tests/test-search.lisp"
check_file "tests/test-ast.lisp"
echo ""

echo "9. Checking demo scripts..."
check_file "demo-api.lisp"
echo ""

echo "10. Analyzing code statistics..."
if command -v cloc &> /dev/null; then
    cloc --quiet src/ tests/ 2>/dev/null | grep -A 3 "SUM:"
else
    echo -e "${YELLOW}⚠${NC} cloc not installed (install for detailed statistics)"
    echo "Approximate counts:"
    echo "  Source files: $(find src -name '*.lisp' | wc -l)"
    echo "  Test files: $(find tests -name '*.lisp' 2>/dev/null | wc -l)"
    echo "  Total lines: $(cat src/**/*.lisp tests/**/*.lisp 2>/dev/null | wc -l)"
fi
echo ""

echo "11. Checking for common issues..."
# Check for TODO/FIXME comments
todo_count=$(grep -r "TODO\|FIXME" src/ 2>/dev/null | wc -l)
if [ "$todo_count" -gt 0 ]; then
    echo -e "${YELLOW}⚠${NC} Found $todo_count TODO/FIXME comments"
fi

# Check for proper error handling
error_handling=$(grep -r "handler-case\|handler-bind" src/ 2>/dev/null | wc -l)
echo -e "${GREEN}✓${NC} Found $error_handling error handling blocks"

# Check for documentation strings
docstrings=$(grep -r '(:documentation' src/ 2>/dev/null | wc -l)
echo -e "${GREEN}✓${NC} Found $docstrings documentation strings"
echo ""

echo "==================================="
if [ "$errors" -eq 0 ] && [ "$warnings" -eq 0 ]; then
    echo -e "${GREEN}All checks passed! ✓${NC}"
elif [ "$errors" -eq 0 ]; then
    echo -e "${YELLOW}Validation complete with $warnings warnings${NC}"
else
    echo -e "${RED}Validation failed with $errors errors and $warnings warnings${NC}"
fi
echo "==================================="
echo ""

if [ "$errors" -eq 0 ]; then
    echo "Structure is valid. Ready for testing with SBCL."
    echo "Run: ./test-backend.sh (requires SBCL)"
    exit 0
else
    echo "Please fix the errors above before proceeding."
    exit 1
fi
