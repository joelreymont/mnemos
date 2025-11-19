#!/usr/bin/env bash
#
# Code Coverage Script for Hemis v2
#
# Collects code coverage for both backend (Common Lisp) and frontend (TypeScript)

set -e

# Colors
RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
BLUE='\033[0;34m'
CYAN='\033[0;36m'
NC='\033[0m'

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_ROOT="$(cd "$SCRIPT_DIR/.." && pwd)"

MODE="${1:-all}"  # all, backend, frontend
MIN_COVERAGE="${MIN_COVERAGE:-80}"

echo -e "${CYAN}═══════════════════════════════════════════${NC}"
echo -e "${CYAN}   Hemis v2 Code Coverage Report${NC}"
echo -e "${CYAN}═══════════════════════════════════════════${NC}"
echo ""

# Backend coverage (SBCL)
run_backend_coverage() {
    echo -e "${BLUE}[1/2] Running backend coverage...${NC}"

    cd "$PROJECT_ROOT/packages/backend-v2"

    # Create coverage directory
    mkdir -p coverage

    # Run tests with coverage using SBCL's sb-cover
    sbcl --noinform --non-interactive \
         --eval "(require :sb-cover)" \
         --eval "(require :asdf)" \
         --eval "(declaim (optimize sb-cover:store-coverage-data))" \
         --eval "(asdf:load-system :hemis-v2)" \
         --eval "(asdf:test-system :hemis-v2)" \
         --eval "(sb-cover:report \"coverage/backend/\")" \
         --eval "(sb-ext:exit)"

    echo -e "${GREEN}✓ Backend coverage report generated${NC}"
    echo -e "${CYAN}  Report: packages/backend-v2/coverage/backend/cover-index.html${NC}"

    # Parse coverage percentage (simplified)
    if [ -f "coverage/backend/cover-index.html" ]; then
        # Would parse HTML to get percentage - for now just indicate success
        echo -e "${GREEN}  Backend coverage report available${NC}"
    fi

    echo ""
}

# Frontend coverage (TypeScript)
run_frontend_coverage() {
    echo -e "${BLUE}[2/2] Running frontend coverage...${NC}"

    cd "$PROJECT_ROOT/packages/ui-v2"

    # Check if coverage script exists in package.json
    if grep -q "\"test:coverage\"" package.json 2>/dev/null; then
        npm run test:coverage
    else
        # Add coverage collection if not present
        echo -e "${YELLOW}  Adding coverage to frontend tests...${NC}"

        # Run tests with coverage using Vitest or Jest
        if grep -q "vitest" package.json; then
            npx vitest run --coverage
        elif grep -q "jest" package.json; then
            npx jest --coverage
        else
            echo -e "${YELLOW}  No test runner found, skipping frontend coverage${NC}"
            return
        fi
    fi

    echo -e "${GREEN}✓ Frontend coverage report generated${NC}"
    echo -e "${CYAN}  Report: packages/ui-v2/coverage/index.html${NC}"

    # Check coverage threshold
    if [ -f "coverage/coverage-summary.json" ]; then
        COVERAGE=$(node -p "JSON.parse(require('fs').readFileSync('coverage/coverage-summary.json')).total.lines.pct")
        echo -e "${CYAN}  Coverage: ${COVERAGE}%${NC}"

        if (( $(echo "$COVERAGE < $MIN_COVERAGE" | bc -l) )); then
            echo -e "${RED}  ✗ Coverage below minimum ($MIN_COVERAGE%)${NC}"
            return 1
        else
            echo -e "${GREEN}  ✓ Coverage meets minimum ($MIN_COVERAGE%)${NC}"
        fi
    fi

    echo ""
}

# Combined coverage report
generate_combined_report() {
    echo -e "${BLUE}Generating combined coverage report...${NC}"

    cd "$PROJECT_ROOT"

    # Create combined coverage directory
    mkdir -p coverage/combined

    # Generate HTML report combining both
    cat > coverage/combined/index.html <<'EOF'
<!DOCTYPE html>
<html lang="en">
<head>
    <meta charset="UTF-8">
    <meta name="viewport" content="width=device-width, initial-scale=1.0">
    <title>Hemis v2 - Code Coverage Report</title>
    <style>
        body {
            font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, sans-serif;
            max-width: 1200px;
            margin: 0 auto;
            padding: 2rem;
            background: #f5f5f5;
        }
        h1 {
            color: #333;
            border-bottom: 3px solid #007bff;
            padding-bottom: 0.5rem;
        }
        .coverage-grid {
            display: grid;
            grid-template-columns: repeat(auto-fit, minmax(300px, 1fr));
            gap: 1.5rem;
            margin-top: 2rem;
        }
        .coverage-card {
            background: white;
            border-radius: 8px;
            padding: 1.5rem;
            box-shadow: 0 2px 4px rgba(0,0,0,0.1);
        }
        .coverage-card h2 {
            margin-top: 0;
            color: #007bff;
        }
        .coverage-percentage {
            font-size: 3rem;
            font-weight: bold;
            color: #28a745;
            text-align: center;
            margin: 1rem 0;
        }
        .coverage-bar {
            height: 20px;
            background: #e9ecef;
            border-radius: 10px;
            overflow: hidden;
        }
        .coverage-bar-fill {
            height: 100%;
            background: linear-gradient(90deg, #28a745, #20c997);
            transition: width 0.3s ease;
        }
        .links {
            margin-top: 1rem;
            text-align: center;
        }
        .links a {
            display: inline-block;
            margin: 0.5rem;
            padding: 0.5rem 1rem;
            background: #007bff;
            color: white;
            text-decoration: none;
            border-radius: 4px;
        }
        .links a:hover {
            background: #0056b3;
        }
        .timestamp {
            text-align: center;
            color: #666;
            margin-top: 2rem;
            font-size: 0.9rem;
        }
    </style>
</head>
<body>
    <h1>📊 Hemis v2 - Code Coverage Report</h1>

    <div class="coverage-grid">
        <div class="coverage-card">
            <h2>Backend Coverage</h2>
            <div class="coverage-percentage">N/A</div>
            <div class="coverage-bar">
                <div class="coverage-bar-fill" style="width: 0%"></div>
            </div>
            <div class="links">
                <a href="../backend-v2/coverage/backend/cover-index.html">View Detailed Report</a>
            </div>
        </div>

        <div class="coverage-card">
            <h2>Frontend Coverage</h2>
            <div class="coverage-percentage">N/A</div>
            <div class="coverage-bar">
                <div class="coverage-bar-fill" style="width: 0%"></div>
            </div>
            <div class="links">
                <a href="../ui-v2/coverage/index.html">View Detailed Report</a>
            </div>
        </div>
    </div>

    <div class="timestamp">
        Generated: <script>document.write(new Date().toLocaleString())</script>
    </div>
</body>
</html>
EOF

    echo -e "${GREEN}✓ Combined coverage report generated${NC}"
    echo -e "${CYAN}  Report: coverage/combined/index.html${NC}"
    echo ""
}

# Upload to Codecov (if CODECOV_TOKEN is set)
upload_to_codecov() {
    if [ -n "$CODECOV_TOKEN" ]; then
        echo -e "${BLUE}Uploading coverage to Codecov...${NC}"

        # Upload backend coverage
        if [ -f "$PROJECT_ROOT/packages/backend-v2/coverage/coverage.xml" ]; then
            curl -s https://codecov.io/bash | bash -s -- \
                -t "$CODECOV_TOKEN" \
                -f "$PROJECT_ROOT/packages/backend-v2/coverage/coverage.xml" \
                -F backend
        fi

        # Upload frontend coverage
        if [ -f "$PROJECT_ROOT/packages/ui-v2/coverage/coverage-final.json" ]; then
            curl -s https://codecov.io/bash | bash -s -- \
                -t "$CODECOV_TOKEN" \
                -f "$PROJECT_ROOT/packages/ui-v2/coverage/coverage-final.json" \
                -F frontend
        fi

        echo -e "${GREEN}✓ Coverage uploaded to Codecov${NC}"
    fi
}

# Main execution
main() {
    case "$MODE" in
        all)
            run_backend_coverage
            run_frontend_coverage
            generate_combined_report
            upload_to_codecov
            ;;
        backend)
            run_backend_coverage
            ;;
        frontend)
            run_frontend_coverage
            ;;
        *)
            echo -e "${RED}Unknown mode: $MODE${NC}"
            echo "Usage: $0 [all|backend|frontend]"
            exit 1
            ;;
    esac

    echo -e "${CYAN}═══════════════════════════════════════════${NC}"
    echo -e "${GREEN}Coverage collection complete!${NC}"
    echo -e "${CYAN}═══════════════════════════════════════════${NC}"
}

main "$@"
