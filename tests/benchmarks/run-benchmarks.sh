#!/usr/bin/env bash
#
# Run Hemis v2 Performance Benchmarks
#
# This script runs all performance benchmarks and optionally compares
# against baseline for regression detection.

set -e

# Colors
RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
BLUE='\033[0;34m'
NC='\033[0m'

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_ROOT="$(cd "$SCRIPT_DIR/../.." && pwd)"

MODE="${1:-run}"  # run, compare, or baseline

cd "$PROJECT_ROOT/packages/backend-v2"

case "$MODE" in
    run)
        echo -e "${BLUE}Running benchmarks...${NC}"
        sbcl --noinform --non-interactive \
             --eval "(require :asdf)" \
             --eval "(asdf:load-system :hemis-v2)" \
             --eval "(asdf:load-system :hemis-v2/benchmarks)" \
             --eval "(hemis-v2/benchmarks:run-all-benchmarks)" \
             --eval "(sb-ext:exit)"
        ;;

    baseline)
        echo -e "${BLUE}Running benchmarks and saving as baseline...${NC}"
        sbcl --noinform --non-interactive \
             --eval "(require :asdf)" \
             --eval "(asdf:load-system :hemis-v2)" \
             --eval "(asdf:load-system :hemis-v2/benchmarks)" \
             --eval "(hemis-v2/benchmarks:run-all-benchmarks)" \
             --eval "(hemis-v2/benchmarks:save-baseline)" \
             --eval "(sb-ext:exit)"
        echo -e "${GREEN}✓ Baseline saved${NC}"
        ;;

    compare)
        echo -e "${BLUE}Running benchmarks and comparing with baseline...${NC}"
        sbcl --noinform --non-interactive \
             --eval "(require :asdf)" \
             --eval "(asdf:load-system :hemis-v2)" \
             --eval "(asdf:load-system :hemis-v2/benchmarks)" \
             --eval "(hemis-v2/benchmarks:run-all-benchmarks)" \
             --eval "(if (hemis-v2/benchmarks:compare-with-baseline 10) (sb-ext:exit :code 0) (sb-ext:exit :code 1))"

        if [ $? -eq 0 ]; then
            echo -e "${GREEN}✓ No performance regressions${NC}"
        else
            echo -e "${RED}✗ Performance regression detected!${NC}"
            exit 1
        fi
        ;;

    *)
        echo -e "${RED}Unknown mode: $MODE${NC}"
        echo "Usage: $0 [run|baseline|compare]"
        exit 1
        ;;
esac
