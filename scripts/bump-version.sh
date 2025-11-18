#!/usr/bin/env bash
#
# Version bump script for Hemis
#
# Updates version numbers in all relevant files:
# - VERSION file
# - hemis-v2.asd (Common Lisp)
# - package.json (Frontend)
#
# Usage:
#   ./scripts/bump-version.sh <new-version>
#
# Example:
#   ./scripts/bump-version.sh 1.2.3

set -e

# Colors
RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
BLUE='\033[0;34m'
NC='\033[0m'

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_ROOT="$(cd "$SCRIPT_DIR/.." && pwd)"

NEW_VERSION="$1"

if [ -z "$NEW_VERSION" ]; then
    echo -e "${RED}Error: No version specified${NC}"
    echo "Usage: $0 <new-version>"
    exit 1
fi

# Validate version format (semantic versioning)
if [[ ! "$NEW_VERSION" =~ ^[0-9]+\.[0-9]+\.[0-9]+$ ]]; then
    echo -e "${RED}Error: Invalid version format '$NEW_VERSION'${NC}"
    echo "Expected format: X.Y.Z (e.g., 1.2.3)"
    exit 1
fi

echo -e "${BLUE}Bumping version to $NEW_VERSION...${NC}"
echo ""

cd "$PROJECT_ROOT"

# Update VERSION file
echo -e "${BLUE}[1/3] Updating VERSION file...${NC}"
echo "$NEW_VERSION" > VERSION
echo -e "${GREEN}✓ VERSION updated${NC}"

# Update hemis-v2.asd
echo -e "${BLUE}[2/3] Updating hemis-v2.asd...${NC}"
ASD_FILE="packages/backend-v2/hemis-v2.asd"
if [ -f "$ASD_FILE" ]; then
    # Use sed to update the :version field
    if [[ "$OSTYPE" == "darwin"* ]]; then
        # macOS
        sed -i '' "s/:version \"[0-9]*\.[0-9]*\.[0-9]*\"/:version \"$NEW_VERSION\"/" "$ASD_FILE"
    else
        # Linux
        sed -i "s/:version \"[0-9]*\.[0-9]*\.[0-9]*\"/:version \"$NEW_VERSION\"/" "$ASD_FILE"
    fi
    echo -e "${GREEN}✓ hemis-v2.asd updated${NC}"
else
    echo -e "${YELLOW}⚠ hemis-v2.asd not found${NC}"
fi

# Update package.json
echo -e "${BLUE}[3/3] Updating package.json...${NC}"
PACKAGE_JSON="packages/ui-v2/package.json"
if [ -f "$PACKAGE_JSON" ]; then
    # Use sed to update the version field
    if [[ "$OSTYPE" == "darwin"* ]]; then
        # macOS
        sed -i '' "s/\"version\": \"[0-9]*\.[0-9]*\.[0-9]*\"/\"version\": \"$NEW_VERSION\"/" "$PACKAGE_JSON"
    else
        # Linux
        sed -i "s/\"version\": \"[0-9]*\.[0-9]*\.[0-9]*\"/\"version\": \"$NEW_VERSION\"/" "$PACKAGE_JSON"
    fi
    echo -e "${GREEN}✓ package.json updated${NC}"
else
    echo -e "${YELLOW}⚠ package.json not found${NC}"
fi

echo ""
echo -e "${GREEN}✓ Version bumped to $NEW_VERSION in all files${NC}"
