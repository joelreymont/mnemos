#!/usr/bin/env bash
#
# Quick release script for Hemis
#
# Interactive wrapper around release.sh for easier usage
#
# Usage:
#   ./scripts/quick-release.sh

set -e

# Colors
RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
BLUE='\033[0;34m'
CYAN='\033[0;36m'
NC='\033[0m'

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"

echo -e "${CYAN}╔════════════════════════════════════════╗${NC}"
echo -e "${CYAN}║       Hemis Quick Release Tool        ║${NC}"
echo -e "${CYAN}╚════════════════════════════════════════╝${NC}"
echo ""

# Get current version
CURRENT_VERSION=$(cat "$SCRIPT_DIR/../VERSION" 2>/dev/null || echo "0.0.0")
echo -e "${BLUE}Current version: $CURRENT_VERSION${NC}"
echo ""

# Parse version
IFS='.' read -r -a VERSION_PARTS <<< "$CURRENT_VERSION"
MAJOR="${VERSION_PARTS[0]}"
MINOR="${VERSION_PARTS[1]}"
PATCH="${VERSION_PARTS[2]}"

# Calculate potential new versions
NEXT_MAJOR="$((MAJOR + 1)).0.0"
NEXT_MINOR="$MAJOR.$((MINOR + 1)).0"
NEXT_PATCH="$MAJOR.$MINOR.$((PATCH + 1))"

echo "Select release type:"
echo ""
echo -e "  ${GREEN}1${NC}) Patch release   (${CYAN}$NEXT_PATCH${NC}) - Bug fixes, minor changes"
echo -e "  ${GREEN}2${NC}) Minor release   (${CYAN}$NEXT_MINOR${NC}) - New features, backwards compatible"
echo -e "  ${GREEN}3${NC}) Major release   (${CYAN}$NEXT_MAJOR${NC}) - Breaking changes"
echo -e "  ${YELLOW}4${NC}) Dry run         (${YELLOW}test mode${NC}) - Preview without changes"
echo -e "  ${RED}5${NC}) Cancel"
echo ""
read -p "Enter choice [1-5]: " -n 1 -r CHOICE
echo ""
echo ""

case "$CHOICE" in
    1)
        BUMP_TYPE="patch"
        NEW_VERSION="$NEXT_PATCH"
        ;;
    2)
        BUMP_TYPE="minor"
        NEW_VERSION="$NEXT_MINOR"
        ;;
    3)
        BUMP_TYPE="major"
        NEW_VERSION="$NEXT_MAJOR"
        ;;
    4)
        echo -e "${YELLOW}Running in dry run mode...${NC}"
        echo ""
        read -p "Select bump type for preview [major/minor/patch]: " BUMP_TYPE
        DRY_RUN=1 "$SCRIPT_DIR/release.sh" "$BUMP_TYPE"
        exit 0
        ;;
    5)
        echo -e "${YELLOW}Release cancelled${NC}"
        exit 0
        ;;
    *)
        echo -e "${RED}Invalid choice${NC}"
        exit 1
        ;;
esac

# Confirmation
echo -e "${CYAN}Release Summary:${NC}"
echo -e "  Type: ${GREEN}$BUMP_TYPE${NC}"
echo -e "  Version: ${CYAN}$CURRENT_VERSION${NC} → ${GREEN}$NEW_VERSION${NC}"
echo ""
read -p "Proceed with release? [y/N] " -n 1 -r
echo ""

if [[ ! $REPLY =~ ^[Yy]$ ]]; then
    echo -e "${YELLOW}Release cancelled${NC}"
    exit 0
fi

echo ""

# Run release
"$SCRIPT_DIR/release.sh" "$BUMP_TYPE"
