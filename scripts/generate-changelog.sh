#!/usr/bin/env bash
#
# Changelog generation script for Hemis
#
# Generates or updates CHANGELOG.md based on git commits
# Follows Keep a Changelog format: https://keepachangelog.com/
#
# Uses conventional commits to categorize changes:
# - feat: Added (new features)
# - fix: Fixed (bug fixes)
# - docs: Documentation (documentation changes)
# - perf: Performance (performance improvements)
# - refactor: Changed (refactoring)
# - test: Test (test additions/changes)
# - chore: Maintenance (other changes)
#
# Usage:
#   ./scripts/generate-changelog.sh <new-version>
#
# Example:
#   ./scripts/generate-changelog.sh 1.2.3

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

cd "$PROJECT_ROOT"

CHANGELOG="CHANGELOG.md"
TEMP_CHANGELOG=".changelog.tmp"

# Get the last tag
LAST_TAG=$(git describe --tags --abbrev=0 2>/dev/null || echo "")

if [ -z "$LAST_TAG" ]; then
    # No previous tags, get all commits
    COMMIT_RANGE="HEAD"
    echo -e "${YELLOW}No previous tags found, generating changelog for all commits${NC}"
else
    COMMIT_RANGE="$LAST_TAG..HEAD"
    echo -e "${BLUE}Generating changelog from $LAST_TAG to HEAD${NC}"
fi

# Extract commits by type
get_commits() {
    local type="$1"
    local prefix="$2"

    git log --pretty=format:"- %s (%h)" "$COMMIT_RANGE" | \
        grep "^- $prefix:" | \
        sed "s/^- $prefix: /- /" || true
}

# Get current date
RELEASE_DATE=$(date +%Y-%m-%d)

# Start building the new changelog entry
echo "## [$NEW_VERSION] - $RELEASE_DATE" > "$TEMP_CHANGELOG"
echo "" >> "$TEMP_CHANGELOG"

# Added (feat)
ADDED=$(get_commits "feat" "feat")
if [ -n "$ADDED" ]; then
    echo "### Added" >> "$TEMP_CHANGELOG"
    echo "$ADDED" >> "$TEMP_CHANGELOG"
    echo "" >> "$TEMP_CHANGELOG"
fi

# Fixed (fix)
FIXED=$(get_commits "fix" "fix")
if [ -n "$FIXED" ]; then
    echo "### Fixed" >> "$TEMP_CHANGELOG"
    echo "$FIXED" >> "$TEMP_CHANGELOG"
    echo "" >> "$TEMP_CHANGELOG"
fi

# Changed (refactor)
CHANGED=$(get_commits "refactor" "refactor")
if [ -n "$CHANGED" ]; then
    echo "### Changed" >> "$TEMP_CHANGELOG"
    echo "$CHANGED" >> "$TEMP_CHANGELOG"
    echo "" >> "$TEMP_CHANGELOG"
fi

# Performance (perf)
PERFORMANCE=$(get_commits "perf" "perf")
if [ -n "$PERFORMANCE" ]; then
    echo "### Performance" >> "$TEMP_CHANGELOG"
    echo "$PERFORMANCE" >> "$TEMP_CHANGELOG"
    echo "" >> "$TEMP_CHANGELOG"
fi

# Documentation (docs)
DOCS=$(get_commits "docs" "docs")
if [ -n "$DOCS" ]; then
    echo "### Documentation" >> "$TEMP_CHANGELOG"
    echo "$DOCS" >> "$TEMP_CHANGELOG"
    echo "" >> "$TEMP_CHANGELOG"
fi

# Tests (test)
TESTS=$(get_commits "test" "test")
if [ -n "$TESTS" ]; then
    echo "### Tests" >> "$TEMP_CHANGELOG"
    echo "$TESTS" >> "$TEMP_CHANGELOG"
    echo "" >> "$TEMP_CHANGELOG"
fi

# Check if changelog has any content (besides the header)
if [ $(wc -l < "$TEMP_CHANGELOG") -le 2 ]; then
    echo -e "${YELLOW}⚠ No conventional commits found${NC}"
    echo "" >> "$TEMP_CHANGELOG"
    echo "### Changed" >> "$TEMP_CHANGELOG"
    echo "- Various improvements and bug fixes" >> "$TEMP_CHANGELOG"
    echo "" >> "$TEMP_CHANGELOG"
fi

# Create or update CHANGELOG.md
if [ ! -f "$CHANGELOG" ]; then
    # Create new changelog
    echo -e "${BLUE}Creating new CHANGELOG.md...${NC}"

    cat > "$CHANGELOG" <<EOF
# Changelog

All notable changes to Hemis will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

EOF
    cat "$TEMP_CHANGELOG" >> "$CHANGELOG"
else
    # Update existing changelog
    echo -e "${BLUE}Updating CHANGELOG.md...${NC}"

    # Insert new entry after the header
    # Find the line number of the first version entry or end of header
    HEADER_END=$(grep -n "^## \[" "$CHANGELOG" | head -1 | cut -d: -f1 || echo "999999")

    if [ "$HEADER_END" = "999999" ]; then
        # No existing entries, append to end
        cat "$TEMP_CHANGELOG" >> "$CHANGELOG"
    else
        # Insert before first entry
        {
            head -n $((HEADER_END - 1)) "$CHANGELOG"
            cat "$TEMP_CHANGELOG"
            tail -n +$HEADER_END "$CHANGELOG"
        } > "${CHANGELOG}.new"
        mv "${CHANGELOG}.new" "$CHANGELOG"
    fi
fi

# Clean up
rm -f "$TEMP_CHANGELOG"

echo -e "${GREEN}✓ CHANGELOG.md updated for version $NEW_VERSION${NC}"

# Show the new entry
echo ""
echo -e "${BLUE}New changelog entry:${NC}"
echo ""
awk "/## \[$NEW_VERSION\]/,/## \[|^$/" "$CHANGELOG" | head -n -1
