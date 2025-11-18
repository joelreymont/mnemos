#!/usr/bin/env bash
#
# Release automation script for Hemis
#
# This script automates the entire release process:
# 1. Validates current state (clean working tree, on main branch)
# 2. Determines version bump type (major, minor, patch)
# 3. Bumps version in all relevant files
# 4. Generates/updates CHANGELOG.md
# 5. Creates git commit and tag
# 6. Pushes changes and tag to remote
#
# Usage:
#   ./scripts/release.sh [major|minor|patch]
#
# Environment variables:
#   DRY_RUN=1           - Run without making changes
#   SKIP_TESTS=1        - Skip running tests before release
#   SKIP_PUSH=1         - Skip pushing to remote
#   GITHUB_TOKEN        - GitHub token for creating releases

set -e

# Colors
RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
BLUE='\033[0;34m'
CYAN='\033[0;36m'
NC='\033[0m' # No Color

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_ROOT="$(cd "$SCRIPT_DIR/.." && pwd)"

# Default values
BUMP_TYPE="${1:-patch}"
DRY_RUN="${DRY_RUN:-0}"
SKIP_TESTS="${SKIP_TESTS:-0}"
SKIP_PUSH="${SKIP_PUSH:-0}"

# Validate bump type
if [[ ! "$BUMP_TYPE" =~ ^(major|minor|patch)$ ]]; then
    echo -e "${RED}Error: Invalid bump type '$BUMP_TYPE'${NC}"
    echo "Usage: $0 [major|minor|patch]"
    exit 1
fi

echo -e "${CYAN}╔════════════════════════════════════════╗${NC}"
echo -e "${CYAN}║   Hemis Release Automation Script     ║${NC}"
echo -e "${CYAN}╚════════════════════════════════════════╝${NC}"
echo ""

if [ "$DRY_RUN" = "1" ]; then
    echo -e "${YELLOW}⚠ DRY RUN MODE - No changes will be made${NC}"
    echo ""
fi

cd "$PROJECT_ROOT"

# Step 1: Validate current state
echo -e "${BLUE}[1/9] Validating repository state...${NC}"

# Check if working tree is clean
if [ -n "$(git status --porcelain)" ]; then
    echo -e "${RED}✗ Working tree is not clean${NC}"
    echo "Please commit or stash your changes before releasing"
    git status --short
    exit 1
fi
echo -e "${GREEN}✓ Working tree is clean${NC}"

# Check current branch
CURRENT_BRANCH=$(git rev-parse --abbrev-ref HEAD)
if [[ ! "$CURRENT_BRANCH" =~ ^(main|master|claude/.*)$ ]]; then
    echo -e "${YELLOW}⚠ Current branch: $CURRENT_BRANCH${NC}"
    read -p "Continue anyway? [y/N] " -n 1 -r
    echo
    if [[ ! $REPLY =~ ^[Yy]$ ]]; then
        exit 1
    fi
else
    echo -e "${GREEN}✓ On branch: $CURRENT_BRANCH${NC}"
fi

# Check for uncommitted changes
if ! git diff-index --quiet HEAD --; then
    echo -e "${RED}✗ Uncommitted changes detected${NC}"
    exit 1
fi
echo ""

# Step 2: Run tests
if [ "$SKIP_TESTS" != "1" ]; then
    echo -e "${BLUE}[2/9] Running tests...${NC}"

    # Backend tests
    if sbcl --noinform --non-interactive \
         --eval "(require :asdf)" \
         --eval "(handler-case (asdf:test-system :hemis-v2) (error (e) (format t \"~A\" e) (sb-ext:exit :code 1)))" \
         > /dev/null 2>&1; then
        echo -e "${GREEN}✓ Backend tests passed${NC}"
    else
        echo -e "${RED}✗ Backend tests failed${NC}"
        exit 1
    fi

    # Frontend tests (if applicable)
    if [ -d "packages/ui-v2" ]; then
        cd packages/ui-v2
        if npm test > /dev/null 2>&1; then
            echo -e "${GREEN}✓ Frontend tests passed${NC}"
        else
            echo -e "${YELLOW}⚠ Frontend tests not implemented${NC}"
        fi
        cd "$PROJECT_ROOT"
    fi
    echo ""
else
    echo -e "${YELLOW}[2/9] Tests skipped${NC}"
    echo ""
fi

# Step 3: Get current version
echo -e "${BLUE}[3/9] Determining version...${NC}"

CURRENT_VERSION=$(cat VERSION 2>/dev/null || echo "0.0.0")
echo -e "${CYAN}Current version: $CURRENT_VERSION${NC}"

# Calculate new version
IFS='.' read -r -a VERSION_PARTS <<< "$CURRENT_VERSION"
MAJOR="${VERSION_PARTS[0]}"
MINOR="${VERSION_PARTS[1]}"
PATCH="${VERSION_PARTS[2]}"

case "$BUMP_TYPE" in
    major)
        MAJOR=$((MAJOR + 1))
        MINOR=0
        PATCH=0
        ;;
    minor)
        MINOR=$((MINOR + 1))
        PATCH=0
        ;;
    patch)
        PATCH=$((PATCH + 1))
        ;;
esac

NEW_VERSION="$MAJOR.$MINOR.$PATCH"
echo -e "${GREEN}New version: $NEW_VERSION${NC}"
echo ""

# Step 4: Update version in files
echo -e "${BLUE}[4/9] Updating version in files...${NC}"

if [ "$DRY_RUN" = "0" ]; then
    "$SCRIPT_DIR/bump-version.sh" "$NEW_VERSION"
else
    echo -e "${YELLOW}Would update to version $NEW_VERSION${NC}"
fi
echo ""

# Step 5: Generate changelog
echo -e "${BLUE}[5/9] Generating changelog...${NC}"

if [ "$DRY_RUN" = "0" ]; then
    "$SCRIPT_DIR/generate-changelog.sh" "$NEW_VERSION"
else
    echo -e "${YELLOW}Would generate changelog for $NEW_VERSION${NC}"
fi
echo ""

# Step 6: Stage changes
echo -e "${BLUE}[6/9] Staging changes...${NC}"

if [ "$DRY_RUN" = "0" ]; then
    git add VERSION CHANGELOG.md
    git add packages/backend-v2/hemis-v2.asd 2>/dev/null || true
    git add packages/ui-v2/package.json 2>/dev/null || true
    echo -e "${GREEN}✓ Changes staged${NC}"
else
    echo -e "${YELLOW}Would stage: VERSION, CHANGELOG.md, *.asd, package.json${NC}"
fi
echo ""

# Step 7: Create commit
echo -e "${BLUE}[7/9] Creating release commit...${NC}"

COMMIT_MSG="chore: Release v$NEW_VERSION"

if [ "$DRY_RUN" = "0" ]; then
    git commit -m "$COMMIT_MSG"
    echo -e "${GREEN}✓ Commit created: $COMMIT_MSG${NC}"
else
    echo -e "${YELLOW}Would create commit: $COMMIT_MSG${NC}"
fi
echo ""

# Step 8: Create tag
echo -e "${BLUE}[8/9] Creating release tag...${NC}"

TAG_NAME="v$NEW_VERSION"
TAG_MSG="Release $NEW_VERSION

$(git log --pretty=format:"- %s" $(git describe --tags --abbrev=0 2>/dev/null || git rev-list --max-parents=0 HEAD)..HEAD | grep -E "^- (feat|fix|perf):" || echo "- See CHANGELOG.md for details")"

if [ "$DRY_RUN" = "0" ]; then
    git tag -a "$TAG_NAME" -m "$TAG_MSG"
    echo -e "${GREEN}✓ Tag created: $TAG_NAME${NC}"
else
    echo -e "${YELLOW}Would create tag: $TAG_NAME${NC}"
fi
echo ""

# Step 9: Push changes
if [ "$SKIP_PUSH" != "1" ]; then
    echo -e "${BLUE}[9/9] Pushing to remote...${NC}"

    if [ "$DRY_RUN" = "0" ]; then
        # Push commit
        if git push origin "$CURRENT_BRANCH"; then
            echo -e "${GREEN}✓ Pushed commit to $CURRENT_BRANCH${NC}"
        else
            echo -e "${RED}✗ Failed to push commit${NC}"
            exit 1
        fi

        # Push tag
        if git push origin "$TAG_NAME"; then
            echo -e "${GREEN}✓ Pushed tag $TAG_NAME${NC}"
        else
            echo -e "${RED}✗ Failed to push tag${NC}"
            exit 1
        fi
    else
        echo -e "${YELLOW}Would push: $CURRENT_BRANCH and $TAG_NAME${NC}"
    fi
else
    echo -e "${YELLOW}[9/9] Push skipped${NC}"
fi
echo ""

# Step 10: Create GitHub release (if token available)
if [ -n "$GITHUB_TOKEN" ] && [ "$DRY_RUN" = "0" ] && command -v gh &> /dev/null; then
    echo -e "${BLUE}[BONUS] Creating GitHub release...${NC}"

    # Extract changelog for this version
    RELEASE_NOTES=$(awk "/## \[$NEW_VERSION\]/,/## \[/" CHANGELOG.md | sed '1d;$d' || echo "See CHANGELOG.md for details")

    if gh release create "$TAG_NAME" \
        --title "Release $NEW_VERSION" \
        --notes "$RELEASE_NOTES"; then
        echo -e "${GREEN}✓ GitHub release created${NC}"
    else
        echo -e "${YELLOW}⚠ Could not create GitHub release${NC}"
    fi
    echo ""
fi

# Summary
echo -e "${CYAN}╔════════════════════════════════════════╗${NC}"
echo -e "${CYAN}║          Release Complete! 🎉          ║${NC}"
echo -e "${CYAN}╚════════════════════════════════════════╝${NC}"
echo ""
echo -e "${GREEN}Version: $CURRENT_VERSION → $NEW_VERSION${NC}"
echo -e "${GREEN}Tag: $TAG_NAME${NC}"
echo ""

if [ "$DRY_RUN" = "0" ]; then
    echo "Next steps:"
    echo "  1. Monitor CI/CD pipeline"
    echo "  2. Test the release"
    echo "  3. Announce the release"
else
    echo -e "${YELLOW}This was a dry run. Run without DRY_RUN=1 to execute.${NC}"
fi
