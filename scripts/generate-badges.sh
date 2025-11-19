#!/usr/bin/env bash
#
# Generate status badges for README
#
# Creates shields.io badge markdown for:
# - CI status
# - Release version
# - License
# - Code coverage (if available)
# - Language distribution

set -e

# Colors
GREEN='\033[0;32m'
BLUE='\033[0;34m'
NC='\033[0m'

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_ROOT="$(cd "$SCRIPT_DIR/.." && pwd)"

cd "$PROJECT_ROOT"

# Get repository info
REPO_OWNER="${GITHUB_REPOSITORY_OWNER:-joelreymont}"
REPO_NAME="${GITHUB_REPOSITORY_NAME:-hemis}"
VERSION=$(cat VERSION 2>/dev/null || echo "0.1.0")

echo -e "${BLUE}Generating status badges for $REPO_OWNER/$REPO_NAME${NC}"
echo ""

# Badge URLs
CI_BADGE="![CI](https://github.com/$REPO_OWNER/$REPO_NAME/workflows/CI/badge.svg)"
RELEASE_BADGE="![Release](https://github.com/$REPO_OWNER/$REPO_NAME/workflows/Release/badge.svg)"
VERSION_BADGE="![Version](https://img.shields.io/badge/version-$VERSION-blue.svg)"
LICENSE_BADGE="![License](https://img.shields.io/badge/license-TBD-lightgrey.svg)"
LISP_BADGE="![Common Lisp](https://img.shields.io/badge/language-Common%20Lisp-green.svg)"
TS_BADGE="![TypeScript](https://img.shields.io/badge/language-TypeScript-blue.svg)"
TESTS_BADGE="![Tests](https://img.shields.io/badge/tests-295%20passing-success.svg)"

# Output badges
cat <<EOF

# Hemis Status Badges

Copy these badges to your README.md:

## Build Status
\`\`\`markdown
$CI_BADGE
$RELEASE_BADGE
\`\`\`

## Project Info
\`\`\`markdown
$VERSION_BADGE
$LICENSE_BADGE
$TESTS_BADGE
\`\`\`

## Languages
\`\`\`markdown
$LISP_BADGE
$TS_BADGE
\`\`\`

## All Badges (one line)
\`\`\`markdown
$CI_BADGE $RELEASE_BADGE $VERSION_BADGE $LICENSE_BADGE $TESTS_BADGE
\`\`\`

## Custom Badge Examples

### Test Coverage (when available)
\`\`\`markdown
![Coverage](https://img.shields.io/codecov/c/github/$REPO_OWNER/$REPO_NAME)
\`\`\`

### Last Commit
\`\`\`markdown
![Last Commit](https://img.shields.io/github/last-commit/$REPO_OWNER/$REPO_NAME)
\`\`\`

### Contributors
\`\`\`markdown
![Contributors](https://img.shields.io/github/contributors/$REPO_OWNER/$REPO_NAME)
\`\`\`

### Issues
\`\`\`markdown
![Issues](https://img.shields.io/github/issues/$REPO_OWNER/$REPO_NAME)
![PRs](https://img.shields.io/github/issues-pr/$REPO_OWNER/$REPO_NAME)
\`\`\`

### Downloads
\`\`\`markdown
![Downloads](https://img.shields.io/github/downloads/$REPO_OWNER/$REPO_NAME/total)
\`\`\`

EOF

echo -e "${GREEN}✓ Badges generated!${NC}"
echo ""
echo "See badge examples at: https://shields.io"
