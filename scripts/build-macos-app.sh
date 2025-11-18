#!/bin/bash
# build-macos-app.sh - Build Hemis.app macOS application bundle

set -e

# Colors
CYAN='\033[0;36m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
RED='\033[0;31m'
NC='\033[0m'

echo -e "${CYAN}╔════════════════════════════════════════╗${NC}"
echo -e "${CYAN}║   Building Hemis.app for macOS        ║${NC}"
echo -e "${CYAN}╚════════════════════════════════════════╝${NC}"
echo ""

# Get script directory
SCRIPT_DIR="$( cd "$( dirname "${BASH_SOURCE[0]}" )" && pwd )"
PROJECT_ROOT="$( cd "$SCRIPT_DIR/.." && pwd )"
DIST_DIR="$PROJECT_ROOT/dist"
APP_BUNDLE="$DIST_DIR/Hemis.app"
CONTENTS_DIR="$APP_BUNDLE/Contents"
MACOS_DIR="$CONTENTS_DIR/MacOS"
RESOURCES_DIR="$CONTENTS_DIR/Resources"
STATIC_DIR="$RESOURCES_DIR/static"

# Step 1: Clean previous build
echo -e "${CYAN}1. Cleaning previous build...${NC}"
rm -rf "$APP_BUNDLE"
rm -f "$PROJECT_ROOT/packages/backend-v2/hemis"
echo -e "${GREEN}✓ Cleaned${NC}"
echo ""

# Step 2: Create bundle structure
echo -e "${CYAN}2. Creating app bundle structure...${NC}"
mkdir -p "$MACOS_DIR"
mkdir -p "$STATIC_DIR"
echo -e "${GREEN}✓ Structure created${NC}"
echo ""

# Step 3: Build backend binary
echo -e "${CYAN}3. Building SBCL binary...${NC}"
cd "$PROJECT_ROOT/packages/backend-v2"

if ! command -v sbcl &> /dev/null; then
    echo -e "${RED}✗ SBCL not found${NC}"
    echo -e "${YELLOW}Install with: brew install sbcl${NC}"
    exit 1
fi

if [ ! -d ~/quicklisp ]; then
    echo -e "${RED}✗ Quicklisp not found at ~/quicklisp${NC}"
    echo -e "${YELLOW}Install from: https://www.quicklisp.org/beta/${NC}"
    exit 1
fi

echo "  Loading Hemis v2 system..."
sbcl --non-interactive \
     --eval '(load "~/quicklisp/setup.lisp")' \
     --eval '(push #P"./" asdf:*central-registry*)' \
     --eval '(ql:quickload :hemis-v2 :silent t)' \
     --load "$PROJECT_ROOT/packages/backend-v2/build-binary.lisp" \
     2>&1 | grep -E "(Loading|Building|Saving)" || true

if [ ! -f "hemis" ]; then
    echo -e "${RED}✗ Failed to build binary${NC}"
    exit 1
fi

echo -e "${GREEN}✓ Binary built ($(du -h hemis | cut -f1))${NC}"
echo ""

# Step 4: Copy binary to app bundle
echo -e "${CYAN}4. Copying binary to app bundle...${NC}"
cp hemis "$MACOS_DIR/"
chmod +x "$MACOS_DIR/hemis"
echo -e "${GREEN}✓ Binary copied${NC}"
echo ""

# Step 5: Build frontend
echo -e "${CYAN}5. Building frontend...${NC}"
cd "$PROJECT_ROOT/packages/ui-v2"

if ! command -v npm &> /dev/null; then
    echo -e "${RED}✗ npm not found${NC}"
    exit 1
fi

npm run build > /dev/null 2>&1
echo -e "${GREEN}✓ Frontend built${NC}"
echo ""

# Step 6: Copy frontend to app bundle
echo -e "${CYAN}6. Copying frontend to app bundle...${NC}"
cp -r dist/* "$STATIC_DIR/"
echo -e "${GREEN}✓ Frontend copied ($(du -sh $STATIC_DIR | cut -f1))${NC}"
echo ""

# Step 7: Create Info.plist
echo -e "${CYAN}7. Creating Info.plist...${NC}"
cp "$SCRIPT_DIR/Info.plist.template" "$CONTENTS_DIR/Info.plist"
echo -e "${GREEN}✓ Info.plist created${NC}"
echo ""

# Step 8: Create PkgInfo
echo -e "${CYAN}8. Creating PkgInfo...${NC}"
echo -n "APPL????" > "$CONTENTS_DIR/PkgInfo"
echo -e "${GREEN}✓ PkgInfo created${NC}"
echo ""

# Step 9: Verify bundle
echo -e "${CYAN}9. Verifying app bundle...${NC}"
if [ -f "$MACOS_DIR/hemis" ] && [ -f "$CONTENTS_DIR/Info.plist" ] && [ -f "$STATIC_DIR/index.html" ]; then
    echo -e "${GREEN}✓ App bundle verified${NC}"
else
    echo -e "${RED}✗ App bundle incomplete${NC}"
    exit 1
fi
echo ""

# Summary
echo -e "${GREEN}╔════════════════════════════════════════╗${NC}"
echo -e "${GREEN}║   Hemis.app built successfully!       ║${NC}"
echo -e "${GREEN}╚════════════════════════════════════════╝${NC}"
echo ""
echo -e "Location: ${CYAN}$APP_BUNDLE${NC}"
echo -e "Size: ${CYAN}$(du -sh $APP_BUNDLE | cut -f1)${NC}"
echo ""
echo "To run:"
echo -e "  ${CYAN}open $APP_BUNDLE${NC}"
echo "  or"
echo -e "  ${CYAN}$MACOS_DIR/hemis${NC}"
echo ""
