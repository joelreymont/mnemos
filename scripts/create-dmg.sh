#!/bin/bash
# create-dmg.sh - Create macOS DMG installer for Hemis

set -e

# Colors
CYAN='\033[0;36m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
RED='\033[0;31m'
NC='\033[0m'

echo -e "${CYAN}╔════════════════════════════════════════╗${NC}"
echo -e "${CYAN}║   Creating Hemis DMG Installer        ║${NC}"
echo -e "${CYAN}╚════════════════════════════════════════╝${NC}"
echo ""

# Check if on macOS
if [[ "$OSTYPE" != "darwin"* ]]; then
    echo -e "${RED}✗ This script only runs on macOS${NC}"
    exit 1
fi

# Get script directory
SCRIPT_DIR="$( cd "$( dirname "${BASH_SOURCE[0]}" )" && pwd )"
PROJECT_ROOT="$( cd "$SCRIPT_DIR/.." && pwd )"
DIST_DIR="$PROJECT_ROOT/dist"
APP_BUNDLE="$DIST_DIR/Hemis.app"
DMG_NAME="Hemis-v2.0.0-macos.dmg"
DMG_PATH="$DIST_DIR/$DMG_NAME"

# Check if app bundle exists
if [ ! -d "$APP_BUNDLE" ]; then
    echo -e "${RED}✗ Hemis.app not found at $APP_BUNDLE${NC}"
    echo -e "${YELLOW}Run 'make app' first${NC}"
    exit 1
fi

echo -e "${CYAN}App Bundle: ${YELLOW}$APP_BUNDLE${NC}"
echo ""

# Remove old DMG if exists
if [ -f "$DMG_PATH" ]; then
    echo -e "${YELLOW}Removing existing DMG...${NC}"
    rm -f "$DMG_PATH"
fi

# Create temporary DMG directory
TEMP_DMG_DIR="$DIST_DIR/dmg-temp"
rm -rf "$TEMP_DMG_DIR"
mkdir -p "$TEMP_DMG_DIR"

echo -e "${CYAN}Step 1: Copying app bundle to temporary directory...${NC}"
cp -R "$APP_BUNDLE" "$TEMP_DMG_DIR/"

# Create Applications symlink
echo -e "${CYAN}Step 2: Creating Applications symlink...${NC}"
ln -s /Applications "$TEMP_DMG_DIR/Applications"

# Create README file for DMG
echo -e "${CYAN}Step 3: Creating README...${NC}"
cat > "$TEMP_DMG_DIR/README.txt" <<'EOF'
Hemis - Second Brain for Code
==============================

Installation:
1. Drag Hemis.app to the Applications folder
2. Open Hemis.app from Applications
3. If prompted about "unidentified developer":
   - Right-click Hemis.app and select "Open"
   - Click "Open" in the dialog

Usage:
- The app will start a server on http://localhost:7777
- Your browser will automatically open to the Hemis UI
- Notes are stored in ~/Documents/Hemis/ by default

Configuration:
Set environment variables to customize:
  HEMIS_PORT=8080       # Change server port
  HEMIS_DB=/path/to/db  # Change database location

Support:
- Documentation: https://github.com/OWNER/hemis
- Issues: https://github.com/OWNER/hemis/issues

Version: 2.0.0
EOF

# Optional: Add custom background image (if exists)
BACKGROUND_IMAGE="$PROJECT_ROOT/resources/dmg-background.png"
if [ -f "$BACKGROUND_IMAGE" ]; then
    echo -e "${CYAN}Step 4: Adding background image...${NC}"
    mkdir -p "$TEMP_DMG_DIR/.background"
    cp "$BACKGROUND_IMAGE" "$TEMP_DMG_DIR/.background/background.png"
fi

# Calculate DMG size (app size + 50MB buffer)
echo -e "${CYAN}Step 5: Calculating DMG size...${NC}"
APP_SIZE=$(du -sm "$TEMP_DMG_DIR" | cut -f1)
DMG_SIZE=$((APP_SIZE + 50))
echo -e "  App size: ${YELLOW}${APP_SIZE}MB${NC}"
echo -e "  DMG size: ${YELLOW}${DMG_SIZE}MB${NC}"

# Create DMG
echo -e "${CYAN}Step 6: Creating DMG...${NC}"

# Check if we have create-dmg tool (optional, makes nicer DMGs)
if command -v create-dmg &> /dev/null; then
    echo -e "${GREEN}✓ Using create-dmg tool${NC}"

    # Using create-dmg for better appearance
    create-dmg \
        --volname "Hemis" \
        --volicon "$PROJECT_ROOT/resources/icons/hemis.icns" \
        --window-pos 200 120 \
        --window-size 600 400 \
        --icon-size 100 \
        --icon "Hemis.app" 150 190 \
        --hide-extension "Hemis.app" \
        --app-drop-link 450 190 \
        --background "$BACKGROUND_IMAGE" \
        "$DMG_PATH" \
        "$TEMP_DMG_DIR" 2>/dev/null || true
else
    echo -e "${YELLOW}⚠ create-dmg not found, using hdiutil${NC}"
    echo -e "  Install with: ${CYAN}brew install create-dmg${NC}"
    echo ""

    # Fallback to hdiutil
    hdiutil create -volname "Hemis" \
        -srcfolder "$TEMP_DMG_DIR" \
        -ov -format UDZO \
        -size ${DMG_SIZE}m \
        "$DMG_PATH"
fi

# Clean up temporary directory
echo -e "${CYAN}Step 7: Cleaning up...${NC}"
rm -rf "$TEMP_DMG_DIR"

# Verify DMG was created
if [ ! -f "$DMG_PATH" ]; then
    echo -e "${RED}✗ DMG creation failed${NC}"
    exit 1
fi

# Get DMG size
DMG_FILE_SIZE=$(du -h "$DMG_PATH" | cut -f1)

# Summary
echo ""
echo -e "${GREEN}╔════════════════════════════════════════╗${NC}"
echo -e "${GREEN}║   DMG creation complete!               ║${NC}"
echo -e "${GREEN}╚════════════════════════════════════════╝${NC}"
echo ""
echo -e "DMG: ${CYAN}$DMG_PATH${NC}"
echo -e "Size: ${YELLOW}$DMG_FILE_SIZE${NC}"
echo ""
echo "Distribution steps:"
echo -e "  1. ${CYAN}Test the DMG:${NC} Double-click to mount and test installation"
echo -e "  2. ${CYAN}Code sign:${NC} Sign the app before creating DMG (if not already)"
echo -e "  3. ${CYAN}Notarize:${NC} Notarize with Apple (make notarize)"
echo -e "  4. ${CYAN}Distribute:${NC} Upload to GitHub releases or your website"
echo ""
echo "Test installation:"
echo -e "  ${CYAN}open $DMG_PATH${NC}"
echo ""
