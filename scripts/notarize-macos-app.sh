#!/bin/bash
# notarize-macos-app.sh - Notarize Hemis.app with Apple

set -e

# Colors
CYAN='\033[0;36m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
RED='\033[0;31m'
NC='\033[0m'

echo -e "${CYAN}╔════════════════════════════════════════╗${NC}"
echo -e "${CYAN}║   Notarizing Hemis.app                 ║${NC}"
echo -e "${CYAN}╚════════════════════════════════════════╝${NC}"
echo ""

# Get script directory
SCRIPT_DIR="$( cd "$( dirname "${BASH_SOURCE[0]}" )" && pwd )"
PROJECT_ROOT="$( cd "$SCRIPT_DIR/.." && pwd )"
APP_BUNDLE="$PROJECT_ROOT/dist/Hemis.app"
DIST_DIR="$PROJECT_ROOT/dist"

# Check if app exists
if [ ! -d "$APP_BUNDLE" ]; then
    echo -e "${RED}✗ Hemis.app not found at $APP_BUNDLE${NC}"
    echo -e "${YELLOW}Run 'make app' first${NC}"
    exit 1
fi

# Check required environment variables
if [ -z "$APPLE_ID" ]; then
    echo -e "${RED}✗ APPLE_ID environment variable not set${NC}"
    echo -e "${YELLOW}Set your Apple ID email: export APPLE_ID=your@email.com${NC}"
    exit 1
fi

if [ -z "$APPLE_TEAM_ID" ]; then
    echo -e "${RED}✗ APPLE_TEAM_ID environment variable not set${NC}"
    echo -e "${YELLOW}Set your Team ID: export APPLE_TEAM_ID=XXXXXXXXXX${NC}"
    echo "Find it at: https://developer.apple.com/account"
    exit 1
fi

echo -e "${CYAN}Configuration:${NC}"
echo -e "  Apple ID: ${YELLOW}$APPLE_ID${NC}"
echo -e "  Team ID: ${YELLOW}$APPLE_TEAM_ID${NC}"
echo ""

# Check if app is signed
echo -e "${CYAN}Step 1: Verifying code signature...${NC}"
codesign --verify --deep --strict "$APP_BUNDLE" 2>&1

if [ $? -ne 0 ]; then
    echo -e "${RED}✗ App is not signed${NC}"
    echo -e "${YELLOW}Run 'make sign' first${NC}"
    exit 1
fi
echo -e "${GREEN}✓ App is properly signed${NC}"
echo ""

# Step 2: Create a zip for notarization
echo -e "${CYAN}Step 2: Creating zip archive...${NC}"
ZIP_FILE="$DIST_DIR/Hemis-notarize.zip"
rm -f "$ZIP_FILE"

cd "$DIST_DIR"
ditto -c -k --keepParent "Hemis.app" "Hemis-notarize.zip"

if [ ! -f "$ZIP_FILE" ]; then
    echo -e "${RED}✗ Failed to create zip${NC}"
    exit 1
fi

echo -e "${GREEN}✓ Zip created: $(du -h $ZIP_FILE | cut -f1)${NC}"
echo ""

# Step 3: Submit for notarization
echo -e "${CYAN}Step 3: Submitting to Apple for notarization...${NC}"
echo "This may take several minutes..."
echo ""

# Check if app-specific password is set
if [ -z "$APPLE_APP_PASSWORD" ]; then
    echo -e "${YELLOW}⚠ APPLE_APP_PASSWORD not set${NC}"
    echo "You'll need to create an app-specific password at:"
    echo "https://appleid.apple.com/account/manage"
    echo ""
    echo "Then set it: export APPLE_APP_PASSWORD=xxxx-xxxx-xxxx-xxxx"
    echo ""
fi

xcrun notarytool submit "$ZIP_FILE" \
    --apple-id "$APPLE_ID" \
    --team-id "$APPLE_TEAM_ID" \
    --password "${APPLE_APP_PASSWORD:-@keychain:NOTARIZATION_PASSWORD}" \
    --wait 2>&1

SUBMIT_STATUS=$?

if [ $SUBMIT_STATUS -ne 0 ]; then
    echo -e "${RED}✗ Notarization submission failed${NC}"
    echo ""
    echo "Common issues:"
    echo "1. Invalid Apple ID or Team ID"
    echo "2. Invalid app-specific password"
    echo "3. App not properly signed"
    echo "4. Network connectivity issues"
    exit 1
fi

echo -e "${GREEN}✓ Notarization completed${NC}"
echo ""

# Step 4: Staple the notarization ticket
echo -e "${CYAN}Step 4: Stapling notarization ticket...${NC}"
xcrun stapler staple "$APP_BUNDLE" 2>&1

if [ $? -eq 0 ]; then
    echo -e "${GREEN}✓ Notarization ticket stapled${NC}"
else
    echo -e "${YELLOW}⚠ Stapling failed (app may still work)${NC}"
fi
echo ""

# Step 5: Verify Gatekeeper will accept it
echo -e "${CYAN}Step 5: Verifying Gatekeeper acceptance...${NC}"
spctl -a -t exec -vv "$APP_BUNDLE" 2>&1 | grep -v "^$"

if [ $? -eq 0 ]; then
    echo -e "${GREEN}✓ Gatekeeper will accept this app${NC}"
else
    echo -e "${YELLOW}⚠ Gatekeeper check inconclusive${NC}"
fi
echo ""

# Cleanup
rm -f "$ZIP_FILE"

# Summary
echo -e "${GREEN}╔════════════════════════════════════════╗${NC}"
echo -e "${GREEN}║   Notarization completed!              ║${NC}"
echo -e "${GREEN}╚════════════════════════════════════════╝${NC}"
echo ""
echo -e "App: ${CYAN}$APP_BUNDLE${NC}"
echo ""
echo "Your app is now ready for distribution!"
echo ""
echo "Distribution options:"
echo -e "  1. Zip it: ${CYAN}cd dist && zip -r Hemis.zip Hemis.app${NC}"
echo -e "  2. Create DMG: ${CYAN}make dmg${NC} (if implemented)"
echo -e "  3. Upload to your website or GitHub releases"
echo ""
echo "Users can now download and run without warnings!"
echo ""
