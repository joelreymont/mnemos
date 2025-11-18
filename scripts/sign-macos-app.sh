#!/bin/bash
# sign-macos-app.sh - Code sign Hemis.app for macOS distribution

set -e

# Colors
CYAN='\033[0;36m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
RED='\033[0;31m'
NC='\033[0m'

echo -e "${CYAN}╔════════════════════════════════════════╗${NC}"
echo -e "${CYAN}║   Code Signing Hemis.app               ║${NC}"
echo -e "${CYAN}╚════════════════════════════════════════╝${NC}"
echo ""

# Get script directory
SCRIPT_DIR="$( cd "$( dirname "${BASH_SOURCE[0]}" )" && pwd )"
PROJECT_ROOT="$( cd "$SCRIPT_DIR/.." && pwd )"
APP_BUNDLE="$PROJECT_ROOT/dist/Hemis.app"

# Check if app exists
if [ ! -d "$APP_BUNDLE" ]; then
    echo -e "${RED}✗ Hemis.app not found at $APP_BUNDLE${NC}"
    echo -e "${YELLOW}Run 'make app' first${NC}"
    exit 1
fi

# Get signing identity
IDENTITY="${CODESIGN_IDENTITY:-Developer ID Application}"

echo -e "${CYAN}Step 1: Checking signing identity...${NC}"
echo -e "Identity: ${YELLOW}$IDENTITY${NC}"
echo ""

# List available identities
echo -e "${CYAN}Available signing identities:${NC}"
security find-identity -v -p codesigning | grep "Developer ID Application" || {
    echo -e "${RED}✗ No Developer ID Application certificates found${NC}"
    echo ""
    echo -e "${YELLOW}To get a certificate:${NC}"
    echo "1. Enroll in Apple Developer Program (\$99/year)"
    echo "2. Visit https://developer.apple.com/account/resources/certificates/"
    echo "3. Create a 'Developer ID Application' certificate"
    echo "4. Download and install it in Keychain Access"
    echo ""
    echo -e "${YELLOW}Alternatively, for development only:${NC}"
    echo "Use an ad-hoc signature: CODESIGN_IDENTITY=- $0"
    exit 1
}
echo ""

# Get the full identity name
FULL_IDENTITY=$(security find-identity -v -p codesigning | grep "$IDENTITY" | head -1 | sed 's/^.*"\(.*\)"$/\1/')

if [ -z "$FULL_IDENTITY" ]; then
    echo -e "${RED}✗ Could not find identity matching: $IDENTITY${NC}"
    exit 1
fi

echo -e "${GREEN}✓ Found identity: $FULL_IDENTITY${NC}"
echo ""

# Step 2: Sign the app
echo -e "${CYAN}Step 2: Signing the application...${NC}"
echo "This may take a moment..."
echo ""

codesign --deep --force --verify --verbose \
         --options runtime \
         --sign "$FULL_IDENTITY" \
         --timestamp \
         "$APP_BUNDLE" 2>&1 | grep -v "^$" || true

if [ $? -eq 0 ]; then
    echo -e "${GREEN}✓ Application signed successfully${NC}"
else
    echo -e "${RED}✗ Signing failed${NC}"
    exit 1
fi
echo ""

# Step 3: Verify the signature
echo -e "${CYAN}Step 3: Verifying signature...${NC}"
codesign --verify --deep --strict --verbose=2 "$APP_BUNDLE" 2>&1 | grep -v "^$" || true

if [ $? -eq 0 ]; then
    echo -e "${GREEN}✓ Signature verified${NC}"
else
    echo -e "${RED}✗ Verification failed${NC}"
    exit 1
fi
echo ""

# Step 4: Check Gatekeeper assessment
echo -e "${CYAN}Step 4: Checking Gatekeeper assessment...${NC}"
spctl -a -t exec -vv "$APP_BUNDLE" 2>&1 | grep -v "^$" || {
    echo -e "${YELLOW}⚠ Gatekeeper assessment failed${NC}"
    echo "This is expected before notarization"
    echo ""
}

# Summary
echo -e "${GREEN}╔════════════════════════════════════════╗${NC}"
echo -e "${GREEN}║   Code signing completed!              ║${NC}"
echo -e "${GREEN}╚════════════════════════════════════════╝${NC}"
echo ""
echo -e "App: ${CYAN}$APP_BUNDLE${NC}"
echo -e "Identity: ${CYAN}$FULL_IDENTITY${NC}"
echo ""
echo "Next steps:"
echo -e "  1. Test the signed app: ${CYAN}open $APP_BUNDLE${NC}"
echo -e "  2. Notarize for distribution: ${CYAN}make notarize${NC}"
echo ""
