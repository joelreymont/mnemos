#!/usr/bin/env bash
#
# create-appimage.sh - Create AppImage for Hemis (universal Linux binary)
#
# Usage:
#   ./scripts/create-appimage.sh [version]
#
# Requirements:
#   - appimagetool (or will download automatically)
#   - FUSE (for running AppImages)
#
# Output:
#   dist/Hemis-<version>-x86_64.AppImage

set -e

# Colors for output
RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
NC='\033[0m' # No Color

# Project configuration
PROJECT_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
VERSION="${1:-0.1.0}"
ARCHITECTURE="x86_64"
APP_NAME="Hemis"

# Paths
BUILD_DIR="${PROJECT_ROOT}/build/appimage"
APP_DIR="${BUILD_DIR}/${APP_NAME}.AppDir"
DIST_DIR="${PROJECT_ROOT}/dist"
APPIMAGE_FILE="${DIST_DIR}/${APP_NAME}-${VERSION}-${ARCHITECTURE}.AppImage"
APPIMAGETOOL_URL="https://github.com/AppImage/AppImageKit/releases/download/continuous/appimagetool-x86_64.AppImage"
APPIMAGETOOL="${BUILD_DIR}/appimagetool"

echo -e "${GREEN}Creating AppImage for Hemis v${VERSION}${NC}"
echo ""

# Check/download appimagetool
if [ ! -f "$APPIMAGETOOL" ]; then
    echo "Downloading appimagetool..."
    mkdir -p "$BUILD_DIR"
    wget -O "$APPIMAGETOOL" "$APPIMAGETOOL_URL" || {
        echo -e "${RED}Error: Failed to download appimagetool${NC}" >&2
        exit 1
    }
    chmod +x "$APPIMAGETOOL"
fi

# Clean previous build
if [ -d "$APP_DIR" ]; then
    echo "Cleaning previous build..."
    rm -rf "$APP_DIR"
fi

# Create AppDir structure
echo "Creating AppImage structure..."
mkdir -p "$APP_DIR/usr/bin"
mkdir -p "$APP_DIR/usr/lib"
mkdir -p "$APP_DIR/usr/share/hemis"
mkdir -p "$APP_DIR/usr/share/applications"
mkdir -p "$APP_DIR/usr/share/icons/hicolor/256x256/apps"

# Build backend
echo "Building backend..."
cd "$PROJECT_ROOT/packages/backend-v2"
sbcl --non-interactive \
     --eval "(require :asdf)" \
     --eval "(asdf:load-system :hemis-v2)" \
     --eval "(sb-ext:save-lisp-and-die \"hemis-backend\" :toplevel #'hemis-v2.api:start-server :executable t :compression t)" \
     || {
    echo -e "${RED}Error: Backend build failed${NC}" >&2
    exit 1
}

# Build frontend
echo "Building frontend..."
cd "$PROJECT_ROOT/packages/ui-v2"
npm run build || {
    echo -e "${RED}Error: Frontend build failed${NC}" >&2
    exit 1
}

cd "$PROJECT_ROOT"

# Copy backend binary
echo "Copying backend binary..."
cp packages/backend-v2/hemis-backend "$APP_DIR/usr/share/hemis/"
chmod +x "$APP_DIR/usr/share/hemis/hemis-backend"

# Copy frontend build
echo "Copying frontend build..."
cp -r packages/ui-v2/dist "$APP_DIR/usr/share/hemis/public"

# Copy dependencies (if needed)
echo "Copying runtime dependencies..."
# Copy any required shared libraries that might not be on target system
# This is optional - SBCL executables are usually self-contained
# ldd packages/backend-v2/hemis-backend | grep "=> /" | awk '{print $3}' | while read lib; do
#     cp "$lib" "$APP_DIR/usr/lib/" 2>/dev/null || true
# done

# Create wrapper script
echo "Creating wrapper script..."
cat > "$APP_DIR/usr/bin/hemis" <<'WRAPPER_EOF'
#!/bin/bash
# Hemis AppImage wrapper script

# Get the directory where this script is located
HERE="$(dirname "$(readlink -f "${0}")")"
APP_DIR="${HERE}/.."

# Set environment variables
export HEMIS_STATIC="${APP_DIR}/usr/share/hemis/public"
export HEMIS_PORT="${HEMIS_PORT:-7777}"
export HEMIS_HOST="${HEMIS_HOST:-localhost}"
export LD_LIBRARY_PATH="${APP_DIR}/usr/lib:${LD_LIBRARY_PATH}"

# Start backend server
exec "${APP_DIR}/usr/share/hemis/hemis-backend" "$@"
WRAPPER_EOF

chmod +x "$APP_DIR/usr/bin/hemis"

# Create AppRun (main entry point)
echo "Creating AppRun..."
cat > "$APP_DIR/AppRun" <<'APPRUN_EOF'
#!/bin/bash
# AppImage main entry point

# Get the directory where AppImage is mounted
HERE="$(dirname "$(readlink -f "${0}")")"

# Set environment
export PATH="${HERE}/usr/bin:${PATH}"
export LD_LIBRARY_PATH="${HERE}/usr/lib:${LD_LIBRARY_PATH}"
export HEMIS_STATIC="${HERE}/usr/share/hemis/public"
export HEMIS_PORT="${HEMIS_PORT:-7777}"
export HEMIS_HOST="${HEMIS_HOST:-localhost}"

# Start application
exec "${HERE}/usr/bin/hemis" "$@"
APPRUN_EOF

chmod +x "$APP_DIR/AppRun"

# Create desktop file
echo "Creating desktop file..."
cat > "$APP_DIR/hemis.desktop" <<DESKTOP_EOF
[Desktop Entry]
Type=Application
Name=Hemis
GenericName=Code Second Brain
Comment=Semantic notes for code with AST integration
Exec=hemis
Icon=hemis
Categories=Development;IDE;
Terminal=false
StartupNotify=true
Keywords=code;notes;ast;semantic;search;

[Desktop Action OpenBrowser]
Name=Open in Browser
Exec=xdg-open http://localhost:7777
DESKTOP_EOF

# Copy desktop file to standard location
cp "$APP_DIR/hemis.desktop" "$APP_DIR/usr/share/applications/"

# Copy icon
echo "Copying icon..."
if [ -f "resources/icons/hemis-256.png" ]; then
    cp resources/icons/hemis-256.png "$APP_DIR/hemis.png"
    cp resources/icons/hemis-256.png "$APP_DIR/usr/share/icons/hicolor/256x256/apps/hemis.png"
    cp resources/icons/hemis-256.png "$APP_DIR/.DirIcon"
else
    echo -e "${YELLOW}Warning: Icon not found. AppImage will have no icon.${NC}"
fi

# Create .desktop file symlink (required by AppImage spec)
ln -sf hemis.desktop "$APP_DIR/.desktop"

# Set permissions
echo "Setting permissions..."
find "$APP_DIR" -type d -exec chmod 755 {} \;
find "$APP_DIR" -type f -exec chmod 644 {} \;
chmod +x "$APP_DIR/AppRun"
chmod +x "$APP_DIR/usr/bin/hemis"
chmod +x "$APP_DIR/usr/share/hemis/hemis-backend"

# Build AppImage
echo "Building AppImage..."
mkdir -p "$DIST_DIR"

# Use appimagetool to create AppImage
ARCH="${ARCHITECTURE}" "$APPIMAGETOOL" "$APP_DIR" "$APPIMAGE_FILE" || {
    echo -e "${RED}Error: Failed to create AppImage${NC}" >&2
    exit 1
}

# Make AppImage executable
chmod +x "$APPIMAGE_FILE"

# Calculate size
APPIMAGE_SIZE=$(du -h "$APPIMAGE_FILE" | cut -f1)

echo ""
echo -e "${GREEN}✓ AppImage created successfully!${NC}"
echo ""
echo "AppImage: $APPIMAGE_FILE"
echo "Size: $APPIMAGE_SIZE"
echo ""
echo "To run:"
echo "  ./$APPIMAGE_FILE"
echo ""
echo "To install system-wide:"
echo "  sudo cp $APPIMAGE_FILE /usr/local/bin/hemis"
echo "  sudo chmod +x /usr/local/bin/hemis"
echo ""
echo "To integrate with desktop:"
echo "  ./$(basename $APPIMAGE_FILE) --appimage-integrate"
echo ""
echo "To extract contents:"
echo "  ./$(basename $APPIMAGE_FILE) --appimage-extract"
echo ""

# Verify AppImage
if command -v file >/dev/null 2>&1; then
    echo "AppImage verification:"
    file "$APPIMAGE_FILE"
fi
