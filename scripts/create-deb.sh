#!/usr/bin/env bash
#
# create-deb.sh - Create Debian/Ubuntu package for Hemis
#
# Usage:
#   ./scripts/create-deb.sh [version]
#
# Requirements:
#   - dpkg-deb
#   - fakeroot (optional, for proper permissions)
#
# Output:
#   dist/hemis_<version>_amd64.deb

set -e

# Colors for output
RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
NC='\033[0m' # No Color

# Project configuration
PROJECT_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
VERSION="${1:-0.1.0}"
ARCHITECTURE="amd64"
PACKAGE_NAME="hemis"
MAINTAINER="Joel Reymont <18791+joelreymont@users.noreply.github.com>"
DESCRIPTION="Second brain for code with semantic notes linked to AST elements"
HOMEPAGE="https://github.com/joelreymont/hemis"

# Paths
BUILD_DIR="${PROJECT_ROOT}/build/deb"
PACKAGE_DIR="${BUILD_DIR}/${PACKAGE_NAME}_${VERSION}_${ARCHITECTURE}"
DEBIAN_DIR="${PACKAGE_DIR}/DEBIAN"
DIST_DIR="${PROJECT_ROOT}/dist"
DEB_FILE="${DIST_DIR}/${PACKAGE_NAME}_${VERSION}_${ARCHITECTURE}.deb"

echo -e "${GREEN}Creating Debian package for Hemis v${VERSION}${NC}"
echo ""

# Check requirements
command -v dpkg-deb >/dev/null 2>&1 || {
    echo -e "${RED}Error: dpkg-deb is required but not installed.${NC}" >&2
    echo "Install with: sudo apt-get install dpkg-dev"
    exit 1
}

# Clean previous build
if [ -d "$BUILD_DIR" ]; then
    echo "Cleaning previous build..."
    rm -rf "$BUILD_DIR"
fi

# Create directory structure
echo "Creating package structure..."
mkdir -p "$DEBIAN_DIR"
mkdir -p "$PACKAGE_DIR/usr/bin"
mkdir -p "$PACKAGE_DIR/usr/share/hemis"
mkdir -p "$PACKAGE_DIR/usr/share/applications"
mkdir -p "$PACKAGE_DIR/usr/share/icons/hicolor/256x256/apps"
mkdir -p "$PACKAGE_DIR/usr/share/icons/hicolor/128x128/apps"
mkdir -p "$PACKAGE_DIR/usr/share/icons/hicolor/64x64/apps"
mkdir -p "$PACKAGE_DIR/usr/share/doc/${PACKAGE_NAME}"
mkdir -p "$PACKAGE_DIR/usr/share/man/man1"
mkdir -p "$PACKAGE_DIR/etc/hemis"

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
cp packages/backend-v2/hemis-backend "$PACKAGE_DIR/usr/share/hemis/"

# Copy frontend build
echo "Copying frontend build..."
cp -r packages/ui-v2/dist "$PACKAGE_DIR/usr/share/hemis/public"

# Create launcher script
echo "Creating launcher script..."
cat > "$PACKAGE_DIR/usr/bin/hemis" <<'LAUNCHER_EOF'
#!/bin/bash
# Hemis launcher script

HEMIS_DIR="/usr/share/hemis"
HEMIS_BACKEND="${HEMIS_DIR}/hemis-backend"

# Set environment variables
export HEMIS_STATIC="${HEMIS_DIR}/public"
export HEMIS_PORT="${HEMIS_PORT:-7777}"
export HEMIS_HOST="${HEMIS_HOST:-localhost}"

# Start backend server
exec "${HEMIS_BACKEND}" "$@"
LAUNCHER_EOF

chmod +x "$PACKAGE_DIR/usr/bin/hemis"

# Copy desktop file
echo "Copying desktop integration..."
if [ -f "deployment/hemis.desktop" ]; then
    cp deployment/hemis.desktop "$PACKAGE_DIR/usr/share/applications/"
fi

# Copy icons
echo "Copying icons..."
if [ -f "resources/icons/hemis-256.png" ]; then
    cp resources/icons/hemis-256.png "$PACKAGE_DIR/usr/share/icons/hicolor/256x256/apps/hemis.png"
fi
if [ -f "resources/icons/hemis-128.png" ]; then
    cp resources/icons/hemis-128.png "$PACKAGE_DIR/usr/share/icons/hicolor/128x128/apps/hemis.png"
fi
if [ -f "resources/icons/hemis-64.png" ]; then
    cp resources/icons/hemis-64.png "$PACKAGE_DIR/usr/share/icons/hicolor/64x64/apps/hemis.png"
fi

# Copy documentation
echo "Copying documentation..."
cp README.md "$PACKAGE_DIR/usr/share/doc/${PACKAGE_NAME}/" 2>/dev/null || true
cp LICENSE "$PACKAGE_DIR/usr/share/doc/${PACKAGE_NAME}/" 2>/dev/null || true
cp GETTING_STARTED_V2.md "$PACKAGE_DIR/usr/share/doc/${PACKAGE_NAME}/" 2>/dev/null || true

# Create sample configuration
echo "Creating sample configuration..."
cat > "$PACKAGE_DIR/etc/hemis/config.json" <<'CONFIG_EOF'
{
  "server": {
    "port": 7777,
    "host": "localhost",
    "maxConnections": 100
  },
  "database": {
    "path": "~/.hemis/hemis.db",
    "backupInterval": 3600,
    "backupCount": 7
  },
  "logging": {
    "level": "info",
    "file": "~/.hemis/logs/hemis.log",
    "maxSize": 10485760,
    "maxFiles": 5
  },
  "ui": {
    "theme": "dark",
    "autoSave": true
  },
  "performance": {
    "cacheSize": 1000,
    "enableCaching": true
  }
}
CONFIG_EOF

# Create control file
echo "Creating DEBIAN/control..."
cat > "$DEBIAN_DIR/control" <<CONTROL_EOF
Package: ${PACKAGE_NAME}
Version: ${VERSION}
Section: devel
Priority: optional
Architecture: ${ARCHITECTURE}
Depends: libc6 (>= 2.31), zlib1g (>= 1:1.2.11)
Maintainer: ${MAINTAINER}
Homepage: ${HOMEPAGE}
Description: ${DESCRIPTION}
 Hemis is a second brain for code that allows you to attach semantic notes
 to AST (Abstract Syntax Tree) elements in your codebase. It features:
 .
  - Semantic note attachments to code elements
  - Full-text and AST-based search
  - Tag hierarchies for organization
  - JSON-RPC API
  - Modern web UI with Monaco editor
  - SQLite database for persistence
CONTROL_EOF

# Calculate installed size
INSTALLED_SIZE=$(du -sk "$PACKAGE_DIR" | cut -f1)
echo "Installed-Size: ${INSTALLED_SIZE}" >> "$DEBIAN_DIR/control"

# Create postinst script
echo "Creating DEBIAN/postinst..."
cat > "$DEBIAN_DIR/postinst" <<'POSTINST_EOF'
#!/bin/bash
set -e

# Update desktop database
if command -v update-desktop-database >/dev/null 2>&1; then
    update-desktop-database -q
fi

# Update icon cache
if command -v gtk-update-icon-cache >/dev/null 2>&1; then
    gtk-update-icon-cache -f -t /usr/share/icons/hicolor 2>/dev/null || true
fi

exit 0
POSTINST_EOF

chmod 755 "$DEBIAN_DIR/postinst"

# Create postrm script
echo "Creating DEBIAN/postrm..."
cat > "$DEBIAN_DIR/postrm" <<'POSTRM_EOF'
#!/bin/bash
set -e

if [ "$1" = "purge" ]; then
    # Remove user data (optional - commented out by default)
    # rm -rf /home/*/.hemis
    # rm -rf /home/*/.config/hemis
    :
fi

# Update desktop database
if command -v update-desktop-database >/dev/null 2>&1; then
    update-desktop-database -q
fi

# Update icon cache
if command -v gtk-update-icon-cache >/dev/null 2>&1; then
    gtk-update-icon-cache -f -t /usr/share/icons/hicolor 2>/dev/null || true
fi

exit 0
POSTRM_EOF

chmod 755 "$DEBIAN_DIR/postrm"

# Create copyright file
echo "Creating copyright..."
cat > "$PACKAGE_DIR/usr/share/doc/${PACKAGE_NAME}/copyright" <<COPYRIGHT_EOF
Format: https://www.debian.org/doc/packaging-manuals/copyright-format/1.0/
Upstream-Name: hemis
Upstream-Contact: ${MAINTAINER}
Source: ${HOMEPAGE}

Files: *
Copyright: 2024 Joel Reymont
License: TBD
 License information to be determined.
COPYRIGHT_EOF

# Set permissions
echo "Setting permissions..."
find "$PACKAGE_DIR" -type d -exec chmod 755 {} \;
find "$PACKAGE_DIR" -type f -exec chmod 644 {} \;
chmod 755 "$PACKAGE_DIR/usr/bin/hemis"
chmod 755 "$PACKAGE_DIR/usr/share/hemis/hemis-backend"

# Build package
echo "Building DEB package..."
mkdir -p "$DIST_DIR"

if command -v fakeroot >/dev/null 2>&1; then
    fakeroot dpkg-deb --build "$PACKAGE_DIR" "$DEB_FILE"
else
    dpkg-deb --build "$PACKAGE_DIR" "$DEB_FILE"
fi

# Verify package
echo ""
echo "Verifying package..."
dpkg-deb --info "$DEB_FILE"
echo ""
dpkg-deb --contents "$DEB_FILE" | head -20

# Calculate package size
PACKAGE_SIZE=$(du -h "$DEB_FILE" | cut -f1)

echo ""
echo -e "${GREEN}✓ Debian package created successfully!${NC}"
echo ""
echo "Package: $DEB_FILE"
echo "Size: $PACKAGE_SIZE"
echo ""
echo "To install:"
echo "  sudo dpkg -i $DEB_FILE"
echo "  sudo apt-get install -f  # Install dependencies if needed"
echo ""
echo "To remove:"
echo "  sudo apt-get remove ${PACKAGE_NAME}"
echo ""
