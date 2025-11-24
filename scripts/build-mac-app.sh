#!/usr/bin/env bash
# build-mac-app.sh - Build Hemis as a Mac application

set -e

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_ROOT="$(cd "$SCRIPT_DIR/.." && pwd)"
BACKEND_DIR="$PROJECT_ROOT/packages/backend"
UI_DIR="$PROJECT_ROOT/packages/ui"

# Colors
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
RED='\033[0;31m'
NC='\033[0m'

log_info() {
    echo -e "${GREEN}[INFO]${NC} $1"
}

log_warn() {
    echo -e "${YELLOW}[WARN]${NC} $1"
}

log_error() {
    echo -e "${RED}[ERROR]${NC} $1"
}

log_info "Building Hemis Mac Application..."
log_info "=================================="

# Step 1: Build backend binary
log_info ""
log_info "Step 1/4: Building backend binary..."
cd "$BACKEND_DIR"

if [ -f "hemis-backend" ]; then
    log_warn "Backend binary already exists. Skipping build."
    log_warn "Delete hemis-backend to rebuild."
else
    log_info "Compiling standalone SBCL executable..."
    sbcl --non-interactive --load build-binary.lisp

    if [ ! -f "hemis-backend" ]; then
        log_error "Backend binary was not created!"
        exit 1
    fi

    chmod +x hemis-backend
    log_info "Backend binary created: $(ls -lh hemis-backend | awk '{print $5}')"
fi

# Step 2: Build frontend
log_info ""
log_info "Step 2/4: Building React frontend..."
cd "$UI_DIR"

log_info "Installing dependencies (if needed)..."
npm install --silent

log_info "Building production frontend..."
npm run build

if [ ! -d "dist" ]; then
    log_error "Frontend build failed - dist directory not created!"
    exit 1
fi

log_info "Frontend built successfully"

# Step 3: Create icon (if not exists)
log_info ""
log_info "Step 3/4: Checking for application icon..."

if [ ! -f "build/icon.icns" ]; then
    log_warn "No icon found at build/icon.icns"
    log_warn "Creating a placeholder icon..."

    # Create a simple colored icon
    mkdir -p build/icon.iconset
    for size in 16 32 64 128 256 512 1024; do
        sips -z $size $size "$SCRIPT_DIR/../packages/ui/public/favicon.svg" \
            --out "build/icon.iconset/icon_${size}x${size}.png" 2>/dev/null || true
    done

    if [ -d "build/icon.iconset" ]; then
        iconutil -c icns build/icon.iconset -o build/icon.icns 2>/dev/null || true
        rm -rf build/icon.iconset

        if [ -f "build/icon.icns" ]; then
            log_info "Placeholder icon created"
        else
            log_warn "Could not create icon. App will use default Electron icon."
        fi
    fi
else
    log_info "Icon found: build/icon.icns"
fi

# Step 4: Build Mac app
log_info ""
log_info "Step 4/4: Packaging Mac application..."

log_info "Running electron-builder..."
npm run electron:build:mac

# Resolve output directory (electron-builder may emit mac-arm64)
APP_ROOT="dist-electron"
APP_DIR="$APP_ROOT/mac"
if [ ! -d "$APP_DIR" ] && [ -d "$APP_ROOT/mac-arm64" ]; then
    APP_DIR="$APP_ROOT/mac-arm64"
fi

if [ -d "$APP_DIR" ]; then
    log_info ""
    log_info "=================================="
    log_info "✅ Build Complete!"
    log_info "=================================="
    log_info ""
    log_info "Application:"
    ls -lh "$APP_DIR"/*.app 2>/dev/null || ls -d "$APP_DIR"/*.app
    log_info ""

    if ls "$APP_ROOT"/Hemis-*-mac*.zip >/dev/null 2>&1; then
        log_info "ZIP Archive:"
        ls -lh "$APP_ROOT"/Hemis-*-mac*.zip
        log_info ""
    fi

    if ls "$APP_ROOT"/Hemis-*.dmg >/dev/null 2>&1; then
        log_info "DMG Installer:"
        ls -lh "$APP_ROOT"/Hemis-*.dmg
        log_info ""
    fi

    log_info "To run the app:"
    log_info "  open $APP_DIR/Hemis.app"
    log_info ""
    log_info "To install:"
    log_info "  cp -r $APP_DIR/Hemis.app /Applications/"
else
    log_error "Build failed - app not found in dist-electron/mac or dist-electron/mac-arm64"
    exit 1
fi
