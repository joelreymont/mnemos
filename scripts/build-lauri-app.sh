#!/usr/bin/env bash
# build-lauri-app.sh - Package Hemis using the Lauri host (WKWebView)

set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_ROOT="$(cd "$SCRIPT_DIR/.." && pwd)"
UI_DIR="$PROJECT_ROOT/packages/ui"
BACKEND_DIR="$PROJECT_ROOT/packages/backend"
LAURI_DIR="$PROJECT_ROOT/packages/lauri"
DIST_DIR="$PROJECT_ROOT/dist-lauri"
APP_NAME="Hemis"
APP_DIR="$DIST_DIR/$APP_NAME.app"
RESOURCES_DIR="$APP_DIR/Contents/Resources"
MACOS_DIR="$APP_DIR/Contents/MacOS"

echo "[INFO] Building Hemis (Lauri host)..."

# Build backend binary (always rebuild to pick up latest changes; set SKIP_BACKEND_BUILD=1 to skip)
if [ "${SKIP_BACKEND_BUILD:-0}" != "1" ]; then
  echo "[INFO] Building backend binary..."
  (cd "$BACKEND_DIR" && sbcl --non-interactive --load build-binary.lisp)
else
  echo "[INFO] Skipping backend build (SKIP_BACKEND_BUILD=1)"
fi

# Build UI bundle
echo "[INFO] Building UI bundle..."
(cd "$UI_DIR" && npm install --silent && npm run build)

# Clean output
rm -rf "$APP_DIR"
mkdir -p "$RESOURCES_DIR" "$MACOS_DIR"

# Copy UI dist
echo "[INFO] Copying UI dist..."
mkdir -p "$RESOURCES_DIR/ui-dist"
cp -R "$UI_DIR/dist/" "$RESOURCES_DIR/ui-dist/"

# Copy backend binary
echo "[INFO] Copying backend binary..."
mkdir -p "$RESOURCES_DIR/backend"
cp "$BACKEND_DIR/hemis-backend" "$RESOURCES_DIR/backend/"
chmod +x "$RESOURCES_DIR/backend/hemis-backend"

# Copy Lauri host and sources
echo "[INFO] Copying Lauri host..."
mkdir -p "$RESOURCES_DIR/lauri"
cp -R "$LAURI_DIR/"* "$RESOURCES_DIR/lauri/"

# Info.plist
cat > "$APP_DIR/Contents/Info.plist" <<'PLIST'
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
<dict>
  <key>CFBundleName</key><string>Hemis</string>
  <key>CFBundleDisplayName</key><string>Hemis</string>
  <key>CFBundleIdentifier</key><string>ai.hemis.app</string>
  <key>CFBundleVersion</key><string>0.1.0</string>
  <key>CFBundleShortVersionString</key><string>0.1.0</string>
  <key>CFBundleExecutable</key><string>hemis</string>
  <key>LSMinimumSystemVersion</key><string>10.15</string>
</dict>
</plist>
PLIST

# Launcher
cat > "$MACOS_DIR/hemis" <<'LAUNCH'
#!/usr/bin/env bash
set -euo pipefail
BIN_DIR="$(cd "$(dirname "$0")" && pwd)"
APP_ROOT="$(cd "$BIN_DIR/.." && pwd)"
RESOURCES="$APP_ROOT/Resources"

export HEMIS_UI_DIST="$RESOURCES/ui-dist/index.html"
export HEMIS_BACKEND_BIN="$RESOURCES/backend/hemis-backend"

cd "$RESOURCES/lauri"
exec sbcl --noinform --load hemis-app.lisp
LAUNCH
chmod +x "$MACOS_DIR/hemis"

echo "[INFO] Lauri app built at $APP_DIR"
