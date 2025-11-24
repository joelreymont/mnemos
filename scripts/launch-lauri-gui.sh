#!/usr/bin/env bash
# Launch Lauri app as a proper GUI application using open command

set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_ROOT="$(cd "$SCRIPT_DIR/.." && pwd)"

echo "[INFO] Launching Hemis Lauri app as GUI application..."

# Create a temporary app wrapper
TMP_APP="/tmp/HemisLauri.app"
rm -rf "$TMP_APP"
mkdir -p "$TMP_APP/Contents/MacOS"
mkdir -p "$TMP_APP/Contents/Resources"

# Create Info.plist
cat > "$TMP_APP/Contents/Info.plist" << 'EOF'
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
<dict>
    <key>CFBundleExecutable</key>
    <string>hemis-lauri</string>
    <key>CFBundleIdentifier</key>
    <string>com.hemis.lauri</string>
    <key>CFBundleName</key>
    <string>Hemis</string>
    <key>CFBundlePackageType</key>
    <string>APPL</string>
    <key>LSMinimumSystemVersion</key>
    <string>10.15</string>
    <key>NSHighResolutionCapable</key>
    <true/>
</dict>
</plist>
EOF

# Create launcher script
cat > "$TMP_APP/Contents/MacOS/hemis-lauri" << EOF
#!/usr/bin/env bash
cd "$PROJECT_ROOT/packages/lauri"
exec sbcl --noinform --disable-debugger --load hemis-app.lisp
EOF

chmod +x "$TMP_APP/Contents/MacOS/hemis-lauri"

# Launch using open command (this makes macOS treat it as a proper GUI app)
echo "[INFO] Opening app bundle..."
open "$TMP_APP"

echo "[INFO] App launched. Check your dock and windows."
