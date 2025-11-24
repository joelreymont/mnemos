# Hemis Mac App - Build & Run Guide

Complete guide for building and running Hemis as a native Mac application.

---

## Quick Start

### Option 1: Run Development App (Fastest)

**Best for development and testing:**

```bash
cd /Users/joel/Work/hemis/packages/ui
npm run electron:dev
```

This will:
- Start Vite dev server (hot reload enabled)
- Launch Electron with the frontend
- Start the backend automatically

**Pros:** Fast, hot reload, dev tools
**Cons:** Requires both dev servers running

### Option 2: Build Production App (One Command)

**Best for creating a distributable app:**

```bash
cd /Users/joel/Work/hemis
./scripts/build-mac-app.sh
```

This will:
1. Build backend binary (13MB standalone executable)
2. Build React frontend (production optimized)
3. Package everything into a Mac .app bundle
4. Create DMG installer and ZIP archive

**Output:** `packages/ui/dist-electron/mac/Hemis.app`

### Option 3: Manual Build (Step by Step)

See "Manual Build Process" below.

---

## Quick Run (Existing Build)

If you've already built the app:

```bash
# Run from build location
open packages/ui/dist-electron/mac/Hemis.app

# Or install to Applications
cp -r packages/ui/dist-electron/mac/Hemis.app /Applications/
open /Applications/Hemis.app
```

---

## Build Status Check

Check what's already built:

```bash
# Check backend binary
ls -lh packages/backend/hemis-backend
# Output: -rwxr-xr-x  1 joel  staff  13M Nov 21 18:16 hemis-backend

# Check if app exists
ls packages/ui/dist-electron/mac/*.app 2>/dev/null

# Check if DMG exists
ls packages/ui/dist-electron/*.dmg 2>/dev/null
```

---

## Full Build Process

### Prerequisites

1. **SBCL** (Common Lisp) - `brew install sbcl`
2. **Node.js 18+** - `brew install node`
3. **Electron dependencies** - Installed via npm

### Step 1: Build Backend Binary

```bash
cd packages/backend

# Delete old binary (optional, to force rebuild)
rm -f hemis-backend

# Build standalone executable
sbcl --non-interactive --load build-binary.lisp

# Verify it works
./hemis-backend &
sleep 2
curl http://127.0.0.1:7777/health
kill %1
```

**Result:** `packages/backend/hemis-backend` (13MB executable)

### Step 2: Build Frontend

```bash
cd packages/ui

# Install dependencies (first time)
npm install

# Build production frontend
npm run build

# Verify build
ls -la dist/
```

**Result:** `packages/ui/dist/` with optimized HTML/JS/CSS

### Step 3: Package Mac App

```bash
cd packages/ui

# Build .app bundle, DMG, and ZIP
npm run electron:build:mac

# Or just build the .app (no DMG)
npm run pack
```

**Result:**
- `dist-electron/mac/Hemis.app` - Mac application bundle
- `dist-electron/Hemis-0.1.0.dmg` - DMG installer
- `dist-electron/Hemis-0.1.0-mac.zip` - ZIP archive

### Step 4: Run or Install

```bash
# Run directly
open dist-electron/mac/Hemis.app

# Or install to Applications folder
cp -r dist-electron/mac/Hemis.app /Applications/
open /Applications/Hemis.app
```

---

## Build Script (Automated)

Use the build script for automated builds:

```bash
cd /Users/joel/Work/hemis
./scripts/build-mac-app.sh
```

The script handles:
- ✅ Checking for existing binaries
- ✅ Building backend if needed
- ✅ Installing npm dependencies
- ✅ Building frontend
- ✅ Creating icon (if missing)
- ✅ Packaging Mac app
- ✅ Creating DMG and ZIP
- ✅ Verification and output

---

## App Structure

When built, the app has this structure:

```
Hemis.app/
├── Contents/
│   ├── Info.plist              # App metadata
│   ├── MacOS/
│   │   └── Hemis               # Electron launcher
│   └── Resources/
│       ├── app.asar            # Frontend + Electron code
│       ├── backend/
│       │   └── hemis-backend   # Lisp backend binary
│       └── icon.icns           # App icon
```

The Electron process (`electron.cjs`):
1. Starts the `hemis-backend` binary
2. Waits for backend health check (http://127.0.0.1:7777/health)
3. Opens window with React frontend
4. Frontend connects to backend via JSON-RPC

---

## Development Workflow

### Hot Reload Development

```bash
# Terminal 1: Start Vite dev server
cd packages/ui
npm run dev

# Terminal 2: Start Electron (watches Vite)
npm run electron
```

### With Backend Changes

```bash
# Terminal 1: Run backend with script (auto-restarts)
./scripts/hemis-start.sh

# Terminal 2: Start frontend dev server
cd packages/ui
npm run dev

# Open browser or Electron
open http://localhost:5173
# OR
npm run electron
```

### Testing Electron Without Rebuild

If you change only the Electron code (`electron.cjs`):

```bash
cd packages/ui
npm run electron
```

No need to rebuild the entire app.

---

## Common Issues & Solutions

### Issue: Backend binary not found

**Error:** `Backend binary not found at: ...hemis-backend`

**Solution:**
```bash
cd packages/backend
sbcl --non-interactive --load build-binary.lisp
chmod +x hemis-backend
```

### Issue: Electron app won't open (Gatekeeper)

**Error:** "Hemis.app is damaged and can't be opened"

**Solution:**
```bash
# Remove quarantine attribute
xattr -cr dist-electron/mac/Hemis.app

# Or
sudo spctl --master-disable  # Disable Gatekeeper temporarily
```

### Issue: Backend port already in use

**Error:** `Port 7777 is already in use`

**Solution:**
```bash
# Kill existing backend
./scripts/hemis-stop.sh

# Or find and kill manually
lsof -ti:7777 | xargs kill -9
```

### Issue: Electron build fails

**Error:** `electron-builder failed`

**Solution:**
```bash
cd packages/ui

# Clean and reinstall
rm -rf node_modules dist dist-electron
npm install

# Rebuild
npm run electron:build:mac
```

### Issue: Icon missing

**Error:** `No icon found at build/icon.icns`

**Solution:**
The build script creates a placeholder automatically. For a custom icon:

```bash
cd packages/ui
mkdir -p build/icon.iconset

# Create PNG files at different sizes (16x16 to 1024x1024)
# Then convert to .icns:
iconutil -c icns build/icon.iconset -o build/icon.icns
```

---

## Environment Variables

The Electron app uses these environment variables:

```bash
# Port for backend server
HEMIS_SERVER_PORT=7777

# Host for backend server
HEMIS_SERVER_HOST=127.0.0.1

# Environment (development/production)
HEMIS_ENV=production

# Log level (debug/info/warn/error)
HEMIS_LOG_LEVEL=info

# Library paths (for tree-sitter)
DYLD_LIBRARY_PATH=/opt/homebrew/lib:/usr/local/lib
```

These are set automatically in `electron.cjs`.

---

## Distribution

### Create DMG Installer

```bash
cd packages/ui
npm run electron:build:mac

# Output: dist-electron/Hemis-0.1.0.dmg
```

**Features:**
- Drag-to-install interface
- Custom background
- Automatic /Applications link
- Compressed and notarized (if signed)

### Create ZIP Archive

```bash
# Built automatically with DMG
ls dist-electron/Hemis-0.1.0-mac.zip
```

**Use case:** Direct download from website

### Code Signing (Optional)

For distribution outside the App Store:

1. **Get Developer ID Certificate** from Apple
2. **Add to build config:**

```json
// In package.json
"mac": {
  "identity": "Developer ID Application: Your Name (TEAMID)",
  "hardenedRuntime": true,
  "gatekeeperAssess": false
}
```

3. **Sign during build:**
```bash
export CSC_NAME="Developer ID Application: Your Name"
npm run electron:build:mac
```

4. **Notarize:**
```bash
xcrun notarytool submit dist-electron/Hemis-0.1.0.dmg \
  --apple-id "your@email.com" \
  --team-id "TEAMID" \
  --password "app-specific-password"
```

---

## Size Optimization

Current sizes:
- Backend binary: **13 MB**
- Frontend bundle: **~200 KB** (gzipped)
- Electron framework: **~150 MB**
- **Total app size: ~165 MB**

To reduce size:

1. **Backend:** Already compressed with SBCL `:compression t`
2. **Frontend:** Already minified by Vite
3. **Electron:** Can't reduce much (framework requirement)

---

## Testing the Built App

### Automated Tests

```bash
# Test backend binary
packages/backend/hemis-backend &
sleep 2
curl http://127.0.0.1:7777/health
kill %1

# Test app launch
open -a "dist-electron/mac/Hemis.app" --wait-apps
```

### Manual Testing Checklist

- [ ] App launches without errors
- [ ] Backend starts automatically
- [ ] Frontend loads and connects
- [ ] Can browse files
- [ ] Can create notes
- [ ] Can search notes (Cmd+K)
- [ ] Can create new note (Cmd+N)
- [ ] App quits cleanly (backend stops)

---

## Advanced Configuration

### Custom Build Config

Edit `packages/ui/package.json` build section:

```json
"build": {
  "appId": "com.yourcompany.hemis",
  "productName": "Hemis",
  "directories": {
    "buildResources": "build",
    "output": "dist-electron"
  },
  // ... more config
}
```

### Backend Configuration

Edit `packages/backend/build-binary.lisp`:

```lisp
;; Change default port
(let ((port (parse-integer (or (uiop:getenv "HEMIS_SERVER_PORT") "8888")))
      ...)
```

---

## Next Steps

1. **For Development:**
   ```bash
   npm run electron:dev
   ```

2. **For Production Build:**
   ```bash
   ./scripts/build-mac-app.sh
   ```

3. **For Installation:**
   ```bash
   cp -r packages/ui/dist-electron/mac/Hemis.app /Applications/
   ```

4. **For Distribution:**
   - Use the DMG: `dist-electron/Hemis-0.1.0.dmg`
   - Or ZIP: `dist-electron/Hemis-0.1.0-mac.zip`

---

## Troubleshooting Resources

- **Electron Issues:** Check `packages/ui/electron.cjs` logs
- **Backend Issues:** Check `~/.hemis/logs/hemis.log`
- **Build Issues:** Check electron-builder logs in console
- **Runtime Issues:** Open DevTools in Electron (Cmd+Option+I)

---

## Quick Reference

```bash
# Build everything
./scripts/build-mac-app.sh

# Run dev mode
cd packages/ui && npm run electron:dev

# Run production build
open packages/ui/dist-electron/mac/Hemis.app

# Install to Applications
cp -r packages/ui/dist-electron/mac/Hemis.app /Applications/

# Clean and rebuild
rm -rf packages/backend/hemis-backend packages/ui/dist packages/ui/dist-electron
./scripts/build-mac-app.sh
```

---

**Need Help?** Check the logs:
- Backend: `tail -f ~/.hemis/logs/hemis.log`
- Electron: Look in the terminal output where you ran `electron`
- Frontend: Open DevTools (Cmd+Option+I in the app)
