# macOS Application Bundle Plan

**Goal:** Create a proper macOS application bundle (Hemis.app) with a single SBCL binary as the default make target.

## Overview

Package Hemis v2 as a native macOS application with:
- Single SBCL binary containing all backend code
- Bundled frontend static files
- Proper macOS app bundle structure
- Easy distribution and installation

## macOS App Bundle Structure

```
Hemis.app/
├── Contents/
│   ├── Info.plist              # App metadata (name, version, icon, etc.)
│   ├── MacOS/
│   │   └── hemis               # Standalone SBCL binary
│   ├── Resources/
│   │   ├── static/             # Frontend build output
│   │   │   ├── index.html
│   │   │   └── assets/
│   │   │       ├── index-*.js
│   │   │       └── index-*.css
│   │   ├── hemis.icns          # App icon (optional, future)
│   │   └── database/           # Default database location (optional)
│   └── PkgInfo                 # App type identifier
```

## Implementation Steps

### Phase 1: SBCL Binary Creation

**File:** `packages/backend-v2/build-binary.lisp`

**Purpose:** Create standalone executable with SBCL's `save-lisp-and-die`

**Key Features:**
1. Load all Hemis v2 dependencies via Quicklisp
2. Define `main` function as entry point
3. Parse command-line arguments (--help, --version)
4. Read environment variables (HEMIS_PORT, HEMIS_DB, HEMIS_STATIC)
5. Initialize database
6. Start HTTP server with static file serving
7. Handle Ctrl+C gracefully
8. Save compressed binary

**Entry Point Behavior:**
```lisp
(defun main ()
  ;; 1. Parse CLI args
  ;; 2. Read env vars (PORT, DB, STATIC_DIR)
  ;; 3. Init database
  ;; 4. Start HTTP server
  ;; 5. Print status
  ;; 6. Wait for interrupt
  ;; 7. Cleanup and exit)
```

**Build Command:**
```bash
cd packages/backend-v2
sbcl --load build-binary.lisp
# Outputs: hemis binary (~50-100 MB compressed)
```

### Phase 2: macOS App Bundle Creation

**File:** `scripts/build-macos-app.sh`

**Purpose:** Create proper .app bundle structure

**Steps:**
1. Create directory structure
2. Build SBCL binary
3. Build frontend
4. Copy binary to Contents/MacOS/
5. Copy frontend to Contents/Resources/static/
6. Generate Info.plist
7. Generate PkgInfo
8. Set executable permissions
9. Create DMG (optional, future)

**Script Pseudocode:**
```bash
#!/bin/bash
# 1. Clean previous build
rm -rf dist/Hemis.app

# 2. Create bundle structure
mkdir -p dist/Hemis.app/Contents/{MacOS,Resources/static}

# 3. Build backend binary
cd packages/backend-v2
sbcl --load build-binary.lisp
mv hemis ../../dist/Hemis.app/Contents/MacOS/

# 4. Build frontend
cd ../ui-v2
npm run build
cp -r dist/* ../../dist/Hemis.app/Contents/Resources/static/

# 5. Create Info.plist and PkgInfo
# 6. Set permissions
chmod +x dist/Hemis.app/Contents/MacOS/hemis

# 7. Codesign (optional, requires dev account)
```

### Phase 3: Info.plist Configuration

**File:** `scripts/Info.plist.template`

**Purpose:** macOS application metadata

**Contents:**
```xml
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN"
  "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
<dict>
    <key>CFBundleName</key>
    <string>Hemis</string>

    <key>CFBundleDisplayName</key>
    <string>Hemis</string>

    <key>CFBundleIdentifier</key>
    <string>com.hemis.app</string>

    <key>CFBundleVersion</key>
    <string>2.0.0</string>

    <key>CFBundleShortVersionString</key>
    <string>2.0.0</string>

    <key>CFBundlePackageType</key>
    <string>APPL</string>

    <key>CFBundleExecutable</key>
    <string>hemis</string>

    <key>LSMinimumSystemVersion</key>
    <string>10.13</string>

    <key>NSHighResolutionCapable</key>
    <true/>

    <key>LSApplicationCategoryType</key>
    <string>public.app-category.developer-tools</string>

    <key>CFBundleInfoDictionaryVersion</key>
    <string>6.0</string>
</dict>
</plist>
```

### Phase 4: PkgInfo File

**File:** Created in bundle

**Purpose:** Quick app type identification

**Contents:**
```
APPL????
```

### Phase 5: Makefile Integration

**File:** `Makefile`

**Changes:**
1. Add `app` target to build macOS bundle
2. Make `app` the default target (change `.DEFAULT_GOAL`)
3. Add `app-clean` to clean build artifacts
4. Add `app-run` to test the app locally

**New Targets:**
```makefile
.DEFAULT_GOAL := app

app: ## Build macOS application bundle
	@echo "$(CYAN)Building Hemis.app...$(NC)"
	./scripts/build-macos-app.sh
	@echo "$(GREEN)✓ Hemis.app built successfully$(NC)"
	@echo "Location: dist/Hemis.app"

app-run: app ## Build and run the macOS app
	@echo "$(CYAN)Starting Hemis.app...$(NC)"
	open dist/Hemis.app

app-clean: ## Clean macOS app build artifacts
	@echo "$(CYAN)Cleaning app build...$(NC)"
	rm -rf dist/Hemis.app
	rm -f packages/backend-v2/hemis
	@echo "$(GREEN)✓ App build cleaned$(NC)"

install-sbcl-deps: check-sbcl ## Install SBCL dependencies for building
	@echo "$(CYAN)Installing SBCL dependencies...$(NC)"
	sbcl --eval '(ql:quickload :hemis-v2 :silent t)' --quit
	@echo "$(GREEN)✓ Dependencies installed$(NC)"
```

### Phase 6: Backend HTTP Server Updates

**File:** `packages/backend-v2/src/api/http-server.lisp`

**Changes:**
1. Add static file serving from configurable directory
2. Serve index.html as fallback for SPA routing
3. Support HEMIS_STATIC environment variable

**Pseudocode:**
```lisp
(defun start-http-server (&key (port 7777) (static-dir nil))
  ;; 1. Set up Hunchentoot acceptor
  ;; 2. Add static file handler for /
  ;; 3. Add API handler for /api
  ;; 4. Add health check for /health
  ;; 5. Start acceptor
  )

(defun serve-static-file (path static-dir)
  ;; 1. Resolve file path
  ;; 2. Check if exists
  ;; 3. Return file or index.html for SPA
  )
```

## Build Requirements

### Development Machine (macOS)
- ✅ SBCL 2.2.9+
- ✅ Quicklisp installed
- ✅ Node.js 18+ and npm
- ✅ Hemis v2 dependencies installed

### CI/CD (GitHub Actions, etc.)
- Use macOS runner (macos-latest)
- Install SBCL via Homebrew
- Install Quicklisp
- Install dependencies
- Build app
- Create DMG (optional)
- Upload as artifact

## Distribution Options

### Option 1: Direct .app Distribution
- Zip Hemis.app → hemis-v2.0.0-macos.zip
- Users download, unzip, drag to Applications
- **Issue:** macOS Gatekeeper will block unsigned apps

### Option 2: Code Signing (Recommended)
- Requires Apple Developer Account ($99/year)
- Sign with `codesign`
- Notarize with Apple
- Users can open without warnings

### Option 3: DMG Distribution
- Create disk image with Hemis.app
- Add Applications symlink for drag-to-install
- Can be signed and notarized

### Option 4: Homebrew Cask (Future)
- Package as Homebrew formula
- Easy installation: `brew install --cask hemis`

## Usage Scenarios

### Scenario 1: Direct Launch
```bash
# Double-click Hemis.app in Finder
# or
open /Applications/Hemis.app
# App starts on http://localhost:7777
# Browser opens automatically (future enhancement)
```

### Scenario 2: Command Line
```bash
# Run with custom port
HEMIS_PORT=8080 /Applications/Hemis.app/Contents/MacOS/hemis

# Run with custom database
HEMIS_DB=/path/to/my-notes.db /Applications/Hemis.app/Contents/MacOS/hemis

# Show help
/Applications/Hemis.app/Contents/MacOS/hemis --help

# Show version
/Applications/Hemis.app/Contents/MacOS/hemis --version
```

### Scenario 3: Developer Mode
```bash
# Use make targets
make app          # Build the app
make app-run      # Build and run
make app-clean    # Clean build

# Manual build
cd packages/backend-v2
sbcl --load build-binary.lisp
./hemis
```

## Testing Plan

### Test 1: Binary Build
```bash
cd packages/backend-v2
sbcl --load build-binary.lisp
# Expected: hemis binary created (~50-100 MB)
./hemis --version
# Expected: Version info printed
./hemis --help
# Expected: Help text printed
```

### Test 2: App Bundle Build
```bash
make app
# Expected: Hemis.app created in dist/
ls -la dist/Hemis.app/Contents/
# Expected: MacOS/ and Resources/ directories exist
file dist/Hemis.app/Contents/MacOS/hemis
# Expected: Mach-O 64-bit executable
```

### Test 3: App Functionality
```bash
make app-run
# Expected: App starts, server runs on 7777
curl http://localhost:7777/health
# Expected: {"status":"ok"}
open http://localhost:7777
# Expected: Frontend UI loads in browser
```

### Test 4: Static Files
```bash
# Check frontend files copied
ls dist/Hemis.app/Contents/Resources/static/
# Expected: index.html, assets/
curl http://localhost:7777/
# Expected: HTML content from index.html
```

## File Checklist

- [ ] `packages/backend-v2/build-binary.lisp` - Binary builder
- [ ] `scripts/build-macos-app.sh` - App bundle builder
- [ ] `scripts/Info.plist.template` - App metadata
- [ ] `Makefile` - Updated with app targets
- [ ] `packages/backend-v2/src/api/http-server.lisp` - Static file serving
- [ ] `MACOS_APP_PLAN.md` - This file
- [ ] `SESSION_CONTEXT.md` - Updated with Phase 5

## Success Criteria

✅ **Criteria 1:** `make app` builds Hemis.app without errors
✅ **Criteria 2:** App bundle has correct structure (Info.plist, binary, static files)
✅ **Criteria 3:** Double-clicking Hemis.app starts the server
✅ **Criteria 4:** Opening http://localhost:7777 shows the UI
✅ **Criteria 5:** App responds to --help and --version flags
✅ **Criteria 6:** App can be stopped with Ctrl+C cleanly
✅ **Criteria 7:** App is self-contained (no external dependencies needed)

## Timeline

1. **Phase 1-3** (Binary + Bundle + Metadata): 30 minutes
2. **Phase 4-5** (Makefile + Server Updates): 20 minutes
3. **Phase 6** (Testing): 10 minutes
4. **Total:** ~1 hour

## Future Enhancements

- Add app icon (hemis.icns)
- Auto-open browser on launch
- Code signing and notarization
- DMG creation with custom background
- Homebrew Cask formula
- Auto-updater
- Dock icon badge with notification count
- Menu bar app mode
- Multiple database profiles

## Notes

- Binary size: SBCL binaries are 50-100 MB due to runtime inclusion
- First launch may be slow due to database initialization
- App stores data in `~/Library/Application Support/Hemis/` (future)
- Logs go to console (can be viewed with Console.app)

---

**Status:** Planning complete, ready to implement
**Next:** Update SESSION_CONTEXT.md and begin implementation
