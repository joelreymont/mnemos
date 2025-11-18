# Hemis macOS Application

Build and run Hemis as a native macOS application bundle.

## Quick Start

```bash
# Build the app (default target)
make

# Run the app
make app-run

# Or open manually
open dist/Hemis.app
```

The app will start on http://localhost:7777. Open this URL in your browser to use Hemis.

## Requirements

- **SBCL** 2.2.9+ - `brew install sbcl`
- **Quicklisp** - https://www.quicklisp.org/beta/
- **Node.js** 18+ and npm - `brew install node`

## Building

### Default Build (macOS App Bundle)

```bash
make
```

This creates `dist/Hemis.app` with the following structure:

```
Hemis.app/
├── Contents/
│   ├── Info.plist              # App metadata
│   ├── MacOS/
│   │   └── hemis               # SBCL binary (~50-100 MB)
│   └── Resources/
│       └── static/             # Frontend files
│           ├── index.html
│           └── assets/
```

### Clean Build

```bash
make app-clean   # Clean previous builds
make             # Build fresh
```

## Running

### Option 1: Double-click

```bash
open dist/Hemis.app
```

Or double-click `Hemis.app` in Finder.

### Option 2: Command Line

```bash
# Run directly
dist/Hemis.app/Contents/MacOS/hemis

# With custom port
HEMIS_PORT=8080 dist/Hemis.app/Contents/MacOS/hemis

# With custom database
HEMIS_DB=/path/to/notes.db dist/Hemis.app/Contents/MacOS/hemis
```

### Option 3: Make Target

```bash
make app-run
```

## Environment Variables

| Variable | Description | Default |
|----------|-------------|---------|
| `HEMIS_PORT` | Server port | 7777 |
| `HEMIS_DB` | Database file path | hemis.db |
| `HEMIS_STATIC` | Static files directory | (app bundle Resources/static) |

## Development Mode

For development with hot reload:

```bash
make develop
```

This starts:
- Backend server on http://localhost:7777 (auto-restart on code changes with REPL)
- Frontend dev server on http://localhost:3000 (auto-reload on file changes)

Press Ctrl+C to stop.

## Command Line Options

```bash
# Show help
dist/Hemis.app/Contents/MacOS/hemis --help

# Show version
dist/Hemis.app/Contents/MacOS/hemis --version
```

## App Bundle Details

### Binary Size

The SBCL binary is 50-100 MB compressed due to including the full Common Lisp runtime. This is normal for SBCL applications.

### First Launch

The first launch may take a few seconds to initialize the database.

### Data Storage

By default, data is stored in `hemis.db` in the current directory. You can customize this with the `HEMIS_DB` environment variable.

### Logs

When running from the command line, logs are output to stdout. When running as a GUI app, logs can be viewed in Console.app.

## Distribution

### Option 1: Zip the App Bundle

```bash
cd dist
zip -r Hemis-v2.0.0-macos.zip Hemis.app
```

Recipients can unzip and drag to `/Applications`.

**Note:** macOS Gatekeeper will block unsigned apps. Recipients will need to right-click → Open the first time.

### Option 2: Code Signing (Recommended)

Requires Apple Developer Account ($99/year):

```bash
# Sign the app
codesign --deep --force --verify --verbose \
         --sign "Developer ID Application: Your Name" \
         dist/Hemis.app

# Verify signature
codesign --verify --deep --strict --verbose=2 dist/Hemis.app
spctl -a -t exec -vv dist/Hemis.app
```

### Option 3: Notarization (Best)

After code signing:

```bash
# Create a zip
ditto -c -k --keepParent dist/Hemis.app Hemis.app.zip

# Submit for notarization
xcrun notarytool submit Hemis.app.zip \
    --apple-id "your@email.com" \
    --team-id "TEAM_ID" \
    --wait

# Staple the notarization
xcrun stapler staple dist/Hemis.app
```

## Troubleshooting

### "SBCL not found"

```bash
brew install sbcl
```

### "Quicklisp not found"

Install Quicklisp:

```bash
curl -O https://beta.quicklisp.org/quicklisp.lisp
sbcl --load quicklisp.lisp
# In REPL:
(quicklisp-quickstart:install)
(ql:add-to-init-file)
(quit)
```

### "npm not found"

```bash
brew install node
```

### Port 7777 already in use

```bash
# Stop the backend
make stop-backend

# Or use a different port
HEMIS_PORT=8080 make app-run
```

### App won't open (macOS Gatekeeper)

Right-click the app → Open → Open anyway

Or disable Gatekeeper temporarily:

```bash
sudo spctl --master-disable  # Disable
# Open the app
sudo spctl --master-enable   # Re-enable
```

### Build fails

```bash
# Clean and retry
make app-clean
make install-backend  # Reinstall dependencies
make                  # Build again
```

## Makefile Targets

### Application

```bash
make                    # Build Hemis.app (default)
make app                # Build Hemis.app (explicit)
make app-run            # Build and run
make app-clean          # Clean build artifacts
```

### Development

```bash
make develop            # Start dev mode (hot reload)
make dev                # Start dev mode (alias)
make dev-frontend       # Frontend dev server only
make start-backend      # Backend server only (foreground)
make start-backend-bg   # Backend server only (background)
make stop-backend       # Stop backend server
make stop-dev           # Stop development environment
```

### Testing

```bash
make quick-test         # Structure + type check (~10s)
make test               # All available tests (~30s)
make test-backend       # Backend unit tests (requires SBCL)
make validate-backend   # Backend structure check
make check-types        # TypeScript type check
```

### Build

```bash
make frontend           # Build frontend only
make build              # Build all packages
make clean              # Clean build artifacts
```

### Utilities

```bash
make status             # Show project status
make info               # Show project information
make help               # Show all commands
```

## Architecture

```
┌─────────────────────────────────────────┐
│         Hemis.app Bundle                │
├─────────────────────────────────────────┤
│  Contents/MacOS/hemis (SBCL binary)     │
│  ┌───────────────────────────────────┐  │
│  │  Common Lisp Backend              │  │
│  │  - HTTP Server (Hunchentoot)      │  │
│  │  - JSON-RPC API                   │  │
│  │  - SQLite Database                │  │
│  │  - Static File Serving            │  │
│  └───────────────────────────────────┘  │
│                                          │
│  Contents/Resources/static/              │
│  ┌───────────────────────────────────┐  │
│  │  React Frontend                   │  │
│  │  - Monaco Editor                  │  │
│  │  - Note Browser                   │  │
│  │  - File Browser                   │  │
│  └───────────────────────────────────┘  │
└─────────────────────────────────────────┘

User accesses: http://localhost:7777
```

## Features

- ✅ Single-binary distribution
- ✅ Self-contained (includes all dependencies)
- ✅ Proper macOS app bundle structure
- ✅ Static file serving (frontend integrated)
- ✅ Command-line options (--help, --version)
- ✅ Environment variable configuration
- ✅ Graceful shutdown (Ctrl+C handling)
- ✅ Development mode with hot reload

## Future Enhancements

- [ ] App icon (hemis.icns)
- [ ] Auto-open browser on launch
- [ ] Menu bar integration
- [ ] DMG installer with custom background
- [ ] Code signing and notarization automation
- [ ] Homebrew Cask formula
- [ ] Auto-updater
- [ ] Multiple database profiles
- [ ] Preferences UI

## See Also

- [MACOS_APP_PLAN.md](MACOS_APP_PLAN.md) - Detailed implementation plan
- [GETTING_STARTED_V2.md](GETTING_STARTED_V2.md) - General getting started guide
- [HEADLESS_TESTING.md](HEADLESS_TESTING.md) - Testing documentation
- [INTEGRATION_GUIDE.md](INTEGRATION_GUIDE.md) - Full-stack integration guide

---

**Built with:** SBCL, Common Lisp, React, TypeScript, Hunchentoot, SQLite

**License:** [TBD]
