# Hemis Development Guide

Complete guide for developing, building, and distributing Hemis.

## Table of Contents

- [Quick Start](#quick-start)
- [Development Workflow](#development-workflow)
- [Building](#building)
- [Code Signing & Distribution](#code-signing--distribution)
- [Platform-Specific](#platform-specific)
- [Troubleshooting](#troubleshooting)

## Quick Start

### Prerequisites

**Required:**
- **SBCL** 2.2.9+ - Common Lisp implementation
  - macOS: `brew install sbcl`
  - Linux: `sudo apt-get install sbcl`
- **Quicklisp** - Common Lisp package manager
  - Install from https://www.quicklisp.org/beta/
- **Node.js** 18+ and npm
  - macOS: `brew install node`
  - Linux: `sudo apt-get install nodejs npm`

**Optional (for distribution):**
- **Apple Developer Account** - For code signing/notarization (macOS)
- **Xcode Command Line Tools** - `xcode-select --install` (macOS)

### Initial Setup

```bash
# Clone the repository
git clone https://github.com/your-org/hemis.git
cd hemis

# Install dependencies
make install-backend   # Install Common Lisp dependencies
make install-frontend  # Install Node.js dependencies
```

## Development Workflow

### Development Mode (Recommended)

Start both backend and frontend in development mode with hot reload:

```bash
make develop
```

This starts:
- **Backend** on http://localhost:7777 (REPL-driven, auto-reload)
- **Frontend** on http://localhost:3000 (Vite dev server, hot reload)

Press `Ctrl+C` to stop both servers.

### Manual Development

Start services separately:

```bash
# Terminal 1: Backend
make start-backend-bg

# Terminal 2: Frontend
make dev-frontend

# Stop backend when done
make stop-backend
```

### Testing During Development

```bash
# Quick validation (structure + types)
make quick-test

# Full test suite
make test

# Backend tests only (requires SBCL)
make test-backend

# Type checking only
make check-types
```

### Making Changes

1. **Backend changes** (Common Lisp)
   - Edit files in `packages/backend-v2/src/`
   - If using REPL: Reload modified files
   - If using `make develop`: Backend auto-restarts

2. **Frontend changes** (TypeScript/React)
   - Edit files in `packages/ui-v2/src/`
   - Vite automatically reloads the browser
   - Check types: `make check-types`

3. **Test your changes**
   ```bash
   make quick-test  # Fast validation
   make test        # Full test suite
   ```

4. **Commit**
   ```bash
   git add .
   git commit -m "Description of changes"
   ```

## Building

### macOS Application Bundle

Build Hemis.app (default target):

```bash
make              # Build Hemis.app
make app          # Same as above
make app-run      # Build and run locally
```

Output: `dist/Hemis.app`

### Linux Distribution

Build Linux tarball:

```bash
make linux        # Build hemis-linux/
make linux-test   # Build and verify
```

Output:
- `dist/hemis-linux/` - Distribution directory
- `dist/hemis-linux-x86_64.tar.gz` - Tarball for distribution

### Production Frontend Only

```bash
make frontend     # Build frontend static files
```

Output: `packages/ui-v2/dist/`

### Clean Builds

```bash
make app-clean     # Clean macOS build
make linux-clean   # Clean Linux build
make clean         # Clean frontend artifacts
```

## Code Signing & Distribution

### macOS Code Signing

#### Prerequisites

1. **Apple Developer Account** ($99/year)
   - Enroll at https://developer.apple.com/programs/

2. **Developer ID Application Certificate**
   - Visit https://developer.apple.com/account/resources/certificates/
   - Create "Developer ID Application" certificate
   - Download and install in Keychain Access

3. **Verify certificate**
   ```bash
   security find-identity -v -p codesigning
   ```

#### Sign the App

```bash
make sign
```

This runs `scripts/sign-macos-app.sh` which:
1. Checks for valid signing identity
2. Signs the app with `codesign`
3. Verifies the signature
4. Checks Gatekeeper assessment

**Custom identity:**
```bash
CODESIGN_IDENTITY="Developer ID Application: Your Name (TEAMID)" make sign
```

**Ad-hoc signature (development only):**
```bash
CODESIGN_IDENTITY=- make sign
```

### macOS Notarization

#### Prerequisites

1. **App-specific password**
   - Visit https://appleid.apple.com/account/manage
   - Generate app-specific password under "Security"
   - Save it securely

2. **Set environment variables**
   ```bash
   export APPLE_ID="your@email.com"
   export APPLE_TEAM_ID="XXXXXXXXXX"  # From developer.apple.com/account
   export APPLE_APP_PASSWORD="xxxx-xxxx-xxxx-xxxx"
   ```

3. **Or store password in keychain**
   ```bash
   xcrun notarytool store-credentials "NOTARIZATION_PASSWORD" \
       --apple-id "your@email.com" \
       --team-id "XXXXXXXXXX"
   ```

#### Notarize the App

```bash
make notarize
```

This runs `scripts/notarize-macos-app.sh` which:
1. Verifies code signature
2. Creates zip archive
3. Submits to Apple for notarization (takes 2-10 minutes)
4. Staples notarization ticket to app
5. Verifies Gatekeeper acceptance

### Create Distribution Package

```bash
make distribute
```

This:
1. Builds the app
2. Code signs it
3. Notarizes it
4. Creates `dist/Hemis-v2.0.0-macos.zip`

The zip file is ready to distribute! Users can:
- Download and unzip
- Drag to Applications
- Open without warnings

### Linux Distribution

Linux doesn't require code signing:

```bash
make linux
```

Distribute `dist/hemis-linux-x86_64.tar.gz`

## Platform-Specific

### macOS Development

**Building:**
```bash
make              # Default: Build Hemis.app
make app-run      # Build and test locally
make sign         # Code sign (optional)
make notarize     # Notarize (for distribution)
```

**Testing:**
```bash
open dist/Hemis.app                              # Run the app
dist/Hemis.app/Contents/MacOS/hemis --version    # CLI test
```

**Distribution:**
- Signed only: Works on your machine
- Notarized: Works on all Macs without warnings

### Linux Development

**Building:**
```bash
make linux        # Build distribution
make linux-test   # Build and verify
```

**Testing:**
```bash
cd dist/hemis-linux
./hemis --version
./hemis           # Start server
```

**Distribution:**
- No signing needed
- Works on all x86_64 Linux distributions

### Cross-Platform Notes

- **Backend code** is identical (Common Lisp)
- **Frontend code** is identical (React/TypeScript)
- **Distribution format** differs (bundle vs tarball)
- **Build scripts** handle platform differences

## Development Commands Reference

### Essential Commands

```bash
make develop      # Start dev mode with hot reload
make              # Build app (macOS) or show help
make test         # Run all tests
make clean        # Clean build artifacts
```

### Build Commands

```bash
make app          # Build macOS app bundle
make app-run      # Build and run macOS app
make app-clean    # Clean macOS artifacts

make linux        # Build Linux distribution
make linux-test   # Build and test Linux
make linux-clean  # Clean Linux artifacts

make frontend     # Build frontend only
```

### Development Commands

```bash
make develop      # Full dev mode (backend + frontend)
make dev          # Alias for develop
make stop-dev     # Stop dev servers

make dev-frontend # Frontend dev server only
make start-backend    # Backend only (foreground)
make start-backend-bg # Backend only (background)
make stop-backend     # Stop backend
```

### Testing Commands

```bash
make test              # All available tests
make quick-test        # Fast validation (~10s)
make test-backend      # Backend unit tests
make test-frontend     # Frontend tests
make test-api          # API integration tests
make validate-backend  # Structure validation
make check-types       # TypeScript types
```

### Distribution Commands

```bash
make sign         # Code sign macOS app
make notarize     # Notarize with Apple
make distribute   # Full distribution package
```

### Utility Commands

```bash
make status       # Show project status
make info         # Show project info
make help         # Show all commands
```

## Troubleshooting

### SBCL Issues

**"SBCL not found"**
```bash
# macOS
brew install sbcl

# Linux
sudo apt-get install sbcl
```

**"Quicklisp not found"**
```bash
curl -O https://beta.quicklisp.org/quicklisp.lisp
sbcl --load quicklisp.lisp
# In REPL:
(quicklisp-quickstart:install)
(ql:add-to-init-file)
(quit)
```

**Backend dependencies fail to load**
```bash
make install-backend  # Reinstall
```

### Frontend Issues

**"npm not found"**
```bash
# macOS
brew install node

# Linux
sudo apt-get install nodejs npm
```

**Type errors**
```bash
make check-types      # Show all type errors
cd packages/ui-v2
npm run build         # Try direct build
```

**Frontend won't start**
```bash
make clean
make install-frontend
make dev-frontend
```

### Code Signing Issues

**"No valid signing identity"**
- Verify certificate in Keychain Access
- Check: `security find-identity -v -p codesigning`
- Use ad-hoc for testing: `CODESIGN_IDENTITY=- make sign`

**"codesign failed"**
- Ensure app is built first: `make app`
- Check certificate hasn't expired
- Try signing manually to see detailed errors

### Notarization Issues

**"Invalid credentials"**
- Verify APPLE_ID and APPLE_TEAM_ID
- Check app-specific password
- Test credentials: `xcrun notarytool history --apple-id your@email.com`

**"Notarization failed"**
- Ensure app is properly signed first
- Check notarization log for details
- Common issues: unsigned binaries, invalid bundle structure

**"Stapling failed"**
- App may still work, just won't work offline
- Try stapling manually: `xcrun stapler staple dist/Hemis.app`

### Build Issues

**"Build failed"**
```bash
make app-clean        # Or make linux-clean
make install-backend
make                  # Or make linux
```

**Port 7777 in use**
```bash
make stop-backend
# Or
lsof -ti:7777 | xargs kill
```

**"Permission denied"**
```bash
chmod +x scripts/*.sh
chmod +x packages/backend-v2/*.lisp
```

## Development Tips

### 1. Use Development Mode

Always use `make develop` for the best experience:
- Automatic backend restart on code changes
- Frontend hot reload
- Integrated console output
- Easy to stop (Ctrl+C)

### 2. Test Early, Test Often

```bash
make quick-test     # After every significant change
make test           # Before committing
```

### 3. Check Types Frequently

```bash
make check-types    # Catches errors early
```

### 4. Clean Builds When Stuck

```bash
make clean-all      # Nuclear option
make install
make
```

### 5. Use the REPL

For backend development, connect a REPL (e.g., Emacs/SLIME or VSCode/Alive):
- Faster iteration
- Interactive debugging
- Immediate feedback

### 6. Monitor Logs

**Backend logs:**
```bash
make logs-backend   # If running in background
```

**Frontend console:**
- Open browser DevTools
- Check Console tab for errors

### 7. Version Control

```bash
git status          # Before making changes
git add .
git commit -m "..." # Descriptive messages
git push
```

## Best Practices

### Code Organization

- **Backend**: One feature per file in appropriate module
- **Frontend**: Components in `components/`, hooks in `hooks/`
- **Types**: Share types between frontend and backend
- **Tests**: Co-locate tests with code when possible

### Testing

- Write tests for new features
- Run `make quick-test` during development
- Run `make test` before pushing
- Add integration tests for API changes

### Documentation

- Update README files when adding features
- Document environment variables
- Add comments for complex logic
- Keep SESSION_CONTEXT.md updated

### Distribution

- Always test builds locally before distributing
- Use `make distribute` for production releases
- Version your releases (update version in files)
- Test on clean macOS/Linux systems when possible

## See Also

- [README_MACOS_APP.md](README_MACOS_APP.md) - macOS user guide
- [README_LINUX.md](README_LINUX.md) - Linux user guide
- [GETTING_STARTED_V2.md](GETTING_STARTED_V2.md) - Getting started
- [HEADLESS_TESTING.md](HEADLESS_TESTING.md) - Testing guide
- [INTEGRATION_GUIDE.md](INTEGRATION_GUIDE.md) - Integration docs
- [SESSION_CONTEXT.md](SESSION_CONTEXT.md) - Development history

---

**Happy developing!** 🚀

For questions or issues, check the documentation or open an issue on GitHub.
