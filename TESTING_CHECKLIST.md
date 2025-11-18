# Hemis v2 Testing Checklist

This checklist verifies that Hemis v2 works correctly on both macOS and Linux.

**Note:** Some tests require Quicklisp to be installed and working (not available in containerized environments with DNS restrictions).

## Prerequisites

### All Platforms
- [ ] SBCL 2.2.9+ installed (`sbcl --version`)
- [ ] Quicklisp installed at `~/quicklisp/`
- [ ] Node.js 18+ installed (`node --version`)
- [ ] npm installed (`npm --version`)
- [ ] Git repository cloned

### macOS Only
- [ ] Xcode Command Line Tools (`xcode-select --install`)
- [ ] For distribution: Apple Developer Account
- [ ] For distribution: Developer ID Application certificate

### Linux Only
- [ ] x86_64 architecture (`uname -m` shows `x86_64`)

## Installation Tests

### Frontend Dependencies
```bash
cd hemis
make install-frontend
```
- [ ] npm ci completes without errors
- [ ] `packages/ui-v2/node_modules/` directory created
- [ ] No security warnings (or acceptable warnings only)

### Backend Dependencies (Requires Quicklisp)
```bash
make install-backend
```
- [ ] Quicklisp loads successfully
- [ ] All dependencies installed (hemis-v2 system loads)
- [ ] No compilation errors
- [ ] Output shows: "✓ Backend dependencies installed"

## Structure Validation Tests

### Backend Structure (No SBCL Required)
```bash
make validate-backend
```
- [ ] All 28 files validated
- [ ] ASDF system definition checked
- [ ] Package structure verified
- [ ] All modules present (notes, ast, tags, api)
- [ ] Test suite files found
- [ ] Output shows: "All checks passed! ✓"

### TypeScript Type Checking
```bash
make check-types
```
- [ ] Zero type errors
- [ ] All TypeScript files compile
- [ ] Output shows: "✓ Type checking passed"

## Build Tests

### Frontend Production Build
```bash
make frontend
```
- [ ] Build completes without errors
- [ ] `packages/ui-v2/dist/` directory created
- [ ] `dist/index.html` exists
- [ ] `dist/assets/` directory contains JS and CSS files
- [ ] Bundle size ~400 KB (uncompressed)
- [ ] Bundle size ~145 KB (gzipped)
- [ ] No console errors about missing modules

### Quick Test (Combined)
```bash
make quick-test
```
- [ ] Backend validation passes
- [ ] Type checking passes
- [ ] Completes in ~10 seconds
- [ ] Output shows: "✓ Quick tests passed"

## macOS Build Tests

### macOS Application Bundle
```bash
make
# or
make app
```
- [ ] Build completes without errors
- [ ] `dist/Hemis.app` created
- [ ] `dist/Hemis.app/Contents/MacOS/hemis` binary exists
- [ ] `dist/Hemis.app/Contents/Resources/static/` contains frontend
- [ ] `dist/Hemis.app/Contents/Info.plist` exists
- [ ] `dist/Hemis.app/Contents/PkgInfo` exists
- [ ] Binary size ~50-100 MB
- [ ] Output shows build summary with file sizes

### macOS App Execution
```bash
make app-run
# or
open dist/Hemis.app
```
- [ ] App opens without errors
- [ ] Console shows "Loading Hemis v2..."
- [ ] Console shows "Server ready!"
- [ ] Server starts on port 7777
- [ ] Visit http://localhost:7777 in browser
- [ ] Frontend UI loads correctly
- [ ] No errors in browser console
- [ ] Database file `hemis.db` created

### macOS App CLI
```bash
dist/Hemis.app/Contents/MacOS/hemis --version
```
- [ ] Shows "Hemis v2.0.0"
- [ ] Shows SBCL version

```bash
dist/Hemis.app/Contents/MacOS/hemis --help
```
- [ ] Shows usage information
- [ ] Shows environment variables
- [ ] Shows command options

### macOS App with Custom Settings
```bash
HEMIS_PORT=8080 HEMIS_DB=/tmp/test.db dist/Hemis.app/Contents/MacOS/hemis
```
- [ ] Starts on port 8080
- [ ] Creates database at /tmp/test.db
- [ ] Visit http://localhost:8080 works
- [ ] Ctrl+C stops cleanly

### macOS Code Signing (Requires Developer ID)
```bash
make sign
```
- [ ] Detects signing identity
- [ ] Signs app successfully
- [ ] Signature verified
- [ ] No codesign errors
- [ ] Output shows: "✓ Application signed successfully"

```bash
codesign --verify --deep --strict dist/Hemis.app
```
- [ ] No output (success)

```bash
codesign -dv dist/Hemis.app
```
- [ ] Shows signing authority
- [ ] Shows bundle identifier
- [ ] Shows seal status

### macOS Notarization (Requires Apple ID)
```bash
export APPLE_ID="your@email.com"
export APPLE_TEAM_ID="XXXXXXXXXX"
export APPLE_APP_PASSWORD="xxxx-xxxx-xxxx-xxxx"
make notarize
```
- [ ] Submits to Apple successfully
- [ ] Waits for notarization (2-10 minutes)
- [ ] Notarization approved
- [ ] Ticket stapled to app
- [ ] Output shows: "✓ Notarization completed"

```bash
spctl -a -t exec -vv dist/Hemis.app
```
- [ ] Shows "accepted"
- [ ] Shows "source=Notarized Developer ID"

### macOS Distribution Package
```bash
make distribute
```
- [ ] Builds app
- [ ] Signs app
- [ ] Notarizes app
- [ ] Creates `dist/Hemis-v2.0.0-macos.zip`
- [ ] Zip file exists and is ~50-100 MB
- [ ] Output shows file size

Extract and test the zip:
```bash
cd /tmp
unzip ~/hemis/dist/Hemis-v2.0.0-macos.zip
open Hemis.app
```
- [ ] Extracts without errors
- [ ] App opens without warnings
- [ ] App runs normally

## Linux Build Tests

### Linux Distribution
```bash
make linux
```
- [ ] Build completes without errors
- [ ] `dist/hemis-linux/` directory created
- [ ] `dist/hemis-linux/hemis` launcher script exists
- [ ] `dist/hemis-linux/bin/hemis` binary exists
- [ ] `dist/hemis-linux/static/` contains frontend
- [ ] `dist/hemis-linux/data/` directory exists
- [ ] `dist/hemis-linux/README.txt` exists
- [ ] `dist/hemis-linux-x86_64.tar.gz` created
- [ ] Binary size ~50-100 MB
- [ ] Tarball size ~50-100 MB

### Linux Distribution Execution
```bash
cd dist/hemis-linux
./hemis --version
```
- [ ] Shows "Hemis v2.0.0"
- [ ] Shows SBCL version

```bash
./hemis --help
```
- [ ] Shows usage information
- [ ] Shows environment variables
- [ ] Shows command options

```bash
./hemis
```
- [ ] Console shows "Loading Hemis v2..."
- [ ] Console shows "Server ready!"
- [ ] Server starts on port 7777
- [ ] Visit http://localhost:7777 in browser
- [ ] Frontend UI loads correctly
- [ ] No errors in browser console
- [ ] Database file `data/hemis.db` created
- [ ] Ctrl+C stops cleanly

### Linux Distribution with Custom Settings
```bash
HEMIS_PORT=8080 HEMIS_DB=/tmp/test.db ./hemis
```
- [ ] Starts on port 8080
- [ ] Creates database at /tmp/test.db
- [ ] Visit http://localhost:8080 works
- [ ] Ctrl+C stops cleanly

### Linux Tarball Extraction
```bash
cd /tmp
tar -xzf ~/hemis/dist/hemis-linux-x86_64.tar.gz
cd hemis-linux
./hemis
```
- [ ] Extracts without errors
- [ ] All files present
- [ ] App runs normally
- [ ] Server starts on 7777

### Linux System-Wide Installation
```bash
sudo mv hemis-linux /opt/hemis
sudo ln -s /opt/hemis/hemis /usr/local/bin/hemis
hemis
```
- [ ] Moves successfully
- [ ] Symlink created
- [ ] Runs from anywhere
- [ ] Server starts normally

## Development Mode Tests (Requires Quicklisp)

### Start Development Environment
```bash
make develop
```
- [ ] Backend starts in background
- [ ] Backend shows on http://localhost:7777
- [ ] Frontend dev server starts
- [ ] Frontend shows on http://localhost:3000
- [ ] Visit http://localhost:3000 in browser
- [ ] Frontend UI loads
- [ ] Frontend connects to backend API
- [ ] No errors in terminal or browser console

### Hot Reload - Backend Changes
With `make develop` running:
1. Edit a backend file (e.g., add a comment to `packages/backend-v2/src/api/server.lisp`)
2. Save the file

- [ ] Backend detects change (if using REPL/hot reload)
- [ ] Server continues running
- [ ] API still responds

### Hot Reload - Frontend Changes
With `make develop` running:
1. Edit a frontend file (e.g., `packages/ui-v2/src/App.tsx`)
2. Save the file

- [ ] Browser automatically refreshes
- [ ] Changes visible immediately
- [ ] No manual reload needed

### Stop Development Environment
Press `Ctrl+C` in the terminal running `make develop`

- [ ] Frontend dev server stops
- [ ] Backend server stops
- [ ] Terminal returns to prompt
- [ ] No zombie processes (`lsof -ti:7777` and `lsof -ti:3000` return nothing)

Or use:
```bash
make stop-dev
```
- [ ] Backend stops
- [ ] Output shows: "✓ Development environment stopped"

## Backend Unit Tests (Requires Quicklisp)

```bash
make test-backend
```
- [ ] Loads Hemis v2 system
- [ ] Runs 50+ tests
- [ ] All tests pass
- [ ] No failures or errors
- [ ] Output shows: "✓ Backend tests passed"

Tests should cover:
- [ ] Database initialization
- [ ] Note CRUD operations
- [ ] Two-way linking
- [ ] Hierarchical tags
- [ ] Full-text search (FTS5)
- [ ] AST parsing
- [ ] API endpoints
- [ ] HTTP server

## API Integration Tests (Requires Running Backend)

### Start Backend
```bash
make start-backend-bg
```
- [ ] Backend starts in background
- [ ] Shows PID
- [ ] Server ready on port 7777

### Health Check
```bash
curl http://localhost:7777/health
```
- [ ] Returns `{"status":"ok","timestamp":...}`
- [ ] HTTP 200 status

### Run API Tests
```bash
make test-api
```
- [ ] All 11 API endpoints tested
- [ ] notes.create works
- [ ] notes.get works
- [ ] notes.update works
- [ ] notes.delete works
- [ ] notes.list works
- [ ] notes.search works
- [ ] notes.backlinks works
- [ ] ast.parse works
- [ ] tags.get-hierarchy works
- [ ] tags.filter-notes works
- [ ] All tests pass
- [ ] Output shows: "✓ API integration tests passed"

### Stop Backend
```bash
make stop-backend
```
- [ ] Backend stops
- [ ] Port 7777 freed
- [ ] Output shows: "✓ Backend server stopped"

## Full Test Suite

```bash
make test
```
- [ ] Backend structure validation passes
- [ ] TypeScript type checking passes
- [ ] Backend unit tests pass (if SBCL available)
- [ ] Frontend build passes
- [ ] All available tests pass
- [ ] Output shows: "✓ All available tests passed"

## CI Pipeline Tests

### CI Without Backend Tests
```bash
make ci
```
- [ ] Backend structure validation passes
- [ ] TypeScript type checking passes
- [ ] Frontend production build passes
- [ ] Completes in ~20 seconds
- [ ] Output shows: "✓ CI pipeline passed"

### Full CI Pipeline
```bash
make ci-full
```
- [ ] Installs dependencies
- [ ] Runs all tests
- [ ] Includes backend tests
- [ ] Includes integration tests
- [ ] All tests pass
- [ ] Output shows: "✓ Full CI pipeline passed"

## Cross-Platform Verification

### Same Makefile Targets Work on Both Platforms
On both macOS and Linux:
- [ ] `make` works (builds for current platform)
- [ ] `make develop` works identically
- [ ] `make test` works identically
- [ ] `make quick-test` works identically
- [ ] `make status` shows correct info
- [ ] `make help` shows all commands

### Platform-Specific Targets
macOS only:
- [ ] `make app` builds Hemis.app
- [ ] `make sign` available
- [ ] `make notarize` available

Linux only:
- [ ] `make linux` builds hemis-linux/

### Development Experience Identical
- [ ] Same port configuration (7777, 3000)
- [ ] Same hot reload behavior
- [ ] Same TypeScript compilation
- [ ] Same test output
- [ ] Same error messages

## Documentation Verification

### README Files Exist and Are Accurate
- [ ] README.md - Main project README
- [ ] README_MACOS_APP.md - macOS guide accurate
- [ ] README_LINUX.md - Linux guide accurate
- [ ] DEVELOPMENT.md - Development guide complete
- [ ] GETTING_STARTED_V2.md - Quick start guide
- [ ] HEADLESS_TESTING.md - Testing guide
- [ ] INTEGRATION_GUIDE.md - Integration docs
- [ ] MACOS_APP_PLAN.md - Implementation plan
- [ ] SESSION_CONTEXT.md - Development history

### Makefile Help
```bash
make help
```
- [ ] Shows all targets
- [ ] Descriptions are clear
- [ ] Grouped logically
- [ ] Color-coded output

### Project Status
```bash
make status
```
- [ ] Shows SBCL status
- [ ] Shows Node.js status
- [ ] Shows server status
- [ ] Shows dependencies status
- [ ] Shows build status
- [ ] Shows database status

### Project Info
```bash
make info
```
- [ ] Shows current branch
- [ ] Shows current commit
- [ ] Shows package locations
- [ ] Shows documentation links
- [ ] Shows quick start commands

## Performance Tests

### Build Times
- [ ] `make frontend` completes in ~8-10 seconds
- [ ] `make app` completes in ~2-3 minutes (first build)
- [ ] `make linux` completes in ~2-3 minutes (first build)
- [ ] `make quick-test` completes in ~10 seconds
- [ ] `make test` completes in ~30-50 seconds

### Binary Sizes
- [ ] macOS binary ~50-100 MB
- [ ] Linux binary ~50-100 MB
- [ ] Frontend bundle ~400 KB (145 KB gzipped)
- [ ] Total app size ~50-100 MB

### Runtime Performance
- [ ] Server starts in <5 seconds
- [ ] Frontend loads in <2 seconds
- [ ] API responds in <100ms
- [ ] No memory leaks during development

## Clean Build Tests

### Clean All Artifacts
```bash
make clean-all
```
- [ ] Removes all build artifacts
- [ ] Removes node_modules
- [ ] Removes backend build files
- [ ] Output shows: "✓ Everything cleaned"

### Rebuild From Clean State
```bash
make install
make
```
- [ ] Installs dependencies successfully
- [ ] Builds successfully
- [ ] App runs normally

## Edge Cases and Error Handling

### Port Already in Use
```bash
# Start first instance
make start-backend-bg
# Try to start second instance
make start-backend
```
- [ ] Shows "Port 7777 already in use"
- [ ] Provides helpful message
- [ ] Suggests using `make stop-backend` or HEMIS_PORT

### Invalid Database Path
```bash
HEMIS_DB=/invalid/path/db.db dist/Hemis.app/Contents/MacOS/hemis
```
- [ ] Shows clear error message
- [ ] Doesn't crash
- [ ] Exits gracefully

### Missing Dependencies
```bash
rm -rf packages/ui-v2/node_modules
make frontend
```
- [ ] Shows clear error about missing dependencies
- [ ] Suggests running `make install-frontend`

### Ctrl+C Handling
Start the app and press Ctrl+C:
- [ ] Shows "Shutting down..."
- [ ] Stops HTTP server
- [ ] Closes database
- [ ] Shows "Goodbye!"
- [ ] Exits cleanly

## Security Tests

### Path Traversal Prevention
```bash
# Start the app
curl http://localhost:7777/../../../etc/passwd
```
- [ ] Returns 404 or index.html (not the file)
- [ ] No directory traversal allowed

### CORS Headers
```bash
curl -v http://localhost:7777/api
```
- [ ] Includes `Access-Control-Allow-Origin: *`
- [ ] Includes proper CORS headers

## Final Checklist

### macOS Distribution Ready
- [ ] App builds successfully
- [ ] App runs without errors
- [ ] Code signed (for distribution)
- [ ] Notarized (for distribution)
- [ ] Zip package created
- [ ] Ready to distribute

### Linux Distribution Ready
- [ ] Distribution builds successfully
- [ ] Binary runs without errors
- [ ] Tarball created
- [ ] Works on clean Linux systems
- [ ] Ready to distribute

### Development Workflow Ready
- [ ] `make develop` works on both platforms
- [ ] Hot reload works correctly
- [ ] Tests run successfully
- [ ] Documentation is complete

### All Tests Passing
- [ ] Structure validation ✓
- [ ] Type checking ✓
- [ ] Frontend build ✓
- [ ] Backend tests ✓ (with Quicklisp)
- [ ] Integration tests ✓ (with backend)
- [ ] CI pipeline ✓

---

## Testing Notes

**Date Tested:** _______________
**Tester:** _______________
**Platform:** macOS ☐  Linux ☐  Both ☐
**SBCL Version:** _______________
**Node.js Version:** _______________

**Issues Found:**
-
-
-

**Overall Result:** PASS ☐  FAIL ☐  PARTIAL ☐

**Notes:**
