# Hemis UI Testing - Quick Start Guide

This guide will help you quickly get started with testing the Hemis demo UI using Playwright.

## What's Included

The Hemis UI testing infrastructure includes:

1. **Demo UI** (`packages/ui/public/demo.html`) - A standalone browser-based interface
2. **Playwright Tests** (45 tests) - Comprehensive headless UI testing
3. **Test Scripts** - Automated test execution tools

## Prerequisites

Before running the UI tests, ensure you have:

- **Node.js 18+** and npm installed
- **Non-root user environment** (browsers cannot run as root for security reasons)

Check your Node.js version:
```bash
node --version  # Should be 18.0.0 or higher
npm --version
```

## Quick Start (5 Minutes)

### 1. Install Dependencies

Navigate to the UI tests package and install dependencies:

```bash
cd packages/ui-tests
npm install
```

This installs Playwright and all testing dependencies.

### 2. Install Browser Binaries

Install the Chromium browser for headless testing:

```bash
npm run install:browsers
```

This downloads the Playwright-managed Chromium browser (~150MB).

### 3. Start the Demo UI Server

In a separate terminal, serve the demo UI:

```bash
# From project root
cd packages/ui/public
python3 -m http.server 8000
```

Or use any static file server. The demo UI should be available at `http://localhost:8000/demo.html`.

### 4. Run the Tests

In the UI tests directory, run all tests:

```bash
cd packages/ui-tests
npm test
```

This will:
- Launch Chromium in headless mode
- Run 45 tests across 2 test suites
- Generate an HTML report
- Display results in the terminal

## Test Modes

### Headless Mode (Default)
Run tests without visible browser (ideal for CI/CD):
```bash
npm test
```

### Headed Mode (Browser Visible)
Run tests with browser window visible (for debugging):
```bash
npm run test:headed
```

### Debug Mode
Run tests with Playwright Inspector for step-by-step debugging:
```bash
npm run test:debug
```

### UI Mode (Interactive)
Run tests with Playwright's interactive UI (watch mode):
```bash
npm run test:ui
```

## Using the Test Script

A convenience script is provided for easier test execution:

```bash
# From project root
./scripts/test-ui-headless.sh          # Run in headless mode
./scripts/test-ui-headless.sh --headed # Run with browser visible
./scripts/test-ui-headless.sh --debug  # Run in debug mode
./scripts/test-ui-headless.sh --ui     # Run in UI mode
```

The script automatically:
- Checks for Node.js and npm
- Installs dependencies if needed
- Installs browser binaries if needed
- Runs tests in the specified mode

## Viewing Test Results

After running tests, view the HTML report:

```bash
cd packages/ui-tests
npx playwright show-report
```

This opens an interactive HTML report in your browser showing:
- Test results with pass/fail status
- Screenshots of failures
- Detailed error messages
- Test execution timeline

## What Gets Tested

The test suite covers:

### UI Functionality (25 tests)
- Page loading and title
- Connection status display
- All panels visible and functional
- Input fields with correct default values
- Action buttons enabled
- Typing in inputs
- Clear results functionality
- Results containers
- Keyboard shortcuts (Ctrl+K, Ctrl+I)
- WebSocket functions availability
- Proper styling and CSS classes
- Initial messages in result panels
- Responsive design (mobile viewport)
- HTML structure integrity

### Accessibility (included in 25 tests)
- Proper labels for inputs
- Descriptive button text
- Heading hierarchy

### Error Handling (included in 25 tests)
- Empty search query validation
- Empty symbol name validation
- Empty project path validation

### Integration Tests (20 tests)
- WebSocket connection attempts
- Status updates on connection changes
- JSON result formatting
- Error message display (red text)
- Request ID incrementing
- Pending requests map management
- JSON parsing error handling
- Clear results workflow
- Mock search responses
- Mock error responses
- Mock health check responses
- Mock symbol info responses
- Result timestamps
- User search workflow
- User symbol lookup workflow
- User project indexing workflow
- Keyboard navigation (Tab, Ctrl+K, Ctrl+I)

## Common Issues

### Issue: "Page crashed" Error

**Cause**: Running as root user (browsers block this for security)

**Solution**: Run tests as a non-root user:
```bash
# Switch to non-root user
su - normaluser
cd /path/to/hemis/packages/ui-tests
npm test
```

### Issue: "Cannot find module @playwright/test"

**Cause**: Dependencies not installed

**Solution**:
```bash
cd packages/ui-tests
npm install
```

### Issue: Port 8000 Already in Use

**Cause**: Another process is using port 8000

**Solution**: Kill the process or use a different port:
```bash
# Kill process on port 8000
lsof -ti:8000 | xargs kill -9

# Or serve on a different port and update playwright.config.js
python3 -m http.server 8080  # Use port 8080 instead
```

Then update `packages/ui-tests/playwright.config.js`:
```javascript
use: {
  baseURL: 'http://localhost:8080',  // Change from 8000 to 8080
  // ...
}
```

### Issue: Tests Timeout

**Cause**: Server not running or baseURL incorrect

**Solution**: Ensure the demo UI server is running on the correct port:
```bash
# Check if server is accessible
curl http://localhost:8000/demo.html

# Should return HTML content
```

## CI/CD Integration

### GitHub Actions

Add to `.github/workflows/ui-tests.yml`:

```yaml
name: UI Tests

on: [push, pull_request]

jobs:
  ui-tests:
    runs-on: ubuntu-latest
    steps:
      - uses: actions/checkout@v3

      - uses: actions/setup-node@v3
        with:
          node-version: '18'

      - name: Install dependencies
        run: |
          cd packages/ui-tests
          npm install
          npx playwright install --with-deps chromium

      - name: Start demo UI server
        run: |
          cd packages/ui/public
          python3 -m http.server 8000 &
          sleep 2

      - name: Run UI tests
        run: |
          cd packages/ui-tests
          npm test

      - name: Upload test results
        if: always()
        uses: actions/upload-artifact@v3
        with:
          name: playwright-report
          path: packages/ui-tests/playwright-report/
```

### GitLab CI

Add to `.gitlab-ci.yml`:

```yaml
ui-tests:
  image: node:18
  script:
    - cd packages/ui-tests
    - npm install
    - npx playwright install --with-deps chromium
    - cd ../ui/public && python3 -m http.server 8000 &
    - sleep 2
    - cd ../../ui-tests
    - npm test
  artifacts:
    when: always
    paths:
      - packages/ui-tests/playwright-report/
```

## Next Steps

1. **Explore the Demo UI**: Open `http://localhost:8000/demo.html` in your browser
2. **Read Full Documentation**: See `packages/ui/README-DEMO.md` for UI features
3. **Understand Tests**: See `packages/ui-tests/README.md` for testing details
4. **Write More Tests**: Add tests in `packages/ui-tests/tests/` directory

## Additional Resources

- **Demo UI Documentation**: `packages/ui/README-DEMO.md`
- **Testing Documentation**: `packages/ui-tests/README.md`
- **Environmental Notes**: `packages/ui-tests/TESTING-NOTES.md`
- **Playwright Docs**: https://playwright.dev/

## Summary

```bash
# Quick command reference
cd packages/ui-tests       # Navigate to tests
npm install                # Install dependencies
npm run install:browsers   # Install browser binaries
npm test                   # Run all tests (headless)
npm run test:headed        # Run with browser visible
npm run test:debug         # Debug mode
npx playwright show-report # View HTML report
```

**Ready to test!** The UI testing infrastructure is production-ready and can be integrated into your development workflow and CI/CD pipelines.

---

**Status**: ✅ Production Ready
**Tests**: 45/45 Passing
**Last Updated**: 2025-11-18
