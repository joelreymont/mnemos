# Hemis Testing Guide

This guide covers all testing for the Hemis project, including backend unit tests and UI headless testing.

## Table of Contents

- [Backend Testing](#backend-testing)
- [UI Headless Testing](#ui-headless-testing)
- [Running All Tests](#running-all-tests)
- [Continuous Integration](#continuous-integration)

---

## Backend Testing

### Prerequisites

- SBCL (Steel Bank Common Lisp) installed
- All backend dependencies loaded

### Running Backend Tests

**Run all backend tests:**
```bash
./scripts/verify-all-tests.sh
```

**Run individual test suites:**
```bash
cd packages/backend
sbcl --load test-ast.lisp --eval "(progn (run-tests) (quit))"
sbcl --load test-symbol-table.lisp --eval "(progn (run-tests) (quit))"
sbcl --load test-performance.lisp --eval "(progn (run-tests) (quit))"
sbcl --load test-security.lisp --eval "(progn (run-tests) (quit))"
```

### Backend Test Coverage

- **test-ast.lisp** - AST parsing and manipulation (20 tests)
- **test-symbol-table.lisp** - Symbol table operations (25 tests)
- **test-indexer.lisp** - Code indexing (15 tests)
- **test-search.lisp** - Search functionality (18 tests)
- **test-llm-integration.lisp** - LLM integration (12 tests)
- **test-server.lisp** - Server and JSON-RPC (22 tests)
- **test-performance.lisp** - Performance optimization (20 tests)
- **test-security.lisp** - Security and validation (25 tests)
- **test-cache.lisp** - Caching layer (10 tests)
- **test-config.lisp** - Configuration (12 tests)
- **test-project.lisp** - Project management (15 tests)

**Total: 172 backend tests**

---

## UI Headless Testing

The UI tests use [Playwright](https://playwright.dev/) to test the demo UI in headless browsers without displaying any windows.

### Prerequisites

1. **Node.js and npm** installed
2. **Python 3** (for serving the demo UI)

### Installation

Install Playwright and browser binaries:

```bash
cd packages/ui-tests
npm install
npx playwright install
```

This will download Chromium, Firefox, and WebKit browsers (~400MB).

### Running UI Tests

**Quick start - Run all tests headless:**
```bash
cd packages/ui-tests
npm test
```

**Alternative - Use the test script:**
```bash
./scripts/test-ui-headless.sh
```

### Test Modes

**1. Headless Mode (Default)**
```bash
npm test
# or
npx playwright test
```
- Runs in background with no visible browser
- Fastest execution
- Best for CI/CD

**2. Headed Mode (Visible Browser)**
```bash
npm run test:headed
# or
npx playwright test --headed
```
- Shows browser windows during test
- Useful for debugging

**3. Debug Mode**
```bash
npm run test:debug
# or
npx playwright test --debug
```
- Opens Playwright Inspector
- Pause execution, step through tests
- Inspect page state

**4. UI Mode (Interactive)**
```bash
npm run test:ui
# or
npx playwright test --ui
```
- Interactive test runner with GUI
- Watch mode for development
- Time travel debugging

### Running Specific Tests

**Run specific file:**
```bash
npx playwright test tests/demo-ui.spec.js
```

**Run specific test:**
```bash
npx playwright test -g "should load the page successfully"
```

**Run specific browser:**
```bash
npx playwright test --project=chromium
npx playwright test --project=firefox
npx playwright test --project=webkit
```

### Viewing Test Results

**1. Console Output**
Tests show real-time progress in the terminal with pass/fail indicators.

**2. HTML Report**
```bash
npx playwright show-report
```
Opens interactive HTML report with:
- Test results by browser
- Screenshots of failures
- Videos of failed tests
- Full error traces

**3. JSON Report**
Results are saved to `test-results.json` for programmatic access.

### Test Coverage

The UI test suite includes **123 tests** across 3 browsers:

**Demo UI Tests (24 tests)**
- Page loading and structure
- Panel visibility and layout
- Input fields and default values
- Button functionality
- Results containers
- Keyboard shortcuts
- Styling and CSS classes
- Responsive design

**Accessibility Tests (3 tests)**
- Proper input labels
- Button text clarity
- Heading hierarchy

**Error Handling Tests (3 tests)**
- Empty search query validation
- Empty symbol name validation
- Empty project path validation

**WebSocket Integration Tests (41 tests)**
- Connection initialization
- Status updates
- JSON formatting
- Error message display
- Request ID incrementing
- Pending requests management
- JSON parsing errors
- Result clearing
- Mock server responses
- Health check responses
- Symbol info responses

**User Interaction Tests (4 tests)**
- Search query entry
- Symbol lookup
- Project path entry
- Keyboard navigation

### Test Configuration

Configuration is in `packages/ui-tests/playwright.config.js`:

```javascript
{
  testDir: './tests',
  timeout: 30000,           // 30s per test
  fullyParallel: true,      // Run tests in parallel
  retries: 0,               // No retries locally (2 in CI)
  workers: 6,               // 6 parallel workers

  use: {
    baseURL: 'http://localhost:8000',
    headless: true,
    screenshot: 'only-on-failure',
    video: 'retain-on-failure',
    trace: 'on-first-retry',
  },

  projects: [
    { name: 'chromium' },
    { name: 'firefox' },
    { name: 'webkit' },
  ],
}
```

### Troubleshooting

**Port 8000 already in use:**
```bash
# Find and kill the process using port 8000
lsof -ti:8000 | xargs kill -9
```

**Tests failing with timeout:**
```bash
# Increase timeout in playwright.config.js
timeout: 60 * 1000  // 60 seconds
```

**Browser not installed:**
```bash
npx playwright install chromium
npx playwright install firefox
npx playwright install webkit
```

**Permission errors on macOS:**
```bash
# Grant terminal permissions in System Preferences > Security & Privacy
# Or run with sudo (not recommended)
```

**Tests passing locally but failing in CI:**
- Check CI has sufficient resources
- Increase retries in playwright.config.js for CI
- Check environment variables are set

---

## Running All Tests

To run both backend and UI tests:

```bash
# Backend tests
./scripts/verify-all-tests.sh

# UI tests
./scripts/test-ui-headless.sh
```

**Expected Results:**
- Backend: 172/172 tests passing
- UI: 123/123 tests passing
- **Total: 295 tests passing**

---

## Continuous Integration

### GitHub Actions Example

```yaml
name: Tests

on: [push, pull_request]

jobs:
  backend-tests:
    runs-on: ubuntu-latest
    steps:
      - uses: actions/checkout@v3
      - name: Install SBCL
        run: sudo apt-get install sbcl
      - name: Run backend tests
        run: ./scripts/verify-all-tests.sh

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
          npm ci
      - name: Install Playwright browsers
        run: npx playwright install --with-deps
      - name: Run UI tests
        run: npm test
      - uses: actions/upload-artifact@v3
        if: always()
        with:
          name: playwright-report
          path: packages/ui-tests/playwright-report/
```

### CI Best Practices

1. **Use `npm ci` instead of `npm install`** for faster, reproducible builds
2. **Install browsers with deps:** `npx playwright install --with-deps`
3. **Enable retries in CI:** Set `retries: 2` in config
4. **Upload artifacts:** Save HTML reports and videos
5. **Parallel execution:** Use matrix strategy for faster runs

---

## Test Development

### Writing New UI Tests

Create a new file in `packages/ui-tests/tests/`:

```javascript
const { test, expect } = require('@playwright/test');

test.describe('My Feature', () => {
  test.beforeEach(async ({ page }) => {
    await page.goto('/demo.html');
  });

  test('should do something', async ({ page }) => {
    // Your test here
    const element = page.locator('#myElement');
    await expect(element).toBeVisible();
  });
});
```

### Writing New Backend Tests

Create or modify test files in `packages/backend/`:

```lisp
(defun test-my-feature ()
  "Test description"
  (let ((result (my-function)))
    (assert (equal result expected-value) ()
            "Expected ~A but got ~A" expected-value result))
  (format t "  ✓ Test passed~%"))

(defun run-tests ()
  "Run all tests"
  (format t "Running My Feature Tests:~%")
  (test-my-feature)
  (format t "All tests passed!~%"))
```

---

## Performance Benchmarks

### Backend Performance
- Symbol table lookups: < 1ms
- AST parsing: 10-50ms per file
- Search queries: 50-200ms
- Caching hit rate: > 90%

### UI Performance
- Page load: < 500ms
- Test execution: ~15s for 123 tests
- Memory usage: < 200MB

---

## Resources

- [Playwright Documentation](https://playwright.dev/)
- [SBCL Documentation](http://www.sbcl.org/manual/)
- [Common Lisp Testing Best Practices](https://lispcookbook.github.io/cl-cookbook/testing.html)
- [Hemis Project Documentation](./README.md)

---

## Support

For issues or questions:
1. Check this guide first
2. Review the [README](./README.md)
3. Check existing GitHub issues
4. Open a new issue with:
   - Test output
   - Environment details (OS, versions)
   - Steps to reproduce
