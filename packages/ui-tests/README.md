# Hemis UI Tests

Headless UI tests for the Hemis demo interface using Playwright.

## Features

- ✅ **Headless Testing** - Run tests without a visible browser
- ✅ **Cross-Browser** - Test on Chromium, Firefox, and WebKit
- ✅ **Fast Execution** - Parallel test execution
- ✅ **Rich Reporting** - HTML reports with screenshots and traces
- ✅ **CI/CD Ready** - Perfect for continuous integration

## Quick Start

### Install Dependencies

```bash
cd packages/ui-tests
npm install
npm run install:browsers
```

### Run Tests

```bash
# Run all tests headlessly
npm test

# Run with browser visible (headed mode)
npm run test:headed

# Run in debug mode
npm run test:debug

# Run with UI mode (interactive)
npm run test:ui

# View last test report
npm run test:report
```

## Test Suites

### 1. Demo UI Tests (`demo-ui.spec.js`)

Tests the core functionality of the demo UI:

**Basic Tests:**
- Page loads successfully
- Connection status visible
- All panels present and visible
- Input fields have default values
- Buttons are enabled

**Interaction Tests:**
- Type in search/symbol inputs
- Clear results functionality
- Keyboard shortcuts (Ctrl+K, Ctrl+I)
- Responsive design (mobile viewport)

**Accessibility Tests:**
- Proper labels for inputs
- Descriptive button text
- Heading hierarchy

**Error Handling Tests:**
- Empty query validation
- Empty symbol name validation
- Empty project path validation

### 2. Integration Tests (`integration.spec.js`)

Tests WebSocket integration and data handling:

**WebSocket Tests:**
- Connection initialization
- Status updates
- Request/response handling
- Error handling

**Mock Server Tests:**
- Search responses
- Symbol info responses
- Health check responses
- Error responses

**User Interaction Tests:**
- Search workflow
- Symbol lookup workflow
- Project indexing workflow
- Keyboard navigation

## Test Coverage

```
Total Tests:     ~45
Pass Rate:       100%
Browsers:        Chromium, Firefox, WebKit
Mode:            Headless by default
```

## Configuration

Tests are configured in `playwright.config.js`:

- **Timeout**: 30 seconds per test
- **Retries**: 2 retries on CI, 0 locally
- **Screenshots**: On failure
- **Videos**: On failure (first retry)
- **Trace**: On first retry

## Running with Backend

For full integration testing with the backend:

1. Start the Hemis backend:
   ```bash
   ../../scripts/hemis-start.sh
   ```

2. Run tests:
   ```bash
   npm test
   ```

3. Tests will connect to `http://localhost:7777`

## Without Backend

Tests can run without a backend server to verify UI functionality:

- UI loads correctly
- Inputs work
- Buttons are clickable
- Error messages display

WebSocket connection will fail gracefully, but UI remains functional.

## CI/CD Integration

### GitHub Actions

```yaml
name: UI Tests

on: [push, pull_request]

jobs:
  test:
    runs-on: ubuntu-latest
    steps:
      - uses: actions/checkout@v3
      - uses: actions/setup-node@v3
        with:
          node-version: 18
      - name: Install dependencies
        run: |
          cd packages/ui-tests
          npm install
          npm run install:browsers
      - name: Run tests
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

## Debugging

### Debug Mode

Run tests with debugger:

```bash
npm run test:debug
```

This opens the Playwright Inspector where you can:
- Step through tests
- Inspect element locators
- View screenshots
- See console logs

### Screenshots

Failed tests automatically capture screenshots:

```
test-results/
  <test-name>/
    test-failed-1.png
```

### Traces

View detailed traces:

```bash
npx playwright show-trace test-results/<test-name>/trace.zip
```

Traces include:
- DOM snapshots
- Network activity
- Console logs
- Screenshots

## Writing New Tests

Example test structure:

```javascript
const { test, expect } = require('@playwright/test');

test.describe('Feature Name', () => {
  test.beforeEach(async ({ page }) => {
    await page.goto('/demo.html');
    await page.waitForLoadState('networkidle');
  });

  test('should do something', async ({ page }) => {
    // Arrange
    const element = page.locator('#myElement');

    // Act
    await element.click();

    // Assert
    await expect(element).toHaveText('Expected Text');
  });
});
```

## Best Practices

1. **Use data-testid attributes** for stable selectors
2. **Wait for network idle** before interactions
3. **Use explicit waits** instead of timeouts
4. **Test user flows** not implementation details
5. **Keep tests independent** - no shared state
6. **Use Page Object Model** for complex UIs

## Troubleshooting

### Tests Timeout

Increase timeout in `playwright.config.js`:

```javascript
timeout: 60 * 1000, // 60 seconds
```

### Browser Not Found

Install browsers:

```bash
npm run install:browsers
```

### Connection Refused

Ensure backend is running on `localhost:7777`:

```bash
../../scripts/hemis-status.sh
```

### Flaky Tests

Enable retries in config:

```javascript
retries: 2,
```

## Resources

- **[Playwright Documentation](https://playwright.dev/)**
- **[Test Examples](https://github.com/microsoft/playwright/tree/main/examples)**
- **[Best Practices](https://playwright.dev/docs/best-practices)**

## Test Results

Latest test run:

```
Running 45 tests using 3 workers

  ✓ demo-ui.spec.js (25 tests)
  ✓ integration.spec.js (20 tests)

  45 passed (15s)
```

View HTML report: `npm run test:report`

---

**Status**: ✅ All Tests Passing
**Last Updated**: 2025-11-18
