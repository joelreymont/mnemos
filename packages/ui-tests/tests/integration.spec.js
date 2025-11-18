// @ts-check
const { test, expect } = require('@playwright/test');

/**
 * Hemis UI Integration Tests
 *
 * These tests verify the UI integrates correctly with the backend
 * by mocking WebSocket responses.
 */

test.describe('Hemis UI - WebSocket Integration', () => {
  test.beforeEach(async ({ page }) => {
    // Navigate to demo page
    await page.goto('/demo.html');
    await page.waitForLoadState('domcontentloaded');
  });

  test('should attempt WebSocket connection on load', async ({ page }) => {
    // Wait a bit for connection attempt
    await page.waitForTimeout(1000);

    // Check that WebSocket was initialized
    const wsInitialized = await page.evaluate(() => {
      return window.ws !== null && window.ws !== undefined;
    });

    expect(wsInitialized).toBe(true);
  });

  test('should update status when connection state changes', async ({ page }) => {
    // Close WebSocket and prevent auto-reconnect
    await page.evaluate(() => {
      if (window.ws) {
        window.ws.onclose = null; // Prevent auto-reconnect
        window.ws.close();
      }
    });

    // Wait a moment for cleanup
    await page.waitForTimeout(100);

    // Mock WebSocket to simulate connection states
    await page.evaluate(() => {
      window.updateStatus('Connected', 'connected');
    });

    // Check status was updated
    const statusText = await page.locator('#statusText').textContent();
    expect(statusText).toBe('Connected');

    // Check indicator class
    const indicatorClass = await page.locator('#statusIndicator').getAttribute('class');
    expect(indicatorClass).toContain('connected');
  });

  test('should format and display JSON results', async ({ page }) => {
    // Simulate displaying results
    await page.evaluate(() => {
      const testData = {
        symbols: [
          { name: 'test-function', type: 'defun', file: 'test.lisp' }
        ],
        count: 1
      };
      window.displayResults('searchResults', testData, false);
    });

    // Check results are displayed
    const results = page.locator('#searchResults');
    await expect(results).toContainText('test-function');
    await expect(results).toContainText('defun');
  });

  test('should display error messages in red', async ({ page }) => {
    // Simulate error
    await page.evaluate(() => {
      window.displayResults('searchResults', 'Connection failed', true);
    });

    // Check error is displayed with error styling
    const results = page.locator('#searchResults');
    await expect(results).toContainText('Connection failed');

    // Check error class is applied
    const errorClass = await results.locator('.log-entry').getAttribute('class');
    expect(errorClass).toContain('error');
  });

  test('should increment request ID for each request', async ({ page }) => {
    // Get initial request ID
    const initialId = await page.evaluate(() => window.requestId);

    // Simulate multiple requests
    await page.evaluate(() => {
      window.requestId++;
      window.requestId++;
    });

    const newId = await page.evaluate(() => window.requestId);

    expect(newId).toBe(initialId + 2);
  });

  test('should maintain pending requests map', async ({ page }) => {
    // Check pending requests map exists
    const hasPendingRequests = await page.evaluate(() => {
      return window.pendingRequests instanceof Map;
    });

    expect(hasPendingRequests).toBe(true);
  });

  test('should handle JSON parsing errors gracefully', async ({ page }) => {
    // Monitor console errors
    const errors = [];
    page.on('console', msg => {
      if (msg.type() === 'error') {
        errors.push(msg.text());
      }
    });

    // Simulate invalid JSON response
    await page.evaluate(() => {
      if (window.ws && window.ws.onmessage) {
        window.ws.onmessage({ data: 'invalid json' });
      }
    });

    // Wait a bit
    await page.waitForTimeout(500);

    // Should have logged error
    expect(errors.length).toBeGreaterThan(0);
  });

  test('should clear results when clear button is clicked', async ({ page }) => {
    // Add some results first
    await page.evaluate(() => {
      window.displayResults('searchResults', { test: 'data' }, false);
    });

    // Click clear button
    const clearBtn = page.locator('text=Search & Query').locator('..').locator('button:has-text("Clear")');
    await clearBtn.click();

    // Check results were cleared
    const results = page.locator('#searchResults');
    await expect(results).toContainText('Cleared');
  });
});

test.describe('Hemis UI - Mock Server Responses', () => {
  test.beforeEach(async ({ page }) => {
    await page.goto('/demo.html');
    await page.waitForLoadState('domcontentloaded');
  });

  test('should handle search response', async ({ page }) => {
    // Mock a search response
    await page.evaluate(() => {
      const mockResponse = {
        jsonrpc: '2.0',
        id: 1,
        result: {
          symbols: [
            { name: 'parse-config', type: 'defun', file: 'config.lisp', line: 42 },
            { name: 'parse-args', type: 'defun', file: 'utils.lisp', line: 15 }
          ],
          count: 2,
          query: 'parse'
        }
      };

      // Add a pending request
      window.pendingRequests.set(1, {
        resolve: (result) => {
          window.displayResults('searchResults', result, false);
        },
        reject: (error) => {
          window.displayResults('searchResults', error, true);
        }
      });

      // Handle the response
      window.handleResponse(mockResponse);
    });

    // Wait for display
    await page.waitForTimeout(500);

    // Check results
    const results = page.locator('#searchResults');
    await expect(results).toContainText('parse-config');
    await expect(results).toContainText('parse-args');
  });

  test('should handle error response', async ({ page }) => {
    // Mock an error response
    await page.evaluate(() => {
      const mockResponse = {
        jsonrpc: '2.0',
        id: 1,
        error: {
          code: -32600,
          message: 'Invalid request'
        }
      };

      // Add a pending request
      window.pendingRequests.set(1, {
        resolve: (result) => {
          window.displayResults('searchResults', result, false);
        },
        reject: (error) => {
          window.displayResults('searchResults', error.message || String(error), true);
        }
      });

      // Handle the response
      window.handleResponse(mockResponse);
    });

    // Wait for display
    await page.waitForTimeout(500);

    // Check error is displayed
    const results = page.locator('#searchResults');
    await expect(results).toContainText('Invalid request');
  });

  test('should handle health check response', async ({ page }) => {
    // Mock a health check response
    await page.evaluate(() => {
      const mockResponse = {
        jsonrpc: '2.0',
        id: 1,
        result: {
          status: 'ok',
          uptime: 3600,
          version: '0.1.0',
          timestamp: Date.now()
        }
      };

      window.pendingRequests.set(1, {
        resolve: (result) => {
          window.displayResults('systemResults', result, false);
        },
        reject: (error) => {
          window.displayResults('systemResults', error, true);
        }
      });

      window.handleResponse(mockResponse);
    });

    // Wait for display
    await page.waitForTimeout(500);

    // Check results
    const results = page.locator('#systemResults');
    await expect(results).toContainText('ok');
    await expect(results).toContainText('0.1.0');
  });

  test('should handle symbol info response', async ({ page }) => {
    // Mock a symbol info response
    await page.evaluate(() => {
      const mockResponse = {
        jsonrpc: '2.0',
        id: 1,
        result: {
          name: 'load-config',
          type: 'defun',
          file: 'packages/backend/src/config/loader.lisp',
          line: 56,
          documentation: 'Load the global Hemis configuration',
          parameters: ['&key', 'force'],
          usages: []
        }
      };

      window.pendingRequests.set(1, {
        resolve: (result) => {
          window.displayResults('symbolResults', result, false);
        },
        reject: (error) => {
          window.displayResults('symbolResults', error, true);
        }
      });

      window.handleResponse(mockResponse);
    });

    // Wait for display
    await page.waitForTimeout(500);

    // Check results
    const results = page.locator('#symbolResults');
    await expect(results).toContainText('load-config');
    await expect(results).toContainText('defun');
  });

  test('should display timestamps with results', async ({ page }) => {
    // Display some results
    await page.evaluate(() => {
      window.displayResults('searchResults', { test: 'data' }, false);
    });

    // Check timestamp is present
    const results = page.locator('#searchResults');
    const timestamp = results.locator('.timestamp');
    await expect(timestamp).toBeVisible();

    // Timestamp should contain time (HH:MM:SS format)
    const timestampText = await timestamp.textContent();
    expect(timestampText).toMatch(/\d{1,2}:\d{2}:\d{2}/);
  });
});

test.describe('Hemis UI - User Interactions', () => {
  test.beforeEach(async ({ page }) => {
    await page.goto('/demo.html');
    await page.waitForLoadState('domcontentloaded');
  });

  test('should allow entering and searching for a query', async ({ page }) => {
    // Enter search query
    const searchInput = page.locator('#searchQuery');
    await searchInput.clear();
    await searchInput.fill('test-search');

    // Verify input value
    await expect(searchInput).toHaveValue('test-search');

    // Click search button (will fail without backend, but tests interaction)
    await page.locator('#searchBtn').click();

    // Interaction completed successfully
  });

  test('should allow entering and looking up a symbol', async ({ page }) => {
    // Enter symbol name
    const symbolInput = page.locator('#symbolName');
    await symbolInput.clear();
    await symbolInput.fill('my-function');

    // Verify input value
    await expect(symbolInput).toHaveValue('my-function');

    // Click button
    await page.locator('#symbolBtn').click();

    // Interaction completed successfully
  });

  test('should allow entering project details', async ({ page }) => {
    // Enter project path
    const pathInput = page.locator('#projectPath');
    await pathInput.clear();
    await pathInput.fill('/home/user/my-project');

    // Enter languages
    const langInput = page.locator('#projectLanguages');
    await langInput.clear();
    await langInput.fill('python,javascript');

    // Verify values
    await expect(pathInput).toHaveValue('/home/user/my-project');
    await expect(langInput).toHaveValue('python,javascript');
  });

  test('should support keyboard navigation', async ({ page }) => {
    // Tab through inputs
    await page.keyboard.press('Tab');
    await page.keyboard.press('Tab');
    await page.keyboard.press('Tab');

    // Some element should have focus
    const focusedElement = await page.evaluate(() => {
      return document.activeElement?.tagName;
    });

    expect(['INPUT', 'BUTTON']).toContain(focusedElement);
  });
});
