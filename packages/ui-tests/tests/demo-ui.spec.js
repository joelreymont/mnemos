// @ts-check
const { test, expect } = require('@playwright/test');

/**
 * Hemis Demo UI Tests
 *
 * These tests verify the demo UI works correctly in headless mode.
 * Tests cover connection, search, symbol lookup, and project management.
 */

test.describe('Hemis Demo UI', () => {
  test.beforeEach(async ({ page }) => {
    // Navigate to demo page
    await page.goto('/demo.html');

    // Wait for page to load (use domcontentloaded instead of networkidle
    // because WebSocket keeps retrying connection)
    await page.waitForLoadState('domcontentloaded');
  });

  test('should load the page successfully', async ({ page }) => {
    // Check title
    await expect(page).toHaveTitle(/Hemis Demo UI/);

    // Check main heading
    const heading = page.locator('h1');
    await expect(heading).toContainText('Hemis Demo UI');
  });

  test('should show connection status', async ({ page }) => {
    // Check status element exists
    const status = page.locator('#status');
    await expect(status).toBeVisible();

    // Check status indicator exists
    const indicator = page.locator('#statusIndicator');
    await expect(indicator).toBeVisible();

    // Check status text
    const statusText = page.locator('#statusText');
    await expect(statusText).toBeVisible();
  });

  test('should have all panels visible', async ({ page }) => {
    // Check all four panels are present
    const panels = page.locator('.panel');
    await expect(panels).toHaveCount(4);

    // Check panel titles
    await expect(page.locator('text=Search & Query')).toBeVisible();
    await expect(page.locator('text=Symbol Information')).toBeVisible();
    await expect(page.locator('text=Project Management')).toBeVisible();
    await expect(page.locator('text=System Information')).toBeVisible();
  });

  test('should have search input with default value', async ({ page }) => {
    const searchInput = page.locator('#searchQuery');
    await expect(searchInput).toBeVisible();
    await expect(searchInput).toHaveValue('parse');
  });

  test('should have symbol input with default value', async ({ page }) => {
    const symbolInput = page.locator('#symbolName');
    await expect(symbolInput).toBeVisible();
    await expect(symbolInput).toHaveValue('load-config');
  });

  test('should have project path input with default value', async ({ page }) => {
    const pathInput = page.locator('#projectPath');
    await expect(pathInput).toBeVisible();
    await expect(pathInput).toHaveValue('/home/user/hemis');
  });

  test('should have all action buttons enabled', async ({ page }) => {
    // Search panel buttons
    await expect(page.locator('#searchBtn')).toBeEnabled();

    // Symbol panel buttons
    await expect(page.locator('#symbolBtn')).toBeEnabled();

    // Project panel buttons
    await expect(page.locator('#indexBtn')).toBeEnabled();
    await expect(page.locator('#listBtn')).toBeEnabled();

    // System panel buttons
    await expect(page.locator('#healthBtn')).toBeEnabled();
    await expect(page.locator('#metricsBtn')).toBeEnabled();
  });

  test('should allow typing in search input', async ({ page }) => {
    const searchInput = page.locator('#searchQuery');
    await searchInput.clear();
    await searchInput.fill('test-query');
    await expect(searchInput).toHaveValue('test-query');
  });

  test('should allow typing in symbol input', async ({ page }) => {
    const symbolInput = page.locator('#symbolName');
    await symbolInput.clear();
    await symbolInput.fill('test-symbol');
    await expect(symbolInput).toHaveValue('test-symbol');
  });

  test('should clear results when clear button is clicked', async ({ page }) => {
    // Click clear button for search results
    const clearBtn = page.locator('text=Search & Query').locator('..').locator('button:has-text("Clear")');
    await clearBtn.click();

    // Check results were cleared
    const results = page.locator('#searchResults');
    await expect(results).toContainText('Cleared');
  });

  test('should have results containers', async ({ page }) => {
    // Check all result containers exist
    await expect(page.locator('#searchResults')).toBeVisible();
    await expect(page.locator('#symbolResults')).toBeVisible();
    await expect(page.locator('#projectResults')).toBeVisible();
    await expect(page.locator('#systemResults')).toBeVisible();
  });

  test('should have keyboard shortcuts registered', async ({ page }) => {
    // Focus search input with Ctrl+K
    await page.keyboard.press('Control+k');
    await expect(page.locator('#searchQuery')).toBeFocused();

    // Focus symbol input with Ctrl+I
    await page.keyboard.press('Control+i');
    await expect(page.locator('#symbolName')).toBeFocused();
  });

  test('should have proper styling classes', async ({ page }) => {
    // Check status indicator classes
    const indicator = page.locator('#statusIndicator');
    const classList = await indicator.getAttribute('class');
    expect(classList).toContain('status-indicator');
  });

  test('should have WebSocket connection script loaded', async ({ page }) => {
    // Check that WebSocket connection code is present
    const wsScriptPresent = await page.evaluate(() => {
      return typeof window.connect === 'function';
    });
    expect(wsScriptPresent).toBe(true);
  });

  test('should have all utility functions available', async ({ page }) => {
    // Check that UI functions are defined
    const functionsPresent = await page.evaluate(() => {
      return {
        connect: typeof window.connect === 'function',
        searchSymbols: typeof window.searchSymbols === 'function',
        getSymbolInfo: typeof window.getSymbolInfo === 'function',
        indexProject: typeof window.indexProject === 'function',
        listProjects: typeof window.listProjects === 'function',
        getHealth: typeof window.getHealth === 'function',
        getMetrics: typeof window.getMetrics === 'function',
      };
    });

    expect(functionsPresent.connect).toBe(true);
    expect(functionsPresent.searchSymbols).toBe(true);
    expect(functionsPresent.getSymbolInfo).toBe(true);
    expect(functionsPresent.indexProject).toBe(true);
    expect(functionsPresent.listProjects).toBe(true);
    expect(functionsPresent.getHealth).toBe(true);
    expect(functionsPresent.getMetrics).toBe(true);
  });

  test('should display proper initial messages in result panels', async ({ page }) => {
    // Check initial messages
    await expect(page.locator('#searchResults')).toContainText('Ready to search');
    await expect(page.locator('#symbolResults')).toContainText('Enter a symbol name');
    await expect(page.locator('#projectResults')).toContainText('Ready to index');
    await expect(page.locator('#systemResults')).toContainText('Click a button');
  });

  test('should be responsive (mobile viewport)', async ({ page }) => {
    // Set mobile viewport
    await page.setViewportSize({ width: 375, height: 667 });

    // Check that main elements are still visible
    await expect(page.locator('h1')).toBeVisible();
    await expect(page.locator('#status')).toBeVisible();

    // Panels should still be present (may stack vertically)
    const panels = page.locator('.panel');
    await expect(panels).toHaveCount(4);
  });

  test('should have proper HTML structure', async ({ page }) => {
    // Check document structure
    const container = page.locator('.container');
    await expect(container).toBeVisible();

    // Check panels container
    const panelsContainer = page.locator('.panels');
    await expect(panelsContainer).toHaveCount(2); // Two rows of panels
  });
});

test.describe('Hemis Demo UI - Accessibility', () => {
  test.beforeEach(async ({ page }) => {
    await page.goto('/demo.html');
    await page.waitForLoadState('networkidle');
  });

  test('should have proper labels for inputs', async ({ page }) => {
    // Check all inputs have associated labels
    const labels = await page.locator('label').count();
    expect(labels).toBeGreaterThan(0);

    // Check specific labels
    await expect(page.locator('label[for="searchQuery"]')).toContainText('Search Query');
    await expect(page.locator('label[for="symbolName"]')).toContainText('Symbol Name');
    await expect(page.locator('label[for="projectPath"]')).toContainText('Project Path');
  });

  test('should have proper button text', async ({ page }) => {
    // Check buttons have descriptive text
    await expect(page.locator('button:has-text("Search Symbols")')).toBeVisible();
    await expect(page.locator('button:has-text("Get Symbol Info")')).toBeVisible();
    await expect(page.locator('button:has-text("Index Project")')).toBeVisible();
    await expect(page.locator('button:has-text("Health Check")')).toBeVisible();
  });

  test('should have proper heading hierarchy', async ({ page }) => {
    // Check h1 is present and unique
    const h1 = page.locator('h1');
    await expect(h1).toHaveCount(1);

    // Check h2 headings for panels
    const h2 = page.locator('h2');
    await expect(h2).toHaveCount(4);
  });
});

test.describe('Hemis Demo UI - Error Handling', () => {
  test.beforeEach(async ({ page }) => {
    await page.goto('/demo.html');
    await page.waitForLoadState('networkidle');
  });

  test('should show error when search query is empty', async ({ page }) => {
    // Clear search input
    const searchInput = page.locator('#searchQuery');
    await searchInput.clear();

    // Click search button
    await page.locator('#searchBtn').click();

    // Wait for error message
    await page.waitForTimeout(500);

    // Check error is displayed
    const results = page.locator('#searchResults');
    await expect(results).toContainText('Please enter a search query');
  });

  test('should show error when symbol name is empty', async ({ page }) => {
    // Clear symbol input
    const symbolInput = page.locator('#symbolName');
    await symbolInput.clear();

    // Click get info button
    await page.locator('#symbolBtn').click();

    // Wait for error message
    await page.waitForTimeout(500);

    // Check error is displayed
    const results = page.locator('#symbolResults');
    await expect(results).toContainText('Please enter a symbol name');
  });

  test('should show error when project path is empty', async ({ page }) => {
    // Clear project path
    const pathInput = page.locator('#projectPath');
    await pathInput.clear();

    // Click index button
    await page.locator('#indexBtn').click();

    // Wait for error message
    await page.waitForTimeout(500);

    // Check error is displayed
    const results = page.locator('#projectResults');
    await expect(results).toContainText('Please enter a project path');
  });
});
