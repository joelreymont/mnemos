const { test, expect } = require('@playwright/test');

test('simple page loads', async ({ page }) => {
  await page.goto('http://localhost:8000/test-simple.html', { timeout: 5000 });
  const title = await page.title();
  console.log('Title:', title);
  expect(title).toBe('Simple Test');
});
