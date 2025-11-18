const { test, expect } = require('@playwright/test');

test('debug page load', async ({ page }) => {
  console.log('Navigating to page...');
  await page.goto('http://localhost:8000/demo.html', { waitUntil: 'domcontentloaded', timeout: 10000 });
  
  console.log('Page loaded');
  
  const title = await page.title();
  console.log('Title:', title);
  
  const h1 = await page.locator('h1').textContent().catch(() => 'NOT FOUND');
  console.log('H1:', h1);
  
  const html = await page.content();
  console.log('HTML length:', html.length);
  console.log('HTML preview:', html.substring(0, 200));
});
