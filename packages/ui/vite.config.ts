import { defineConfig, Plugin } from 'vite';
import react from '@vitejs/plugin-react';

// Plugin to fix HTML for WKWebView file:// loading
// - Removes crossorigin attributes (breaks file:// CORS)
// - Removes type="module" (ES modules don't work from file://)
// - Adds defer to scripts so they run after DOM is ready
function wkWebViewCompat(): Plugin {
  return {
    name: 'wkwebview-compat',
    transformIndexHtml(html) {
      return html
        .replace(/ crossorigin/g, '')
        .replace(/ type="module"/g, '')
        .replace(/<script src=/g, '<script defer src=');
    },
  };
}

export default defineConfig({
  plugins: [react(), wkWebViewCompat()],
  base: './',  // Use relative paths for file:// loading
  server: {
    port: 5173,
  },
  build: {
    outDir: 'dist',
    emptyOutDir: true,
    modulePreload: false,  // Don't add modulepreload links
    rollupOptions: {
      output: {
        // Use IIFE format for file:// compatibility (ES modules don't work in WKWebView file://)
        format: 'iife',
        // Put everything in one file
        inlineDynamicImports: true,
        // Name for the IIFE global
        name: 'HemisApp',
        entryFileNames: 'assets/[name]-[hash].js',
      },
    },
  },
});
