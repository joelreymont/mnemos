# Hemis Documentation Website

> **Status:** Foundation - Ready for implementation

Comprehensive documentation site built with VitePress, deployed to GitHub Pages.

## Features

### Documentation Structure

**Getting Started:**
- Quick Start Guide
- Installation
- Configuration
- First Steps Tutorial

**User Guide:**
- Creating Notes
- Organizing with Tags
- AST Integration
- Searching
- Keyboard Shortcuts

**Developer Guide:**
- Architecture Overview
- API Reference
- Plugin Development
- Contributing Guide
- Testing Guide

**Deployment:**
- Self-Hosting Guide
- Docker Deployment
- Production Best Practices

## Tech Stack

- **VitePress** - Vue-powered static site generator
- **Vue 3** - Interactive components
- **TypeScript** - Type-safe docs
- **GitHub Pages** - Free hosting

## Project Structure

```
docs-site/
├── .vitepress/
│   ├── config.ts          # VitePress config
│   └── theme/             # Custom theme
├── guide/
│   ├── getting-started.md
│   ├── installation.md
│   └── quickstart.md
├── api/
│   ├── notes.md
│   ├── plugins.md
│   └── websocket.md
├── plugins/
│   ├── development.md
│   ├── examples.md
│   └── api.md
├── deployment/
│   ├── docker.md
│   ├── production.md
│   └── monitoring.md
├── index.md               # Homepage
└── package.json
```

## Setup Instructions

### Initialize VitePress

```bash
cd docs-site

# Initialize npm project
npm init -y

# Install VitePress
npm install -D vitepress

# Create basic structure
npm install -D @vitepress/theme-default
```

### Create Configuration

**`.vitepress/config.ts`:**
```typescript
import { defineConfig } from 'vitepress'

export default defineConfig({
  title: 'Hemis Documentation',
  description: 'A second brain for your codebase',

  themeConfig: {
    nav: [
      { text: 'Guide', link: '/guide/getting-started' },
      { text: 'API', link: '/api/notes' },
      { text: 'Plugins', link: '/plugins/development' },
      { text: 'GitHub', link: 'https://github.com/joelreymont/hemis' }
    ],

    sidebar: {
      '/guide/': [
        {
          text: 'Introduction',
          items: [
            { text: 'Getting Started', link: '/guide/getting-started' },
            { text: 'Installation', link: '/guide/installation' },
            { text: 'Quick Start', link: '/guide/quickstart' }
          ]
        }
      ],
      '/api/': [
        {
          text: 'API Reference',
          items: [
            { text: 'Notes API', link: '/api/notes' },
            { text: 'Search API', link: '/api/search' },
            { text: 'Plugins API', link: '/api/plugins' },
            { text: 'WebSocket API', link: '/api/websocket' }
          ]
        }
      ]
    },

    socialLinks: [
      { icon: 'github', link: 'https://github.com/joelreymont/hemis' }
    ],

    footer: {
      message: 'Released under the MIT License.',
      copyright: 'Copyright © 2025 Joel Reymont'
    }
  }
})
```

### Add to package.json

```json
{
  "scripts": {
    "docs:dev": "vitepress dev",
    "docs:build": "vitepress build",
    "docs:preview": "vitepress preview"
  }
}
```

## Development

```bash
# Start development server
npm run docs:dev

# Access at http://localhost:5173
```

## Build and Deploy

### Build for Production

```bash
npm run docs:build

# Output in .vitepress/dist
```

### Deploy to GitHub Pages

**`.github/workflows/docs.yml`:**
```yaml
name: Deploy Docs

on:
  push:
    branches: [main]
  workflow_dispatch:

permissions:
  contents: read
  pages: write
  id-token: write

jobs:
  build:
    runs-on: ubuntu-latest
    steps:
      - uses: actions/checkout@v4

      - uses: actions/setup-node@v4
        with:
          node-version: 18
          cache: npm
          cache-dependency-path: docs-site/package-lock.json

      - name: Install dependencies
        working-directory: docs-site
        run: npm ci

      - name: Build docs
        working-directory: docs-site
        run: npm run docs:build

      - name: Upload artifact
        uses: actions/upload-pages-artifact@v2
        with:
          path: docs-site/.vitepress/dist

  deploy:
    needs: build
    runs-on: ubuntu-latest
    environment:
      name: github-pages
      url: ${{ steps.deployment.outputs.page_url }}
    steps:
      - name: Deploy to GitHub Pages
        id: deployment
        uses: actions/deploy-pages@v2
```

## Content Creation

### Homepage (`index.md`)

```markdown
---
layout: home

hero:
  name: "Hemis"
  text: "A Second Brain for Your Codebase"
  tagline: "Local-first, LLM-powered developer tool for code understanding"
  actions:
    - theme: brand
      text: Get Started
      link: /guide/getting-started
    - theme: alt
      text: View on GitHub
      link: https://github.com/joelreymont/hemis

features:
  - title: Semantic Understanding
    details: Goes beyond syntax to understand code intent using local LLMs
  - title: AST Integration
    details: Attach notes to specific code elements with tree-sitter parsing
  - title: Plugin System
    details: Extend functionality with custom plugins and hooks
  - title: Local-First
    details: All data stays on your machine, complete privacy
---
```

### API Documentation

Auto-generate from code using JSDoc/TypeDoc:

```bash
# Generate TypeScript API docs
npx typedoc --out docs-site/api/generated packages/ui-v2/src

# Include in VitePress
```

## Search Integration

Add Algolia DocSearch or local search:

```typescript
// .vitepress/config.ts
export default defineConfig({
  themeConfig: {
    search: {
      provider: 'local' // or 'algolia'
    }
  }
})
```

## Analytics

Add analytics to track documentation usage:

```typescript
// .vitepress/config.ts
export default defineConfig({
  head: [
    ['script', {
      async: true,
      src: 'https://www.googletagmanager.com/gtag/js?id=G-XXXXXXXXXX'
    }]
  ]
})
```

## Next Steps

1. Initialize VitePress project
2. Create basic page structure
3. Write getting started guide
4. Document API endpoints
5. Add plugin development guide
6. Set up GitHub Pages deployment
7. Add search functionality
8. Collect feedback and iterate

## Resources

- [VitePress Documentation](https://vitepress.dev/)
- [Vue 3 Documentation](https://vuejs.org/)
- [GitHub Pages](https://pages.github.com/)
