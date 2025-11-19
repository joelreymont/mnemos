import { defineConfig } from 'vitepress'

export default defineConfig({
  title: 'Hemis Documentation',
  description: 'A second brain for your codebase - Local-first, LLM-powered developer tool',
  base: '/hemis/',

  themeConfig: {
    logo: '/logo.svg',

    nav: [
      { text: 'Guide', link: '/guide/getting-started' },
      { text: 'API', link: '/api/overview' },
      { text: 'Plugins', link: '/plugins/overview' },
      { text: 'Deployment', link: '/deployment/docker' },
      { text: 'GitHub', link: 'https://github.com/joelreymont/hemis' }
    ],

    sidebar: {
      '/guide/': [
        {
          text: 'Introduction',
          items: [
            { text: 'Getting Started', link: '/guide/getting-started' },
            { text: 'Installation', link: '/guide/installation' },
            { text: 'Quick Start', link: '/guide/quickstart' },
            { text: 'Configuration', link: '/guide/configuration' }
          ]
        },
        {
          text: 'User Guide',
          items: [
            { text: 'Creating Notes', link: '/guide/creating-notes' },
            { text: 'Organizing with Tags', link: '/guide/tags' },
            { text: 'AST Integration', link: '/guide/ast' },
            { text: 'Searching Notes', link: '/guide/searching' },
            { text: 'Keyboard Shortcuts', link: '/guide/shortcuts' }
          ]
        },
        {
          text: 'Advanced',
          items: [
            { text: 'CLI Tool', link: '/guide/cli' },
            { text: 'Performance', link: '/guide/performance' },
            { text: 'Backup & Restore', link: '/guide/backup' }
          ]
        }
      ],
      '/api/': [
        {
          text: 'API Reference',
          items: [
            { text: 'Overview', link: '/api/overview' },
            { text: 'Notes API', link: '/api/notes' },
            { text: 'Search API', link: '/api/search' },
            { text: 'Tags API', link: '/api/tags' },
            { text: 'Plugins API', link: '/api/plugins' },
            { text: 'WebSocket API', link: '/api/websocket' }
          ]
        },
        {
          text: 'Client Libraries',
          items: [
            { text: 'TypeScript Client', link: '/api/typescript-client' },
            { text: 'Common Lisp Client', link: '/api/lisp-client' },
            { text: 'Mobile Client', link: '/api/mobile-client' }
          ]
        }
      ],
      '/plugins/': [
        {
          text: 'Plugin System',
          items: [
            { text: 'Overview', link: '/plugins/overview' },
            { text: 'Getting Started', link: '/plugins/getting-started' },
            { text: 'Plugin API', link: '/plugins/api' },
            { text: 'Hooks Reference', link: '/plugins/hooks' },
            { text: 'Examples', link: '/plugins/examples' }
          ]
        }
      ],
      '/deployment/': [
        {
          text: 'Deployment',
          items: [
            { text: 'Docker', link: '/deployment/docker' },
            { text: 'Production', link: '/deployment/production' },
            { text: 'Monitoring', link: '/deployment/monitoring' },
            { text: 'Backup Strategy', link: '/deployment/backup' }
          ]
        }
      ]
    },

    socialLinks: [
      { icon: 'github', link: 'https://github.com/joelreymont/hemis' }
    ],

    search: {
      provider: 'local'
    },

    footer: {
      message: 'Released under the MIT License.',
      copyright: 'Copyright © 2025 Joel Reymont'
    },

    editLink: {
      pattern: 'https://github.com/joelreymont/hemis/edit/main/docs-site/:path'
    }
  },

  markdown: {
    theme: {
      light: 'github-light',
      dark: 'github-dark'
    },
    lineNumbers: true
  }
})
