---
layout: home

hero:
  name: "Hemis"
  text: "A Second Brain for Your Codebase"
  tagline: "Local-first, LLM-powered developer tool for deep code understanding"
  actions:
    - theme: brand
      text: Get Started
      link: /guide/getting-started
    - theme: alt
      text: View on GitHub
      link: https://github.com/joelreymont/hemis

features:
  - icon: 🧠
    title: Semantic Understanding
    details: Goes beyond syntax to understand code intent using local LLMs. Analyze, annotate, and explore your codebase with AI assistance.

  - icon: 🌳
    title: AST Integration
    details: Attach notes to specific code elements with tree-sitter parsing. Navigate your code at the structural level.

  - icon: 🔌
    title: Extensible Plugin System
    details: Extend functionality with custom plugins and hooks. 12 built-in hooks for complete customization.

  - icon: 🔒
    title: Local-First & Private
    details: All data stays on your machine. Complete privacy with no external dependencies or cloud services.

  - icon: 📱
    title: Cross-Platform
    details: Desktop web UI, mobile app for iOS/Android, and powerful CLI tool. Access your notes anywhere.

  - icon: ⚡
    title: High Performance
    details: Built with Common Lisp backend for speed. SQLite with FTS5 for instant search across thousands of notes.
---

## Why Hemis?

Modern codebases are complex. Understanding intent, relationships, and patterns requires more than reading code - it requires context, notes, and intelligent search.

**Hemis is your second brain for code:**
- 📝 Take notes on code with AST-level precision
- 🔍 Search semantically across your codebase
- 🤖 Use local LLMs to analyze and understand code
- 🏷️ Organize with flexible tagging
- 📊 Track architectural decisions and patterns

## Quick Example

```bash
# Install Hemis
git clone https://github.com/joelreymont/hemis.git
cd hemis

# Start the backend
cd packages/backend-v2
sbcl --load hemis-v2.asd
(ql:quickload :hemis-v2)
(hemis-v2:start-server)

# In another terminal, start the UI
cd packages/ui-v2
npm install
npm run dev
```

Visit `http://localhost:5173` and start annotating your code!

## Use Cases

### 📚 Documentation
Attach rich documentation to code elements. Better than comments, searchable, and organized.

### 🐛 Bug Investigation
Track investigation notes, hypotheses, and solutions alongside the relevant code.

### 🏗️ Architecture Decisions
Document why certain architectural decisions were made, linked to the actual code.

### 🎓 Learning New Codebases
Build understanding incrementally. Take notes as you explore unfamiliar code.

### 👥 Team Knowledge Sharing
Share insights, gotchas, and best practices within your codebase context.

## Key Features

### JSON-RPC 2.0 API
Clean, versioned API for all operations. Easy to integrate with any tool or editor.

### Full-Text Search
Powered by SQLite FTS5. Lightning-fast search with ranking and fuzzy matching.

### Plugin System
12 extensible hooks:
- `before-note-create`, `after-note-create`
- `before-note-update`, `after-note-update`
- `before-note-delete`, `after-note-delete`
- `before-search`, `after-search`
- `on-server-start`, `on-server-stop`
- `on-backup`, `on-error`

### Developer Tools
- Comprehensive CLI (`bin/hemis`)
- Performance profiling and flame graphs
- Code coverage reporting
- Automated benchmarking
- Database migrations

## Architecture

```
┌─────────────────┐
│   Frontend UI   │  ← React + TypeScript
│   (Port 5173)   │
└────────┬────────┘
         │ JSON-RPC 2.0
         │
┌────────┴────────┐
│  Backend Server │  ← Common Lisp (SBCL)
│   (Port 7777)   │
└────────┬────────┘
         │
┌────────┴────────┐
│  SQLite + FTS5  │  ← Local database
└─────────────────┘
```

## Community

- 🐛 [Report Issues](https://github.com/joelreymont/hemis/issues)
- 💬 [Discussions](https://github.com/joelreymont/hemis/discussions)
- 📖 [Contributing Guide](https://github.com/joelreymont/hemis/blob/main/CONTRIBUTING.md)

## License

MIT License - see [LICENSE](https://github.com/joelreymont/hemis/blob/main/LICENSE) for details.
