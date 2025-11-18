# Hemis

> **A second brain for your codebase**

Hemis is a local-first, LLM-powered developer tool that provides deep code understanding, semantic search, and intelligent navigation for your projects.

## What is Hemis?

Hemis combines:
- **Common Lisp backend** for interactive, REPL-driven development
- **Tree-sitter** for accurate code parsing across multiple languages
- **Local LLM** (Qwen/Llama) for intelligent code analysis
- **React UI** via Lauri (a Tauri-like framework in Lisp)
- **MCP integration** for AI-driven development

## Features

- 🧠 **Semantic Code Understanding** - Goes beyond syntax to understand intent
- 🔍 **Intent-Aware Search** - Find code by what it does, not just what it's called
- 📝 **Notes & Backlinks** - Attach notes to code and track relationships
- 🔗 **Symbol Navigation** - Jump to definitions, find all usages
- 💬 **AI Chat Interface** - Ask questions about your codebase
- 🏃 **Fast Incremental Indexing** - Updates as you code
- 🔒 **Local-First** - All data stays on your machine

## Status

**Current Phase:** Phase 1 - MCP Server (In Progress)

This project is in active development. See [IMPLEMENTATION-PLAN.md](./IMPLEMENTATION-PLAN.md) for the full roadmap.

## Repository Structure

This is a monorepo containing all Hemis components:

```
hemis/
├── docs/                      # Documentation
│   ├── specs/                 # Specifications
│   ├── architecture/          # Architecture docs
│   ├── api/                   # API documentation
│   └── guides/                # User and developer guides
│
├── packages/                  # Main code packages
│   ├── mcp/                   # MCP server for AI integration
│   ├── backend/               # Hemis backend (Common Lisp)
│   ├── ui/                    # React frontend
│   ├── llm-runner/            # LLM runner wrapper
│   └── lauri/                 # Lauri runtime framework
│
├── scripts/                   # Build and development scripts
├── examples/                  # Example projects
│
├── SESSION-CONTEXT.md         # Current development state
├── IMPLEMENTATION-PLAN.md     # Full implementation plan
└── README.md                  # This file
```

## Quick Start

### Prerequisites

- [SBCL](http://www.sbcl.org/) (Common Lisp implementation)
- [Quicklisp](https://www.quicklisp.org/) (Lisp package manager)
- [Node.js](https://nodejs.org/) 18+ and npm (for UI)
- [Emacs](https://www.gnu.org/software/emacs/) + [SLY](https://github.com/joaotavora/sly) (optional, for development)

### Development Setup

```bash
# Clone the repository
git clone <repository-url>
cd hemis

# Install Lisp dependencies (via Quicklisp)
sbcl --eval "(ql:quickload :jonathan)" --eval "(ql:quickload :slynk)" --quit

# Install UI dependencies
cd packages/ui
npm install
cd ../..

# Start the MCP server (when ready)
./scripts/dev.sh mcp
```

## Development

### Headless Development

Hemis is designed to work **without a GUI**, which enables:
- Testing without UI dependencies
- AI-driven development via MCP
- REPL-based interactive development

See [docs/guides/HEADLESS-TESTING.md](./docs/guides/HEADLESS-TESTING.md) for details.

### Development Workflow

1. **Start MCP server** - Enables AI assistant interaction
2. **Connect SLY** - For REPL-driven development
3. **Make changes** - Edit code in your editor
4. **Reload** - Hot-reload via REPL or MCP tools
5. **Test** - Run automated tests or manual testing

### Using with AI Assistants

Hemis includes an MCP (Model Context Protocol) server that allows AI assistants like Claude Code to:
- Read and write files
- Evaluate Lisp code
- Reload systems and files
- Test changes interactively

This enables AI-driven development where the AI can help build Hemis itself!

## Architecture

Hemis uses a **three-process architecture**:

1. **UI Process** (Lauri + React)
   - Renders code, notes, and conversations
   - Communicates via JSON-RPC with backend

2. **Backend Process** (Common Lisp)
   - Indexes code and maintains symbol graph
   - Provides tools for LLM to use
   - Serves JSON-RPC API for UI

3. **LLM Runner Process** (llama-server / Ollama)
   - Runs local language model
   - Provides completions and tool calls
   - No application logic

See [docs/specs/Hemis-Book.md](./docs/specs/Hemis-Book.md) for full architecture details.

## Documentation

- **[IMPLEMENTATION-PLAN.md](./IMPLEMENTATION-PLAN.md)** - Complete implementation roadmap
- **[SESSION-CONTEXT.md](./SESSION-CONTEXT.md)** - Current development state
- **[docs/guides/HEADLESS-TESTING.md](./docs/guides/HEADLESS-TESTING.md)** - Testing without GUI
- **[docs/specs/Hemis-Book.md](./docs/specs/Hemis-Book.md)** - Full specification
- **[docs/architecture/](./docs/architecture/)** - Architecture documents

## Contributing

This is currently a personal project, but contributions and feedback are welcome!

### Development Process

1. Read [IMPLEMENTATION-PLAN.md](./IMPLEMENTATION-PLAN.md)
2. Check [SESSION-CONTEXT.md](./SESSION-CONTEXT.md) for current state
3. Pick a task from the current phase
4. Test headlessly (see testing guide)
5. Submit PR with clear description

## Roadmap

See [IMPLEMENTATION-PLAN.md](./IMPLEMENTATION-PLAN.md) for the detailed 7-phase plan.

**Current:** Phase 1 - MCP Server
**Next:** Phase 2 - Backend Core
**Future:** LLM Integration, UI, Indexing, Packaging

## Philosophy

### Why Common Lisp?

- **Interactive development** - REPL-driven, hot code reloading
- **AI-friendly** - Easy for AI to iterate and experiment
- **Powerful** - Macros, condition system, introspection
- **Stable** - Decades of refinement, battle-tested

### Why Local-First?

- **Privacy** - Your code never leaves your machine
- **Speed** - No network latency
- **Reliability** - Works offline
- **Control** - You own your data

### Why Headless-First?

- **Testability** - Easy to automate
- **AI Development** - AI can help build it
- **Flexibility** - UI is optional
- **Focus** - Backend first, polish later

## License

[To be determined]

## Acknowledgments

Inspired by:
- [Tauri](https://tauri.app/) - For the desktop app framework idea
- [Tree-sitter](https://tree-sitter.github.io/) - For code parsing
- [Sourcegraph](https://sourcegraph.com/) - For code intelligence
- [Roam Research](https://roamresearch.com/) - For backlinks and notes

Built with:
- [SBCL](http://www.sbcl.org/)
- [Jonathan](https://github.com/Rudolph-Miller/jonathan)
- [Slynk](https://github.com/joaotavora/sly)
- [React](https://react.dev/)
- [Vite](https://vitejs.dev/)

---

**Status:** In Development | **Phase:** 1 (MCP Server) | **Last Updated:** 2025-11-18
