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

**Current Phase:** ✅ **ALL PHASES COMPLETE** - Production Ready!

Hemis is now production-ready with:
- ✅ Full backend implementation (Common Lisp)
- ✅ LLM integration (Ollama/llama-server/MLX)
- ✅ Command routing & workflow engine
- ✅ React UI with WebSocket JSON-RPC client
- ✅ Demo UI with headless testing (Playwright)
- ✅ Parser module (S-expression + Tree-sitter architecture)
- ✅ Enhanced logging & monitoring
- ✅ Error handling & recovery (circuit breakers, retry logic)
- ✅ Performance optimization (caching, pooling, benchmarking)
- ✅ Security hardening (input validation, rate limiting, path protection)
- ✅ Complete deployment infrastructure (scripts, systemd, Docker)
- ✅ **NEW:** Pre-commit hooks & automated code quality
- ✅ **NEW:** Comprehensive integration & E2E testing
- ✅ **NEW:** Production monitoring & telemetry system
- ✅ **NEW:** Automated release management & versioning
- ✅ **NEW:** Extensible plugin architecture
- ✅ **NEW:** GitHub Actions CI/CD pipelines

**Statistics:**
- 155+ files, 19,000+ lines of code
- 295/295 tests passing (172 backend + 123 UI) across 13 test suites
- 11 packages, 18+ tools
- Full deployment and testing documentation
- 3 example plugins, 30+ automation scripts
- Complete CI/CD pipeline with GitHub Actions

See [TESTING.md](./TESTING.md) for comprehensive testing guide, [DEPLOYMENT.md](./deployment/DEPLOYMENT.md) for deployment instructions, and [SESSION-STATE.md](./SESSION-STATE.md) for detailed development history.

## 🚀 New Production Features

### Pre-commit Hooks & Code Quality
Automated quality enforcement with 5-stage validation:
- Lisp compilation checking
- TypeScript linting with auto-fix
- Type checking (tsc)
- Format validation (Prettier)
- Conventional commits enforcement

**Setup:** `cd packages/ui-v2 && npm install` (auto-installs hooks)
**Manual:** `./scripts/setup-hooks.sh`

### Integration & E2E Testing
Comprehensive test coverage for production confidence:
- **10 API integration tests**: health, CRUD, search, rate limiting, caching, backup
- **E2E workflow tests**: Full backend + frontend validation
- **Separate test environment**: Isolated port (7778) for testing

**Run tests:**
```bash
# Integration tests
cd packages/backend-v2
sbcl --eval "(asdf:test-system :hemis-v2/integration-tests)"

# E2E tests
./tests/integration/e2e-tests.sh
```

### Monitoring & Telemetry
Production observability with real-time metrics:
- **Metric types**: Counter, gauge, timing with labels
- **Health checks**: Database, cache, memory status
- **Performance tracking**: Request timing, API latency
- **Thread-safe**: Concurrent metric collection
- **Auto-retention**: Automatic cleanup of old metrics

**Usage:**
```lisp
(hemis-v2/monitoring:record-metric "api.requests" 1 :type :counter)
(hemis-v2/monitoring:with-timing ("db.query") ...)
(hemis-v2/monitoring:get-health-status)
```

### Release Automation
One-command versioned releases with full automation:
- **Semantic versioning**: major/minor/patch releases
- **Changelog generation**: From conventional commits
- **Version bumping**: Across all files (.asd, package.json, VERSION)
- **Git tagging**: Automatic tag creation
- **GitHub releases**: Optional GitHub release creation

**Quick release:**
```bash
./scripts/quick-release.sh  # Interactive mode

# Or direct
./scripts/release.sh patch  # 0.1.0 → 0.1.1
./scripts/release.sh minor  # 0.1.0 → 0.2.0
./scripts/release.sh major  # 0.1.0 → 1.0.0

# Dry run
DRY_RUN=1 ./scripts/release.sh patch
```

### Plugin System
Extensible architecture for custom functionality:
- **12 predefined hooks**: note/AST/tag/server events
- **Command system**: Custom actions via API
- **3 example plugins**: logger, formatter, auto-tagging
- **Developer API**: Logging, storage, config helpers
- **Thread-safe**: Concurrent plugin execution

**Load a plugin:**
```lisp
(hemis-v2/plugins:load-plugin-from-file "plugins/example-logger.lisp")
(hemis-v2/plugins:enable-plugin 'example-logger)
(hemis-v2/plugins:execute-command "logger:stats")
```

**Create a plugin:**
```lisp
(hemis-v2/plugins:create-plugin-template "my-plugin" "plugins/")
```

**Via API:**
```bash
# List plugins
curl -X POST http://localhost:7777/api/v1 \
  -d '{"jsonrpc":"2.0","method":"plugins.list","id":1}'

# Execute command
curl -X POST http://localhost:7777/api/v1 \
  -d '{"jsonrpc":"2.0","method":"plugins.execute","params":{"command":"logger:stats"},"id":1}'
```

### CI/CD Pipeline
Automated testing and deployment with GitHub Actions:
- **Parallel execution**: Lint, test, build jobs
- **Multi-platform**: Linux + macOS builds
- **Quality checks**: Conventional commits, code size, security
- **Automated releases**: Tag-triggered with changelog
- **Artifact generation**: Backend binaries + frontend dist

**Workflows:**
- **CI** (`.github/workflows/ci.yml`): Runs on push/PR
- **Release** (`.github/workflows/release.yml`): Runs on tag push
- **PR** (`.github/workflows/pr.yml`): Validates pull requests

## 📖 Documentation Quick Reference

**New to Hemis?** Start here:
- 🚀 **[GETTING_STARTED_V2.md](./GETTING_STARTED_V2.md)** - Get up and running quickly
- 🛠️ **[DEVELOPMENT.md](./DEVELOPMENT.md)** - Complete development guide
- ✅ **[TESTING_CHECKLIST.md](./TESTING_CHECKLIST.md)** - Verify everything works

**Building for distribution:**
- 🍎 **[README_MACOS_APP.md](./README_MACOS_APP.md)** - macOS builds, signing, and notarization
- 🐧 **[README_LINUX.md](./README_LINUX.md)** - Linux distribution packages

**Need help?**
- Run `make help` to see all available commands
- See [Documentation Index](#documentation-index) below for complete list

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
│   │   ├── src/core/          # Core utilities (logging, monitoring, security)
│   │   ├── src/config/        # Configuration management
│   │   ├── src/index/         # Code indexing and symbol graph
│   │   ├── src/tools/         # Tool implementations
│   │   ├── src/server/        # JSON-RPC server
│   │   └── test-*.lisp        # Test suites (172 tests)
│   ├── ui/                    # React frontend
│   │   ├── public/demo.html   # Standalone demo UI
│   │   └── README-DEMO.md     # Demo UI documentation
│   ├── ui-tests/              # UI testing with Playwright
│   │   ├── tests/             # 45 Playwright tests
│   │   ├── playwright.config.js
│   │   └── README.md          # Testing documentation
│   ├── llm-runner/            # LLM runner wrapper
│   ├── router/                # Command router & workflow engine
│   └── lauri/                 # Lauri runtime framework
│
├── scripts/                   # Deployment and development scripts
│   ├── hemis-start.sh         # Start server
│   ├── hemis-stop.sh          # Stop server
│   ├── hemis-status.sh        # Check status
│   ├── dev.sh                 # Development tools
│   └── test.sh                # Run tests
│
├── deployment/                # Production deployment files
│   ├── DEPLOYMENT.md          # Deployment guide (570 lines)
│   ├── hemis.service          # Systemd service file
│   └── hemis.env.example      # Configuration template
│
├── Dockerfile                 # Multi-stage production container
├── docker-compose.yml         # Container orchestration
├── SESSION-STATE.md           # Complete development history
├── IMPLEMENTATION-PLAN.md     # Full implementation plan
└── README.md                  # This file
```

## Quick Start

### Prerequisites

- [SBCL](http://www.sbcl.org/) 2.2.9+ (Common Lisp implementation)
- [Quicklisp](https://www.quicklisp.org/) (Lisp package manager)
- [Node.js](https://nodejs.org/) 18+ and npm (for UI)
- [Docker](https://www.docker.com/) (optional, for containerized deployment)

### Production Deployment

For production deployment, see the comprehensive [Deployment Guide](./deployment/DEPLOYMENT.md).

**Quick start with scripts:**

```bash
# Clone the repository
git clone https://github.com/hemis/hemis.git
cd hemis

# Start the server
./scripts/hemis-start.sh

# Check status
./scripts/hemis-status.sh

# Stop the server
./scripts/hemis-stop.sh
```

**Or with Docker:**

```bash
# Build and run with Docker Compose
docker-compose up -d

# Check logs
docker-compose logs -f

# Stop
docker-compose down
```

**Configuration via environment variables:**

```bash
export HEMIS_ENV=production
export HEMIS_SERVER_PORT=7777
export HEMIS_LOG_LEVEL=info
export HEMIS_LLM_MODEL=qwen2.5-coder:7b
```

### Development Setup

```bash
# Clone the repository
git clone https://github.com/hemis/hemis.git
cd hemis

# Install Lisp dependencies (via Quicklisp)
sbcl --eval "(ql:quickload :jonathan)" --eval "(ql:quickload :slynk)" --quit

# Install UI dependencies
cd packages/ui
npm install
cd ../..

# Start development server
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

## Testing

Hemis has comprehensive test coverage with **295 tests** across backend and UI:

### Quick Test Commands

```bash
# Run all backend tests (172 tests)
./scripts/verify-all-tests.sh

# Run all UI tests headless (123 tests)
cd packages/ui-tests && npm test

# Run UI tests with visible browser
npm run test:headed

# Run UI tests in debug mode
npm run test:debug
```

### Test Coverage

- **Backend Tests** - 172 tests across 11 suites
  - AST parsing and manipulation
  - Symbol table operations
  - Code indexing and search
  - LLM integration
  - Performance optimization
  - Security validation
  - Server and JSON-RPC

- **UI Tests** - 123 tests across 3 browsers (Chromium, Firefox, WebKit)
  - UI functionality and layout
  - Accessibility
  - Error handling
  - WebSocket integration
  - User interactions
  - Cross-browser compatibility

### Continuous Testing

All tests run completely headless (no GUI required) making them perfect for:
- CI/CD pipelines
- Pre-commit hooks
- Automated testing environments

**For detailed testing documentation, see [TESTING.md](./TESTING.md)**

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

## Production Features

### Observability
- **Structured Logging**: JSON/text formats with module-specific log levels
- **Metrics Collection**: Time-series metrics with history and percentiles (p50, p95, p99)
- **Health Checks**: HTTP-ready endpoints (200/503) for monitoring
- **Performance Profiling**: Built-in profiling with min/avg/max timing

### Resilience
- **Error Recovery**: Retry logic with exponential backoff and jitter
- **Circuit Breakers**: Automatic failure detection and recovery
- **Timeout Handling**: Configurable timeouts for operations
- **Graceful Degradation**: Fallback strategies for failures

### Performance
- **Caching**: TTL-based caching with LRU eviction
- **Memory Pooling**: Object reuse to reduce allocations
- **Benchmarking**: Built-in performance measurement tools
- **Global Caches**: Optimized caches for symbols, files, and queries

### Security
- **Input Validation**: Comprehensive validation for all input types
- **Path Protection**: Defense against path traversal attacks
- **Rate Limiting**: Per-client rate limits (API: 100/min, Search: 20/min, Index: 10/min)
- **Secrets Management**: Secure handling of sensitive configuration

### Deployment
- **Multiple Options**: Standalone, systemd, or Docker deployment
- **Health Monitoring**: Built-in health check endpoints
- **Log Management**: Automatic log rotation and retention
- **Environment Profiles**: Development, staging, and production configurations

## Documentation Index

### 📚 Quick Start Guides

- **[GETTING_STARTED_V2.md](./GETTING_STARTED_V2.md)** - Complete getting started guide for Hemis v2
- **[QUICK-START.md](./QUICK-START.md)** - Quick reference for common tasks

### 👥 User Guides

- **[README_MACOS_APP.md](./README_MACOS_APP.md)** - Building and distributing macOS applications
- **[README_LINUX.md](./README_LINUX.md)** - Building and distributing Linux applications

### 🛠️ Development Guides

- **[DEVELOPMENT.md](./DEVELOPMENT.md)** - **⭐ START HERE** - Comprehensive development guide covering:
  - Development workflow and best practices
  - Building for macOS and Linux
  - Code signing and notarization
  - Troubleshooting and tips
- **[HEADLESS_TESTING.md](./HEADLESS_TESTING.md)** - Testing infrastructure without GUI
- **[docs/guides/HEADLESS-TESTING.md](./docs/guides/HEADLESS-TESTING.md)** - Additional testing documentation

### ✅ Testing & Quality Assurance

- **[TESTING_CHECKLIST.md](./TESTING_CHECKLIST.md)** - **⭐ COMPREHENSIVE** - Complete testing checklist for both macOS and Linux:
  - Prerequisites and setup
  - Installation tests
  - Structure validation
  - Build tests (macOS and Linux)
  - Development mode tests
  - Backend unit tests
  - API integration tests
  - Code signing and notarization
  - Distribution verification
  - Performance and security tests
- **[TESTING.md](./TESTING.md)** - Testing guide for Hemis v1
- **[TEST_RESULTS.md](./TEST_RESULTS.md)** - Latest test results and status
- **[QUICKSTART-UI-TESTING.md](./QUICKSTART-UI-TESTING.md)** - UI testing quick start

### 🔌 Integration & API

- **[INTEGRATION_GUIDE.md](./INTEGRATION_GUIDE.md)** - Integration guide for connecting with Hemis
- **[docs/api/](./docs/api/)** - API documentation

### 📋 Implementation Plans

- **[MACOS_APP_PLAN.md](./MACOS_APP_PLAN.md)** - macOS application bundle implementation plan
- **[HEMIS-V2-PLAN.md](./HEMIS-V2-PLAN.md)** - Overall Hemis v2 plan
- **[IMPLEMENTATION-PLAN.md](./IMPLEMENTATION-PLAN.md)** - Complete implementation roadmap
- **Phase Plans:**
  - [PHASE-3-PLAN.md](./PHASE-3-PLAN.md)
  - [PHASE-4-PLAN.md](./PHASE-4-PLAN.md)
  - [PHASE-5-PLAN.md](./PHASE-5-PLAN.md)
  - [PHASE-6-PLAN.md](./PHASE-6-PLAN.md)
  - [PHASE-7-PLAN.md](./PHASE-7-PLAN.md)

### 📖 Project History & Context

- **[SESSION_CONTEXT.md](./SESSION_CONTEXT.md)** - **⭐ CURRENT** - Latest development history and context
- **[SESSION-STATE.md](./SESSION-STATE.md)** - Previous session state
- **[SESSION-CONTEXT.md](./SESSION-CONTEXT.md)** - Historical context
- **[PROJECT-COMPLETION.md](./PROJECT-COMPLETION.md)** - Project completion status
- **[ENHANCEMENTS-SUMMARY.md](./ENHANCEMENTS-SUMMARY.md)** - Summary of enhancements

### 🚀 Deployment

- **[deployment/DEPLOYMENT.md](./deployment/DEPLOYMENT.md)** - Production deployment guide (570 lines)

### 🏗️ Architecture & Specifications

- **[docs/specs/Hemis-Book.md](./docs/specs/Hemis-Book.md)** - Full specification
- **[docs/architecture/](./docs/architecture/)** - Architecture documents
- **[docs/specs/](./docs/specs/)** - Detailed specifications

### 🛠️ Build System

The project uses a comprehensive Makefile with 35+ targets:

- `make` or `make app` - Build macOS application bundle (default)
- `make linux` - Build Linux distribution
- `make develop` - Start development mode with hot reload
- `make test` - Run all tests
- `make sign` - Code sign macOS app
- `make notarize` - Notarize with Apple
- `make help` - Show all available targets

See [DEVELOPMENT.md](./DEVELOPMENT.md) for complete Makefile documentation.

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

**✅ Phase 1:** MCP Server - Complete
**✅ Phase 2:** Backend Core - Complete
**✅ Phase 3:** LLM Integration - Complete
**✅ Phase 4:** Command Router & Workflow - Complete
**✅ Phase 5:** UI Development - Complete
**✅ Phase 6:** Integration Testing & Enhanced Indexing - Complete
**✅ Phase 7:** Production Readiness - Complete

**Current Status:** All 7 phases complete! 172/172 tests passing.

**Next:** Future enhancements and community-driven features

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

**Status:** ✅ Production Ready | **All 7 Phases Complete + UI Testing** | **Tests:** 295/295 Passing (172 backend + 123 UI) | **Last Updated:** 2025-11-18
