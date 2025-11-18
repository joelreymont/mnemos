# Hemis Implementation Plan

**Project:** Hemis - A Second Brain for Your Codebase
**Repository Structure:** Monorepo
**Development Approach:** Incremental, AI-driven, headless-first

---

## Table of Contents

1. [Overview](#overview)
2. [Repository Structure](#repository-structure)
3. [Phase 1: MCP Server](#phase-1-mcp-server)
4. [Phase 2: Backend Core](#phase-2-backend-core)
5. [Phase 3: LLM Integration](#phase-3-llm-integration)
6. [Phase 4: UI Development](#phase-4-ui-development)
7. [Phase 5: Indexing & Intelligence](#phase-5-indexing--intelligence)
8. [Phase 6: Lauri Integration](#phase-6-lauri-integration)
9. [Phase 7: Packaging & Distribution](#phase-7-packaging--distribution)
10. [Development Workflow](#development-workflow)
11. [Success Criteria](#success-criteria)

---

## Overview

### Vision

Hemis is a local-first, LLM-powered "second brain" for developers. It combines:
- **Common Lisp backend** for live, interactive development
- **Tree-sitter** for deep code understanding
- **Local LLM** (Qwen/Llama) for intelligent code analysis
- **React UI** via Lauri (Tauri-style WebView framework)
- **MCP integration** for AI-driven development

### Core Principles

1. **Headless-first**: Every component must work without GUI
2. **Interactive development**: REPL-driven, hot-reload everything
3. **AI-native**: Built to be driven by AI assistants
4. **Local-first**: No cloud dependencies, all data stays local
5. **Incremental**: Ship working features early and often

### Development Strategy

- Start with **MCP server** (enables AI-driven development)
- Build **backend incrementally** (test as we go)
- Add **LLM integration** (local models only)
- Develop **UI** (last, since backend can work headlessly)
- Package as **Lauri app** (final step)

---

## Repository Structure

```
hemis/                          # Root of monorepo
├── docs/                       # All documentation
│   ├── specs/                  # Specifications
│   ├── architecture/           # Architecture docs
│   ├── api/                    # API documentation
│   └── guides/                 # User and developer guides
│
├── packages/                   # Main code packages
│   ├── mcp/                    # MCP server (Phase 1)
│   │   ├── mcp-server.lisp
│   │   ├── mcp.asd
│   │   ├── README.md
│   │   └── tests/
│   │
│   ├── backend/                # Hemis backend (Phase 2-3)
│   │   ├── src/
│   │   │   ├── core/          # Core utilities
│   │   │   ├── config/        # Configuration
│   │   │   ├── index/         # Indexing engine
│   │   │   ├── tools/         # MCP tools implementation
│   │   │   ├── llm/           # LLM client
│   │   │   └── server/        # JSON-RPC server
│   │   ├── hemis.asd
│   │   ├── README.md
│   │   └── tests/
│   │
│   ├── ui/                     # React frontend (Phase 4)
│   │   ├── src/
│   │   │   ├── components/
│   │   │   ├── services/
│   │   │   └── App.tsx
│   │   ├── package.json
│   │   ├── vite.config.ts
│   │   └── README.md
│   │
│   ├── llm-runner/             # LLM runner wrapper (Phase 3)
│   │   ├── runner.lisp
│   │   ├── llm-runner.asd
│   │   ├── models/             # Model configs
│   │   └── README.md
│   │
│   └── lauri/                  # Lauri runtime (Phase 6)
│       ├── src/
│       │   ├── webview/
│       │   ├── bridge/
│       │   └── packaging/
│       ├── lauri.asd
│       └── README.md
│
├── scripts/                    # Build and utility scripts
│   ├── setup.sh
│   ├── dev.sh
│   ├── test.sh
│   └── build.sh
│
├── examples/                   # Example projects to index
│   └── sample-project/
│
├── .github/                    # GitHub configuration
│   └── workflows/
│       └── test.yml
│
├── SESSION-CONTEXT.md          # Current session state (auto-updated)
├── IMPLEMENTATION-PLAN.md      # This file
├── HEADLESS-TESTING.md         # Testing guide
├── README.md                   # Project overview
└── .gitignore
```

---

## Phase 1: MCP Server

**Goal:** Create a working MCP server that enables AI-driven interaction with Hemis.

### Tasks

1. **Setup monorepo structure**
   - Create `packages/mcp/` directory
   - Move existing context docs to `docs/`
   - Create `scripts/` for automation

2. **Implement MCP server**
   - Extract code from `hemis-mcp-context.md`
   - Create `packages/mcp/mcp-server.lisp`
   - Implement JSON-RPC protocol over stdio
   - Add Jonathan for JSON parsing
   - Integrate Slynk for REPL access

3. **Define initial MCP tools**
   - `lisp_eval` - Evaluate Lisp forms
   - `lisp_describe` - Describe symbols
   - `fs_read_text` - Read files
   - `fs_write_text` - Write files
   - `hemis_reload_system` - Reload ASDF systems
   - `hemis_reload_file` - Reload files
   - `hemis_reload_ui` - Reload UI (stub for now)
   - `hemis_apply_patch` - Apply patches (stub)

4. **Create build system**
   - Write `packages/mcp/mcp.asd` system definition
   - Add Quicklisp dependencies
   - Create startup script

5. **Test headlessly**
   - Write test suite
   - Verify tools work via stdio
   - Document usage

### Deliverables

- [ ] Working MCP server that responds to tool calls
- [ ] ASDF system definition for easy loading
- [ ] Test suite demonstrating all tools
- [ ] Documentation for using with Claude Code/Codex

### Success Criteria

- Can start MCP server with single command
- AI assistant can call all tools successfully
- Can connect SLY/SLIME to running server
- All tests pass

---

## Phase 2: Backend Core

**Goal:** Build the foundational Hemis backend components.

### Tasks

1. **Core package** (`packages/backend/src/core/`)
   - Basic utilities
   - Data structures
   - Error handling
   - Logging

2. **Configuration** (`packages/backend/src/config/`)
   - Global config loader (TOML)
   - Project config loader
   - Path management
   - Defaults and validation

3. **Index stubs** (`packages/backend/src/index/`)
   - File scanner
   - Symbol graph (basic)
   - Notes storage (simple JSON)
   - Project state management

4. **JSON-RPC Server** (`packages/backend/src/server/`)
   - HTTP/WebSocket server
   - Method dispatch
   - Error handling
   - Streaming responses

5. **Tools implementation** (`packages/backend/src/tools/`)
   - Implement actual tool logic
   - Connect to index
   - Return structured results

### Deliverables

- [ ] `hemis.asd` system definition
- [ ] All core packages loadable
- [ ] JSON-RPC server accepting requests
- [ ] Basic indexing working (file list, simple search)

### Success Criteria

- Can load full Hemis system
- Can start backend server
- Can query files and simple data
- Integration tests pass

---

## Phase 3: LLM Integration

**Goal:** Connect to local LLM for intelligent code analysis.

### Tasks

1. **LLM runner wrapper** (`packages/llm-runner/`)
   - Start/stop llama-server or Ollama
   - Health checks
   - Process supervision

2. **LLM client** (`packages/backend/src/llm/`)
   - HTTP client for LLM API
   - Message formatting
   - Tool schema generation
   - Streaming response handling
   - Tool call execution loop

3. **Prompt engineering**
   - System prompts for Hemis persona
   - Context assembly (code + index data)
   - Template system
   - Token management

4. **Tool integration**
   - LLM can call backend tools
   - Results fed back to LLM
   - Multi-turn conversations

5. **Model management**
   - Download models
   - Verify checksums
   - Store in app support directory
   - Model switching

### Deliverables

- [ ] Can start local LLM runner
- [ ] Backend can send queries to LLM
- [ ] LLM can call tools and use results
- [ ] Basic "explain code" flow works

### Success Criteria

- Can ask "what does this function do?" and get answer
- LLM successfully uses `find-usages` and `find-definition` tools
- Streaming responses work
- Model loads in reasonable time

---

## Phase 4: UI Development

**Goal:** Create the React frontend for Hemis.

### Tasks

1. **Project setup** (`packages/ui/`)
   - Vite + React + TypeScript
   - Tailwind CSS
   - shadcn/ui components
   - Code editor component

2. **JSON-RPC client** (`packages/ui/src/services/`)
   - WebSocket client
   - Request/response handling
   - Streaming support
   - Reconnection logic

3. **Core components**
   - Code viewer
   - File tree
   - Search panel
   - Notes panel
   - Conversation panel

4. **State management**
   - Project state
   - UI state
   - WebSocket connection state
   - Streaming response state

5. **Integration with backend**
   - Connect to JSON-RPC server
   - Call methods
   - Display results
   - Handle errors

### Deliverables

- [ ] React app builds successfully
- [ ] Can connect to backend
- [ ] Can browse files
- [ ] Can view code
- [ ] Can ask questions and see responses

### Success Criteria

- UI loads and connects to backend
- Can navigate project structure
- Can trigger LLM queries
- Responses stream in real-time
- No UI crashes or major bugs

---

## Phase 5: Indexing & Intelligence

**Goal:** Add deep code understanding via Tree-sitter and embeddings.

### Tasks

1. **Tree-sitter integration**
   - Add cl-tree-sitter bindings
   - Support multiple languages (Lisp, Python, JS, Rust)
   - Parse files into ASTs
   - Extract symbols and references

2. **Symbol graph**
   - Build graph of definitions and references
   - Store in SQLite
   - Query by symbol name
   - Find usages efficiently

3. **Embedding system**
   - Choose embedding model (local)
   - Generate embeddings for functions/methods
   - Store in vector database
   - Semantic search

4. **Notes and backlinks**
   - Attach notes to code locations
   - Bidirectional links
   - Markdown support
   - Search notes

5. **Incremental indexing**
   - Watch for file changes
   - Re-index only changed files
   - Update symbol graph incrementally
   - Background indexing

### Deliverables

- [ ] Tree-sitter parsing working
- [ ] Symbol graph populated
- [ ] Can find definitions and usages
- [ ] Semantic search working
- [ ] Notes system functional

### Success Criteria

- Can index a real project (e.g., Hemis itself)
- Find-definition works accurately
- Find-usages returns all references
- Semantic search finds related code
- Notes persist across sessions

---

## Phase 6: Lauri Integration

**Goal:** Package Hemis as a standalone macOS app using Lauri.

### Tasks

1. **Lauri core** (`packages/lauri/`)
   - WebView integration (cl-webkit)
   - Window management
   - IPC bridge
   - App lifecycle

2. **Resource management**
   - Bundle frontend assets
   - Locate resources at runtime
   - Path resolution

3. **App wrapper**
   - Main entry point
   - Start backend server
   - Create WebView window
   - Load UI
   - Handle shutdown

4. **macOS packaging**
   - Build script
   - Create .app bundle
   - Info.plist
   - Icon
   - Code signing

### Deliverables

- [ ] Lauri framework working
- [ ] Can launch Hemis as .app
- [ ] UI loads in WebView
- [ ] Backend runs in background
- [ ] Clean shutdown

### Success Criteria

- Double-click Hemis.app launches successfully
- UI appears in window
- All features work as in development mode
- App quits cleanly
- No external dependencies needed

---

## Phase 7: Packaging & Distribution

**Goal:** Make Hemis easy to install and distribute.

### Tasks

1. **Build automation**
   - Automated builds
   - Version management
   - Asset bundling
   - Binary optimization

2. **Code signing & notarization**
   - Developer certificate
   - Codesign
   - Notarize with Apple
   - Staple ticket

3. **Installer**
   - DMG creation
   - Installation wizard
   - Uninstaller
   - Auto-updater

4. **Documentation**
   - User guide
   - Installation instructions
   - Troubleshooting
   - FAQ

### Deliverables

- [ ] Signed and notarized .app
- [ ] DMG installer
- [ ] User documentation
- [ ] Release notes

### Success Criteria

- Users can download and install without issues
- App passes Gatekeeper
- No security warnings
- Clear documentation available

---

## Development Workflow

### Daily Development

1. **Start MCP server**
   ```bash
   ./scripts/dev.sh mcp
   ```

2. **Connect with SLY**
   ```
   M-x sly-connect (127.0.0.1:4008)
   ```

3. **Make changes**
   - Edit code
   - Reload via SLY or MCP tools
   - Test via REPL or automated tests

4. **Use AI assistant**
   - Claude Code can read/write files
   - Use `lisp_eval` to test changes
   - Use `hemis_reload_file` to apply changes

### Testing Strategy

1. **Unit tests**: Test individual functions
2. **Integration tests**: Test component interactions
3. **Headless tests**: Test via MCP and JSON-RPC
4. **Manual tests**: Test UI and end-to-end flows

### Version Control

- Commit frequently
- Clear commit messages
- Branch for features
- PR reviews (if working with others)

---

## Success Criteria

### Phase 1 (MCP Server)
- [x] MCP server responds to tool calls
- [x] Can connect SLY/SLIME
- [x] All basic tools work
- [x] Documentation complete

### Phase 2 (Backend Core)
- [ ] Backend loads without errors
- [ ] Can index a simple project
- [ ] JSON-RPC server accepts requests
- [ ] Tests pass

### Phase 3 (LLM Integration)
- [ ] LLM runner starts successfully
- [ ] Can ask questions about code
- [ ] Tool calls work
- [ ] Streaming responses work

### Phase 4 (UI)
- [ ] UI loads and connects
- [ ] Can browse code
- [ ] Can see LLM responses
- [ ] No major bugs

### Phase 5 (Indexing)
- [ ] Tree-sitter parsing works
- [ ] Symbol graph accurate
- [ ] Semantic search useful
- [ ] Notes persist

### Phase 6 (Lauri)
- [ ] App launches
- [ ] All features work
- [ ] Clean shutdown

### Phase 7 (Distribution)
- [ ] Signed and notarized
- [ ] Users can install
- [ ] Documentation clear

---

## Timeline (Estimated)

| Phase | Duration | Priority |
|-------|----------|----------|
| Phase 1: MCP Server | 1-2 days | **HIGH** |
| Phase 2: Backend Core | 3-5 days | **HIGH** |
| Phase 3: LLM Integration | 3-5 days | **MEDIUM** |
| Phase 4: UI Development | 5-7 days | **MEDIUM** |
| Phase 5: Indexing | 7-10 days | **HIGH** |
| Phase 6: Lauri Integration | 3-5 days | **LOW** |
| Phase 7: Distribution | 2-3 days | **LOW** |

**Total**: ~4-6 weeks for MVP

---

## Next Steps

**Immediate (Today):**
1. ✓ Create implementation plan (this document)
2. Create session context document
3. Reorganize repository into monorepo structure
4. Implement MCP server
5. Test MCP server headlessly

**This Week:**
- Complete Phase 1 (MCP Server)
- Start Phase 2 (Backend Core)

**This Month:**
- Complete Phases 1-3
- Have working headless backend with LLM

**Next Month:**
- Complete Phases 4-5
- Have working UI and indexing

---

## Notes

- This plan is **flexible** - adjust as needed
- **Headless-first** approach means we can test without UI
- **AI-driven** development via MCP server
- Focus on **working software** over perfect design
- **Document as we go** - keep SESSION-CONTEXT.md updated

---

**Last Updated:** 2025-11-18
**Current Phase:** 1 (MCP Server)
**Status:** In Progress
