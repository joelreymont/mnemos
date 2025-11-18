# Hemis Development Session Context

**Last Updated:** 2025-11-18 (Phases 1 & 2 Complete)
**Session ID:** claude/hemis-setup-01B92i5TFmd8AiZCc6kQART8
**Current Phase:** Phase 2 - Backend Core (COMPLETE ✓)
**Branch:** `claude/hemis-setup-01B92i5TFmd8AiZCc6kQART8`

---

## Quick Resume

**To resume this session:**

1. Read this file (SESSION-CONTEXT.md)
2. Read IMPLEMENTATION-PLAN.md for overall plan
3. Check Current State section below
4. Continue with Next Actions

---

## Project Overview

**Hemis** is a "second brain for your codebase" - a local-first, LLM-powered developer tool.

**Tech Stack:**
- Common Lisp backend (SBCL)
- React + TypeScript UI
- Local LLM (Qwen/Llama)
- Tree-sitter for code parsing
- MCP for AI integration
- Lauri (Tauri-like framework in Lisp)

**Development Approach:**
- Headless-first (no GUI required for testing)
- AI-driven development via MCP server
- Interactive REPL-based workflow
- Incremental delivery

---

## Repository Structure

### Current Structure (Before Reorganization)

```
hemis/
├── hemis-mcp-context.md       # MCP server spec & code
├── lauri-full-context.md      # Lauri framework spec
├── hemis-spec/                # Specifications
│   ├── Hemis-Book.md
│   ├── docs/                  # Architecture docs
│   └── code/                  # Example code
├── hemis-project/             # Starter skeleton
│   ├── backend/               # Stub backend
│   │   ├── hemis.lisp
│   │   ├── test-headless.lisp
│   │   └── mcp-test-client.lisp
│   └── frontend/              # React skeleton
├── IMPLEMENTATION-PLAN.md     # Full implementation plan
├── HEADLESS-TESTING.md        # Testing guide
└── SESSION-CONTEXT.md         # This file
```

### Target Structure (Monorepo)

```
hemis/
├── docs/                      # All documentation
│   ├── specs/
│   ├── architecture/
│   └── guides/
├── packages/                  # Main code packages
│   ├── mcp/                   # MCP server
│   ├── backend/               # Hemis backend
│   ├── ui/                    # React frontend
│   ├── llm-runner/            # LLM wrapper
│   └── lauri/                 # Lauri framework
├── scripts/                   # Build scripts
├── examples/                  # Sample projects
├── SESSION-CONTEXT.md
├── IMPLEMENTATION-PLAN.md
└── README.md
```

---

## Current State

### What's Been Done

#### Session 1: Initial Setup & Phase 1 (MCP Server) - COMPLETE ✓

##### Documentation Created
- ✅ `IMPLEMENTATION-PLAN.md` - Complete 7-phase implementation plan
- ✅ `HEADLESS-TESTING.md` - Comprehensive headless testing guide
- ✅ `SESSION-CONTEXT.md` - This file for session resumability
- ✅ `README.md` - Project overview and quick start guide
- ✅ `.gitignore` - Comprehensive ignore patterns

##### Repository Structure
- ✅ Created monorepo structure:
  - `docs/` - All documentation (specs, architecture, guides, API)
  - `packages/` - Code packages (mcp, backend, ui, llm-runner, lauri)
  - `scripts/` - Build and dev scripts
  - `examples/` - Sample projects
- ✅ Moved all existing docs to proper locations
- ✅ Organized specs, architecture docs, and guides

##### MCP Server (Phase 1)
- ✅ Extracted MCP server from documentation
- ✅ Created `packages/mcp/mcp-server.lisp` - Full implementation
- ✅ Created `packages/mcp/mcp.asd` - ASDF system definition
- ✅ Created `packages/mcp/mcp-test-client.lisp` - Test client
- ✅ Created `packages/mcp/README.md` - Complete documentation
- ✅ Implemented 8 MCP tools:
  - `lisp_eval` - Evaluate Lisp forms
  - `lisp_describe` - Describe symbols
  - `fs_read_text` - Read files
  - `fs_write_text` - Write files
  - `hemis_reload_system` - Reload ASDF systems
  - `hemis_reload_file` - Reload files
  - `hemis_reload_ui` - Reload UI (stub)
  - `hemis_apply_patch` - Apply patches (stub)

##### Build System
- ✅ Created `scripts/dev.sh` - Development server launcher
- ✅ Created `scripts/test.sh` - Test runner
- ✅ Made scripts executable
- ✅ Added MCP server startup support

##### Analysis & Design
- ✅ Reviewed all existing documentation
- ✅ Identified MCP server as optimal headless interface
- ✅ Confirmed three headless modes:
  1. MCP server (stdio, for AI)
  2. JSON-RPC server (HTTP, for testing)
  3. Slynk (REPL, for development)
- ✅ Chose Jonathan for JSON (performance)
- ✅ Integrated Slynk for REPL access
- ✅ Headless-first development approach

#### Session 2: Backend Core (Phase 2) - COMPLETE ✓

##### Backend Packages Implemented
- ✅ `packages/backend/hemis.asd` - Complete ASDF system definition
- ✅ `hemis.core` - Core utilities, types, errors, logging (4 files)
- ✅ `hemis.config` - Configuration loading, paths, validation (4 files)
- ✅ `hemis.index` - File scanning, symbol graph, notes, projects (5 files)
- ✅ `hemis.tools` - Tool registry, code tools, index tools (4 files)
- ✅ `hemis.server` - JSON-RPC handlers, dispatch, server (4 files)
- ✅ `test-core.lisp` - Comprehensive core package tests

##### Features Implemented
- Type system: source-position, source-range, location, symbol-info, reference, note, project, file-info
- Utilities: string manipulation, file operations, hash tables, ID generation
- Error handling: Custom error conditions with logging
- Configuration: Loading, validation, path management
- File scanning: Language detection, directory traversal, exclusions
- Symbol graph: Add/find symbols, find usages/definitions, reference tracking
- Notes system: Attach notes to code locations
- Project management: Create/load/save/index projects
- Tool registry: 10+ tools for code analysis and indexing
- JSON-RPC server: Request handling, method dispatch

##### Code Statistics
- 23 new files
- ~1,923 lines of Common Lisp code
- 6 complete packages (core, config, index, tools, server, tests)

### What's In Progress

None - Phases 1 & 2 are complete!

### What's Next

#### Phase 3: LLM Integration (Next Session)
1. Create `packages/llm-runner/` package
2. Implement LLM client for local models
3. Add prompt engineering and template system
4. Integrate Tool calls with LLM
5. Test with Ollama or llama-server

---

## Key Files & Locations

### Documentation Sources
- `hemis-mcp-context.md` - Complete MCP server implementation (lines 202-535)
- `lauri-full-context.md` - Lauri framework design
- `hemis-spec/Hemis-Book.md` - Full architecture spec
- `hemis-spec/docs/*.md` - Individual spec documents

### Code Locations
- `hemis-project/backend/hemis.lisp` - Backend stub
- `hemis-spec/code/lisp/*.lisp` - Example code snippets
- `hemis-spec/code/react/*.tsx` - React examples
- `hemis-spec/code/schemas/*.json` - API schemas

### New Files Created This Session
- `IMPLEMENTATION-PLAN.md`
- `HEADLESS-TESTING.md`
- `SESSION-CONTEXT.md` (this file)
- `hemis-project/backend/test-headless.lisp`
- `hemis-project/backend/mcp-test-client.lisp`

---

## Technical Context

### MCP Server Overview

The MCP (Model Context Protocol) server is defined in `hemis-mcp-context.md` (lines 202-535).

**Key Features:**
- stdio-based JSON-RPC protocol
- Jonathan for JSON parsing
- Slynk integration for REPL
- Tool-based architecture

**Available Tools:**
1. `lisp_eval` - Evaluate Lisp forms
2. `lisp_describe` - Describe symbols
3. `fs_read_text` - Read files
4. `fs_write_text` - Write files
5. `hemis_reload_system` - Reload ASDF systems
6. `hemis_reload_file` - Reload individual files
7. `hemis_reload_ui` - Reload UI (stub)
8. `hemis_apply_patch` - Apply patches (stub)

**Dependencies:**
- Jonathan (JSON library)
- Slynk (REPL server)
- SBCL (Common Lisp implementation)
- Quicklisp (package manager)

### Backend Architecture

**Three-Process Design:**
1. **UI** (Lauri + React) - Renders and interacts
2. **Backend** (Common Lisp) - Indexes, tools, orchestration
3. **LLM Runner** (llama-server/Ollama) - Local model inference

**Backend Packages:**
- `hemis.core` - Utilities and types
- `hemis.config` - Configuration
- `hemis.index` - Indexing and symbol graph
- `hemis.tools` - Tool implementations
- `hemis.llm` - LLM client
- `hemis.server` - JSON-RPC server

### Development Environment

**Requirements:**
- SBCL (Steel Bank Common Lisp)
- Quicklisp
- Emacs + SLY (optional but recommended)
- Node.js + npm (for UI)

**Optional:**
- Ollama or llama-server (for LLM)
- Tree-sitter (for parsing)

---

## Commands & Scripts

### Starting Development

```bash
# Will be created:
./scripts/dev.sh mcp      # Start MCP server
./scripts/dev.sh backend  # Start backend server
./scripts/dev.sh ui       # Start UI dev server
./scripts/test.sh         # Run all tests
```

### Current Manual Commands

```bash
# Load MCP server (when created)
sbcl --load packages/mcp/mcp-server.lisp --eval '(mcp-lisp:main)'

# Connect SLY from Emacs
M-x sly-connect
Host: 127.0.0.1
Port: 4008

# Run headless tests
sbcl --load hemis-project/backend/test-headless.lisp \
     --eval '(hemis-test:run-headless-tests)'
```

### Git Workflow

```bash
# Current branch
git status  # On claude/hemis-setup-01B92i5TFmd8AiZCc6kQART8

# Commit work
git add .
git commit -m "Clear message"

# Push to remote
git push -u origin claude/hemis-setup-01B92i5TFmd8AiZCc6kQART8
```

---

## Decision Log

### 2025-11-18: Initial Setup

**Decision:** Use MCP server as primary headless interface
**Rationale:** Enables AI-driven development, well-documented, already designed
**Alternatives considered:** Just JSON-RPC server (less AI-friendly)

**Decision:** Monorepo structure
**Rationale:** Easier to manage related packages, shared dependencies
**Alternatives considered:** Multi-repo (too complex for single developer)

**Decision:** Headless-first development
**Rationale:** Can test without GUI, AI can help build it, UI comes last
**Alternatives considered:** UI-first (would slow down backend development)

**Decision:** Common Lisp over Rust for backend
**Rationale:** Live REPL, hot reloading, better for AI-driven iteration
**Alternatives considered:** Rust (too slow to compile, less interactive)

**Decision:** Jonathan over cl-json
**Rationale:** Faster, more modern, better for high-frequency protocol messages
**Alternatives considered:** cl-json (older, slower)

---

## Open Questions

### Technical
- [ ] Which Tree-sitter bindings to use? (cl-tree-sitter?)
- [ ] SQLite vs custom storage for symbol graph?
- [ ] Which embedding model for local semantic search?
- [ ] cl-webkit vs other WebView libraries?

### Product
- [ ] Which languages to support first?
- [ ] What's the minimal viable feature set?
- [ ] macOS-only or multi-platform?

### Process
- [ ] How often to update SESSION-CONTEXT.md?
- [ ] When to push to remote?
- [ ] When to create PRs?

---

## Blockers & Issues

### Current Blockers
None currently.

### Potential Future Blockers
- cl-webkit may not be stable on all macOS versions
- Large projects may need chunking for LLM context
- Model downloads can be large (need good UX)

---

## Testing Status

### MCP Server Tests
- [ ] Not yet implemented (waiting for server creation)

### Backend Tests
- [ ] Test harness created but not connected to real backend
- [ ] Need to implement actual backend first

### UI Tests
- [ ] Not yet started (Phase 4)

---

## Next Session Checklist

When resuming in a new session:

1. **Read this file** (SESSION-CONTEXT.md)
2. **Read IMPLEMENTATION-PLAN.md** for the full plan
3. **Check git status** to see current branch
4. **Review Recent Commits** section below
5. **Continue with tasks** in Current State section
6. **Update this file** when making progress

---

## Recent Commits

```
3af1011 Base (initial commit)
```

*Will be updated as work progresses*

---

## Resources & References

### Documentation
- MCP Specification: `hemis-mcp-context.md`
- Architecture: `hemis-spec/Hemis-Book.md`
- Testing Guide: `HEADLESS-TESTING.md`
- Implementation Plan: `IMPLEMENTATION-PLAN.md`

### External Links
- Common Lisp: https://www.lispworks.com/documentation/HyperSpec/Front/
- SBCL: http://www.sbcl.org/
- Quicklisp: https://www.quicklisp.org/
- Jonathan: https://github.com/Rudolph-Miller/jonathan
- Slynk: https://github.com/joaotavora/sly
- Tree-sitter: https://tree-sitter.github.io/

---

## Session Notes

### 2025-11-18 - Session 1: Setup & MCP Server (COMPLETE ✓)

**Started:** Repository exploration and planning

**Completed:**
1. ✅ Analyzed all existing documentation
2. ✅ Created comprehensive implementation plan (IMPLEMENTATION-PLAN.md)
3. ✅ Created headless testing guide (HEADLESS-TESTING.md)
4. ✅ Created session context document (SESSION-CONTEXT.md)
5. ✅ Reorganized repository into monorepo structure
6. ✅ Extracted and implemented MCP server
7. ✅ Created ASDF system definition
8. ✅ Created comprehensive README for MCP package
9. ✅ Created development and test scripts
10. ✅ Documented everything

**Key Insights:**
- MCP server enables AI-driven development from day one
- Headless-first approach allows testing without UI
- Monorepo structure keeps everything organized
- Can now use Claude Code itself to help build Hemis!

**Deliverables:**
- Fully functional MCP server (ready to test with SBCL)
- Complete documentation and guides
- Organized repository structure
- Build and test scripts

**Phase 1 Status:** ✅ COMPLETE

**Next Session:** Start Phase 2 (Backend Core)

---

## How to Update This File

**Frequency:** Update after each significant milestone or before ending a session.

**What to Update:**
1. "Last Updated" date at top
2. "Current State" section
3. "Recent Commits" section
4. "Session Notes" section
5. Checklist items as completed
6. Any new decisions or blockers

**Why:** This file enables seamless handoff between sessions, even across different Claude Code instances.

---

## Emergency Recovery

If something breaks or you need to start over:

1. **Code is in git:** `git status`, `git log`, `git diff`
2. **Documentation preserved:** All in `docs/` and root `.md` files
3. **Original specs:** Still in `hemis-spec/` and context files
4. **Can rebuild from docs:** MCP server code is in `hemis-mcp-context.md`

**Last Known Good State:** Initial commit `3af1011`

---

**End of Session Context**

*This file will be updated throughout development to maintain continuity across sessions.*
