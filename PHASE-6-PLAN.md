# Phase 6: Integration Testing & Enhanced Indexing - Execution Plan

**Created:** 2025-11-18
**Status:** In Progress
**Goal:** Test full stack end-to-end and enhance indexing with Tree-sitter

---

## Overview

Phase 6 focuses on integration testing and enhancing the indexing system. We need to verify that all components (MCP server, backend, LLM, router, UI) work together seamlessly, and then add deep code understanding via Tree-sitter.

---

## Architecture Verification

```
UI (React + WebSocket)
     ↓
Backend JSON-RPC Server (hemis.server)
     ↓
Command Router (hemis.router)
     ↓
  ┌──┴───┬─────────┬──────────┐
  ↓      ↓         ↓          ↓
Tools  LLM    Workflow    Index
  ↓      ↓         ↓          ↓
       MCP Server (for dev)
```

---

## Tasks

### 1. Integration Testing Setup
- [ ] Create integration test suite
- [ ] Set up test environment
- [ ] Create test fixtures (sample projects)
- [ ] Add test utilities

### 2. Backend Integration Tests
- [ ] Test backend server startup
- [ ] Test JSON-RPC protocol
- [ ] Test all tool executions
- [ ] Test router command handling
- [ ] Test LLM integration (with mock)
- [ ] Test workflow execution
- [ ] Test error handling

### 3. Full Stack Integration Tests
- [ ] Start backend server programmatically
- [ ] Connect UI client
- [ ] Test end-to-end flows:
  - Open project
  - Search code
  - Ask LLM questions
  - Execute workflows
  - Stream responses
- [ ] Test reconnection logic
- [ ] Test error scenarios

### 4. Tree-sitter Integration
- [ ] Research cl-tree-sitter bindings
- [ ] Add Tree-sitter to dependencies
- [ ] Create parser wrapper
- [ ] Support languages:
  - Common Lisp
  - Python
  - JavaScript/TypeScript
  - Rust (optional)
- [ ] Extract symbols from AST
- [ ] Extract references from AST

### 5. Enhanced Symbol Graph
- [ ] Upgrade symbol graph with AST data
- [ ] Store precise locations (line, column, byte offset)
- [ ] Store symbol types (function, class, variable, etc.)
- [ ] Build reference graph (who calls whom)
- [ ] Add parent-child relationships (e.g., methods in classes)
- [ ] Optimize queries

### 6. Incremental Indexing
- [ ] File watcher integration
- [ ] Detect changed files
- [ ] Re-parse only changed files
- [ ] Update symbol graph incrementally
- [ ] Background indexing worker
- [ ] Progress reporting

### 7. Bug Fixes & Polish
- [ ] Fix any integration test failures
- [ ] Resolve known issues
- [ ] Improve error messages
- [ ] Add missing validations
- [ ] Performance optimization
- [ ] Code cleanup

### 8. Documentation Updates
- [ ] Update SESSION-STATE.md
- [ ] Create integration testing guide
- [ ] Document Tree-sitter integration
- [ ] Update architecture diagrams
- [ ] Add troubleshooting guide

---

## Implementation Order

1. **Integration Test Framework** (15 min)
   - Create test directory structure
   - Add test utilities
   - Set up test fixtures

2. **Backend Integration Tests** (30 min)
   - Server startup/shutdown
   - JSON-RPC communication
   - Tool execution
   - Router integration
   - Workflow execution

3. **Full Stack Tests** (25 min)
   - End-to-end user flows
   - WebSocket communication
   - Streaming responses
   - Error handling

4. **Fix Issues Found** (20 min)
   - Debug and fix any failures
   - Improve error handling
   - Add missing features

5. **Tree-sitter Setup** (20 min)
   - Research bindings
   - Add dependencies
   - Create parser wrapper
   - Test parsing

6. **Enhanced Symbol Extraction** (25 min)
   - Extract symbols from AST
   - Build reference graph
   - Update index storage
   - Add queries

7. **Incremental Indexing** (20 min)
   - File watching
   - Incremental updates
   - Background worker
   - Progress tracking

8. **Polish & Documentation** (15 min)
   - Code cleanup
   - Documentation updates
   - Final testing

**Total Estimated Time:** ~170 minutes

---

## Success Criteria

- [ ] All integration tests pass
- [ ] Can start full stack with one command
- [ ] UI connects to backend successfully
- [ ] Can ask questions and get streaming responses
- [ ] Can search code and get results
- [ ] Tree-sitter parses Common Lisp files
- [ ] Symbol graph contains accurate data
- [ ] Incremental indexing works
- [ ] No critical bugs
- [ ] Documentation complete

---

## Integration Test Scenarios

### Scenario 1: Basic Connectivity
```
1. Start backend server
2. Connect UI client
3. Verify connection status
4. Send ping command
5. Receive pong response
```

### Scenario 2: Project Management
```
1. Open project (Hemis itself)
2. Verify project info returned
3. Get file list
4. Verify files present
```

### Scenario 3: Code Search
```
1. Send search command: "factorial"
2. Verify tool execution
3. Verify results returned
4. Check result format
```

### Scenario 4: LLM Query
```
1. Send question: "What does make-project do?"
2. Router detects LLM intent
3. Context assembled
4. LLM query executed (or mocked)
5. Streaming response received
6. Response complete
```

### Scenario 5: Workflow Execution
```
1. Send command: "Find factorial and explain it"
2. Router detects workflow intent
3. Step 1: Search for "factorial"
4. Step 2: LLM explains results
5. Final response streamed
```

### Scenario 6: Error Handling
```
1. Send invalid command
2. Verify error response
3. Verify connection maintained
4. Send valid command
5. Verify recovery
```

---

## Tree-sitter Integration Details

### Languages to Support

1. **Common Lisp** (Priority 1)
   - Functions (defun, defmethod, defgeneric)
   - Macros (defmacro)
   - Classes (defclass, defstruct)
   - Variables (defvar, defparameter)
   - Packages (defpackage, in-package)

2. **Python** (Priority 2)
   - Functions (def)
   - Classes (class)
   - Variables
   - Imports

3. **JavaScript/TypeScript** (Priority 2)
   - Functions
   - Classes
   - Variables (const, let, var)
   - Imports/exports

4. **Rust** (Priority 3)
   - Functions (fn)
   - Structs
   - Traits
   - Impls

### Parser Wrapper API

```lisp
(defun parse-file (path language)
  "Parse file at PATH using LANGUAGE parser.
   Returns AST tree."
  ...)

(defun extract-symbols (ast)
  "Extract symbols from AST.
   Returns list of SYMBOL-INFO structures."
  ...)

(defun extract-references (ast)
  "Extract references from AST.
   Returns list of REFERENCE-INFO structures."
  ...)

(defun find-symbol-at-position (ast line column)
  "Find symbol at LINE, COLUMN in AST.
   Returns SYMBOL-INFO or NIL."
  ...)
```

### Symbol Graph Schema

```lisp
(defstruct symbol-info
  name           ; string
  kind           ; :function, :class, :variable, etc.
  location       ; (file line column byte-offset)
  signature      ; for functions: parameter list
  doc-string     ; documentation
  parent         ; parent symbol (e.g., class for methods)
  children       ; child symbols (e.g., methods in class)
  references     ; list of locations where used
  )
```

---

## Test Fixtures

Create sample projects to test against:

### Fixture 1: Simple Lisp Project
```
test-project-lisp/
├── main.lisp
├── utils.lisp
└── package.lisp
```

### Fixture 2: Multi-language Project
```
test-project-multi/
├── src/
│   ├── main.py
│   ├── utils.ts
│   └── core.lisp
└── README.md
```

### Fixture 3: Large Project
```
Use Hemis itself as test fixture!
```

---

## Known Issues to Fix

From SESSION-STATE.md:

1. **Logging function warning**
   - Location: `packages/backend/src/core/errors.lisp:60`
   - Issue: Unused variable in `log-level-p`
   - Fix: Check scope of `levels` variable

2. **Dependencies**
   - Some dependencies not installed (network issues)
   - Need: jonathan, slynk, hunchentoot, dexador
   - May need placeholder implementations for now

---

## Performance Targets

- **Indexing**: < 1 second for 100 files
- **Symbol lookup**: < 100ms
- **Search**: < 500ms for 1000 files
- **LLM response**: First token < 2 seconds
- **UI responsiveness**: No blocking on main thread

---

## Documentation to Create

1. **Integration Testing Guide**
   - How to run tests
   - How to add new tests
   - Test fixtures
   - Mocking strategies

2. **Tree-sitter Guide**
   - Supported languages
   - How to add new languages
   - Parser configuration
   - Symbol extraction

3. **Deployment Guide**
   - Starting the full stack
   - Environment variables
   - Configuration
   - Troubleshooting

---

## Dependencies

### New Dependencies
- `cl-tree-sitter` - Tree-sitter bindings (or FFI if not available)
- Tree-sitter language grammars
- File watching library (cl-inotify or equivalent)

### Testing Dependencies
- Test framework (already have basic testing)
- Mock framework for LLM
- HTTP client for integration tests

---

## Execution Strategy

1. **Start with integration tests** - Verify what we have works
2. **Fix any critical issues** - Ensure stability
3. **Add Tree-sitter** - Enhance indexing capabilities
4. **Test enhanced indexing** - Verify improvements
5. **Polish and document** - Prepare for next phase

Focus on getting the full stack working reliably before adding complex features.

---

## Progress Tracking

Tasks will be marked as complete in this file and in SESSION-STATE.md as they're finished.

**Start Time:** Now
**Target Completion:** Within this session

---

## Next Phase Preview

After Phase 6, we'll move to:

**Phase 7: Lauri Integration** (from original plan Phase 6)
- Package as macOS app
- WebView integration
- App bundling
- Resource management

Or alternatively:

**Phase 7: Production Readiness**
- Logging improvements
- Monitoring
- Error reporting
- Performance optimization
- Security hardening
