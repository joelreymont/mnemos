# Phase 4: Command Router & Workflow Engine - Execution Plan

**Created:** 2025-11-18
**Status:** ✅ Complete
**Goal:** Create orchestration layer between user commands and tools/LLM

---

## Overview

Phase 4 builds the "brain" of Hemis - the command router and workflow engine that decides how to handle user requests. It sits between the JSON-RPC server and the tools/LLM, orchestrating complex multi-step operations.

---

## Architecture

```
User Request
     ↓
JSON-RPC Server (hemis.server)
     ↓
Command Router (hemis.router) ← NEW
     ↓
  ┌──┴───┬─────────┬──────────┐
  ↓      ↓         ↓          ↓
Tools  LLM    Workflow    Context
       ↓      Engine
    Response
```

---

## Tasks

### 1. Package Structure Setup
- [x] Create `packages/router/` directory
- [x] Create ASDF system definition (`router.asd`)
- [x] Create package structure:
  - `src/package.lisp` - Package definition
  - `src/parser.lisp` - Command parsing and intent detection
  - `src/workflow.lisp` - Workflow definitions and execution
  - `src/orchestrator.lisp` - Main orchestration logic
  - `src/context.lisp` - Context management across steps
- [x] Create README.md with usage examples

### 2. Command Parser Implementation
- [x] Intent detection from user queries
- [x] Extract parameters from commands
- [x] Command classification:
  - Direct tool calls ("search for X")
  - Questions requiring LLM ("what does X do?")
  - Multi-step workflows ("refactor X and explain changes")
  - Context switches ("switch to project Y")
- [x] Pattern matching for common command types

### 3. Workflow Engine
- [x] Define workflow as DAG (directed acyclic graph)
- [x] Workflow step types:
  - Tool execution step
  - LLM query step
  - Conditional step
  - Parallel execution step
- [x] Workflow state machine
- [x] Error handling and rollback
- [x] Workflow templates for common tasks:
  - Code search → LLM explanation
  - Symbol lookup → Definition → Usage examples
  - File modification → Diff → Confirm

### 4. Orchestrator Implementation
- [x] Main `handle-command` function
- [x] Route to appropriate handler:
  - Simple tool call
  - LLM query with context
  - Workflow execution
- [x] Context assembly for LLM
- [x] Response formatting
- [x] Streaming support for LLM responses

### 5. Context Management
- [x] Track current project/file/symbol
- [x] Maintain conversation context
- [x] Build context for LLM queries:
  - Relevant code snippets
  - Symbol definitions
  - Related notes
- [x] Context windowing (stay within token limits)

### 6. Integration with Existing Packages
- [x] Wire up to hemis.server handlers
- [x] Use hemis.tools for tool execution
- [x] Use hemis.llm for LLM queries
- [x] Use hemis.index for context gathering

### 7. Testing
- [x] Unit tests for command parsing
- [x] Unit tests for workflow execution
- [x] Integration tests for end-to-end flows
- [x] Test error handling and recovery

### 8. Documentation
- [x] Update SESSION-STATE.md
- [x] Create router package README
- [x] Add workflow examples
- [x] Document command patterns

---

## Implementation Order

1. **Package Setup** (5 min)
   - Directory structure
   - ASDF system definition
   - Package definitions

2. **Command Parser** (20 min)
   - Intent detection patterns
   - Parameter extraction
   - Command classification

3. **Workflow Engine** (25 min)
   - Workflow data structures
   - Step execution
   - State management
   - Error handling

4. **Orchestrator** (20 min)
   - Main routing logic
   - Handler dispatch
   - Context assembly
   - Response formatting

5. **Context Management** (15 min)
   - Context tracking
   - Context building for LLM
   - Token management

6. **Integration** (10 min)
   - Wire up to server
   - Connect to tools/LLM
   - End-to-end flow

7. **Tests** (15 min)
   - Test suite
   - Mock workflows
   - Integration tests

8. **Documentation** (10 min)
   - README
   - Update session state

**Total Estimated Time:** ~120 minutes

---

## Success Criteria

- [x] Can parse user commands and detect intent
- [x] Can route simple commands to tools
- [x] Can route questions to LLM with context
- [x] Can execute multi-step workflows
- [x] Can handle errors and recover gracefully
- [x] All tests pass
- [x] Documentation complete
- [x] Integrated with server/tools/LLM

---

## Example Workflows

### 1. Code Search + Explanation
```
User: "Find the factorial function and explain how it works"

Workflow:
1. Parse: intent=search+explain, target="factorial function"
2. Tool: code/search "factorial"
3. Context: Gather function definition
4. LLM: Explain with context
5. Response: Stream to user
```

### 2. Symbol Lookup + Usage
```
User: "Where is make-project defined and used?"

Workflow:
1. Parse: intent=lookup+usage, symbol="make-project"
2. Tool: symbol/lookup "make-project"
3. Tool: symbol/references "make-project"
4. Context: Gather definitions and usage sites
5. LLM: Summarize findings
6. Response: Formatted output
```

### 3. Refactor + Explain
```
User: "Refactor the logging function to use structured logging"

Workflow:
1. Parse: intent=refactor+explain, target="logging function"
2. Tool: symbol/lookup "logging"
3. LLM: Generate refactored code
4. Tool: file/diff (show changes)
5. User: Confirm?
6. Tool: file/write (apply changes)
7. LLM: Explain changes
8. Response: Summary
```

---

## Command Patterns

### Direct Tool Calls
- "Search for X"
- "Read file Y"
- "List tools"
- "Get project info"

### LLM Questions
- "What does X do?"
- "How does Y work?"
- "Explain this code"
- "Summarize the project"

### Multi-Step Workflows
- "Find X and explain it"
- "Refactor Y and show changes"
- "Search for Z, analyze it, and suggest improvements"

### Context Switches
- "Switch to project X"
- "Focus on file Y"
- "Clear conversation"

---

## Dependencies

### Required
- `hemis.server` - Receives commands
- `hemis.tools` - Executes tools
- `hemis.llm` - Queries LLM
- `hemis.index` - Gathers context

### Optional
- Pattern matching library (can use CL built-ins)

---

## Execution Strategy

Execute all tasks in order without stopping. Build incrementally, testing as we go. Focus on core orchestration first, then add more sophisticated workflow capabilities.

---

## Progress Tracking

Tasks will be marked as complete in this file and in SESSION-STATE.md as they're finished.

**Start Time:** Now
**Target Completion:** Within this session
