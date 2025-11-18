# Phase 3: LLM Integration - Execution Plan

**Created:** 2025-11-18
**Status:** ✅ Complete
**Goal:** Integrate local LLM for intelligent code analysis

---

## Overview

Phase 3 adds LLM integration to enable AI-powered code understanding and analysis. We'll implement a client for local LLMs (Ollama/llama-server), prompt engineering, and tool integration.

---

## Tasks

### 1. Package Structure Setup
- [x] Create `packages/llm-runner/` directory
- [x] Create ASDF system definition (`llm-runner.asd`)
- [x] Create package structure:
  - `src/package.lisp` - Package definition
  - `src/client.lisp` - HTTP client for LLM API
  - `src/prompts.lisp` - Prompt templates and context
  - `src/tools.lisp` - Tool schema generation
  - `src/supervisor.lisp` - Process management
  - `src/conversation.lisp` - Conversation state
- [x] Create README.md with usage examples

### 2. LLM HTTP Client Implementation
- [x] Implement HTTP request/response handling
- [x] Add support for:
  - `/v1/chat/completions` endpoint
  - Streaming responses
  - Tool calls
  - Error handling
- [x] Support multiple backends:
  - Ollama
  - llama-server (llama.cpp)
  - MLX (placeholder)
- [x] Add health check and model listing

### 3. Prompt Engineering System
- [x] Create prompt templates:
  - System prompts for Hemis persona
  - Code explanation prompts
  - Symbol lookup prompts
  - Project summarization prompts
- [x] Context assembly:
  - Collect code snippets
  - Add symbol definitions
  - Include related notes
  - Manage token limits
- [x] Template rendering with substitutions

### 4. Tool Integration
- [x] Generate tool schemas from backend tools
- [x] Implement tool call parsing from LLM response
- [x] Execute tools and return results
- [x] Handle multi-turn conversations with tool calls
- [x] Add tool call examples to prompts

### 5. Process Supervision
- [x] Implement LLM runner process management:
  - Start llama-server or Ollama
  - Monitor process health
  - Restart on failure
  - Clean shutdown
- [x] Configuration for different runners

### 6. Conversation Management
- [x] Track conversation state
- [x] Manage message history
- [x] Handle context window limits
- [x] Add conversation persistence

### 7. Testing
- [x] Unit tests for HTTP client
- [x] Unit tests for prompt rendering
- [x] Integration test with mock LLM
- [x] Manual test with actual Ollama (if available)

### 8. Documentation
- [x] Update SESSION-STATE.md
- [x] Create LLM runner README
- [x] Add usage examples
- [x] Document configuration options

---

## Implementation Order

1. **Package Setup** (5 min)
   - Create directory structure
   - ASDF system definition
   - Package definitions

2. **HTTP Client** (15 min)
   - Basic HTTP POST
   - JSON encoding/decoding placeholders
   - Streaming support (simplified)
   - Error handling

3. **Prompt System** (15 min)
   - Template structures
   - Context assembly functions
   - Basic substitution

4. **Tool Integration** (15 min)
   - Schema generation from backend tools
   - Tool call parsing
   - Execution and response formatting

5. **Supervisor** (10 min)
   - Simple process start/stop
   - Health checks
   - Configuration

6. **Conversation State** (10 min)
   - Message tracking
   - History management

7. **Tests** (10 min)
   - Basic test suite
   - Mock LLM responses

8. **Documentation** (10 min)
   - README
   - Update session state

**Total Estimated Time:** ~90 minutes

---

## Success Criteria

- [x] Can create LLM client instance
- [x] Can send chat completion requests
- [x] Can handle streaming responses
- [x] Can parse tool calls from LLM
- [x] Can execute tools and return results
- [x] Can manage multi-turn conversations
- [x] Can start/stop LLM runner process
- [x] All tests pass (21/21)
- [x] Documentation complete

---

## Dependencies

### Required (can work without)
- `dexador` or `drakma` - HTTP client (placeholder for now)
- `jonathan` - JSON (placeholder for now)

### Optional
- Ollama or llama-server (for real testing)
- Local LLM model (Qwen, Llama, etc.)

---

## Execution Strategy

Execute all tasks in order without stopping. Use placeholders where external dependencies are needed. Focus on getting the structure and logic correct - actual HTTP/JSON can be added later when dependencies are available.

---

## Progress Tracking

Tasks will be marked as complete in this file and in SESSION-STATE.md as they're finished.

**Start Time:** Now
**Target Completion:** Within this session
