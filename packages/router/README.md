# Router - Hemis Command Router & Workflow Engine

> Intelligent command routing and workflow orchestration for Hemis

## Overview

The Router package is the "brain" of Hemis - it sits between the JSON-RPC server and the backend tools/LLM, intelligently routing user commands and orchestrating complex multi-step workflows.

## Architecture

```
User Command
     ↓
JSON-RPC Server (hemis.server)
     ↓
COMMAND ROUTER (hemis.router) ← This Package
     ↓
  Parse → Route → Execute
     ↓
  ┌──┴───┬─────────┬──────────┐
  ↓      ↓         ↓          ↓
Tools  LLM    Workflow    Context
```

## Package Structure

```
router/
├── router.asd              # ASDF system definition
├── README.md               # This file
├── test-router.lisp        # Test suite (44 tests)
└── src/
    ├── package.lisp        # Package definition
    ├── parser.lisp         # Command parsing & intent detection
    ├── workflow.lisp       # Workflow engine
    ├── context.lisp        # Context management
    └── orchestrator.lisp   # Main orchestration logic
```

## Core Components

### 1. Command Parser (`parser.lisp`)

**Intent Detection:**
- Analyzes user commands and detects intent
- Pattern matching against known command templates
- Extracts parameters from commands
- Confidence scoring

**Supported Intents:**
- `:search` - Search for code
- `:explain` - Explain code/symbols
- `:lookup` - Symbol definition lookup
- `:read-file` / `:write-file` - File operations
- `:list-tools` / `:project-info` - Tool/project queries
- `:search-and-explain` - Multi-step workflows
- `:lookup-and-usage` - Symbol lookup with usage
- `:switch-project` - Context switches

### 2. Workflow Engine (`workflow.lisp`)

**DAG-Based Workflows:**
- Steps organized as directed acyclic graphs
- Dependency management between steps
- Topological sort for execution order
- Error handling and recovery

**Step Types:**
- `:tool` - Execute a backend tool
- `:llm` - Query the LLM
- `:conditional` - Branch based on condition
- `:parallel` - Execute steps concurrently

**Workflow Templates:**
- Predefined workflows for common tasks
- Template instantiation with parameters
- Reusable workflow definitions via `defworkflow` macro

### 3. Context Management (`context.lisp`)

**Tracks:**
- Current project path
- Current file being viewed
- Current symbol focus
- Conversation ID for LLM
- Command history
- Arbitrary workspace key-value pairs

**Context Assembly:**
- Gathers relevant context for LLM queries
- Code snippets, symbol definitions, notes
- Token budget management
- Path resolution (relative/absolute)

### 4. Orchestrator (`orchestrator.lisp`)

**Main Entry Point:**
- `handle-command` - Process user commands
- Route to appropriate handler (tool/LLM/workflow)
- Format and return responses
- Streaming support for LLM responses

**Routing Logic:**
- Simple tool calls → Execute directly
- Questions/explanations → LLM with context
- Multi-step operations → Workflow engine
- Context switches → Update state

## Usage

### Basic Command Handling

```lisp
(require :router)

;; Create a context
(defvar *context* (hemis.router:make-context
                    :project-path "/path/to/project"))

;; Handle a command
(hemis.router:handle-command "search for factorial" *context*)
; => "Tool call: code/search with :query \"factorial\""

(hemis.router:handle-command "explain make-project" *context*)
; => "LLM query with context"
```

### Command Parsing

```lisp
;; Parse a command
(let ((parsed (hemis.router:parse-command "find factorial and explain")))
  (format t "Intent: ~A~%" (hemis.router:parsed-command-intent parsed))
  (format t "Params: ~S~%" (hemis.router:parsed-command-params parsed))
  (format t "Confidence: ~,2F~%" (hemis.router:parsed-command-confidence parsed)))

; Output:
; Intent: SEARCH-AND-EXPLAIN
; Params: (:TARGET "factorial")
; Confidence: 1.00
```

### Workflow Creation

```lisp
;; Define a custom workflow
(hemis.router:defworkflow analyze-and-refactor
    "Analyze code and suggest refactoring"
  (hemis.router:make-step 'analyze :llm "Analyze this code"
                          :params '(:code target-code))
  (hemis.router:make-step 'suggest :llm "Suggest refactoring"
                          :params '(:analysis result-from-analyze)
                          :dependencies '(analyze)))

;; Execute the workflow
(let ((workflow (hemis.router:instantiate-workflow 'analyze-and-refactor
                                                    '(:code "(defun foo () ...)"))))
  (hemis.router:execute-workflow workflow *context*))
```

### Context Management

```lisp
;; Update context
(hemis.router:update-context *context* :current-file "src/core.lisp")
(hemis.router:update-context *context* :current-symbol "factorial")

;; Get context summary
(hemis.router:context-summary *context*)

;; Gather LLM context
(let ((llm-context (hemis.router:gather-llm-context *context*)))
  (format t "Context for LLM:~%~A" llm-context))

;; Add to history
(hemis.router:add-to-history *context* "test command" "test result")
```

### Streaming Responses

```lisp
;; Handle command with streaming
(hemis.router:handle-command-streaming
  "explain the factorial function"
  *context*
  (lambda (chunk)
    (format t "~A" chunk)  ; Print each chunk as it arrives
    (force-output)))
```

## Command Patterns

### Direct Tool Calls

```
User: "search for factorial"
Router: Parse → Route to code/search tool → Return results
```

```
User: "list tools"
Router: Parse → Route to tools/list → Return tool list
```

### LLM Queries

```
User: "explain make-project"
Router: Parse → Gather context → Call LLM → Stream response
```

```
User: "what does this code do?"
Router: Parse → Gather code context → LLM explain → Return
```

### Multi-Step Workflows

```
User: "find factorial and explain it"
Router:
  1. Parse → Detect search-and-explain workflow
  2. Step 1: code/search "factorial"
  3. Step 2: Gather results as context
  4. Step 3: LLM explain with context
  5. Return explanation
```

```
User: "where is make-project used?"
Router:
  1. Parse → Detect lookup-and-usage workflow
  2. Step 1: symbol/lookup "make-project"
  3. Step 2: symbol/references "make-project"
  4. Step 3: LLM summarize findings
  5. Return summary
```

### Context Switches

```
User: "switch to project /path/to/other"
Router:
  1. Parse → Detect context switch
  2. Update context (clear file/symbol, set new project)
  3. Return confirmation
```

## Testing

Run the test suite:

```bash
cd packages/router
sbcl --script test-router.lisp
```

**44 tests covering:**
- Command parsing (4 tests)
- Pattern matching (3 tests)
- Keyword extraction (2 tests)
- Workflow creation (5 tests)
- Workflow dependencies (2 tests)
- Workflow templates (2 tests)
- Context creation (2 tests)
- Context updates (2 tests)
- Context history (2 tests)
- Path resolution (2 tests)
- Command routing (3 tests)
- Response formatting (2 tests)
- Command validation (3 tests)
- End-to-end tool call (3 tests)
- End-to-end LLM query (3 tests)
- End-to-end workflow (4 tests)

All tests run without external dependencies using mocked data.

## Integration

### With hemis.server

```lisp
;; In hemis.server handlers
(defun handle-user-query (params)
  (let* ((query (cdr (assoc "query" params :test #'string=)))
         (context (get-user-context))
         (result (hemis.router:handle-command query context)))
    (list (cons "result" result))))
```

### With hemis.tools

```lisp
;; Router calls tools
(defun call-tool (tool-name params context)
  (hemis.tools:call-tool tool-name params))
```

### With hemis.llm

```lisp
;; Router calls LLM
(defun call-llm (prompt-type params context)
  (let* ((client (hemis.llm:make-llm-client))
         (conversation (hemis.llm:make-conversation))
         (messages (build-messages prompt-type params context)))
    (hemis.llm:chat-completion client messages)))
```

### With hemis.index

```lisp
;; Router gathers context
(defun gather-code-context (context target)
  (let ((project (hemis.index:current-project)))
    (hemis.index:search-code project target)))
```

## API Reference

### Parser Functions

- `parse-command (command-string)` - Parse command and detect intent
- `detect-intent (command)` - Detect intent from command
- `command-type (parsed-command)` - Classify command type
- `get-param (parsed-command param-name &optional default)` - Get parameter
- `command-requires-llm-p (parsed-command)` - Check if LLM needed

### Workflow Functions

- `make-workflow (id steps &key initial-step final-step description)` - Create workflow
- `make-step (id type action &key params dependencies error-handler description)` - Create step
- `execute-workflow (workflow context)` - Execute workflow
- `defworkflow (name description &body steps)` - Macro to define workflow template
- `instantiate-workflow (template-name params)` - Instantiate from template
- `list-workflow-templates ()` - List available templates

### Context Functions

- `make-context (&key project-path current-file current-symbol conversation-id)` - Create context
- `update-context (context key value)` - Update context value
- `get-context-value (context key &optional default)` - Get context value
- `clear-context (context &key keep-project)` - Clear context
- `add-to-history (context command result)` - Add to history
- `gather-llm-context (context &key max-tokens)` - Gather LLM context
- `context-summary (context)` - Get context summary

### Orchestrator Functions

- `handle-command (command-string context)` - Main entry point
- `handle-command-streaming (command-string context callback)` - Streaming version
- `execute-simple-tool (parsed-command context)` - Execute tool
- `execute-llm-query (parsed-command context)` - Execute LLM query
- `execute-workflow-command (parsed-command context)` - Execute workflow
- `execute-context-switch (parsed-command context)` - Execute context switch
- `format-response (result &key format-type)` - Format response
- `validate-command (command-string)` - Validate command

## Error Handling

Custom error conditions:

- `router-error` - Base router error
- `command-parse-error` - Command parsing failed
- `workflow-execution-error` - Workflow execution failed

```lisp
(handler-case
    (hemis.router:handle-command "invalid" context)
  (hemis.router:command-parse-error (e)
    (format t "Parse error: ~A~%" (hemis.router:router-error-message e)))
  (hemis.router:workflow-execution-error (e)
    (format t "Workflow error at step ~A: ~A~%"
            (hemis.router:workflow-error-step e)
            (hemis.router:router-error-message e))))
```

## Performance Considerations

- **Intent Detection**: O(n) where n is number of patterns (currently ~20)
- **Workflow Execution**: O(m) where m is number of steps (typically <10)
- **Context Assembly**: Lazy loading, only gathers what's needed
- **History Management**: Keeps last 50 items, automatic trimming

## Design Decisions

1. **Pattern-Based Parsing**: Simple, extensible, works without ML
2. **DAG Workflows**: Flexible, composable, easy to reason about
3. **Macro-Based Templates**: Reusable workflows with `defworkflow` macro
4. **Context-Aware Routing**: Uses project/file/symbol context for intelligent routing
5. **Placeholder Integration**: Ready for hemis.tools/llm integration, works standalone for testing

## Future Enhancements

- [ ] Machine learning-based intent detection
- [ ] Parallel workflow step execution (currently sequential)
- [ ] Workflow versioning and migration
- [ ] Context persistence to disk
- [ ] Caching for frequent queries
- [ ] User-defined custom workflows at runtime
- [ ] Workflow visualization/debugging
- [ ] Performance metrics and optimization

## Dependencies

- **uiop**: File and process utilities (available via ASDF)

Ready for integration with:
- **hemis.server**: Receives commands
- **hemis.tools**: Executes tools
- **hemis.llm**: Queries LLM
- **hemis.index**: Gathers context

## License

MIT License - Part of the Hemis project

## See Also

- `packages/backend/` - Hemis backend core
- `packages/llm-runner/` - LLM integration
- `packages/mcp/` - MCP server
- `docs/specs/Hemis-Book.md` - Full architecture
