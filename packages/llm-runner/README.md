# LLM Runner - Hemis AI Integration

> Local LLM integration for intelligent code analysis and tool execution

## Overview

The LLM Runner package provides integration between Hemis and local LLM servers (Ollama, llama-server, MLX). It handles:

- HTTP client for LLM APIs (OpenAI-compatible)
- Prompt templates and context assembly
- Tool schema generation and execution
- Process supervision for LLM servers
- Conversation state management

## Architecture

```
┌─────────────────┐
│  Hemis Backend  │
│   (hemis.llm)   │
└────────┬────────┘
         │
    ┌────┴─────┬──────────┬──────────┐
    │          │          │          │
    v          v          v          v
 Client    Prompts    Tools    Supervisor
    │          │          │          │
    v          v          v          v
[Ollama] [Templates] [Schemas] [Process Mgmt]
```

## Package Structure

```
llm-runner/
├── llm-runner.asd          # ASDF system definition
├── README.md               # This file
├── test-llm-runner.lisp    # Test suite (21 tests)
└── src/
    ├── package.lisp        # Package definition
    ├── client.lisp         # HTTP client for LLM API
    ├── prompts.lisp        # Prompt templates
    ├── tools.lisp          # Tool integration
    ├── supervisor.lisp     # Process management
    └── conversation.lisp   # Conversation state
```

## Usage

### 1. Basic LLM Client

```lisp
(require :llm-runner)

;; Create a client (defaults to Ollama on localhost:11434)
(defvar *client* (hemis.llm:make-llm-client
                   :base-url "http://localhost:11434"
                   :model "qwen2.5-coder:7b"
                   :timeout 60))

;; Send a chat completion request
(let* ((messages (list (hemis.llm:make-user-message "Explain this code: (defun factorial (n) ...)")))
       (response (hemis.llm:chat-completion *client* messages)))
  (format t "Response: ~A~%" (hemis.llm:extract-content response)))
```

### 2. Using Prompt Templates

```lisp
;; Use built-in templates
(let* ((prompt (hemis.llm:render-prompt
                hemis.llm:*code-explanation-prompt*
                '(("file" . "src/core.lisp")
                  ("language" . "lisp")
                  ("code" . "(defun hello () (print \"hi\"))")
                  ("start_line" . 10)
                  ("end_line" . 12)
                  ("project" . "hemis"))))
       (messages (list (hemis.llm:make-user-message prompt))))
  (hemis.llm:chat-completion *client* messages))
```

### 3. Tool Integration

```lisp
;; Generate tool schemas for LLM
(let ((tools (hemis.llm:get-tools-for-llm)))
  ;; Send to LLM with tool schemas
  (let* ((messages (list (hemis.llm:make-user-message "Search for 'defun factorial'")))
         (response (hemis.llm:chat-completion *client* messages :tools tools)))
    ;; LLM can now call tools
    (let ((tool-calls (hemis.llm:extract-tool-calls response)))
      (when tool-calls
        (hemis.llm:execute-tool-calls tool-calls)))))
```

### 4. Managing Conversations

```lisp
;; Create a conversation
(defvar *conv* (hemis.llm:make-conversation
                 :system-prompt hemis.llm:*hemis-system-prompt*
                 :max-messages 50
                 :max-tokens 4000))

;; Run a conversation turn
(hemis.llm:run-conversation-turn
  *client*
  *conv*
  "What files define the symbol 'make-project'?"
  :tools (hemis.llm:get-tools-for-llm))

;; Get conversation history
(hemis.llm:get-messages *conv*)

;; Get token count
(hemis.llm:conversation-token-count *conv*)
```

### 5. Process Supervision

```lisp
;; Start Ollama server
(defvar *supervisor* (hemis.llm:make-llm-supervisor :runner-type :ollama))
(hemis.llm:start-llm-process *supervisor*)

;; Check health
(hemis.llm:check-llm-health *supervisor*)

;; Stop when done
(hemis.llm:stop-llm-process *supervisor*)

;; Or use with-llm-supervisor macro
(hemis.llm:with-llm-supervisor (sup :runner-type :ollama)
  (let ((client (hemis.llm:make-llm-client
                  :base-url (hemis.llm:llm-supervisor-base-url sup))))
    (hemis.llm:chat-completion client messages)))
```

## Supported LLM Runners

### Ollama (Default)

```bash
# Install Ollama
curl -fsSL https://ollama.ai/install.sh | sh

# Pull a model
ollama pull qwen2.5-coder:7b

# Start server (or use supervisor)
ollama serve
```

```lisp
(make-llm-supervisor :runner-type :ollama)
```

### llama-server (llama.cpp)

```bash
# Build llama.cpp with server
git clone https://github.com/ggerganov/llama.cpp
cd llama.cpp && make llama-server

# Start manually or via supervisor
./llama-server -m /path/to/model.gguf --port 8080
```

```lisp
(make-llm-supervisor
  :runner-type :llama-server
  :model-path "/path/to/model.gguf"
  :port 8080)
```

### MLX (Apple Silicon)

```bash
# Install MLX server
pip install mlx-lm

# Start server
mlx_lm.server --model mlx-community/Qwen2.5-Coder-7B-Instruct-4bit
```

```lisp
(make-llm-supervisor
  :runner-type :mlx
  :port 8080)
```

## Built-in Prompt Templates

- `*hemis-system-prompt*` - Main system prompt for Hemis
- `*code-explanation-prompt*` - Template for code explanations
- `*symbol-lookup-prompt*` - Template for symbol lookups
- `*project-summary-prompt*` - Template for project summaries

Create custom templates:

```lisp
(defvar *my-prompt*
  (make-prompt-template
    "custom"
    "Analyze {{code}} and suggest {{improvements}}"
    '(code improvements)))

(render-prompt *my-prompt*
               '(("code" . "(defun foo () ...)")
                 ("improvements" . "performance optimizations")))
```

## Testing

Run the test suite:

```bash
cd packages/llm-runner
sbcl --script test-llm-runner.lisp
```

**21 tests covering:**
- Client creation and configuration
- Prompt template substitution
- Tool schema generation
- Conversation management
- Token estimation
- Data structure conversions
- Response parsing
- Supervisor configuration
- End-to-end conversation flow

All tests run without external dependencies using mocked data.

## Dependencies

Specified in `llm-runner.asd`:

- **dexador** - HTTP client (placeholder for now)
- **jonathan** - JSON encoding/decoding (placeholder)
- **uiop** - File and process utilities (available via ASDF)

Current implementation uses placeholders for HTTP/JSON that will be replaced when dependencies are installed.

## API Reference

### Client Functions

- `make-llm-client` - Create LLM client instance
- `chat-completion` - Send chat completion request
- `chat-completion-streaming` - Send streaming request
- `parse-completion-response` - Parse LLM response
- `extract-content` - Get text from response
- `extract-tool-calls` - Get tool calls from response
- `check-llm-health` - Health check

### Prompt Functions

- `make-prompt-template` - Create template
- `render-prompt` - Render with variables
- `assemble-context` - Assemble code context
- `estimate-token-count` - Estimate tokens
- `truncate-context` - Fit within token limit

### Tool Functions

- `generate-tool-schema` - Generate OpenAI schema
- `generate-tool-schemas` - Generate multiple schemas
- `parse-tool-call` - Parse tool call from LLM
- `execute-tool-call` - Execute a tool
- `execute-tool-calls` - Execute multiple tools
- `get-tools-for-llm` - Get all available tools

### Supervisor Functions

- `make-llm-supervisor` - Create supervisor
- `start-llm-process` - Start LLM server
- `stop-llm-process` - Stop LLM server
- `llm-process-alive-p` - Check if running
- `check-llm-health` - Health check
- `restart-llm-process` - Restart server
- `with-llm-supervisor` - Macro for lifecycle

### Conversation Functions

- `make-conversation` - Create conversation
- `add-message` - Add message to conversation
- `add-user-message` - Add user message
- `add-assistant-message` - Add assistant message
- `add-tool-result` - Add tool result
- `get-messages` - Get all messages
- `get-last-message` - Get most recent message
- `conversation-token-count` - Count tokens
- `clear-conversation` - Clear history
- `run-conversation-turn` - Execute one turn
- `save-conversation` - Save to file
- `load-conversation` - Load from file

## Integration with Hemis Backend

The LLM runner integrates with `hemis.tools` for tool execution:

```lisp
;; In hemis.tools, tools are defined like:
(hemis.tools:deftool "code/search" (args)
  "Search for code patterns"
  {...schema...}
  (search-code (getf args :query)))

;; In hemis.llm, tools are exposed to LLM:
(let ((tools (hemis.llm:get-tools-for-llm)))
  ;; Tools are converted to OpenAI format automatically
  (hemis.llm:chat-completion client messages :tools tools))
```

## Performance Considerations

- **Token Management**: Conversations auto-trim to stay within token limits
- **Streaming**: Use `chat-completion-streaming` for long responses
- **Process Supervision**: Supervisor monitors and restarts failed processes
- **Context Assembly**: Efficiently gather only relevant code snippets

## Error Handling

Custom error conditions:

- `llm-error` - Base LLM error
- `llm-connection-error` - Connection failed
- `llm-timeout-error` - Request timeout
- `llm-response-error` - Bad response from LLM

```lisp
(handler-case
    (hemis.llm:chat-completion client messages)
  (hemis.llm:llm-connection-error (e)
    (format t "Failed to connect: ~A~%" (hemis.llm:llm-error-message e)))
  (hemis.llm:llm-timeout-error (e)
    (format t "Request timed out: ~A~%" (hemis.llm:llm-error-message e))))
```

## Future Enhancements

- [ ] Streaming response handler with callbacks
- [ ] Multi-model support (switching models mid-conversation)
- [ ] Token counting with tiktoken-like library
- [ ] Conversation branching and forking
- [ ] Caching for repeated queries
- [ ] Batch request processing
- [ ] Fine-tuning integration
- [ ] RAG (Retrieval Augmented Generation) support

## License

MIT License - Part of the Hemis project

## See Also

- `packages/backend/` - Hemis backend core
- `packages/mcp/` - MCP server for AI integration
- `docs/specs/Hemis-Book.md` - Full architecture specification
