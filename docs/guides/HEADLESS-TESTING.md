# Hemis Headless Testing Guide

This document describes how to test and interact with Hemis **without a graphical UI**.

## Overview

Hemis supports multiple headless modes for testing, development, and AI-driven interaction:

1. **MCP Server Mode** (stdio) - For AI assistants like Claude Code/Codex
2. **JSON-RPC Server Mode** (HTTP) - For programmatic API testing
3. **REPL Mode** (Slynk) - For interactive Lisp development via Emacs/SLY

---

## 1. MCP Server Mode (Recommended for AI Testing)

The MCP server provides a stdio-based interface that AI assistants can use to interact with Hemis.

### What is MCP?

MCP (Model Context Protocol) is a standardized way for AI models to interact with tools. The Hemis MCP server exposes the backend functionality as a set of tools that can be called via JSON-RPC over stdio.

### Available Tools

The MCP server (as documented in `hemis-mcp-context.md`) provides:

| Tool | Description | Arguments |
|------|-------------|-----------|
| `lisp_eval` | Evaluate a Lisp form in the running image | `{"form": "string"}` |
| `lisp_describe` | Describe a symbol | `{"symbol": "string"}` |
| `fs_read_text` | Read a UTF-8 text file | `{"path": "string"}` |
| `fs_write_text` | Write a UTF-8 text file | `{"path": "string", "content": "string"}` |
| `hemis_reload_system` | Reload an ASDF system | `{"system": "string"}` |
| `hemis_reload_file` | Reload a single Lisp file | `{"path": "string"}` |
| `hemis_reload_ui` | Reload the Hemis UI | `{}` |
| `hemis_apply_patch` | Apply a diff patch | `{"path": "string", "patch": "string"}` |

### Starting the MCP Server

```bash
# From the hemis-mcp-context.md, extract the mcp-lisp-server.lisp code
# Then start it:
sbcl --load mcp-lisp-server.lisp --eval '(mcp-lisp:main)'
```

The server will:
1. Start Slynk on port 4008 (for SLY/SLIME connection)
2. Enter MCP stdio loop (reads JSON-RPC from stdin, writes to stdout)

### Testing the MCP Server

You can test the MCP server by sending JSON-RPC requests via stdin:

```bash
# Example: List available tools
echo '{"jsonrpc":"2.0","id":1,"method":"tools/list"}' | sbcl --load mcp-lisp-server.lisp --eval '(mcp-lisp:main)'

# Example: Evaluate Lisp code
echo '{"jsonrpc":"2.0","id":2,"method":"tools/call","params":{"name":"lisp_eval","arguments":{"form":"(+ 1 2 3)"}}}' | sbcl --load mcp-lisp-server.lisp --eval '(mcp-lisp:main)'
```

### Using with Claude Code / Codex

Add to your `~/.codex/config.toml` or Claude Code configuration:

```toml
[mcp.hemis]
command = "sbcl"
args = ["--load", "/absolute/path/to/mcp-lisp-server.lisp", "--eval", "(mcp-lisp:main)"]
```

Then Claude Code can use Hemis tools directly!

---

## 2. JSON-RPC Server Mode

The Hemis backend exposes a JSON-RPC HTTP server for the UI, but it can also be used headlessly for testing.

### Starting the Server

```bash
sbcl --load backend/hemis.lisp --eval '(hemis:start-server :port 7777)'
```

Or using the test harness:

```bash
sbcl --load backend/test-headless.lisp --eval '(hemis-test:start-test-server :port 7777)'
```

### Testing with curl

```bash
# Ping the backend
curl -X POST http://localhost:7777/rpc \
  -H 'Content-Type: application/json' \
  -d '{"jsonrpc":"2.0","method":"ping","id":1}'

# Explain a code region
curl -X POST http://localhost:7777/rpc \
  -H 'Content-Type: application/json' \
  -d '{
    "jsonrpc": "2.0",
    "method": "hemis.explain-region",
    "params": {
      "file": "src/main.lisp",
      "start": {"line": 10, "column": 0},
      "end": {"line": 20, "column": 0}
    },
    "id": 2
  }'
```

### Available Methods

See `hemis-spec/code/schemas/rpc-spec.json` for the full API specification.

Example methods:
- `ping` - Health check
- `hemis.open-project` - Load a project
- `hemis.list-files` - List project files
- `hemis.get-file` - Get file contents
- `hemis.explain-region` - Get AI explanation of code
- `hemis.find-usages` - Find symbol usages
- `hemis.search` - Semantic search

---

## 3. REPL Mode (Slynk / SLY)

For interactive development, you can connect to the running Hemis backend via Slynk.

### Starting Slynk

The MCP server automatically starts Slynk on port 4008. You can also start it manually:

```lisp
(ql:quickload :slynk)
(slynk:create-server :port 4008 :dont-close t)
```

### Connecting from Emacs

In Emacs with SLY installed:

```
M-x sly-connect
Host: 127.0.0.1
Port: 4008
```

Now you have full REPL access to the running Hemis backend!

### Example REPL Commands

```lisp
;; Evaluate in the running Hemis process
(in-package :hemis)

;; Test backend functions
(hemis.index:find-usages "parse-expression")

;; Reload code
(asdf:load-system :hemis :force t)

;; Inspect state
(describe 'hemis:start-server)
```

---

## 4. Automated Test Suites

### Running the Headless Test Suite

```bash
sbcl --load backend/test-headless.lisp --eval '(hemis-test:run-headless-tests)'
```

This will test:
- Backend responsiveness
- Lisp evaluation
- File operations
- Index operations
- Tool dispatch

### Running MCP Tool Tests

```bash
sbcl --load backend/mcp-test-client.lisp --eval '(mcp-test-client:test-all-tools)'
```

This generates test requests for all MCP tools.

---

## 5. Headless Development Workflow

Here's a recommended workflow for developing Hemis headlessly:

### Setup

```bash
# Terminal 1: Start MCP server with Slynk
sbcl --load mcp-lisp-server.lisp --eval '(mcp-lisp:main)'

# Terminal 2: Connect with Emacs/SLY
emacs
M-x sly-connect (127.0.0.1:4008)

# Terminal 3: Run tests
sbcl --load backend/test-headless.lisp --eval '(hemis-test:run-headless-tests)'
```

### Development Loop

1. Edit code in your editor
2. Reload via SLY: `C-c C-k` (compile/load file)
3. Test via MCP tools or REPL
4. Run automated tests to verify
5. Repeat

### AI-Assisted Development

With the MCP server running, you can:

1. Use Claude Code to:
   - Read and edit Hemis source files (`fs_read_text` / `fs_write_text`)
   - Reload changed code (`hemis_reload_file`)
   - Test changes (`lisp_eval`)
   - Inspect the system (`lisp_describe`)

2. The AI can iteratively develop features without ever opening a GUI!

---

## 6. Testing Without Dependencies

If you don't have all dependencies installed yet, you can still test the architecture:

### Minimal Test (No Dependencies)

```lisp
;; Start a basic Lisp REPL
sbcl

;; Load just the test client
(load "backend/mcp-test-client.lisp")

;; Generate test requests (doesn't require server running)
(mcp-test-client:test-all-tools)
```

This will show you what requests would be sent to the MCP server.

---

## 7. Integration with CI/CD

You can run headless tests in CI/CD pipelines:

```yaml
# Example GitHub Actions workflow
name: Hemis Headless Tests

on: [push, pull_request]

jobs:
  test:
    runs-on: ubuntu-latest
    steps:
      - uses: actions/checkout@v2

      - name: Install SBCL
        run: sudo apt-get install -y sbcl

      - name: Install Quicklisp
        run: |
          curl -O https://beta.quicklisp.org/quicklisp.lisp
          sbcl --load quicklisp.lisp --eval "(quicklisp-quickstart:install)" --quit

      - name: Run headless tests
        run: |
          sbcl --load backend/test-headless.lisp --eval '(hemis-test:run-headless-tests)' --quit
```

---

## 8. Debugging Headless Mode

### Enable Verbose Logging

```lisp
(setf *verbose* t)
(hemis-test:run-headless-tests :verbose t)
```

### Check Slynk Connection

```bash
# Test if Slynk is listening
nc -z 127.0.0.1 4008

# Or with telnet
telnet 127.0.0.1 4008
```

### Debug MCP Protocol

```bash
# Log all stdio communication
sbcl --load mcp-lisp-server.lisp --eval '(mcp-lisp:main)' 2>mcp-debug.log
```

---

## Summary

Hemis is **fully testable without a GUI** through:

1. **MCP Server** - Best for AI-driven testing and development
2. **JSON-RPC API** - Best for programmatic testing
3. **Slynk REPL** - Best for interactive development

All three modes can run simultaneously in the same Lisp process!

**Next Steps:**
- Extract the MCP server code from `hemis-mcp-context.md` and save it
- Start experimenting with the MCP tools
- Build out the backend functionality incrementally
- Use headless testing to verify each component
