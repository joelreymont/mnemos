# Hemis MCP Server

This package provides the **MCP (Model Context Protocol) server** for Hemis.

## What is MCP?

MCP is a standardized protocol for AI assistants to interact with tools via JSON-RPC over stdio. The Hemis MCP server exposes development tools that allow AI assistants like Claude Code and Codex to:

- Evaluate Lisp code
- Read and write files
- Reload systems and files
- Inspect symbols and state
- Test changes interactively

This enables **AI-driven development** where the AI can help build Hemis itself!

## Features

- **stdio-based JSON-RPC** - Standard MCP protocol
- **Slynk integration** - REPL access via SLY/SLIME
- **Tool registry** - Easy to add new tools
- **Error handling** - Graceful error responses
- **Hot reloading** - Reload code without restarting

## Available Tools

| Tool | Description | Arguments |
|------|-------------|-----------|
| `lisp_eval` | Evaluate a Lisp form | `{"form": "string"}` |
| `lisp_describe` | Describe a symbol | `{"symbol": "string"}` |
| `fs_read_text` | Read a text file | `{"path": "string"}` |
| `fs_write_text` | Write a text file | `{"path": "string", "content": "string"}` |
| `hemis_reload_system` | Reload ASDF system | `{"system": "string"}` |
| `hemis_reload_file` | Reload a Lisp file | `{"path": "string"}` |
| `hemis_reload_ui` | Reload UI (stub) | `{}` |
| `hemis_apply_patch` | Apply patch (stub) | `{"path": "string", "patch": "string"}` |

## Quick Start

### Prerequisites

- SBCL (Common Lisp)
- Quicklisp

### Install Dependencies

```bash
sbcl --eval "(ql:quickload '(:jonathan :slynk))" --quit
```

### Start the Server

```bash
sbcl --load mcp-server.lisp --eval '(mcp-lisp:main)'
```

The server will:
1. Start Slynk on port 4008 (for SLY connection)
2. Enter MCP stdio loop (reads from stdin, writes to stdout)

### Connect SLY (Optional)

From Emacs with SLY installed:

```
M-x sly-connect
Host: 127.0.0.1
Port: 4008
```

Now you have REPL access to the running MCP server!

## Usage with Claude Code

Add to your Claude Code configuration:

```toml
[mcp.hemis]
command = "sbcl"
args = ["--load", "/absolute/path/to/mcp-server.lisp", "--eval", "(mcp-lisp:main)"]
```

Claude Code can then use all MCP tools directly.

## Testing

### Manual Testing

Send JSON-RPC requests via stdin:

```bash
echo '{"jsonrpc":"2.0","id":1,"method":"tools/list"}' | sbcl --load mcp-server.lisp --eval '(mcp-lisp:main)'
```

### Automated Testing

Run the test client:

```bash
sbcl --load mcp-test-client.lisp --eval '(mcp-test-client:test-all-tools)'
```

## Example Usage

### List Available Tools

```json
{"jsonrpc":"2.0","id":1,"method":"tools/list"}
```

### Evaluate Lisp Code

```json
{
  "jsonrpc": "2.0",
  "id": 2,
  "method": "tools/call",
  "params": {
    "name": "lisp_eval",
    "arguments": {
      "form": "(+ 1 2 3)"
    }
  }
}
```

### Read a File

```json
{
  "jsonrpc": "2.0",
  "id": 3,
  "method": "tools/call",
  "params": {
    "name": "fs_read_text",
    "arguments": {
      "path": "README.md"
    }
  }
}
```

### Write a File

```json
{
  "jsonrpc": "2.0",
  "id": 4,
  "method": "tools/call",
  "params": {
    "name": "fs_write_text",
    "arguments": {
      "path": "/tmp/test.txt",
      "content": "Hello from MCP!"
    }
  }
}
```

## Architecture

```
┌─────────────────┐
│  AI Assistant   │  (Claude Code, Codex, etc.)
│  (MCP Client)   │
└────────┬────────┘
         │ stdio (JSON-RPC)
         ▼
┌─────────────────┐
│  MCP Server     │
│  (mcp-server.   │
│   lisp)         │
├─────────────────┤
│ Tool Registry   │  defmcp-tool macro
│ JSON Codec      │  Jonathan
│ Request Handler │  tools/list, tools/call
└────────┬────────┘
         │
    ┌────┴────┐
    │  Slynk  │  Port 4008 (for SLY/SLIME)
    └─────────┘
```

## Adding New Tools

Use the `defmcp-tool` macro:

```lisp
(defmcp-tool
  "my_tool" (args)
  "Description of what this tool does."
  '(:type "object"
    :properties (("param1" . (:type "string"
                              :description "First parameter")))
    :required ("param1"))
  (let ((param1 (getf args :param1)))
    ;; Tool logic here
    (list :ok t :text (format nil "Result: ~A" param1))))
```

The tool will automatically be registered and available via MCP.

## Error Handling

All tools use `handler-case` to catch errors:

```lisp
(handler-case
    (progn
      ;; Your tool logic
      (list :ok t :text "Success!"))
  (error (e)
    (list :ok nil :text (princ-to-string e))))
```

Errors are returned as JSON responses with `:ok nil`.

## Development

### Project Structure

```
packages/mcp/
├── mcp-server.lisp       # Main server implementation
├── mcp-test-client.lisp  # Test client for testing
├── mcp.asd               # ASDF system definition
└── README.md             # This file
```

### Dependencies

- **Jonathan** - Fast JSON library
- **Slynk** - REPL server for interactive development

### Design Decisions

**Why Jonathan over cl-json?**
- Faster (better for high-frequency protocol messages)
- More modern
- Better defaults

**Why stdio?**
- Standard MCP protocol
- Simple and reliable
- Works with any MCP client
- No network configuration needed

**Why include Slynk?**
- Enables REPL-driven development
- Can inspect and modify running server
- Same process as MCP server (shared state)

## Debugging

### Enable Verbose Output

Errors are logged to stderr:

```bash
sbcl --load mcp-server.lisp --eval '(mcp-lisp:main)' 2>mcp-debug.log
```

### Test Individual Tools

Use the test client to generate requests:

```lisp
(load "mcp-test-client.lisp")
(mcp-test-client:test-lisp-eval)
```

### Connect REPL

If the server is running, connect SLY and inspect:

```lisp
;; In SLY REPL connected to port 4008
(in-package :mcp-lisp)
(hash-table-count *tools*)  ; Check registered tools
(describe 'lisp_eval)       ; Inspect tool
```

## Known Limitations

- `hemis_reload_ui` is a stub (UI doesn't exist yet)
- `hemis_apply_patch` is a stub (patch logic not implemented)
- Single-threaded (one request at a time)
- No authentication (local use only)

## Future Enhancements

- [ ] Implement `hemis_apply_patch` with actual diff logic
- [ ] Add streaming support for large responses
- [ ] Add progress reporting for long operations
- [ ] Add tool categories and discovery
- [ ] Add security/sandboxing options
- [ ] Support multiple concurrent connections

## See Also

- [IMPLEMENTATION-PLAN.md](../../IMPLEMENTATION-PLAN.md) - Overall project plan
- [HEADLESS-TESTING.md](../../docs/guides/HEADLESS-TESTING.md) - Testing guide
- [Hemis-Book.md](../../docs/specs/Hemis-Book.md) - Full specification

## License

TBD
