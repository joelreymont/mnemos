# Hemis Plugins

This directory contains plugins for Hemis v2. Plugins extend Hemis functionality through hooks, commands, and custom logic.

## Plugin System Overview

The Hemis plugin system provides:

- **Hooks**: React to events (note creation, updates, etc.)
- **Commands**: Add new commands accessible via API/UI
- **Configuration**: Per-plugin settings
- **Data Storage**: Plugin-specific persistent data
- **API Access**: Full access to Hemis notes, tags, and AST APIs

## Getting Started

### Installing Plugins

1. Place `.lisp` plugin files in this directory
2. Load via API:
   ```bash
   curl -X POST http://localhost:7777/api/v1 \
     -H "Content-Type: application/json" \
     -d '{
       "jsonrpc": "2.0",
       "method": "plugins.load",
       "params": {"filepath": "/path/to/plugin.lisp"},
       "id": 1
     }'
   ```

3. Enable the plugin:
   ```bash
   curl -X POST http://localhost:7777/api/v1 \
     -H "Content-Type: application/json" \
     -d '{
       "jsonrpc": "2.0",
       "method": "plugins.enable",
       "params": {"name": "my-plugin"},
       "id": 1
     }'
   ```

### Creating a Plugin

Use the plugin template generator:

```lisp
(hemis-v2/plugins:create-plugin-template "my-plugin" "/path/to/plugins/")
```

Or manually create a `.lisp` file:

```lisp
(in-package #:hemis-v2/plugins)

(define-plugin my-plugin
  :version "1.0.0"
  :author "Your Name"
  :description "What this plugin does"

  ;; React to events
  :hooks ((:after-note-create .
           (on-hook :after-note-create (note-id note-data)
             (plugin-info-log "Note created: ~A" note-id))))

  ;; Add commands
  :commands (("my-command" .
              (define-command my-command ()
                "Command description"
                (plugin-info-log "Hello from my plugin!")
                t)))

  ;; Configuration
  :config (:enabled t :setting1 "value1")

  ;; Initialization
  :init (lambda ()
          (plugin-info-log "Plugin initialized"))

  ;; Cleanup
  :cleanup (lambda ()
             (plugin-info-log "Plugin cleanup")))
```

## Available Hooks

Hooks are extension points where plugins can react to events:

| Hook | Arguments | Description |
|------|-----------|-------------|
| `:before-note-create` | `(note-data)` | Before creating a note |
| `:after-note-create` | `(note-id note-data)` | After creating a note |
| `:before-note-update` | `(note-id updates)` | Before updating a note |
| `:after-note-update` | `(note-id updates)` | After updating a note |
| `:before-note-delete` | `(note-id)` | Before deleting a note |
| `:after-note-delete` | `(note-id)` | After deleting a note |
| `:ast-element-attached` | `(note-id ast-data)` | When AST element attached |
| `:note-search` | `(query)` | Extend search functionality |
| `:note-render` | `(content)` | Transform note for display |
| `:tag-created` | `(tag-name)` | After tag creation |
| `:server-start` | `()` | When server starts |
| `:server-stop` | `()` | When server stops |

### Using Hooks

```lisp
:hooks ((:after-note-create .
         (on-hook :after-note-create (note-id note-data)
           ;; Your hook logic here
           (plugin-info-log "Processing note ~A" note-id))))
```

## Commands

Commands are custom actions that can be invoked via API or UI.

### Defining Commands

```lisp
:commands (("my-command" .
            (define-command my-command (arg1 arg2)
              "Command documentation"
              ;; Command logic here
              (plugin-info-log "Executing with ~A, ~A" arg1 arg2)
              (list :result "success"))))
```

### Executing Commands

Via API:
```bash
curl -X POST http://localhost:7777/api/v1 \
  -H "Content-Type: application/json" \
  -d '{
    "jsonrpc": "2.0",
    "method": "plugins.execute",
    "params": {
      "command": "my-command",
      "args": ["value1", "value2"]
    },
    "id": 1
  }'
```

## Plugin API

### Logging

```lisp
(plugin-info-log "Info message: ~A" value)
(plugin-warn-log "Warning: ~A" warning)
(plugin-error-log "Error: ~A" error)
```

### Data Storage

```lisp
;; Save data
(save-plugin-data 'my-plugin 'key data)

;; Load data
(load-plugin-data 'my-plugin 'key default-value)
```

### Configuration

```lisp
;; Get config value
(get-plugin-config 'my-plugin :setting-name)

;; Set config value
(set-plugin-config 'my-plugin :setting-name new-value)
```

### Notes API

```lisp
;; Get note
(get-note note-id)

;; Create note
(create-note "Title" "Content" :tags '("tag1" "tag2"))

;; Update note
(update-note note-id :title "New Title" :content "New Content")

;; Delete note
(delete-note note-id)

;; Search notes
(search-notes "query" :limit 10)
```

## Example Plugins

### Logger Plugin

Logs all note operations:

```bash
# Load and enable
sbcl --eval "(require :hemis-v2)" \
     --eval "(hemis-v2/plugins:load-plugin-from-file \"plugins/example-logger.lisp\")" \
     --eval "(hemis-v2/plugins:enable-plugin 'example-logger)"

# View stats
curl -X POST http://localhost:7777/api/v1 \
  -d '{"jsonrpc":"2.0","method":"plugins.execute","params":{"command":"logger:stats"},"id":1}'
```

### Formatter Plugin

Auto-formats markdown content:

```bash
# Commands
plugins.execute {"command": "format:enable"}
plugins.execute {"command": "format:disable"}
plugins.execute {"command": "format:status"}
```

Features:
- Adds blank lines before headers and lists
- Fixes code block formatting
- Optional timestamps

### Auto-Tagging Plugin

Suggests tags based on content:

```bash
# Commands
plugins.execute {"command": "tags:suggest", "args": [note-id]}
plugins.execute {"command": "tags:popular"}
plugins.execute {"command": "tags:add-keyword", "args": ["keyword", ["tag1", "tag2"]]}
```

## Plugin Management API

### List Plugins

```json
{
  "jsonrpc": "2.0",
  "method": "plugins.list",
  "id": 1
}
```

### Get Plugin Info

```json
{
  "jsonrpc": "2.0",
  "method": "plugins.info",
  "params": {"name": "example-logger"},
  "id": 1
}
```

### Enable/Disable Plugin

```json
{
  "jsonrpc": "2.0",
  "method": "plugins.enable",
  "params": {"name": "example-logger"},
  "id": 1
}
```

### List Hooks

```json
{
  "jsonrpc": "2.0",
  "method": "plugins.hooks",
  "id": 1
}
```

### List Commands

```json
{
  "jsonrpc": "2.0",
  "method": "plugins.commands",
  "id": 1
}
```

### Discover Plugins

```json
{
  "jsonrpc": "2.0",
  "method": "plugins.discover",
  "id": 1
}
```

## Best Practices

### Error Handling

Always wrap plugin logic in error handlers:

```lisp
(handler-case
    (your-plugin-logic)
  (error (e)
    (plugin-error-log "Operation failed: ~A" e)))
```

### Thread Safety

Plugins run in a multi-threaded environment. Use locks for shared state:

```lisp
(defvar *my-lock* (bordeaux-threads:make-lock "my-plugin"))

(bordeaux-threads:with-lock-held (*my-lock*)
  ;; Thread-safe operations
  )
```

### Performance

- Avoid blocking operations in hooks
- Cache expensive computations
- Use `:note-search` hook for search extensions (not `:after-note-create`)

### Testing

Test plugins before deployment:

```lisp
;; Test hooks
(hemis-v2/plugins:test-plugin-hooks 'my-plugin)

;; Test commands
(hemis-v2/plugins:test-plugin-commands 'my-plugin)
```

## Troubleshooting

### Plugin Not Loading

1. Check syntax: `sbcl --load plugin.lisp`
2. Verify package: `(in-package #:hemis-v2/plugins)`
3. Check logs for errors

### Hook Not Firing

1. Verify plugin is enabled: `plugins.list`
2. Check hook name matches available hooks
3. Verify hook function signature

### Command Not Found

1. List commands: `plugins.commands`
2. Check command name (case-sensitive)
3. Verify plugin is enabled

## Plugin Development

### Directory Structure

```
plugins/
├── README.md              # This file
├── example-logger.lisp    # Logger example
├── example-formatter.lisp # Formatter example
├── example-tagging.lisp   # Auto-tagging example
└── your-plugin.lisp       # Your plugins
```

### Plugin Data Location

Plugin data is stored in `~/.hemis/plugin-data/<plugin-name>/`.

### Debugging

Enable verbose logging:

```lisp
(setf (get-plugin-config 'my-plugin :verbose) t)
```

View plugin info:

```bash
curl -X POST http://localhost:7777/api/v1 \
  -d '{"jsonrpc":"2.0","method":"plugins.info","params":{"name":"my-plugin"},"id":1}'
```

## Contributing

To contribute a plugin:

1. Create your plugin following best practices
2. Test thoroughly
3. Document hooks, commands, and configuration
4. Submit a PR with your plugin

## Resources

- [Plugin API Documentation](../docs/API.md#plugins)
- [Hook Reference](../docs/HOOKS.md)
- [Example Plugins](.)

## Support

For help:
- Check the [Troubleshooting Guide](../docs/TROUBLESHOOTING.md)
- Report issues on GitHub
- Join the community discussions
