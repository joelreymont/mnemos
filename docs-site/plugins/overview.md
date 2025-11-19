# Plugin System Overview

Hemis features a powerful plugin system that allows you to extend and customize functionality.

## What are Plugins?

Plugins are Common Lisp modules that hook into Hemis's event system to add custom behavior. They can:

- React to note lifecycle events (create, update, delete)
- Modify or validate data before it's saved
- Add custom search filters
- Automate workflows
- Integrate with external tools
- Add custom commands

## Architecture

```
┌─────────────┐
│   Plugin    │
│   Manager   │
└──────┬──────┘
       │
       ├──[Hook: before-note-create]──> Plugin A
       ├──[Hook: after-note-create]───> Plugin B
       ├──[Hook: before-search]───────> Plugin C
       └──[Command: /custom]──────────> Plugin D
```

## Available Hooks

Hemis provides 12 extensibility hooks:

### Note Lifecycle Hooks

| Hook | Trigger | Use Case |
|------|---------|----------|
| `before-note-create` | Before creating a note | Validation, auto-tagging |
| `after-note-create` | After creating a note | Logging, notifications |
| `before-note-update` | Before updating a note | Version control, backups |
| `after-note-update` | After updating a note | Sync, indexing |
| `before-note-delete` | Before deleting a note | Confirmation, archiving |
| `after-note-delete` | After deleting a note | Cleanup, logging |

### Search Hooks

| Hook | Trigger | Use Case |
|------|---------|----------|
| `before-search` | Before search query | Query modification, logging |
| `after-search` | After search query | Result filtering, ranking |

### Server Hooks

| Hook | Trigger | Use Case |
|------|---------|----------|
| `on-server-start` | Server startup | Initialization, connections |
| `on-server-stop` | Server shutdown | Cleanup, save state |
| `on-backup` | Backup operation | Custom backup logic |
| `on-error` | Error occurred | Error logging, alerts |

## Plugin Types

### 1. Event Listeners

React to events without modifying data:

```lisp
(define-plugin logger
  :version "1.0.0"
  :hooks
  `((:after-note-create . ,#'log-note-creation)
    (:after-note-update . ,#'log-note-update)))
```

### 2. Data Transformers

Modify data before it's processed:

```lisp
(define-plugin formatter
  :version "1.0.0"
  :hooks
  `((:before-note-create . ,#'auto-format-content)))
```

### 3. Validators

Validate data and prevent invalid operations:

```lisp
(define-plugin validator
  :version "1.0.0"
  :hooks
  `((:before-note-create . ,#'validate-required-tags)))
```

### 4. Integrations

Connect with external services:

```lisp
(define-plugin github-sync
  :version "1.0.0"
  :hooks
  `((:after-note-create . ,#'sync-to-github)
    (:after-note-update . ,#'sync-to-github)))
```

### 5. Command Providers

Add custom commands:

```lisp
(define-plugin custom-commands
  :version "1.0.0"
  :commands
  `(("export" . ,#'export-to-markdown)
    ("import" . ,#'import-from-markdown)))
```

## Plugin Lifecycle

```
┌──────────┐
│  LOAD    │  Plugin loaded from file
└────┬─────┘
     │
┌────┴──────┐
│ REGISTER  │  Plugin registered with manager
└────┬──────┘
     │
┌────┴──────┐
│  ENABLE   │  Hooks attached, init() called
└────┬──────┘
     │
┌────┴──────┐
│  ACTIVE   │  Plugin processes events
└────┬──────┘
     │
┌────┴──────┐
│ DISABLE   │  Hooks detached, cleanup() called
└───────────┘
```

## Example Plugins

Hemis includes several example plugins:

### Logger Plugin

Logs all note operations to a file:

```lisp
(define-plugin logger
  :version "1.0.0"
  :description "Logs all note operations"
  :author "Hemis Team"

  :config
  (make-hash-table :test 'equal)

  :init
  (lambda (plugin)
    (ensure-directories-exist "logs/")
    (setf (gethash "log-file" (plugin-config plugin))
          "logs/notes.log"))

  :hooks
  `((:after-note-create . ,#'log-create)
    (:after-note-update . ,#'log-update)
    (:after-note-delete . ,#'log-delete)))
```

[View Full Example →](/plugins/examples#logger)

### Auto-Tagging Plugin

Automatically suggests tags based on content:

```lisp
(define-plugin auto-tagger
  :version "1.0.0"
  :description "Auto-suggest tags from content"

  :hooks
  `((:before-note-create . ,#'suggest-tags)))
```

[View Full Example →](/plugins/examples#auto-tagger)

### Backup Plugin

Automated periodic backups:

```lisp
(define-plugin backup
  :version "1.0.0"
  :description "Automated backups"

  :hooks
  `((:on-server-start . ,#'start-backup-timer)
    (:on-backup . ,#'create-backup)))
```

[View Full Example →](/plugins/examples#backup)

## Plugin Discovery

Hemis looks for plugins in:

1. `plugins/` - Bundled plugins
2. `~/.hemis/plugins/` - User plugins
3. Custom paths via config

```lisp
;; In config file
(:plugin-paths
 ("./plugins"
  "~/.hemis/plugins"
  "/custom/plugin/dir"))
```

## Plugin API

### Core Functions

```lisp
;; Register a plugin
(register-plugin plugin)

;; Enable/disable
(enable-plugin name)
(disable-plugin name)

;; List plugins
(list-plugins)  ; All plugins
(list-enabled-plugins)  ; Only enabled

;; Get plugin info
(plugin-info name)
```

### Hook Execution

```lisp
;; Run hooks for an event
(run-hooks :before-note-create note-data)

;; Run hooks with error handling
(run-hooks-safe :after-search results)
```

### Plugin Configuration

```lisp
;; Get/set plugin config
(defun get-plugin-config (plugin-name key)
  ...)

(defun set-plugin-config (plugin-name key value)
  ...)
```

## Security Considerations

Plugins run with full system access. Only install plugins from trusted sources.

**Best Practices:**
- Review plugin code before installation
- Run Hemis in a sandboxed environment
- Use minimal permissions
- Monitor plugin activity

## Performance

Plugins can impact performance if not optimized:

- **Synchronous hooks** block execution
- **Heavy processing** should be asynchronous
- **External API calls** should timeout
- **Database queries** should be optimized

```lisp
;; Bad: Synchronous external call
(defun slow-hook (note)
  (call-external-api note))  ; Blocks!

;; Good: Asynchronous processing
(defun fast-hook (note)
  (bt:make-thread
    (lambda ()
      (call-external-api note))))
```

## Next Steps

- [Plugin Development →](/plugins/getting-started)
- [Plugin API Reference →](/plugins/api)
- [Hook Reference →](/plugins/hooks)
- [Example Plugins →](/plugins/examples)
