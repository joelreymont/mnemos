# Plugin Development - Getting Started

Learn how to create your first Hemis plugin.

## Prerequisites

- Common Lisp knowledge (SBCL recommended)
- Hemis installed and running
- Text editor with Lisp support

## Your First Plugin

Let's create a simple plugin that logs note creation events.

### Step 1: Create Plugin File

Create `~/.hemis/plugins/my-logger.lisp`:

```lisp
;;;; My First Hemis Plugin
;;;;
;;;; Logs note creation to console

(in-package #:hemis-v2/plugins)

(defun log-note-created (note)
  "Log when a note is created"
  (format t "~&[MY-LOGGER] Note created: ~A (ID: ~A)~%"
          (gethash "title" note)
          (gethash "id" note))
  note)  ; Always return the note

(define-plugin my-logger
  :version "1.0.0"
  :author "Your Name"
  :description "Logs note creation events"

  :hooks
  `((:after-note-create . ,#'log-note-created)))
```

### Step 2: Load Plugin

```bash
# Start Hemis REPL
cd packages/backend-v2
sbcl

# Load Hemis
* (ql:quickload :hemis-v2)
* (in-package :hemis-v2)

# Load your plugin
* (load "~/.hemis/plugins/my-logger.lisp")

# Enable plugin
* (hemis-v2/plugins:enable-plugin 'my-logger)
```

### Step 3: Test Plugin

Create a note via API:

```bash
curl -X POST http://localhost:7777/api/v1 \
  -H "Content-Type: application/json" \
  -d '{
    "jsonrpc": "2.0",
    "method": "notes.create",
    "params": {
      "title": "Test Note",
      "content": "Testing my plugin!"
    },
    "id": 1
  }'
```

You should see in the REPL:
```
[MY-LOGGER] Note created: Test Note (ID: 123)
```

Congratulations! Your first plugin works!

## Plugin Structure

### Basic Template

```lisp
(in-package #:hemis-v2/plugins)

;; Hook functions
(defun my-hook-function (data)
  "Process data"
  ;; Your logic here
  data)  ; Return modified or original data

;; Plugin definition
(define-plugin my-plugin
  :version "1.0.0"
  :author "Author Name"
  :description "What the plugin does"

  :config
  (let ((config (make-hash-table :test 'equal)))
    (setf (gethash "setting1" config) "value1")
    config)

  :init
  (lambda (plugin)
    "Called when plugin is enabled"
    (format t "~&Plugin initialized~%"))

  :cleanup
  (lambda (plugin)
    "Called when plugin is disabled"
    (format t "~&Plugin cleaned up~%"))

  :hooks
  `((:after-note-create . ,#'my-hook-function))

  :commands
  `(("mycommand" . ,#'my-command-function)))
```

### Required Fields

- `:version` - Semantic version (e.g., "1.0.0")
- `:hooks` or `:commands` - At least one required

### Optional Fields

- `:author` - Plugin author
- `:description` - What the plugin does
- `:config` - Configuration hash table
- `:init` - Initialization function
- `:cleanup` - Cleanup function

## Hook Functions

Hook functions receive data and should return data:

```lisp
(defun my-hook (note-data)
  "Hook function signature"
  ;; Modify note-data if needed
  (setf (gethash "processed" note-data) t)

  ;; Return the data
  note-data)
```

### Before Hooks

Modify data before the operation:

```lisp
(defun auto-tag (note-data)
  "Automatically add tags based on content"
  (let ((content (gethash "content" note-data))
        (tags (gethash "tags" note-data)))

    ;; Add "bug" tag if content mentions "bug"
    (when (search "bug" content :test #'char-equal)
      (push "bug" tags)
      (setf (gethash "tags" note-data) tags))

    note-data))

(define-plugin auto-tagger
  :hooks `((:before-note-create . ,#'auto-tag)))
```

### After Hooks

React to completed operations:

```lisp
(defun send-notification (note-data)
  "Send notification after note creation"
  (let ((title (gethash "title" note-data)))
    (format t "~&Notification: New note '~A' created~%" title))

  note-data)

(define-plugin notifier
  :hooks `((:after-note-create . ,#'send-notification)))
```

## Plugin Configuration

Store plugin settings in the config hash table:

```lisp
(define-plugin configurable
  :version "1.0.0"

  :config
  (let ((config (make-hash-table :test 'equal)))
    (setf (gethash "enabled" config) t)
    (setf (gethash "log-level" config) "info")
    config)

  :hooks
  `((:after-note-create . ,#'process-with-config)))

(defun process-with-config (note-data)
  "Use plugin configuration"
  (let ((config (plugin-config (get-plugin 'configurable))))

    (when (gethash "enabled" config)
      (let ((level (gethash "log-level" config)))
        (format t "~&[~A] Processing note~%" level)))

    note-data))
```

## Advanced Examples

### Data Validation Plugin

Ensure notes have required fields:

```lisp
(defun validate-note (note-data)
  "Validate note has required tags"
  (let ((tags (gethash "tags" note-data)))

    (unless tags
      (error "Note must have at least one tag"))

    (when (< (length tags) 2)
      (warn "Note should have at least 2 tags"))

    note-data))

(define-plugin validator
  :hooks `((:before-note-create . ,#'validate-note)
           (:before-note-update . ,#'validate-note)))
```

### Export Plugin

Add custom export command:

```lisp
(defun export-to-markdown (args)
  "Export all notes to markdown files"
  (let ((notes (hemis-v2/db:list-notes))
        (export-dir "exports/"))

    (ensure-directories-exist export-dir)

    (dolist (note notes)
      (let ((filename (format nil "~A~A.md"
                             export-dir
                             (gethash "id" note))))
        (with-open-file (out filename
                            :direction :output
                            :if-exists :supersede)
          (format out "# ~A~%~%~A"
                  (gethash "title" note)
                  (gethash "content" note)))))

    (format nil "Exported ~D notes to ~A" (length notes) export-dir)))

(define-plugin exporter
  :commands `(("export" . ,#'export-to-markdown)))
```

Use with:
```bash
./bin/hemis plugin run exporter export
```

### GitHub Sync Plugin

Sync notes to GitHub repository:

```lisp
(defun sync-to-github (note-data)
  "Sync note to GitHub repository"
  (let ((id (gethash "id" note-data))
        (title (gethash "title" note-data))
        (content (gethash "content" note-data)))

    ;; Create markdown file
    (with-open-file (out (format nil "/tmp/note-~A.md" id)
                        :direction :output
                        :if-exists :supersede)
      (format out "# ~A~%~%~A" title content))

    ;; Commit and push (simplified)
    (uiop:run-program
      (list "git" "-C" "/path/to/repo"
            "add" (format nil "note-~A.md" id)))

    (uiop:run-program
      (list "git" "-C" "/path/to/repo"
            "commit" "-m" (format nil "Update note: ~A" title)))

    (uiop:run-program
      (list "git" "-C" "/path/to/repo" "push"))

    note-data))

(define-plugin github-sync
  :hooks `((:after-note-create . ,#'sync-to-github)
           (:after-note-update . ,#'sync-to-github)))
```

## Testing Plugins

### Unit Tests

```lisp
(defpackage #:my-plugin-tests
  (:use #:cl #:fiveam))

(in-package #:my-plugin-tests)

(def-suite my-plugin-suite
  :description "Tests for my plugin")

(in-suite my-plugin-suite)

(test auto-tagging
  "Test auto-tagging functionality"
  (let ((note (make-hash-table :test 'equal)))
    (setf (gethash "content" note) "This is a bug report")
    (setf (gethash "tags" note) '())

    (auto-tag note)

    (is (member "bug" (gethash "tags" note) :test #'string=))))

(run! 'my-plugin-suite)
```

### Integration Testing

```bash
# Load plugin
./bin/hemis plugin load ~/.hemis/plugins/my-plugin.lisp

# Enable plugin
./bin/hemis plugin enable my-plugin

# Test with real data
curl -X POST http://localhost:7777/api/v1 \
  -d '{"jsonrpc":"2.0","method":"notes.create",...}'

# Check plugin behavior
./bin/hemis plugin info my-plugin
```

## Best Practices

### 1. Always Return Data

```lisp
;; Bad: Doesn't return data
(defun bad-hook (note)
  (format t "Processing...")
  nil)  ; Breaks the chain!

;; Good: Returns data
(defun good-hook (note)
  (format t "Processing...")
  note)  ; Continues the chain
```

### 2. Handle Errors Gracefully

```lisp
(defun safe-hook (note)
  (handler-case
      (progn
        ;; Risky operation
        (call-external-api note)
        note)
    (error (e)
      (format t "~&Error in plugin: ~A~%" e)
      note)))  ; Return original data on error
```

### 3. Use Configuration

```lisp
;; Don't hardcode values
(defun hardcoded-hook (note)
  (when (> (length (gethash "content" note)) 100)  ; Hardcoded!
    ...)
  note)

;; Use configuration
(defun configurable-hook (note)
  (let ((max-length (gethash "max-length" (plugin-config *current-plugin*))))
    (when (> (length (gethash "content" note)) max-length)
      ...)
    note))
```

### 4. Document Your Hooks

```lisp
(defun my-hook (note)
  "Processes note content by:
   1. Converting to uppercase
   2. Adding timestamp
   3. Logging to file

   Args:
     note - Note hash table with keys: id, title, content, tags

   Returns:
     Modified note hash table"
  ...)
```

## Debugging

### Enable Debug Output

```lisp
(setf hemis-v2/plugins:*debug* t)
```

### Trace Hook Execution

```lisp
(trace hemis-v2/plugins:run-hooks)
(trace my-hook-function)
```

### Check Plugin Status

```bash
./bin/hemis plugin list
./bin/hemis plugin info my-plugin
```

## Publishing Plugins

### Package Structure

```
my-plugin/
├── my-plugin.asd
├── my-plugin.lisp
├── README.md
├── LICENSE
└── tests/
    └── my-plugin-tests.lisp
```

### System Definition (my-plugin.asd)

```lisp
(asdf:defsystem #:hemis-plugin-my-plugin
  :description "My Hemis Plugin"
  :author "Your Name"
  :license "MIT"
  :version "1.0.0"
  :depends-on (#:hemis-v2)
  :components ((:file "my-plugin")))
```

### Share on GitHub

```bash
git init
git add .
git commit -m "Initial commit"
git remote add origin https://github.com/username/hemis-plugin-myplugin.git
git push -u origin main
```

## Next Steps

- [Plugin API Reference →](/plugins/api)
- [Hook Reference →](/plugins/hooks)
- [Example Plugins →](/plugins/examples)
- [API Documentation →](/api/overview)
