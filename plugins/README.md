# Hemis Plugins

Collection of example plugins demonstrating the Hemis plugin system.

## Bundled Plugins

### Core Plugins

#### 1. Logger (`example-logger.lisp`)

Logs all note operations to a file for audit trail.

**Features:**
- Logs create, update, delete operations
- Timestamped entries
- Configurable log file location

**Usage:**
```bash
./bin/hemis plugin enable logger
```

**Configuration:**
```lisp
(setf (gethash "log-file" (plugin-config (get-plugin 'logger)))
      "logs/my-notes.log")
```

#### 2. Formatter (`example-formatter.lisp`)

Auto-formats note content with timestamps and metadata.

**Features:**
- Adds creation timestamp to new notes
- Adds "Last updated" timestamp to modified notes
- Ensures consistent formatting

**Usage:**
```bash
./bin/hemis plugin enable formatter
```

#### 3. Auto-Tagger (`example-tagging.lisp`)

Automatically suggests tags based on note content.

**Features:**
- Keyword extraction from content
- Tag suggestions based on common patterns
- Prevents duplicate tags

**Usage:**
```bash
./bin/hemis plugin enable auto-tagger
```

#### 4. Backup (`example-backup.lisp`)

Automated periodic backups with retention policy.

**Features:**
- Scheduled backups every N minutes
- Keeps last M backups
- Compressed archives

**Usage:**
```bash
./bin/hemis plugin enable backup
```

**Configuration:**
```lisp
;; Backup every 30 minutes, keep last 10
(setf (gethash "interval" (plugin-config (get-plugin 'backup))) 30)
(setf (gethash "retention" (plugin-config (get-plugin 'backup))) 10)
```

### Advanced Plugins

#### 5. Export/Import (`export-import.lisp`)

Export notes to various formats and import from external sources.

**Features:**
- Export to: Markdown, Org mode, JSON, HTML
- Import from: Markdown files, directories
- Bulk operations
- Frontmatter support

**Usage:**
```bash
# Export all notes to markdown
./bin/hemis plugin run export-import export --format markdown

# Export single note
./bin/hemis plugin run export-import export --id 123 --format org

# Import from directory
./bin/hemis plugin run export-import import --source ./markdown-notes/
```

**Supported Formats:**
- **Markdown**: Standard markdown with YAML frontmatter
- **Org Mode**: Emacs org-mode format
- **JSON**: Complete note data as JSON
- **HTML**: Rendered HTML (future)

#### 6. Link Checker (`link-checker.lisp`)

Validates URLs and internal links in notes.

**Features:**
- Checks HTTP/HTTPS URLs (HEAD requests)
- Validates internal [[wiki-style]] links
- Auto-check on save (configurable)
- Broken link reports

**Usage:**
```bash
# Check links in single note
./bin/hemis plugin run link-checker check-links --id 123

# Find all broken links
./bin/hemis plugin run link-checker find-broken
```

**Auto-check:**
```lisp
;; Enable/disable auto-checking on save
(setf (gethash "auto-check" (plugin-config (get-plugin 'link-checker))) t)
```

#### 7. Statistics (`statistics.lisp`)

Generate statistics and insights about notes.

**Features:**
- Basic stats (total notes, tags, words)
- Tag frequency analysis
- Time-based statistics
- Content analysis
- Comprehensive reports

**Usage:**
```bash
# Get summary statistics
./bin/hemis plugin run statistics stats

# Get tag statistics
./bin/hemis plugin run statistics stats --type tags

# Get creation timeline (last 30 days)
./bin/hemis plugin run statistics stats --type timeline --days 30

# Generate and save report
./bin/hemis plugin run statistics report
```

**Statistics Included:**
- Total notes, tags, words
- Average note length
- Notes created this week/month
- Most used tags
- Longest notes
- Notes without tags
- Creation timeline

## Installing Plugins

### From Repository

```bash
# Enable bundled plugin
./bin/hemis plugin enable logger

# List available plugins
./bin/hemis plugin list

# Get plugin info
./bin/hemis plugin info logger
```

### From File

```bash
# Load plugin from file
./bin/hemis plugin load /path/to/my-plugin.lisp

# Enable loaded plugin
./bin/hemis plugin enable my-plugin
```

### From Custom Directory

```bash
# Add custom plugin directory
./bin/hemis plugin add-dir ~/.hemis/plugins

# Scan and load plugins
./bin/hemis plugin scan
```

## Creating Custom Plugins

See the [Plugin Development Guide](../docs-site/plugins/getting-started.md) for detailed instructions.

### Quick Start

```lisp
(in-package #:hemis-v2/plugins)

(defun my-hook (note)
  "Process note"
  ;; Your logic here
  note)

(define-plugin my-plugin
  :version "1.0.0"
  :description "What it does"

  :hooks
  `((:after-note-create . ,#'my-hook))

  :commands
  `(("mycommand" . ,#'my-command-function)))
```

## Plugin Configuration

### Via REPL

```lisp
;; Get plugin
(defparameter *plugin* (hemis-v2/plugins:get-plugin 'logger))

;; Update config
(setf (gethash "log-file" (hemis-v2/plugins:plugin-config *plugin*))
      "logs/custom.log")

;; View config
(hemis-v2/plugins:plugin-config *plugin*)
```

### Via Configuration File

```lisp
;; In config/plugins.lisp
(hemis-v2/plugins:configure-plugin 'logger
  :log-file "logs/notes.log"
  :enabled t)

(hemis-v2/plugins:configure-plugin 'backup
  :interval 60
  :retention 20
  :enabled t)
```

## Plugin Hooks

All available hooks:

| Hook | Trigger | Use Case |
|------|---------|----------|
| `:before-note-create` | Before creating note | Validation, auto-tagging |
| `:after-note-create` | After creating note | Logging, notifications |
| `:before-note-update` | Before updating note | Versioning, backup |
| `:after-note-update` | After updating note | Sync, indexing |
| `:before-note-delete` | Before deleting note | Confirmation, archiving |
| `:after-note-delete` | After deleting note | Cleanup, logging |
| `:before-search` | Before search query | Query modification |
| `:after-search` | After search query | Result filtering |
| `:on-server-start` | Server startup | Initialization |
| `:on-server-stop` | Server shutdown | Cleanup |
| `:on-backup` | Backup operation | Custom backup logic |
| `:on-error` | Error occurred | Error logging |

## Best Practices

1. **Always return data from hooks**
   ```lisp
   (defun good-hook (note)
     ;; Process...
     note)  ; Return it!
   ```

2. **Handle errors gracefully**
   ```lisp
   (handler-case
       (risky-operation)
     (error (e)
       (log-error e)
       note))  ; Return original on error
   ```

3. **Use configuration**
   ```lisp
   (let ((config (plugin-config *current-plugin*)))
     (gethash "setting" config))
   ```

4. **Document your plugin**
   - Clear description
   - Example usage
   - Configuration options

## Troubleshooting

### Plugin Not Loading

```
Error: Plugin not found
```

Check:
1. Plugin file exists
2. Plugin is in plugin path
3. File has no syntax errors

### Plugin Disabled

```bash
./bin/hemis plugin enable my-plugin
```

### Hook Not Firing

Check:
1. Plugin is enabled
2. Hook name is correct
3. Function signature matches

### Configuration Not Persisting

Configuration is in-memory by default. Save to file:

```lisp
(hemis-v2/plugins:save-plugin-config 'my-plugin "config/my-plugin.lisp")
```

## Contributing

To contribute a plugin:

1. Create plugin file
2. Add documentation
3. Add tests
4. Submit PR to repository

## Resources

- [Plugin Development Guide](../docs-site/plugins/getting-started.md)
- [Plugin API Reference](../docs-site/plugins/api.md)
- [Hook Reference](../docs-site/plugins/hooks.md)
- [Example Plugins](../docs-site/plugins/examples.md)
