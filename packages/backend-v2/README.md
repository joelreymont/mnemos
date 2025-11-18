# Hemis v2 Backend

Common Lisp backend for Hemis v2 second brain system.

## Features

- SQLite database with FTS5 full-text search
- Note CRUD operations
- Two-way note linking with [[Title]id://123] format
- Hierarchical tags with #tag/sub-tag syntax
- AST parsing (JavaScript regex-based stub, tree-sitter ready)
- AST node attachment and tracking
- JSON-RPC API endpoints
- Comprehensive test suite (45+ tests)

## Development

### Quick Start

```bash
# Run demo script
./demo-api.lisp

# This will:
# - Create a demo database
# - Create sample notes with links
# - Parse JavaScript code
# - Demonstrate all API features
```

### Load System

```lisp
(ql:quickload :hemis-v2)
(hemis-v2.notes:init-database "test.db")
```

### API Example

```lisp
;;; Create a note
(let ((params (make-hash-table :test 'equal)))
  (setf (gethash "title" params) "My Note")
  (setf (gethash "content" params) "Note content")
  (hemis-v2.api:notes-create params))

;;; Search notes
(let ((params (make-hash-table :test 'equal)))
  (setf (gethash "q" params) "search term")
  (hemis-v2.api:search-notes params))

;;; Parse code
(let ((params (make-hash-table :test 'equal)))
  (setf (gethash "file_path" params) "/path/to/file.js")
  (setf (gethash "language" params) "javascript")
  (hemis-v2.api:ast-parse params))
```

### Run Tests

```bash
./run-tests.lisp
```

Or in REPL:

```lisp
(ql:quickload :hemis-v2/tests)
(hemis-v2/tests:run-all-tests)
```

## Modules

### Notes
- `database.lisp` - SQLite schema and connection management
- `storage.lisp` - Note CRUD operations
- `linking.lisp` - Note linking and backlinks
- `search.lisp` - Full-text search with FTS5

### Tags
- `hierarchy.lisp` - Hierarchical tag storage
- `queries.lisp` - Tag-based queries

### AST
- `parser.lisp` - JavaScript parsing (regex-based, tree-sitter ready)
- `tracking.lisp` - AST node tracking and change detection
- `attachment.lisp` - Note-to-AST mapping and lifecycle

### API (JSON-RPC)
- `notes-api.lisp` - Note CRUD, list, backlinks
- `ast-api.lisp` - Parse files, get node info
- `tags-api.lisp` - Create tags, get tree, filter notes
- `search-api.lisp` - Full-text search, autocomplete
- `server.lisp` - JSON-RPC request handler

## Database Schema

See `database.lisp` for complete schema including:
- `notes` table with AST attachment support
- `note_links` for two-way linking
- `tags` for hierarchical tags
- `note_tags` junction table
- `notes_fts` FTS5 virtual table

## JSON-RPC API Methods

### Notes
- `notes.create` - Create a new note
- `notes.get` - Get note by ID
- `notes.update` - Update note fields
- `notes.delete` - Delete a note
- `notes.list` - List notes with filters
- `notes.backlinks` - Get notes linking to this note

### AST
- `ast.parse` - Parse a file and return AST
- `ast.nodeInfo` - Get AST node at position

### Tags
- `tags.create` - Create hierarchical tag
- `tags.tree` - Get tag tree
- `tags.notes` - Get notes with tag

### Search
- `search.notes` - Full-text search
- `search.suggestions` - Autocomplete suggestions

## Testing

45+ tests covering:
- Database initialization and schema
- Note CRUD operations
- Link creation and backlinks
- Tag hierarchy and queries
- Full-text search
- AST parsing and tracking
- JSON-RPC API endpoints
