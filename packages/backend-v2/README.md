# Hemis v2 Backend

Common Lisp backend for Hemis v2 second brain system.

## Features

- SQLite database with FTS5 full-text search
- Note CRUD operations
- Two-way note linking with [[Title]id://123] format
- Hierarchical tags with #tag/sub-tag syntax
- AST node attachment support
- Comprehensive test suite

## Development

### Load System

```lisp
(ql:quickload :hemis-v2)
(hemis-v2.notes:init-database "test.db")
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
- `parser.lisp` - Tree-sitter integration (stub)
- `tracking.lisp` - AST node tracking
- `attachment.lisp` - Note-to-AST mapping

### API
- `notes-api.lisp` - JSON-RPC endpoints for notes
- `ast-api.lisp` - AST parsing endpoints
- `tags-api.lisp` - Tag management endpoints
- `search-api.lisp` - Search endpoints

## Database Schema

See `database.lisp` for complete schema including:
- `notes` table with AST attachment support
- `note_links` for two-way linking
- `tags` for hierarchical tags
- `note_tags` junction table
- `notes_fts` FTS5 virtual table

## Testing

35+ tests covering:
- Database initialization
- Note CRUD operations
- Link creation and backlinks
- Tag hierarchy
- Full-text search
- AST attachment
