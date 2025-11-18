# Hemis v2 Architecture

Comprehensive guide to Hemis v2's system architecture, design decisions, and implementation details.

## Table of Contents

- [Overview](#overview)
- [System Architecture](#system-architecture)
- [Backend Architecture](#backend-architecture)
- [Frontend Architecture](#frontend-architecture)
- [Data Flow](#data-flow)
- [Core Subsystems](#core-subsystems)
- [Design Decisions](#design-decisions)
- [Performance Considerations](#performance-considerations)
- [Security Architecture](#security-architecture)
- [Extension Points](#extension-points)

## Overview

Hemis v2 is a "second brain for code" that enables developers to attach semantic notes to Abstract Syntax Tree (AST) elements in their codebase. The system consists of:

- **Backend**: Common Lisp server with JSON-RPC API
- **Frontend**: React + TypeScript SPA with Monaco editor
- **Database**: SQLite for persistence
- **Parser**: Tree-sitter for multi-language AST parsing

### Key Features

- Semantic note attachments to code elements (functions, classes, variables)
- Full-text and AST-based search
- Hierarchical tag system
- Multi-language support via tree-sitter
- LRU caching for performance
- Rate limiting and input validation for security

## System Architecture

```
┌─────────────────────────────────────────────────────────────┐
│                         Frontend (SPA)                      │
│  ┌─────────────┐  ┌──────────────┐  ┌──────────────────┐  │
│  │   Monaco    │  │   React      │  │   TypeScript     │  │
│  │   Editor    │  │   Components │  │   State Mgmt     │  │
│  └─────────────┘  └──────────────┘  └──────────────────┘  │
└───────────────────────────┬─────────────────────────────────┘
                            │ JSON-RPC over HTTP
                            ↓
┌─────────────────────────────────────────────────────────────┐
│                    Backend (Common Lisp)                     │
│  ┌──────────┐  ┌──────────┐  ┌──────────┐  ┌─────────────┐│
│  │   HTTP   │  │ JSON-RPC │  │  Rate    │  │ Validation  ││
│  │  Server  │  │  Handler │  │ Limiter  │  │  & Errors   ││
│  └─────┬────┘  └────┬─────┘  └─────┬────┘  └──────┬──────┘│
│        └────────────┼──────────────┼───────────────┘       │
│                     ↓              ↓                        │
│  ┌─────────────────────────────────────────────────────┐   │
│  │              Core Business Logic                    │   │
│  │  ┌────────┐  ┌────────┐  ┌────────┐  ┌──────────┐ │   │
│  │  │ Notes  │  │  AST   │  │  Tags  │  │  Search  │ │   │
│  │  │  API   │  │  API   │  │  API   │  │   API    │ │   │
│  │  └───┬────┘  └───┬────┘  └───┬────┘  └────┬─────┘ │   │
│  └──────┼───────────┼───────────┼─────────────┼───────┘   │
│         │           │           │             │            │
│  ┌──────┴───────────┴───────────┴─────────────┴────────┐  │
│  │              Caching Layer (LRU)                     │  │
│  │  ┌─────────┐ ┌──────────┐ ┌────────┐ ┌──────────┐  │  │
│  │  │ AST     │ │ Search   │ │ Tags   │ │ Files    │  │  │
│  │  │ Cache   │ │ Cache    │ │ Cache  │ │ Cache    │  │  │
│  │  └─────────┘ └──────────┘ └────────┘ └──────────┘  │  │
│  └───────────────────────────────────────────────────────┘ │
│         │           │           │             │            │
│  ┌──────┴───────────┴───────────┴─────────────┴────────┐  │
│  │            Storage & Parsing Layer                   │  │
│  │  ┌────────────┐  ┌──────────────┐  ┌─────────────┐ │  │
│  │  │  Database  │  │  Tree-sitter │  │  File I/O   │ │  │
│  │  │  (SQLite)  │  │   Parsers    │  │             │ │  │
│  │  └────────────┘  └──────────────┘  └─────────────┘ │  │
│  └───────────────────────────────────────────────────────┘ │
└─────────────────────────────────────────────────────────────┘
```

## Backend Architecture

### Module Structure

```
packages/backend-v2/src/
├── core/                  # Core utilities
│   ├── errors.lisp       # Error handling & codes
│   ├── retry.lisp        # Retry logic & circuit breaker
│   ├── validation.lisp   # Input validation & sanitization
│   └── rate-limit.lisp   # Token bucket rate limiter
├── cache/                 # Caching layer
│   ├── lru.lisp          # LRU cache implementation
│   └── manager.lisp      # Cache management
├── config/                # Configuration
│   └── manager.lisp      # Multi-source config loading
├── logging/               # Logging system
│   └── logger.lisp       # 5-level logging with rotation
├── dev/                   # Development tools
│   ├── hot-reload.lisp   # File watching & auto-reload
│   └── api-docs.lisp     # API documentation generator
├── notes/                 # Notes subsystem
│   ├── package.lisp      # Package definition
│   ├── database.lisp     # Database schema & operations
│   ├── storage.lisp      # CRUD operations
│   ├── linking.lisp      # AST-note linking
│   └── search.lisp       # Full-text search
├── ast/                   # AST subsystem
│   ├── package.lisp      # Package definition
│   ├── parser.lisp       # Regex-based parser (fallback)
│   ├── tree-sitter.lisp  # Tree-sitter integration
│   ├── tracking.lisp     # AST node tracking
│   └── attachment.lisp   # Note-to-AST attachment
├── tags/                  # Tag subsystem
│   ├── package.lisp      # Package definition
│   ├── hierarchy.lisp    # Hierarchical tags
│   └── queries.lisp      # Tag queries
└── api/                   # API layer
    ├── package.lisp       # Package definition
    ├── notes-api.lisp    # Notes API endpoints
    ├── ast-api.lisp      # AST API endpoints
    ├── tags-api.lisp     # Tags API endpoints
    ├── search-api.lisp   # Search API endpoints
    ├── server.lisp       # JSON-RPC server
    └── http-server.lisp  # Hunchentoot HTTP server
```

### Key Components

#### 1. HTTP Server (Hunchentoot)

- **Port**: 7777 (configurable via HEMIS_PORT)
- **Endpoints**:
  - `/api/v1` - JSON-RPC endpoint
  - `/health` - Health check
  - `/` - Static files (frontend)

#### 2. JSON-RPC Handler

- **Spec**: JSON-RPC 2.0
- **Transport**: HTTP POST
- **Format**: JSON

Request:
```json
{
  "jsonrpc": "2.0",
  "method": "notes.create",
  "params": {"title": "My Note", "content": "Content"},
  "id": 1
}
```

Response:
```json
{
  "jsonrpc": "2.0",
  "result": {"id": 1, "title": "My Note"},
  "id": 1
}
```

#### 3. Error Handling

Structured error codes (1000-5999):
- **1000-1999**: Database errors
- **2000-2999**: API errors
- **3000-3999**: AST errors
- **4000-4999**: File errors
- **5000-5999**: Validation errors

#### 4. Caching Layer

LRU caches with thread-safe operations:
- **AST Cache**: 1000 entries, 10-50x speedup
- **Search Cache**: 500 entries, 20-100x speedup
- **Tag Cache**: 200 entries, 5-10x speedup
- **File Cache**: 100 entries

#### 5. Rate Limiting

Token bucket algorithm:
- **Global**: 1000 burst, 100 req/sec
- **API**: 100 burst, 10 req/sec
- **Search**: 50 burst, 5 req/sec

## Frontend Architecture

### Technology Stack

- **React 18**: Component framework
- **TypeScript**: Type safety
- **Vite**: Build tool & dev server
- **Monaco Editor**: Code editor
- **TanStack Router**: Client-side routing
- **Zustand**: State management (potential)

### Component Structure

```
packages/ui-v2/src/
├── components/           # React components
│   ├── Editor.tsx       # Monaco editor wrapper
│   ├── NoteList.tsx     # Note list view
│   ├── SearchBar.tsx    # Search interface
│   └── TagTree.tsx      # Hierarchical tags
├── api/                  # Backend API client
│   └── client.ts        # JSON-RPC client
├── stores/               # State management
│   ├── notes.ts         # Notes state
│   └── editor.ts        # Editor state
├── types/                # TypeScript types
│   └── api.ts           # API response types
└── App.tsx               # Root component
```

### State Management

Two-tier state strategy:
1. **Server State**: API responses, cached with React Query
2. **Client State**: UI state (editor, selections), managed locally

### API Client

JSON-RPC client with:
- Request ID tracking
- Error handling
- Type safety with TypeScript
- Retry logic

## Data Flow

### Note Creation Flow

```
User Input (Frontend)
       ↓
  Validation (Frontend)
       ↓
  JSON-RPC Request
       ↓
  HTTP Server (Backend)
       ↓
  Rate Limiter Check
       ↓
  Input Validation (Backend)
       ↓
  Business Logic (notes-api)
       ↓
  Database Write
       ↓
  Cache Invalidation
       ↓
  JSON-RPC Response
       ↓
  State Update (Frontend)
       ↓
  UI Re-render
```

### Search Flow with Caching

```
Search Query (Frontend)
       ↓
  JSON-RPC Request
       ↓
  Rate Limiter Check
       ↓
  Cache Lookup (search-cache)
       ├─ Hit → Return Cached Results
       │              ↓
       │        JSON-RPC Response
       │
       └─ Miss → Execute Search
                     ↓
               Database Query
                     ↓
               Cache Results
                     ↓
               JSON-RPC Response
```

## Core Subsystems

### 1. Notes Subsystem

**Purpose**: Manage semantic notes attached to code elements

**Schema**:
```sql
CREATE TABLE notes (
    id INTEGER PRIMARY KEY,
    title TEXT NOT NULL,
    content TEXT,
    file_path TEXT,
    ast_node_id TEXT,
    created_at TIMESTAMP,
    updated_at TIMESTAMP
);

CREATE INDEX idx_notes_file_path ON notes(file_path);
CREATE INDEX idx_notes_ast_node_id ON notes(ast_node_id);
```

**Operations**:
- Create, read, update, delete (CRUD)
- Search by text (full-text search)
- Filter by file path or AST node
- Link to AST elements

### 2. AST Subsystem

**Purpose**: Parse source code and track AST nodes

**Parsers**:
1. **Tree-sitter** (primary): Industry-standard, 40+ languages
2. **Regex parser** (fallback): Basic pattern matching

**Node Tracking**:
- Unique IDs for AST nodes
- Position tracking (line, column)
- Type information (function, class, variable)
- Parent-child relationships

**Supported Languages**:
- JavaScript, TypeScript, Python, Rust, Go
- C, C++, Java, Ruby, PHP
- Common Lisp, Swift, Kotlin

### 3. Tags Subsystem

**Purpose**: Hierarchical organization of notes

**Features**:
- Slash-separated hierarchy (project/backend/api)
- Parent-child relationships
- Tag queries (get children, get ancestors)
- Tag filtering for notes

**Schema**:
```sql
CREATE TABLE note_tags (
    note_id INTEGER REFERENCES notes(id),
    tag TEXT NOT NULL,
    PRIMARY KEY (note_id, tag)
);
```

### 4. Search Subsystem

**Purpose**: Fast full-text and filtered search

**Search Types**:
- Full-text search across titles and content
- File path filtering
- Tag filtering
- Combined searches

**Optimization**:
- Search result caching (20-100x speedup)
- Database indices on common columns
- Pagination support

## Design Decisions

### Why Common Lisp for Backend?

**Pros**:
- **Excellent macro system**: Code generation, DSLs
- **REPL-driven development**: Interactive debugging
- **Mature ecosystem**: 40+ years of libraries
- **Performance**: Native compilation, optimization
- **Stability**: Proven in production systems

**Cons**:
- Smaller community than JS/Python
- Fewer modern web frameworks
- Steeper learning curve

**Alternatives Considered**:
- Node.js (rejected: performance, type safety)
- Python (rejected: async complexity)
- Rust (rejected: development velocity)

### Why Tree-sitter for Parsing?

**Pros**:
- Industry-standard (GitHub, Atom, Neovim)
- 40+ official language parsers
- Incremental parsing (fast updates)
- Error recovery (handles invalid code)
- Query system (pattern matching)

**Cons**:
- C library (requires FFI)
- Parser compilation required
- Not available for all languages

**Alternatives Considered**:
- Regex patterns (implemented as fallback)
- Language-specific parsers (maintenance burden)
- ANTLR (too heavyweight)

### Why SQLite for Database?

**Pros**:
- **Zero configuration**: No server setup
- **Single file**: Easy backup, portable
- **ACID transactions**: Data integrity
- **Fast**: Optimized C implementation
- **Widely supported**: Every platform

**Cons**:
- Not suitable for distributed systems
- Limited concurrent writes
- No built-in replication

**Alternatives Considered**:
- PostgreSQL (rejected: complexity)
- In-memory (rejected: persistence)
- File-based (rejected: querying)

### Why LRU Caching?

**Rationale**:
- AST parsing is expensive (50ms per file)
- Search queries are repeated
- Memory is bounded (prevent leaks)
- LRU is simple and effective

**Implementation**:
- O(1) get/put operations
- Thread-safe with locks
- Per-resource cache instances
- Statistics tracking (hit rate, evictions)

## Performance Considerations

### Bottlenecks

1. **AST Parsing**: 30-50ms per file
   - **Solution**: LRU cache (10-50x speedup)
   - **Future**: Incremental parsing

2. **Search Queries**: 100-500ms for large datasets
   - **Solution**: Result caching (20-100x speedup)
   - **Future**: Full-text search indices

3. **Database Queries**: 10-50ms per query
   - **Solution**: Indices on hot columns
   - **Future**: Connection pooling

### Optimization Strategies

1. **Caching**:
   - LRU caches for all hot paths
   - Cache invalidation on writes
   - Cache warming on startup

2. **Database**:
   - Indices on file_path, ast_node_id
   - WAL mode for concurrent reads
   - Prepared statements

3. **Rate Limiting**:
   - Prevent abuse
   - Protect resources
   - Token bucket algorithm

### Scalability Limits

**Current Design**:
- Single process, single database
- Suitable for 1-10 users, 1K-100K notes
- ~100-1000 req/min throughput

**Future Scaling**:
- Multiple backend instances (load balancing)
- Distributed caching (Redis)
- PostgreSQL for high concurrency

## Security Architecture

### Threat Model

**Threats**:
- SQL injection
- XSS (Cross-Site Scripting)
- Path traversal
- DoS (Denial of Service)
- Malicious file paths

### Defense Layers

1. **Input Validation**:
   - Type checking (string, integer, boolean)
   - Length limits (titles, content)
   - Pattern matching (emails, paths)
   - Sanitization (SQL, HTML, paths)

2. **Rate Limiting**:
   - Per-client token buckets
   - Configurable limits
   - Retry-after headers

3. **Error Handling**:
   - Structured error codes
   - No sensitive info in errors
   - Logging of security events

4. **File Access**:
   - Path validation (no .., ~, /)
   - Sandboxed file operations
   - No arbitrary code execution

### Authentication & Authorization

**Current**: None (local-only application)

**Future** (for multi-user):
- JWT tokens
- Role-based access control (RBAC)
- Per-note permissions

## Extension Points

### Adding New API Methods

1. Define in `api-docs.lisp`:
```lisp
(defapi "custom.method"
  "Description"
  :parameters ((param1 type required "desc"))
  :returns (result "desc"))
```

2. Implement in appropriate API file:
```lisp
(defun handle-custom-method (params)
  ;; Implementation
  )
```

3. Register with JSON-RPC server

### Adding New Languages

1. Install tree-sitter parser (see TREE_SITTER.md)
2. Add to `*language-extensions*` mapping
3. Register with `register-language`

### Adding Custom Caches

1. Create cache instance:
```lisp
(defparameter *my-cache*
  (make-lru-cache :capacity 500))
```

2. Use in code:
```lisp
(cache-get *my-cache* key)
(cache-put *my-cache* key value)
```

### Adding Reload Hooks

```lisp
(hemis-v2.dev.hot-reload:add-reload-hook
  (lambda ()
    (format t "Code reloaded!~%")))
```

## Development Workflow

### Local Development

1. **Start backend**:
   ```bash
   make hot-reload  # With auto-reload
   # or
   make start-backend  # Normal mode
   ```

2. **Start frontend**:
   ```bash
   make dev-frontend
   ```

3. **Run checks**:
   ```bash
   make dev-watch  # Continuous
   # or
   make dev-all    # One-time
   ```

### Testing

```bash
make test           # All tests
make test-backend   # Backend only
make test-frontend  # Frontend only
make coverage       # With coverage
```

### Documentation

```bash
make docs  # Generate API docs
```

### Distribution

```bash
make app        # macOS .app bundle
make deb        # Debian package
make appimage   # Universal Linux
make dmg        # macOS installer
make dist       # All packages
```

## Future Enhancements

### Short Term

- WebSocket support for real-time updates
- Note templates
- Code snippets
- Import/export (JSON, Markdown)
- Dark/light themes

### Medium Term

- Multi-user support
- Git integration (commit notes)
- VSCode extension
- JetBrains plugin
- Vim/Emacs integration

### Long Term

- AI-powered note suggestions
- Semantic search with embeddings
- Call graph visualization
- Refactoring support
- Multi-repo support

## References

- [Tree-sitter](https://tree-sitter.github.io/tree-sitter/)
- [JSON-RPC 2.0](https://www.jsonrpc.org/specification)
- [Common Lisp](https://common-lisp.net/)
- [SBCL](http://www.sbcl.org/)
- [Hunchentoot](https://edicl.github.io/hunchentoot/)
- [SQLite](https://www.sqlite.org/)
- [Monaco Editor](https://microsoft.github.io/monaco-editor/)
