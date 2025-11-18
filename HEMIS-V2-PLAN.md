# Hemis v2: Second Brain Implementation Plan

**Last Updated:** 2025-11-18
**Branch:** claude/hemis-second-brain-015pCzukLuhho1hpijeKLQpC
**Status:** Planning Complete, Ready for Implementation

## Overview

Hemis v2 is a second brain for code that allows developers to attach markdown notes to code AST elements with two-way linking, hierarchical tags, and visual note representations.

## Core Features

### 1. Note System
- Markdown notes stored in SQLite database
- Two-way linking between notes using `[[Note Title]]` syntax
- Automatic backlink tracking
- Notes have unique IDs and can be referenced as `[[Note Title]id://12345]`
- Fast search across all notes

### 2. AST Integration
- Notes linked to tree-sitter AST elements
- When AST element is deleted, note is re-attached to file as a whole
- Notes track both file path and AST node information

### 3. Visual Representation
- **Collapsed State**: Tiny colored rectangles above AST elements
- **Expanded State**: Stacked PostIt-style notes with offset positioning
- Smooth transitions between states

### 4. Hierarchical Tags
- Tag syntax: `#tag` for top-level, `#tag/sub-tag` for hierarchy
- Support arbitrary nesting depth
- Tag-based filtering and search

### 5. Note Linking
- `[[` triggers autocomplete for note lookup
- Shows matching notes as you type
- Inserts note title and ID reference
- Title changes propagate to all references

## Technical Architecture

### Frontend (React + TypeScript)
```
packages/ui-v2/
├── src/
│   ├── components/
│   │   ├── CodeViewer/          # Integrated code viewer
│   │   ├── NoteSystem/
│   │   │   ├── NoteEditor.tsx   # Markdown editor with [[ autocomplete
│   │   │   ├── NoteCard.tsx     # Single note display
│   │   │   ├── NoteStack.tsx    # Expanded PostIt stack
│   │   │   ├── NoteIndicator.tsx # Collapsed colored rectangles
│   │   │   └── NoteLinking.tsx  # Autocomplete and linking logic
│   │   ├── TagSystem/
│   │   │   ├── TagInput.tsx     # Tag editor with hierarchy
│   │   │   └── TagTree.tsx      # Hierarchical tag view
│   │   └── Search/
│   │       └── NoteSearch.tsx   # Fast note search
│   ├── hooks/
│   │   ├── useNotes.ts          # Note CRUD operations
│   │   ├── useBacklinks.ts      # Backlink tracking
│   │   ├── useTags.ts           # Tag management
│   │   └── useAST.ts            # AST node tracking
│   ├── services/
│   │   ├── notes-api.ts         # Note API client
│   │   ├── ast-parser.ts        # Tree-sitter wrapper
│   │   └── search.ts            # Search implementation
│   └── types/
│       ├── note.ts              # Note type definitions
│       ├── ast.ts               # AST type definitions
│       └── tag.ts               # Tag type definitions
```

### Backend (Common Lisp)
```
packages/backend-v2/src/
├── notes/
│   ├── database.lisp            # SQLite schema and operations
│   ├── storage.lisp             # Note CRUD operations
│   ├── linking.lisp             # Note linking and backlinks
│   └── search.lisp              # Full-text search
├── ast/
│   ├── parser.lisp              # Tree-sitter integration
│   ├── tracking.lisp            # AST node change detection
│   └── attachment.lisp          # Note-to-AST mapping
├── tags/
│   ├── hierarchy.lisp           # Hierarchical tag storage
│   └── queries.lisp             # Tag-based queries
└── api/
    └── notes-api.lisp           # JSON-RPC endpoints
```

### Database Schema (SQLite)
```sql
CREATE TABLE notes (
  id INTEGER PRIMARY KEY AUTOINCREMENT,
  title TEXT NOT NULL,
  content TEXT NOT NULL,  -- Markdown
  created_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP,
  updated_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP,
  file_path TEXT,         -- Optional: which file
  ast_node_id TEXT,       -- Optional: AST element reference
  ast_node_type TEXT,     -- e.g., "function", "class"
  ast_node_range TEXT,    -- JSON: {start: {line, col}, end: {line, col}}
  color TEXT              -- Hex color for visual indicator
);

CREATE TABLE note_links (
  id INTEGER PRIMARY KEY AUTOINCREMENT,
  source_note_id INTEGER NOT NULL,
  target_note_id INTEGER NOT NULL,
  created_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP,
  FOREIGN KEY (source_note_id) REFERENCES notes(id) ON DELETE CASCADE,
  FOREIGN KEY (target_note_id) REFERENCES notes(id) ON DELETE CASCADE,
  UNIQUE(source_note_id, target_note_id)
);

CREATE TABLE tags (
  id INTEGER PRIMARY KEY AUTOINCREMENT,
  path TEXT NOT NULL UNIQUE,  -- e.g., "architecture/frontend/components"
  level INTEGER NOT NULL,      -- 0 = root, 1 = sub-tag, etc.
  parent_id INTEGER,
  FOREIGN KEY (parent_id) REFERENCES tags(id) ON DELETE CASCADE
);

CREATE TABLE note_tags (
  note_id INTEGER NOT NULL,
  tag_id INTEGER NOT NULL,
  FOREIGN KEY (note_id) REFERENCES notes(id) ON DELETE CASCADE,
  FOREIGN KEY (tag_id) REFERENCES tags(id) ON DELETE CASCADE,
  PRIMARY KEY (note_id, tag_id)
);

CREATE INDEX idx_notes_file ON notes(file_path);
CREATE INDEX idx_notes_ast ON notes(ast_node_id);
CREATE INDEX idx_note_links_source ON note_links(source_note_id);
CREATE INDEX idx_note_links_target ON note_links(target_note_id);
CREATE INDEX idx_tags_path ON tags(path);
CREATE INDEX idx_tags_parent ON tags(parent_id);
CREATE VIRTUAL TABLE notes_fts USING fts5(title, content, content=notes);
```

## Implementation Phases

### Phase 1: Foundation (Database & API)
**Goal:** Set up SQLite database and basic CRUD operations

**Tasks:**
1. Create SQLite database schema
2. Implement note CRUD operations in Lisp
3. Create JSON-RPC endpoints for notes
4. Write tests for database operations
5. Set up note search with FTS5

**Deliverables:**
- Working SQLite database
- Basic note API
- Tests passing

### Phase 2: AST Integration
**Goal:** Parse code and track AST elements

**Tasks:**
1. Integrate tree-sitter into Lisp backend
2. Implement AST parsing for target languages (start with JavaScript/TypeScript)
3. Create AST node tracking system
4. Implement note-to-AST attachment logic
5. Handle AST element deletion (re-attachment to file)
6. Write tests for AST operations

**Deliverables:**
- Tree-sitter integration
- AST node tracking
- Note attachment system

### Phase 3: Note Linking
**Goal:** Implement two-way note linking

**Tasks:**
1. Implement note link parsing from markdown
2. Create note_links table operations
3. Build backlink tracking
4. Implement link update when title changes
5. Create API endpoints for links and backlinks
6. Write tests for linking system

**Deliverables:**
- Working note linking
- Automatic backlinks
- Title change propagation

### Phase 4: Tag System
**Goal:** Implement hierarchical tags

**Tasks:**
1. Create tag parsing for `#tag/sub-tag` syntax
2. Implement tag hierarchy storage
3. Build tag CRUD operations
4. Create tag-based search and filtering
5. Write tests for tag system

**Deliverables:**
- Hierarchical tag system
- Tag-based queries

### Phase 5: Code Viewer Component
**Goal:** Select and integrate code viewing component

**Tasks:**
1. Evaluate code viewer libraries (Monaco Editor, CodeMirror 6, Prism)
2. Integrate selected viewer into React app
3. Implement syntax highlighting
4. Add AST element selection capability
5. Create overlay system for notes

**Deliverables:**
- Working code viewer
- AST element selection
- Note overlay system

### Phase 6: Note UI Components
**Goal:** Build visual note components

**Tasks:**
1. Set up Shadcn UI components
2. Create NoteEditor with markdown support
3. Implement NoteIndicator (collapsed state - colored rectangles)
4. Implement NoteStack (expanded state - PostIt style)
5. Add smooth transitions between states
6. Implement color picker for notes
7. Write tests for components

**Deliverables:**
- Visual note components
- Collapsed/expanded states
- Smooth transitions

### Phase 7: Note Autocomplete
**Goal:** Implement [[ autocomplete for note linking

**Tasks:**
1. Create autocomplete trigger on `[[`
2. Implement fuzzy search for note titles
3. Build autocomplete UI component
4. Handle note selection and insertion
5. Format as `[[Note Title]id://12345]`
6. Write tests for autocomplete

**Deliverables:**
- Working autocomplete
- Proper link formatting

### Phase 8: Search & Polish
**Goal:** Fast search and UI refinement

**Tasks:**
1. Implement full-text search UI
2. Add tag filtering
3. Create note browser view
4. Optimize search performance
5. Polish UI/UX
6. Write comprehensive tests

**Deliverables:**
- Fast note search
- Polished UI
- Complete test coverage

### Phase 9: Demo & Documentation
**Goal:** Create demo and documentation

**Tasks:**
1. Build demo showcasing all features
2. Create sample project with notes
3. Write user documentation
4. Record demo video
5. Write developer documentation

**Deliverables:**
- Working demo
- Complete documentation

## Technology Decisions

### Code Viewer
Options evaluated:
1. **Monaco Editor** - Full-featured, VSCode-based, excellent TypeScript support
2. **CodeMirror 6** - Lightweight, extensible, good performance
3. **Prism** - Lightweight, syntax highlighting only

**Decision:** Use **Monaco Editor** for full IDE-like experience with excellent AST selection capabilities.

### UI Framework
- **Shadcn UI** - Modern, accessible components
- **Tailwind CSS** - Utility-first styling
- **Radix UI** - Headless components

### Tree-sitter Integration
- Use existing tree-sitter stub from backend
- Extend with note attachment logic
- Support multiple languages (start with JS/TS)

### Note Storage
- **SQLite** with FTS5 for full-text search
- Simple, portable, fast
- No external dependencies

## API Endpoints

### Note Operations
```typescript
// Create note
POST /api/notes/create
Request: { title: string, content: string, file_path?: string, ast_node?: ASTNode, color?: string }
Response: { id: number, note: Note }

// Get note
GET /api/notes/:id
Response: { note: Note }

// Update note
PUT /api/notes/:id
Request: { title?: string, content?: string, color?: string }
Response: { note: Note }

// Delete note
DELETE /api/notes/:id
Response: { success: boolean }

// List notes
GET /api/notes
Query: { file_path?: string, tag?: string, search?: string }
Response: { notes: Note[] }

// Get backlinks
GET /api/notes/:id/backlinks
Response: { backlinks: Note[] }
```

### AST Operations
```typescript
// Parse file
POST /api/ast/parse
Request: { file_path: string, language: string }
Response: { ast: ASTNode }

// Get AST node info
POST /api/ast/node-info
Request: { file_path: string, position: { line: number, column: number } }
Response: { node: ASTNode }
```

### Tag Operations
```typescript
// Create tag
POST /api/tags/create
Request: { path: string }
Response: { tag: Tag }

// Get tag tree
GET /api/tags/tree
Response: { tags: TagTree }

// Get notes by tag
GET /api/tags/:id/notes
Response: { notes: Note[] }
```

### Search Operations
```typescript
// Search notes
GET /api/search
Query: { q: string, tags?: string[], file_path?: string }
Response: { results: Note[] }
```

## Visual Design

### Collapsed Note Indicator
```
┌─────────────────────────────────┐
│ function calculateTotal(items) { │
│ █ █ █                            │  ← Colored rectangles (notes)
│   return items.reduce(...);      │
│ }                                │
└─────────────────────────────────┘
```

### Expanded Note Stack
```
┌─────────────────────────────────────┐
│ function calculateTotal(items) {    │
│   ╔══════════════════════════════╗  │
│   ║ Note 1: Algorithm complexity ║  │
│   ║ This uses O(n) time...      ║  │
│   ╚══════════════════════════════╝  │
│  ╔══════════════════════════════╗   │
│  ║ Note 2: Edge cases          ║   │
│  ║ Handle empty arrays...      ║   │
│  ╚══════════════════════════════╝   │
│ ╔══════════════════════════════╗    │
│ ║ Note 3: Performance         ║    │
│ ║ Benchmark: 0.5ms per 1k...  ║    │
│ ╚══════════════════════════════╝    │
│   return items.reduce(...);         │
│ }                                   │
└─────────────────────────────────────┘
```

## Success Criteria

1. Notes can be created and attached to AST elements
2. `[[` triggers autocomplete showing matching notes
3. Selecting a note inserts `[[Title]id://123]` format
4. Changing note title updates all references
5. Notes display as colored rectangles when collapsed
6. Clicking expands to PostIt-style stacked view
7. Deleting AST element re-attaches notes to file
8. Tags support `#tag/sub-tag` hierarchy
9. Search is fast (<100ms for 1000+ notes)
10. All features have comprehensive test coverage

## Testing Strategy

### Unit Tests
- Note CRUD operations
- Link parsing and creation
- Tag parsing and hierarchy
- AST node tracking
- Search functionality

### Integration Tests
- Full note lifecycle (create, link, update, delete)
- AST attachment and re-attachment
- Link propagation on title change
- Tag filtering across notes

### UI Tests
- Note creation flow
- Autocomplete interaction
- Collapsed/expanded state transitions
- Code viewer integration
- Search interface

### Performance Tests
- Search with 10,000+ notes
- Link resolution performance
- AST parsing large files
- UI rendering with many notes

## Development Guidelines

1. No emojis in code, commits, or documentation
2. One commit per logical feature
3. Short, succinct commit messages
4. Follow existing test patterns
5. Tests should be minimal and focused
6. Comment only when necessary for understanding
7. Use technical language, avoid marketing speak

## Next Steps

1. Set up SESSION_CONTEXT.md for v2
2. Install Shadcn UI and dependencies
3. Create SQLite database schema
4. Implement basic note CRUD
5. Start Phase 1 implementation
