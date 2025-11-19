# Notes API

Complete reference for the Notes API.

## Data Types

### Note Object

```typescript
interface Note {
  id: number              // Unique identifier
  title: string           // Note title
  content: string         // Note content (markdown)
  tags: string[]          // Associated tags
  created_at: number      // Unix timestamp (seconds)
  updated_at: number      // Unix timestamp (seconds)
  ast_node?: ASTNode      // Optional AST attachment
}
```

### ASTNode Object

```typescript
interface ASTNode {
  file: string            // File path
  start_line: number      // Starting line number
  end_line: number        // Ending line number
  node_type: string       // AST node type (e.g., "function", "class")
  identifier?: string     // Node identifier (function/class name)
}
```

## Methods

### notes.create

Create a new note.

**Parameters:**

```typescript
interface CreateNoteParams {
  title: string           // Required
  content: string         // Required
  tags?: string[]         // Optional, default: []
  ast_node?: ASTNode      // Optional
}
```

**Example Request:**

```json
{
  "jsonrpc": "2.0",
  "method": "notes.create",
  "params": {
    "title": "Authentication Implementation",
    "content": "# Auth Flow\n\nUses JWT tokens with 24h expiry...",
    "tags": ["auth", "security"],
    "ast_node": {
      "file": "src/auth.ts",
      "start_line": 42,
      "end_line": 78,
      "node_type": "function",
      "identifier": "authenticate"
    }
  },
  "id": 1
}
```

**Example Response:**

```json
{
  "jsonrpc": "2.0",
  "result": {
    "id": 123,
    "title": "Authentication Implementation",
    "content": "# Auth Flow\n\nUses JWT tokens with 24h expiry...",
    "tags": ["auth", "security"],
    "created_at": 1704067200,
    "updated_at": 1704067200,
    "ast_node": {
      "file": "src/auth.ts",
      "start_line": 42,
      "end_line": 78,
      "node_type": "function",
      "identifier": "authenticate"
    }
  },
  "id": 1
}
```

**Errors:**

- `-32602` - Title or content missing
- `-32603` - Database error

---

### notes.get

Get a note by ID.

**Parameters:**

```typescript
interface GetNoteParams {
  id: number              // Required
}
```

**Example Request:**

```json
{
  "jsonrpc": "2.0",
  "method": "notes.get",
  "params": {
    "id": 123
  },
  "id": 2
}
```

**Example Response:**

```json
{
  "jsonrpc": "2.0",
  "result": {
    "id": 123,
    "title": "Authentication Implementation",
    "content": "# Auth Flow\n\nUses JWT tokens...",
    "tags": ["auth", "security"],
    "created_at": 1704067200,
    "updated_at": 1704067200
  },
  "id": 2
}
```

**Errors:**

- `-32001` - Note not found
- `-32602` - Invalid ID parameter

---

### notes.update

Update an existing note.

**Parameters:**

```typescript
interface UpdateNoteParams {
  id: number              // Required
  title?: string          // Optional
  content?: string        // Optional
  tags?: string[]         // Optional
  ast_node?: ASTNode      // Optional
}
```

**Example Request:**

```json
{
  "jsonrpc": "2.0",
  "method": "notes.update",
  "params": {
    "id": 123,
    "content": "# Auth Flow (Updated)\n\nNow uses refresh tokens...",
    "tags": ["auth", "security", "jwt"]
  },
  "id": 3
}
```

**Example Response:**

```json
{
  "jsonrpc": "2.0",
  "result": {
    "id": 123,
    "title": "Authentication Implementation",
    "content": "# Auth Flow (Updated)\n\nNow uses refresh tokens...",
    "tags": ["auth", "security", "jwt"],
    "created_at": 1704067200,
    "updated_at": 1704070800
  },
  "id": 3
}
```

**Errors:**

- `-32001` - Note not found
- `-32602` - Invalid parameters
- `-32603` - Database error

---

### notes.delete

Delete a note.

**Parameters:**

```typescript
interface DeleteNoteParams {
  id: number              // Required
}
```

**Example Request:**

```json
{
  "jsonrpc": "2.0",
  "method": "notes.delete",
  "params": {
    "id": 123
  },
  "id": 4
}
```

**Example Response:**

```json
{
  "jsonrpc": "2.0",
  "result": {
    "success": true
  },
  "id": 4
}
```

**Errors:**

- `-32001` - Note not found
- `-32603` - Database error

---

### notes.list

List notes with pagination and filtering.

**Parameters:**

```typescript
interface ListNotesParams {
  limit?: number          // Optional, default: 50, max: 1000
  offset?: number         // Optional, default: 0
  tags?: string[]         // Optional, filter by tags
  sort?: 'created' | 'updated' | 'title'  // Optional, default: 'updated'
  order?: 'asc' | 'desc'  // Optional, default: 'desc'
}
```

**Example Request:**

```json
{
  "jsonrpc": "2.0",
  "method": "notes.list",
  "params": {
    "limit": 20,
    "offset": 0,
    "tags": ["security"],
    "sort": "updated",
    "order": "desc"
  },
  "id": 5
}
```

**Example Response:**

```json
{
  "jsonrpc": "2.0",
  "result": {
    "notes": [
      {
        "id": 123,
        "title": "Authentication Implementation",
        "content": "# Auth Flow...",
        "tags": ["auth", "security"],
        "created_at": 1704067200,
        "updated_at": 1704070800
      },
      {
        "id": 124,
        "title": "XSS Prevention",
        "content": "# Security Measures...",
        "tags": ["security", "frontend"],
        "created_at": 1704060000,
        "updated_at": 1704067200
      }
    ],
    "total": 42,
    "limit": 20,
    "offset": 0
  },
  "id": 5
}
```

**Errors:**

- `-32602` - Invalid parameters
- `-32603` - Database error

## Code Examples

### TypeScript Client

```typescript
import { HemisAPIClient } from '@hemis/client'

const client = new HemisAPIClient('http://localhost:7777')

// Create note
const note = await client.createNote({
  title: 'My Note',
  content: 'Content here...',
  tags: ['important']
})

// Update note
await client.updateNote(note.id, {
  content: 'Updated content...'
})

// Get note
const retrieved = await client.getNote(note.id)

// List notes
const { notes, total } = await client.listNotes({
  limit: 10,
  tags: ['important']
})

// Delete note
await client.deleteNote(note.id)
```

### cURL Examples

```bash
# Create note
curl -X POST http://localhost:7777/api/v1 \
  -H "Content-Type: application/json" \
  -d '{
    "jsonrpc": "2.0",
    "method": "notes.create",
    "params": {
      "title": "Test Note",
      "content": "Hello World",
      "tags": ["test"]
    },
    "id": 1
  }'

# Get note
curl -X POST http://localhost:7777/api/v1 \
  -H "Content-Type: application/json" \
  -d '{
    "jsonrpc": "2.0",
    "method": "notes.get",
    "params": {"id": 123},
    "id": 2
  }'

# List notes
curl -X POST http://localhost:7777/api/v1 \
  -H "Content-Type: application/json" \
  -d '{
    "jsonrpc": "2.0",
    "method": "notes.list",
    "params": {"limit": 10},
    "id": 3
  }'
```

### Common Lisp Client

```lisp
(ql:quickload :hemis-client)

(defparameter *client*
  (hemis-client:make-client "http://localhost:7777"))

;; Create note
(defparameter *note*
  (hemis-client:create-note *client*
    :title "My Note"
    :content "Content here..."
    :tags '("important")))

;; Update note
(hemis-client:update-note *client*
  :id (gethash "id" *note*)
  :content "Updated content...")

;; List notes
(defparameter *notes*
  (hemis-client:list-notes *client*
    :limit 10
    :tags '("important")))

;; Delete note
(hemis-client:delete-note *client*
  :id (gethash "id" *note*))
```

## Best Practices

### 1. Use Tags Wisely

```typescript
// Good: Specific, searchable tags
await client.createNote({
  title: 'Auth Flow',
  tags: ['auth', 'jwt', 'security']
})

// Avoid: Generic or redundant tags
await client.createNote({
  title: 'Auth Flow',
  tags: ['code', 'stuff', 'todo']  // Too generic
})
```

### 2. Structure Content with Markdown

```typescript
await client.createNote({
  title: 'API Design',
  content: `
# Overview
Brief description...

## Implementation
\`\`\`typescript
code example
\`\`\`

## Gotchas
- Point 1
- Point 2
  `
})
```

### 3. Use AST Nodes for Code References

```typescript
await client.createNote({
  title: 'Complex Algorithm',
  content: 'Explanation of the algorithm...',
  ast_node: {
    file: 'src/algorithm.ts',
    start_line: 100,
    end_line: 150,
    node_type: 'function',
    identifier: 'complexSort'
  }
})
```

### 4. Pagination for Large Lists

```typescript
// Fetch all notes in batches
async function* getAllNotes() {
  let offset = 0
  const limit = 100

  while (true) {
    const { notes, total } = await client.listNotes({ limit, offset })

    for (const note of notes) {
      yield note
    }

    offset += limit
    if (offset >= total) break
  }
}

for await (const note of getAllNotes()) {
  console.log(note.title)
}
```

## Next Steps

- [Search API →](/api/search)
- [Tags API →](/api/tags)
- [TypeScript Client →](/api/typescript-client)
