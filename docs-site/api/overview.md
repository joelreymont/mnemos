# API Overview

Hemis provides a comprehensive JSON-RPC 2.0 API for all operations.

## Protocol

Hemis uses **JSON-RPC 2.0** over HTTP for all API communication.

### Endpoint

```
POST http://localhost:7777/api/v1
```

### Request Format

```json
{
  "jsonrpc": "2.0",
  "method": "notes.create",
  "params": {
    "title": "My Note",
    "content": "Note content",
    "tags": ["tag1", "tag2"]
  },
  "id": 1
}
```

### Response Format

**Success:**
```json
{
  "jsonrpc": "2.0",
  "result": {
    "id": 123,
    "title": "My Note",
    "content": "Note content",
    "tags": ["tag1", "tag2"],
    "created_at": 1704067200,
    "updated_at": 1704067200
  },
  "id": 1
}
```

**Error:**
```json
{
  "jsonrpc": "2.0",
  "error": {
    "code": -32602,
    "message": "Invalid params",
    "data": {
      "field": "title",
      "reason": "Title is required"
    }
  },
  "id": 1
}
```

## Available Methods

### Notes API

- `notes.create` - Create a new note
- `notes.get` - Get note by ID
- `notes.update` - Update existing note
- `notes.delete` - Delete note
- `notes.list` - List all notes

[Full Notes API Reference →](/api/notes)

### Search API

- `search.notes` - Search notes with query
- `search.fuzzy` - Fuzzy search with typo tolerance
- `search.saved` - Get saved searches
- `search.save` - Save a search query

[Full Search API Reference →](/api/search)

### Tags API

- `tags.list` - List all tags
- `tags.notes` - Get notes by tag
- `tags.rename` - Rename a tag
- `tags.delete` - Delete a tag

[Full Tags API Reference →](/api/tags)

### Plugins API

- `plugins.list` - List installed plugins
- `plugins.enable` - Enable a plugin
- `plugins.disable` - Disable a plugin
- `plugins.info` - Get plugin information

[Full Plugins API Reference →](/api/plugins)

## Authentication

Currently, Hemis does not require authentication as it's designed for local use. For production deployments with authentication:

```javascript
// Future: Bearer token authentication
fetch('http://localhost:7777/api/v1', {
  method: 'POST',
  headers: {
    'Content-Type': 'application/json',
    'Authorization': 'Bearer YOUR_TOKEN_HERE'
  },
  body: JSON.stringify({
    jsonrpc: '2.0',
    method: 'notes.list',
    params: {},
    id: 1
  })
})
```

## Rate Limiting

Default rate limits:
- **100 requests per minute** per IP
- **1000 requests per hour** per IP

Headers:
```http
X-RateLimit-Limit: 100
X-RateLimit-Remaining: 95
X-RateLimit-Reset: 1704067200
```

When rate limited:
```json
{
  "jsonrpc": "2.0",
  "error": {
    "code": -32000,
    "message": "Rate limit exceeded",
    "data": {
      "retry_after": 60
    }
  },
  "id": 1
}
```

## Error Codes

Hemis uses standard JSON-RPC 2.0 error codes plus custom codes:

### Standard Codes

| Code | Message | Description |
|------|---------|-------------|
| -32700 | Parse error | Invalid JSON |
| -32600 | Invalid request | Invalid JSON-RPC |
| -32601 | Method not found | Method doesn't exist |
| -32602 | Invalid params | Invalid parameters |
| -32603 | Internal error | Server error |

### Custom Codes

| Code | Message | Description |
|------|---------|-------------|
| -32000 | Rate limit exceeded | Too many requests |
| -32001 | Note not found | Note doesn't exist |
| -32002 | Tag not found | Tag doesn't exist |
| -32003 | Plugin error | Plugin execution failed |
| -32004 | Database error | Database operation failed |

## Batching

JSON-RPC 2.0 supports batch requests:

```json
[
  {
    "jsonrpc": "2.0",
    "method": "notes.create",
    "params": {"title": "Note 1", "content": "Content 1"},
    "id": 1
  },
  {
    "jsonrpc": "2.0",
    "method": "notes.create",
    "params": {"title": "Note 2", "content": "Content 2"},
    "id": 2
  }
]
```

Response:
```json
[
  {
    "jsonrpc": "2.0",
    "result": {"id": 123, ...},
    "id": 1
  },
  {
    "jsonrpc": "2.0",
    "result": {"id": 124, ...},
    "id": 2
  }
]
```

## Versioning

API version is specified in the URL path:

- `/api/v1` - Current stable version
- `/api/v2` - Future version (when available)

Version negotiation via header (future):
```http
X-API-Version: 1
```

## Client Libraries

### TypeScript/JavaScript

```typescript
import { HemisAPIClient } from '@hemis/client'

const client = new HemisAPIClient('http://localhost:7777')

// Create note
const note = await client.createNote({
  title: 'My Note',
  content: 'Content',
  tags: ['tag1']
})

// Search
const results = await client.searchNotes({
  query: 'search term',
  limit: 10
})
```

[TypeScript Client Reference →](/api/typescript-client)

### Common Lisp

```lisp
(ql:quickload :hemis-client)

(defparameter *client*
  (hemis-client:make-client "http://localhost:7777"))

;; Create note
(hemis-client:create-note *client*
  :title "My Note"
  :content "Content"
  :tags '("tag1"))

;; Search
(hemis-client:search-notes *client*
  :query "search term"
  :limit 10)
```

[Common Lisp Client Reference →](/api/lisp-client)

### Mobile (React Native)

```typescript
import { HemisAPIClient } from '../api/client'

const api = new HemisAPIClient('http://localhost:7777')

// Works offline with AsyncStorage cache
const note = await api.createNote({
  title: 'My Note',
  content: 'Content'
})
```

[Mobile Client Reference →](/api/mobile-client)

## WebSocket API

For real-time updates:

```javascript
const ws = new WebSocket('ws://localhost:7778')

ws.onmessage = (event) => {
  const data = JSON.parse(event.data)

  if (data.type === 'note-updated') {
    console.log('Note updated:', data.data)
  }
}

// Subscribe to events
ws.send(JSON.stringify({
  type: 'subscribe',
  topic: 'notes'
}))
```

[WebSocket API Reference →](/api/websocket)

## OpenAPI Specification

Download the OpenAPI spec:

```bash
curl http://localhost:7777/api/openapi.json
```

Use with tools like Swagger UI, Postman, or Insomnia.

## Next Steps

- [Notes API →](/api/notes)
- [Search API →](/api/search)
- [TypeScript Client →](/api/typescript-client)
- [Plugin Development →](/plugins/overview)
