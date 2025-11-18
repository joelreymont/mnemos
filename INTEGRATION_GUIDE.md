# Hemis v2 - Full-Stack Integration Guide

## Overview

This guide explains how to run the complete Hemis v2 application with both the Common Lisp backend and React frontend connected via JSON-RPC over HTTP.

## Architecture

```
┌─────────────────┐         ┌──────────────────┐         ┌──────────────┐
│  React Frontend │ ◄─────► │ HTTP/JSON-RPC    │ ◄─────► │   SQLite     │
│  (TypeScript)   │  HTTP   │ (Hunchentoot)    │   SQL   │  Database    │
│  Port 3000      │         │ Port 7777        │         │  hemis.db    │
└─────────────────┘         └──────────────────┘         └──────────────┘
      Vite Dev                Common Lisp Backend
```

## Prerequisites

### Backend (Common Lisp)
- SBCL (Steel Bank Common Lisp)
- Quicklisp package manager
- Dependencies installed via Quicklisp:
  - cl-sqlite
  - jonathan (JSON)
  - hunchentoot (HTTP server)
  - local-time
  - alexandria
  - trivial-types
  - cl-ppcre
  - cl-who

### Frontend (React/TypeScript)
- Node.js 18+
- npm or yarn
- Dependencies listed in package.json

## Installation

### 1. Backend Setup

```bash
cd packages/backend-v2

# Install Quicklisp if not already installed
# Visit https://www.quicklisp.org/beta/ for instructions

# Load dependencies
sbcl
(ql:quickload :hemis-v2)
(quit)
```

### 2. Frontend Setup

```bash
cd packages/ui-v2
npm install
```

## Running the Application

### Method 1: Development Mode (Recommended)

**Terminal 1 - Backend Server:**
```bash
cd packages/backend-v2
./start-server.lisp

# Or with custom port and database:
HEMIS_PORT=8000 HEMIS_DB=/path/to/custom.db ./start-server.lisp
```

Expected output:
```
Loading Hemis v2...
Initializing database at hemis.db...
Starting HTTP server on port 7777...

Hemis v2 API Server
===================
Port: 7777
Database: hemis.db

Endpoints:
  POST /api       - JSON-RPC API
  GET  /health    - Health check

Server ready!

Press Ctrl+C to stop the server
```

**Terminal 2 - Frontend Dev Server:**
```bash
cd packages/ui-v2
npm run dev
```

Expected output:
```
  VITE v5.x.x  ready in xxx ms

  ➜  Local:   http://localhost:3000/
  ➜  Network: use --host to expose
  ➜  press h + enter to show help
```

**Access the application:**
Open http://localhost:3000 in your browser.

### Method 2: Production Build

**Backend:**
```bash
cd packages/backend-v2
./start-server.lisp
```

**Frontend:**
```bash
cd packages/ui-v2
npm run build
npm run preview
```

## Configuration

### Backend Configuration

Environment variables:
- `HEMIS_PORT` - HTTP server port (default: 7777)
- `HEMIS_DB` - SQLite database path (default: hemis.db)

### Frontend Configuration

Edit `packages/ui-v2/vite.config.ts`:

```typescript
export default defineConfig({
  server: {
    port: 3000,
    proxy: {
      '/api': {
        target: 'http://localhost:7777',  // Backend URL
        changeOrigin: true,
      },
    },
  },
})
```

## API Endpoints

The backend exposes the following JSON-RPC methods:

### Notes API
- `notes.create` - Create a new note
- `notes.get` - Get note by ID
- `notes.update` - Update note
- `notes.delete` - Delete note
- `notes.list` - List notes with filters
- `notes.backlinks` - Get backlinks to a note

### AST API
- `ast.parse` - Parse file and return AST
- `ast.nodeInfo` - Get AST node at position

### Tags API
- `tags.create` - Create hierarchical tag
- `tags.tree` - Get tag tree
- `tags.notes` - Get notes with tag

### Search API
- `search.notes` - Full-text search
- `search.suggestions` - Autocomplete suggestions

### Example Request

```bash
curl -X POST http://localhost:7777/api \
  -H "Content-Type: application/json" \
  -d '{
    "jsonrpc": "2.0",
    "method": "notes.create",
    "params": {
      "title": "Example Note",
      "content": "This is a test note with [[Link]id://123]",
      "file_path": "/src/example.js"
    },
    "id": 1
  }'
```

### Example Response

```json
{
  "jsonrpc": "2.0",
  "id": 1,
  "result": {
    "success": true,
    "note": {
      "id": 1,
      "title": "Example Note",
      "content": "This is a test note with [[Link]id://123]",
      "file_path": "/src/example.js",
      "created_at": "2025-11-18T12:00:00Z",
      "updated_at": "2025-11-18T12:00:00Z"
    }
  }
}
```

## Testing the Connection

### 1. Health Check

```bash
curl http://localhost:7777/health
```

Expected response:
```json
{"status":"ok","timestamp":3912345678}
```

### 2. Create a Test Note

From the frontend:
1. Click "New Note" button
2. Fill in title and content
3. Click Save
4. Check the backend terminal for the request log

From the backend REPL:
```lisp
(hemis-v2.notes:create-note
  :title "Test from REPL"
  :content "Testing the backend directly")
```

### 3. Verify Database

```bash
cd packages/backend-v2
sqlite3 hemis.db

sqlite> .tables
notes  note_links  tags  note_tags  notes_fts

sqlite> SELECT * FROM notes;
```

## Troubleshooting

### Backend Issues

**Error: "sbcl: command not found"**
- Install SBCL: `sudo apt install sbcl` (Linux) or `brew install sbcl` (Mac)

**Error: "Quicklisp not found"**
- Install Quicklisp: https://www.quicklisp.org/beta/

**Error: "Component 'hemis-v2' not found"**
- Make sure you're in the `packages/backend-v2` directory
- Add the directory to ASDF: `(push #P"/path/to/backend-v2/" asdf:*central-registry*)`

**Error: "Address already in use"**
- Port 7777 is occupied
- Use a different port: `HEMIS_PORT=8000 ./start-server.lisp`

### Frontend Issues

**Error: "Failed to fetch"**
- Backend server not running
- Wrong port in vite.config.ts
- Check CORS headers

**Error: "JSON-RPC error"**
- Check browser console for error details
- Verify request format matches API spec
- Check backend terminal for error logs

### CORS Issues

If you see CORS errors in the browser console:
1. Verify backend CORS headers are set (they should be by default)
2. Check that the proxy in vite.config.ts is correct
3. Try clearing browser cache

## Development Workflow

### 1. Adding a New API Method

**Backend (Common Lisp):**
```lisp
;; In src/api/notes-api.lisp
(defun notes-custom-method (params)
  (let ((note-id (gethash "id" params)))
    (list :success t :result "Custom result")))

;; In src/api/server.lisp
(defun handle-rpc-request (method params)
  (cond
    ;; ... existing methods
    ((string= method "notes.customMethod") (notes-custom-method params))
    ;; ...
  ))
```

**Frontend (TypeScript):**
```typescript
// In src/services/notes-api.ts
export const notesApi = {
  // ... existing methods
  async customMethod(id: number): Promise<string> {
    const result = await rpcCall<{ success: boolean; result: string }>(
      'notes.customMethod',
      { id }
    )
    if (!result.success) throw new Error('Failed')
    return result.result
  },
}
```

### 2. Testing Changes

**Backend:**
```bash
# Reload the system
sbcl
(ql:quickload :hemis-v2 :force t)

# Or restart the server
# Ctrl+C to stop, then ./start-server.lisp
```

**Frontend:**
```bash
# Hot reload is automatic with Vite
# Just save the file and refresh browser if needed
```

### 3. Running Tests

**Backend:**
```bash
cd packages/backend-v2
sbcl
(ql:quickload :hemis-v2/tests)
(hemis-v2/tests:run-all-tests)
```

**Frontend:**
```bash
cd packages/ui-v2
npm test
```

## Project Structure

```
hemis/
├── packages/
│   ├── backend-v2/
│   │   ├── src/
│   │   │   ├── notes/          # Note storage & linking
│   │   │   ├── ast/            # AST parsing & tracking
│   │   │   ├── tags/           # Hierarchical tags
│   │   │   └── api/            # JSON-RPC handlers
│   │   ├── tests/              # Backend tests
│   │   ├── hemis-v2.asd        # ASDF system definition
│   │   └── start-server.lisp   # Server startup script
│   └── ui-v2/
│       ├── src/
│       │   ├── components/     # React components
│       │   ├── hooks/          # React hooks
│       │   ├── services/       # API client
│       │   ├── types/          # TypeScript types
│       │   ├── IntegratedApp.tsx  # Main app
│       │   └── main.tsx        # Entry point
│       ├── package.json
│       └── vite.config.ts      # Vite configuration
└── INTEGRATION_GUIDE.md        # This file
```

## Performance Considerations

### Backend
- SQLite is fast for read operations
- FTS5 provides efficient full-text search
- Hunchentoot handles concurrent requests well
- Consider connection pooling for production

### Frontend
- Vite provides fast hot module replacement
- Monaco Editor is lazy-loaded
- Implement virtual scrolling for large note lists
- Cache API responses where appropriate

## Security Notes

### Development Mode
- CORS is wide open (`Access-Control-Allow-Origin: *`)
- No authentication required
- Database is local file

### Production Considerations
- Restrict CORS to specific origins
- Add authentication/authorization
- Use HTTPS for API communication
- Validate all user inputs
- Implement rate limiting
- Secure database file permissions

## Next Steps

1. Add user authentication
2. Implement WebSocket for real-time updates
3. Add file system integration
4. Replace regex parser with tree-sitter
5. Add collaborative editing
6. Implement note versioning
7. Add backup/restore functionality
8. Create browser extension

## Support

For issues, questions, or contributions:
- GitHub Issues: https://github.com/joelreymont/hemis/issues
- Documentation: See README.md files in each package

## License

TBD
