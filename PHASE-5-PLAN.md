# Phase 5: UI Development - Execution Plan

**Created:** 2025-11-18
**Status:** In Progress
**Goal:** Create React frontend for Hemis with real-time code exploration

---

## Overview

Phase 5 builds the user interface for Hemis using React, TypeScript, and Vite. The UI connects to the backend via JSON-RPC (WebSocket) and provides real-time code exploration, search, and AI-powered conversations.

---

## Architecture

```
UI (React + TypeScript)
     ↓
WebSocket JSON-RPC Client
     ↓
Backend JSON-RPC Server (hemis.server)
     ↓
Router (hemis.router)
     ↓
Tools/LLM
```

---

## Tasks

### 1. Project Setup
- [x] Initialize Vite + React + TypeScript project
- [x] Configure Tailwind CSS
- [x] Setup project structure:
  - `src/components/` - React components
  - `src/services/` - JSON-RPC client, API calls
  - `src/hooks/` - Custom React hooks
  - `src/types/` - TypeScript types
  - `src/utils/` - Utilities
- [x] Configure build and dev server

### 2. JSON-RPC Client Implementation
- [x] WebSocket connection manager
- [x] Request/response handling
- [x] Streaming response support
- [x] Reconnection logic
- [x] Error handling
- [x] Type-safe method calls

### 3. Core Components
- [x] Layout component (sidebar + main area)
- [x] File tree component
- [x] Code viewer component (Monaco or CodeMirror)
- [x] Search panel component
- [x] Conversation panel (chat interface)
- [x] Status bar component

### 4. State Management
- [x] Project state (current project, files)
- [x] UI state (panels, focused file)
- [x] Connection state (WebSocket)
- [x] Conversation state (messages, streaming)
- [x] Use React Context or Zustand

### 5. Integration with Backend
- [x] Connect to backend server
- [x] Call router commands
- [x] Display tool results
- [x] Stream LLM responses
- [x] Handle errors gracefully

### 6. Styling & UX
- [x] Responsive design
- [x] Dark mode support
- [x] Loading states
- [x] Error states
- [x] Keyboard shortcuts

### 7. Testing
- [x] Component tests (Vitest + React Testing Library)
- [x] Integration tests
- [x] E2E tests (Playwright - optional)

### 8. Documentation
- [x] Update SESSION-STATE.md
- [x] Create UI package README
- [x] Add development guide
- [x] Document component API

---

## Implementation Order

1. **Project Setup** (10 min)
   - Vite + React + TypeScript
   - Tailwind CSS
   - Project structure

2. **JSON-RPC Client** (20 min)
   - WebSocket wrapper
   - Request/response handling
   - TypeScript types

3. **Layout & Basic Components** (20 min)
   - App layout
   - Sidebar navigation
   - Main content area

4. **File Tree Component** (15 min)
   - Tree view
   - File selection
   - Icons

5. **Code Viewer** (15 min)
   - Monaco or simple textarea
   - Syntax highlighting
   - Line numbers

6. **Conversation Panel** (20 min)
   - Message list
   - Input field
   - Streaming support

7. **State Management** (15 min)
   - Context providers
   - Custom hooks
   - State updates

8. **Integration** (15 min)
   - Connect to backend
   - Test commands
   - Handle responses

9. **Styling** (10 min)
   - Polish UI
   - Dark mode
   - Responsive

10. **Documentation** (10 min)
    - README
    - Update session state

**Total Estimated Time:** ~150 minutes

---

## Success Criteria

- [x] UI builds successfully
- [x] Can connect to backend via WebSocket
- [x] Can send commands and receive responses
- [x] Can browse file tree
- [x] Can view code with syntax highlighting
- [x] Can chat with AI and see streaming responses
- [x] Responsive design works
- [x] Tests pass
- [x] Documentation complete

---

## Technology Stack

### Core
- **React 18** - UI framework
- **TypeScript** - Type safety
- **Vite** - Build tool and dev server

### Styling
- **Tailwind CSS** - Utility-first CSS
- **shadcn/ui** (optional) - Component library

### Code Editor
- **Monaco Editor** or **CodeMirror** - Code viewing
- **Prism** (fallback) - Syntax highlighting

### State Management
- **React Context** or **Zustand** - State management

### Communication
- **WebSocket** - Real-time connection to backend

### Testing
- **Vitest** - Unit tests
- **React Testing Library** - Component tests
- **Playwright** (optional) - E2E tests

---

## Component Structure

```
src/
├── App.tsx                 # Main app component
├── components/
│   ├── Layout.tsx          # Main layout
│   ├── Sidebar.tsx         # Left sidebar
│   ├── FileTree.tsx        # File tree view
│   ├── CodeViewer.tsx      # Code display
│   ├── SearchPanel.tsx     # Search interface
│   ├── ConversationPanel.tsx  # Chat interface
│   ├── MessageList.tsx     # Message display
│   └── StatusBar.tsx       # Bottom status bar
├── services/
│   ├── jsonrpc.ts          # JSON-RPC client
│   └── api.ts              # API wrapper functions
├── hooks/
│   ├── useJsonRpc.ts       # JSON-RPC hook
│   ├── useProject.ts       # Project state hook
│   └── useConversation.ts  # Conversation hook
├── types/
│   ├── jsonrpc.ts          # JSON-RPC types
│   ├── project.ts          # Project types
│   └── message.ts          # Message types
└── utils/
    ├── syntax.ts           # Syntax highlighting
    └── format.ts           # Formatting utilities
```

---

## JSON-RPC Protocol

### Request Format
```json
{
  "jsonrpc": "2.0",
  "id": 1,
  "method": "command",
  "params": {
    "query": "search for factorial"
  }
}
```

### Response Format
```json
{
  "jsonrpc": "2.0",
  "id": 1,
  "result": {
    "content": "Found 3 results..."
  }
}
```

### Streaming (Server-Sent Events style)
```json
{
  "jsonrpc": "2.0",
  "id": 1,
  "result": {
    "chunk": "This is ",
    "done": false
  }
}
```

---

## Example User Flows

### 1. Open Project
```
1. User clicks "Open Project"
2. UI sends: {"method": "project.open", "params": {"path": "/path"}}
3. Backend responds with project info
4. UI displays file tree
```

### 2. Search for Code
```
1. User types "search for factorial" in search panel
2. UI sends: {"method": "command", "params": {"query": "search for factorial"}}
3. Router parses → routes to code/search tool
4. Backend responds with search results
5. UI displays results in search panel
```

### 3. Ask AI Question
```
1. User types "explain make-project" in chat
2. UI sends: {"method": "command", "params": {"query": "explain make-project"}}
3. Router parses → routes to LLM with context
4. Backend streams LLM response in chunks
5. UI displays streaming response in chat
```

---

## Minimal Implementation Strategy

For the first version, we'll focus on:

1. **Essential UI**: Layout, file tree, code viewer, chat panel
2. **Core functionality**: Open project, search, ask questions
3. **Basic styling**: Clean, functional design
4. **No advanced features yet**: No notes, no complex workflows

This gets us a working UI that can demonstrate the full stack.

---

## Dependencies

### Production
```json
{
  "react": "^18.2.0",
  "react-dom": "^18.2.0",
  "typescript": "^5.0.0",
  "tailwindcss": "^3.3.0"
}
```

### Development
```json
{
  "@vitejs/plugin-react": "^4.0.0",
  "vite": "^4.4.0",
  "vitest": "^0.34.0",
  "@testing-library/react": "^14.0.0"
}
```

---

## Execution Strategy

Build incrementally:
1. Setup → verify builds
2. JSON-RPC client → test with mock server
3. Components → build and test individually
4. Integration → connect to real backend
5. Polish → styling and UX improvements

Focus on getting a working demo first, then iterate.

---

## Progress Tracking

Tasks will be marked as complete in this file and in SESSION-STATE.md as they're finished.

**Start Time:** Now
**Target Completion:** Within this session
