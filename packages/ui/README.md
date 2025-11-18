# Hemis UI

> React frontend for Hemis - A second brain for your codebase

## Overview

The Hemis UI is a React-based frontend that connects to the Hemis backend via WebSocket JSON-RPC. It provides a clean, functional interface for exploring code, searching, and chatting with AI about your codebase.

## Architecture

```
React UI (TypeScript)
     ↓
WebSocket JSON-RPC Client
     ↓
Backend Server (Common Lisp)
     ↓
Router → Tools/LLM
```

## Features

- **Real-time Connection**: WebSocket-based JSON-RPC client with auto-reconnect
- **Project Management**: Open and browse projects
- **Code Exploration**: View code with syntax highlighting (coming soon)
- **AI Chat**: Ask questions and get streaming responses from local LLM
- **Status Indicators**: Connection status, project info, loading states

## Technology Stack

- **React 18** - UI framework
- **TypeScript** - Type safety
- **Vite** - Build tool and dev server
- **WebSocket** - Real-time connection to backend

## Project Structure

```
src/
├── App.tsx                      # Main app component
├── main.tsx                     # Entry point
├── index.css                    # Global styles
├── components/
│   ├── ConversationPanel.tsx   # Chat interface
│   └── StatusBar.tsx            # Status bar
├── services/
│   ├── jsonrpc.ts               # JSON-RPC WebSocket client
│   └── api.ts                   # High-level API wrapper
├── hooks/
│   ├── useConnection.ts         # Connection management hook
│   ├── useConversation.ts       # Conversation/chat hook
│   └── useProject.ts            # Project state hook
└── types/
    └── jsonrpc.ts               # TypeScript types
```

## Development

### Prerequisites

- Node.js 18+ (for Vite)
- Backend server running (see `packages/backend/`)

### Install Dependencies

```bash
cd packages/ui
npm install
```

### Run Development Server

```bash
npm run dev
```

This will start Vite on `http://localhost:5173` (default).

**Note**: The UI will attempt to connect to the backend at `ws://localhost:8080/rpc`. Make sure the backend server is running.

### Build for Production

```bash
npm run build
```

Output will be in `dist/`.

### Preview Production Build

```bash
npm run preview
```

## Configuration

### Backend URL

The default WebSocket URL is `ws://localhost:8080/rpc`. To change it, update the URL in `src/hooks/useConnection.ts`:

```typescript
const { isConnected, api } = useConnection('ws://your-backend-url/rpc');
```

## Components

### ConversationPanel

Chat interface for interacting with the AI.

**Props:**
- `messages: Message[]` - Array of conversation messages
- `isLoading: boolean` - Whether a response is being generated
- `onSendMessage: (content: string) => void` - Callback for sending messages
- `onClear: () => void` - Callback for clearing conversation

**Features:**
- Auto-scroll to latest message
- Streaming response support (shows ▋ cursor)
- Message timestamps
- Loading states

### StatusBar

Bottom status bar showing connection and project status.

**Props:**
- `isConnected: boolean` - Connection status
- `projectName?: string` - Current project name

## Hooks

### useConnection

Manages WebSocket connection to backend.

```typescript
const { isConnected, isConnecting, error, api } = useConnection();
```

**Returns:**
- `isConnected: boolean` - Whether connected
- `isConnecting: boolean` - Whether currently connecting
- `error: Error | null` - Connection error if any
- `api: HemisAPI` - API instance
- `connect: () => Promise<void>` - Manually connect
- `disconnect: () => void` - Manually disconnect

**Features:**
- Auto-connect on mount
- Auto-reconnect with exponential backoff
- Event handlers for connection state changes

### useConversation

Manages conversation/chat state.

```typescript
const { messages, isLoading, sendMessage, clearConversation } = useConversation(api);
```

**Returns:**
- `messages: Message[]` - All messages
- `isLoading: boolean` - Whether processing
- `sendMessage: (content: string) => void` - Send a message
- `clearConversation: () => void` - Clear all messages

**Features:**
- Streaming response handling
- Message history
- Automatic message ID generation

### useProject

Manages project state.

```typescript
const { project, isLoading, openProject, closeProject } = useProject(api);
```

**Returns:**
- `project: ProjectInfo | null` - Current project
- `isLoading: boolean` - Whether loading
- `error: Error | null` - Error if any
- `openProject: (path: string) => Promise<void>` - Open a project
- `refreshProject: () => Promise<void>` - Refresh project info
- `closeProject: () => void` - Close project

## API Reference

### HemisAPI

High-level API for interacting with backend.

**Project Management:**
- `openProject(path: string): Promise<ProjectInfo>`
- `getProjectInfo(): Promise<ProjectInfo>`

**Tools:**
- `listTools(): Promise<ToolInfo[]>`
- `callTool(name: string, args: Record<string, any>): Promise<any>`

**Commands:**
- `sendCommand(query: string): Promise<CommandResult>`
- `sendCommandStreaming(query: string, onChunk: (chunk: string) => void): Promise<void>`

**Search:**
- `searchCode(query: string): Promise<any>`
- `lookupSymbol(symbol: string): Promise<any>`

**AI:**
- `explain(target: string, onChunk?: (chunk: string) => void): Promise<any>`
- `ask(question: string, onChunk?: (chunk: string) => void): Promise<any>`

**Utility:**
- `ping(): Promise<{ message: string; timestamp: number }>`

### JsonRpcClient

Low-level JSON-RPC client.

```typescript
const client = new JsonRpcClient('ws://localhost:8080/rpc');
await client.connect();

// Send request
const result = await client.request('method', { params });

// Streaming request
await client.requestStreaming('method', { params }, (chunk) => {
  console.log(chunk);
});

client.disconnect();
```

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

### Streaming Responses

For LLM responses, the backend sends multiple responses with the same ID:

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

```json
{
  "jsonrpc": "2.0",
  "id": 1,
  "result": {
    "chunk": "a response",
    "done": true
  }
}
```

## Example Usage

### Send a Command

```typescript
import { getAPI } from './services/api';

const api = getAPI();
await api.connect();

// Simple command
const result = await api.sendCommand('list tools');
console.log(result);

// Streaming command
await api.ask('explain factorial', (chunk) => {
  console.log(chunk);
});
```

### Using in Components

```typescript
import { useConnection } from './hooks/useConnection';
import { useConversation } from './hooks/useConversation';

function MyComponent() {
  const { isConnected, api } = useConnection();
  const { messages, sendMessage } = useConversation(api);

  return (
    <div>
      <button onClick={() => sendMessage('Hello AI')}>
        Send Message
      </button>
      {messages.map(msg => (
        <div key={msg.id}>{msg.content}</div>
      ))}
    </div>
  );
}
```

## Future Enhancements

- [ ] File tree component with navigation
- [ ] Monaco/CodeMirror integration for code viewing
- [ ] Syntax highlighting
- [ ] Symbol navigation and go-to-definition
- [ ] Search panel with results display
- [ ] Notes panel
- [ ] Backlinks visualization
- [ ] Dark mode
- [ ] Keyboard shortcuts
- [ ] Command palette
- [ ] Settings panel

## Troubleshooting

### Cannot connect to backend

- Make sure the backend server is running on port 8080
- Check the WebSocket URL in `useConnection` hook
- Check browser console for connection errors

### UI shows "Disconnected"

- Backend server might have crashed
- Check backend logs
- UI will auto-reconnect when backend is available

### Messages not sending

- Check that `isConnected` is true
- Verify backend router is working
- Check browser dev tools Network tab for WebSocket messages

## License

MIT License - Part of the Hemis project

## See Also

- `packages/backend/` - Hemis backend
- `packages/router/` - Command router
- `packages/llm-runner/` - LLM integration
- `docs/specs/Hemis-Book.md` - Full architecture
