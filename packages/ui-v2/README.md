# Hemis v2 Frontend

React + TypeScript frontend for Hemis v2 second brain system.

## Features

- Monaco Editor integration for code viewing
- Note system with collapsed/expanded states
- Hierarchical tags support
- Note linking with [[ autocomplete
- Markdown note editing
- Shadcn UI components

## Development

```bash
npm install
npm run dev
```

## Build

```bash
npm run build
```

## Components

### Code Viewer
- `MonacoEditor.tsx` - Monaco editor with note decorations

### Note System
- `NoteIndicator.tsx` - Collapsed state (colored rectangles)
- `NoteCard.tsx` - Single note display
- `NoteStack.tsx` - Expanded state (PostIt-style stack)
- `NoteEditor.tsx` - Create/edit notes with markdown
- `NoteLinkAutocomplete.tsx` - [[ autocomplete for linking

### UI Components (Shadcn)
- Button, Input, Card, Dialog, Popover, Tooltip, Textarea
