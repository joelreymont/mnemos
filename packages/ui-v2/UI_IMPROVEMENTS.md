# UI/UX Improvements Guide

Comprehensive guide to the UI/UX enhancements in Hemis v2.

## Table of Contents

- [Keyboard Shortcuts](#keyboard-shortcuts)
- [Command Palette](#command-palette)
- [Theme System](#theme-system)
- [Integration Guide](#integration-guide)
- [Customization](#customization)

## Keyboard Shortcuts

The keyboard shortcuts system provides a powerful way to navigate Hemis without using the mouse.

### Features

- **Cross-platform support**: Automatically uses Cmd on macOS, Ctrl on Windows/Linux
- **Context-aware**: Different shortcuts in different contexts (editor, list, search)
- **Customizable**: Easy to add new shortcuts or modify existing ones
- **Visual feedback**: Shows keyboard shortcuts in UI elements
- **Help overlay**: Press `Cmd/Ctrl+/` to see all shortcuts

### Default Shortcuts

#### General
- `Cmd/Ctrl+K` - Open command palette
- `Cmd/Ctrl+P` - Quick search
- `Cmd/Ctrl+/` - Show keyboard shortcuts help
- `Escape` - Close dialog/modal

#### Notes
- `Cmd/Ctrl+N` - Create new note
- `Cmd/Ctrl+S` - Save current note
- `Cmd/Ctrl+Delete` - Delete current note

#### Navigation
- `Cmd/Ctrl+B` - Toggle sidebar
- `Cmd/Ctrl+E` - Focus editor
- `Cmd/Ctrl+J` - Next note
- `Cmd/Ctrl+K` - Previous note

#### Appearance
- `Cmd/Ctrl+Shift+T` - Toggle theme (light/dark)

### Usage

```tsx
import { useKeyboardShortcuts, getDefaultShortcuts } from '../hooks/useKeyboardShortcuts';

function App() {
  const shortcuts = getDefaultShortcuts({
    onNewNote: () => console.log('New note'),
    onSaveNote: () => console.log('Save note'),
    onToggleTheme: () => console.log('Toggle theme'),
    // ... other callbacks
  });

  useKeyboardShortcuts(shortcuts);

  return <div>Your app</div>;
}
```

### Adding Custom Shortcuts

```tsx
import { useKeyboardShortcuts, ShortcutHandler } from '../hooks/useKeyboardShortcuts';

const customShortcuts: ShortcutHandler[] = [
  {
    key: 'mod+shift+d',
    description: 'Duplicate note',
    handler: () => {
      // Handle duplicate
    },
  },
  {
    key: 'alt+n',
    description: 'New note from template',
    context: 'editor',
    handler: () => {
      // Handle template
    },
  },
];

useKeyboardShortcuts(customShortcuts);
```

### Key Binding Format

Key bindings use a simple string format: `modifier+key`

**Modifiers:**
- `mod` - Cmd on macOS, Ctrl on Windows/Linux (recommended for cross-platform)
- `ctrl` - Control key
- `shift` - Shift key
- `alt` - Alt/Option key
- `meta` - Cmd on macOS, Windows key on Windows

**Examples:**
- `mod+k` - Cmd+K on macOS, Ctrl+K on Windows/Linux
- `ctrl+shift+p` - Ctrl+Shift+P on all platforms
- `alt+enter` - Alt+Enter
- `escape` - Escape key

## Command Palette

The command palette provides quick access to all commands and actions, similar to VS Code.

### Features

- **Fuzzy search**: Find commands by typing part of the name
- **Keyboard navigation**: Navigate with arrow keys, select with Enter
- **Visual categories**: Commands organized by category (Notes, Navigation, etc.)
- **Shortcut display**: Shows keyboard shortcuts next to commands
- **Icon support**: Optional icons for better visual identification

### Usage

```tsx
import { CommandPalette, getDefaultCommands } from '../components/CommandPalette';

function App() {
  const [isPaletteOpen, setIsPaletteOpen] = useState(false);

  const commands = getDefaultCommands({
    onNewNote: () => createNote(),
    onSaveNote: () => saveNote(),
    onSearch: () => openSearch(),
    // ... other callbacks
  });

  return (
    <>
      <CommandPalette
        isOpen={isPaletteOpen}
        onClose={() => setIsPaletteOpen(false)}
        commands={commands}
        placeholder="Type a command or search..."
      />

      {/* Trigger with Cmd+K */}
      <button onClick={() => setIsPaletteOpen(true)}>
        Open Command Palette
      </button>
    </>
  );
}
```

### Custom Commands

```tsx
import { Command } from '../components/CommandPalette';

const customCommands: Command[] = [
  {
    id: 'note.template',
    title: 'New Note from Template',
    description: 'Create a note using a template',
    icon: '📋',
    category: 'Notes',
    shortcut: 'mod+shift+n',
    action: () => {
      // Handle template creation
    },
  },
  {
    id: 'export.pdf',
    title: 'Export to PDF',
    description: 'Export current note as PDF',
    icon: '📄',
    category: 'Export',
    action: () => {
      // Handle PDF export
    },
  },
];
```

## Theme System

The theme system provides light and dark modes with automatic system preference detection.

### Features

- **Light and dark themes**: Professionally designed color schemes
- **System preference**: Automatically follows OS theme setting
- **Manual override**: User can choose specific theme
- **Persistence**: Theme choice saved to localStorage
- **CSS variables**: Easy to customize and extend
- **Monaco integration**: Editor theme switches automatically

### Usage

```tsx
import { useTheme } from '../hooks/useTheme';

function App() {
  const { theme, resolvedTheme, setTheme, toggleTheme, isDark } = useTheme();

  return (
    <div>
      <p>Current theme: {resolvedTheme}</p>
      <p>Theme setting: {theme}</p>

      <button onClick={toggleTheme}>
        Toggle Theme
      </button>

      <button onClick={() => setTheme('light')}>Light</button>
      <button onClick={() => setTheme('dark')}>Dark</button>
      <button onClick={() => setTheme('system')}>System</button>

      {isDark ? '🌙' : '☀️'}
    </div>
  );
}
```

### Theme Colors

The theme system uses CSS variables for all colors:

**Light Theme:**
```css
--bg-primary: #ffffff
--bg-secondary: #f9fafb
--text-primary: #1f2937
--text-secondary: #6b7280
--primary-color: #4f46e5
--border-color: #e5e7eb
```

**Dark Theme:**
```css
--bg-primary: #1f2937
--bg-secondary: #111827
--text-primary: #f9fafb
--text-secondary: #d1d5db
--primary-color: #6366f1
--border-color: #374151
```

### Using Theme Colors in CSS

```css
.my-component {
  background-color: var(--bg-primary);
  color: var(--text-primary);
  border: 1px solid var(--border-color);
}

.my-component:hover {
  background-color: var(--bg-hover);
}
```

### Using Theme Colors in Inline Styles

```tsx
<div
  style={{
    backgroundColor: 'var(--bg-primary)',
    color: 'var(--text-primary)',
    borderColor: 'var(--border-color)',
  }}
>
  Content
</div>
```

### Monaco Editor Theme

```tsx
import { useTheme, getMonacoTheme } from '../hooks/useTheme';

function Editor() {
  const { resolvedTheme } = useTheme();

  return (
    <MonacoEditor
      theme={getMonacoTheme(resolvedTheme)}
      // ... other props
    />
  );
}
```

## Integration Guide

Complete example integrating all UI improvements:

```tsx
import { useState, useCallback } from 'react';
import { useTheme } from './hooks/useTheme';
import { useKeyboardShortcuts, getDefaultShortcuts } from './hooks/useKeyboardShortcuts';
import { CommandPalette, getDefaultCommands } from './components/CommandPalette';
import { ShortcutHelpDialog } from './components/ShortcutHelpDialog';

function App() {
  // Theme
  const { toggleTheme } = useTheme();

  // Command palette
  const [isPaletteOpen, setIsPaletteOpen] = useState(false);

  // Shortcut help
  const [isHelpOpen, setIsHelpOpen] = useState(false);

  // Callbacks
  const handleNewNote = useCallback(() => {
    console.log('Creating new note');
  }, []);

  const handleSaveNote = useCallback(() => {
    console.log('Saving note');
  }, []);

  const handleSearch = useCallback(() => {
    console.log('Opening search');
  }, []);

  // Keyboard shortcuts
  const shortcutCategories = getDefaultShortcuts({
    onOpenCommandPalette: () => setIsPaletteOpen(true),
    onNewNote: handleNewNote,
    onSaveNote: handleSaveNote,
    onSearch: handleSearch,
    onToggleTheme: toggleTheme,
    onShowHelp: () => setIsHelpOpen(true),
    onCloseDialog: () => {
      setIsPaletteOpen(false);
      setIsHelpOpen(false);
    },
  });

  const allShortcuts = shortcutCategories.flatMap(cat => cat.shortcuts);
  useKeyboardShortcuts(allShortcuts);

  // Command palette commands
  const commands = getDefaultCommands({
    onNewNote: handleNewNote,
    onSaveNote: handleSaveNote,
    onSearch: handleSearch,
    onToggleTheme: toggleTheme,
    onShowHelp: () => setIsHelpOpen(true),
  });

  return (
    <div className="app">
      {/* Your app content */}
      <main>
        <h1>Hemis</h1>
        {/* ... */}
      </main>

      {/* Command palette */}
      <CommandPalette
        isOpen={isPaletteOpen}
        onClose={() => setIsPaletteOpen(false)}
        commands={commands}
      />

      {/* Keyboard shortcuts help */}
      <ShortcutHelpDialog
        isOpen={isHelpOpen}
        onClose={() => setIsHelpOpen(false)}
        categories={shortcutCategories}
      />
    </div>
  );
}

export default App;
```

## Customization

### Custom Theme Colors

Extend or override theme colors:

```tsx
import { useEffect } from 'react';
import { useTheme } from './hooks/useTheme';

function useCustomTheme() {
  const theme = useTheme();

  useEffect(() => {
    const root = document.documentElement;

    // Add custom colors
    root.style.setProperty('--accent-purple', '#7c3aed');
    root.style.setProperty('--accent-green', '#10b981');

    // Override existing colors
    if (theme.isDark) {
      root.style.setProperty('--primary-color', '#8b5cf6');
    }
  }, [theme.isDark]);

  return theme;
}
```

### Custom Shortcut Categories

```tsx
const customCategories = [
  ...getDefaultShortcuts(callbacks),
  {
    name: 'Templates',
    shortcuts: [
      {
        key: 'mod+shift+t',
        description: 'Insert template',
        handler: () => insertTemplate(),
      },
    ],
  },
];
```

### Styled Components

If using styled-components or emotion:

```tsx
import styled from 'styled-components';

const Button = styled.button`
  background-color: var(--primary-color);
  color: var(--text-inverse);
  border: 1px solid var(--border-color);

  &:hover {
    background-color: var(--primary-hover);
  }
`;
```

## Performance Considerations

**Keyboard Shortcuts:**
- Event listeners are cleaned up automatically
- Shortcuts are matched in O(n) time where n is number of active shortcuts
- Consider disabling shortcuts in specific contexts if needed

**Theme:**
- CSS variables are applied once on theme change
- System preference listener is added/removed as needed
- localStorage writes are batched

**Command Palette:**
- Fuzzy search is performed on filtered list
- Results are memoized
- Keyboard navigation uses smooth scrolling

## Best Practices

1. **Use `mod` instead of `ctrl`** for cross-platform shortcuts
2. **Provide descriptions** for all shortcuts (shown in help)
3. **Avoid conflicts** with browser shortcuts (Cmd+T, Cmd+W, etc.)
4. **Test on both platforms** (macOS and Windows/Linux)
5. **Use semantic colors** (--primary-color, --error-color, not --blue, --red)
6. **Provide visual feedback** for all keyboard actions
7. **Keep command palette focused** on common actions
8. **Group related shortcuts** in categories

## Troubleshooting

**Shortcuts not working:**
- Check if `enabled` is set to false
- Verify key binding format is correct
- Check browser console for errors
- Ensure no conflicting shortcuts

**Theme not persisting:**
- Check localStorage is enabled
- Verify STORAGE_KEY is unique
- Check for localStorage quota errors

**Command palette styling issues:**
- Ensure CSS variables are defined
- Check z-index conflicts
- Verify theme is applied to root element

**Monaco editor theme not updating:**
- Use `getMonacoTheme(resolvedTheme)` not `theme`
- Ensure Monaco editor re-renders on theme change

## Future Enhancements

- Shortcut recording/customization UI
- Import/export shortcut configurations
- Per-workspace themes
- Custom theme builder
- Shortcut conflict detection
- Command palette history
- Recent commands section
- Fuzzy matching improvements
