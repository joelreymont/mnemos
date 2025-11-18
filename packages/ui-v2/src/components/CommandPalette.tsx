/**
 * Command Palette Component
 *
 * Quick access to commands and navigation (Cmd/Ctrl+K)
 * Similar to VS Code's command palette
 */

import { useState, useEffect, useRef, useMemo } from 'react';
import { formatKeyBinding } from '../hooks/useKeyboardShortcuts';

export interface Command {
  id: string;
  title: string;
  description?: string;
  shortcut?: string;
  category?: string;
  icon?: string;
  action: () => void;
}

interface CommandPaletteProps {
  isOpen: boolean;
  onClose: () => void;
  commands: Command[];
  placeholder?: string;
}

export function CommandPalette({
  isOpen,
  onClose,
  commands,
  placeholder = 'Type a command or search...',
}: CommandPaletteProps) {
  const [query, setQuery] = useState('');
  const [selectedIndex, setSelectedIndex] = useState(0);
  const inputRef = useRef<HTMLInputElement>(null);
  const listRef = useRef<HTMLDivElement>(null);

  // Filter commands based on query
  const filteredCommands = useMemo(() => {
    if (!query.trim()) return commands;

    const lowerQuery = query.toLowerCase();
    return commands.filter(
      cmd =>
        cmd.title.toLowerCase().includes(lowerQuery) ||
        cmd.description?.toLowerCase().includes(lowerQuery) ||
        cmd.category?.toLowerCase().includes(lowerQuery)
    );
  }, [commands, query]);

  // Reset selection when filtered commands change
  useEffect(() => {
    setSelectedIndex(0);
  }, [filteredCommands]);

  // Focus input when opened
  useEffect(() => {
    if (isOpen && inputRef.current) {
      inputRef.current.focus();
      setQuery('');
      setSelectedIndex(0);
    }
  }, [isOpen]);

  // Scroll selected item into view
  useEffect(() => {
    if (listRef.current) {
      const selectedElement = listRef.current.children[selectedIndex] as HTMLElement;
      if (selectedElement) {
        selectedElement.scrollIntoView({
          block: 'nearest',
          behavior: 'smooth',
        });
      }
    }
  }, [selectedIndex]);

  const handleKeyDown = (e: React.KeyboardEvent) => {
    switch (e.key) {
      case 'ArrowDown':
        e.preventDefault();
        setSelectedIndex(prev => Math.min(prev + 1, filteredCommands.length - 1));
        break;

      case 'ArrowUp':
        e.preventDefault();
        setSelectedIndex(prev => Math.max(prev - 1, 0));
        break;

      case 'Enter':
        e.preventDefault();
        if (filteredCommands[selectedIndex]) {
          filteredCommands[selectedIndex].action();
          onClose();
        }
        break;

      case 'Escape':
        e.preventDefault();
        onClose();
        break;
    }
  };

  const handleCommandClick = (command: Command) => {
    command.action();
    onClose();
  };

  if (!isOpen) return null;

  return (
    <div
      className="command-palette-overlay"
      onClick={onClose}
      style={{
        position: 'fixed',
        top: 0,
        left: 0,
        right: 0,
        bottom: 0,
        backgroundColor: 'rgba(0, 0, 0, 0.5)',
        zIndex: 1000,
        display: 'flex',
        alignItems: 'flex-start',
        justifyContent: 'center',
        paddingTop: '20vh',
      }}
    >
      <div
        className="command-palette"
        onClick={e => e.stopPropagation()}
        style={{
          backgroundColor: 'var(--bg-primary, #ffffff)',
          borderRadius: '8px',
          boxShadow: '0 8px 32px rgba(0, 0, 0, 0.2)',
          width: '90%',
          maxWidth: '600px',
          maxHeight: '60vh',
          display: 'flex',
          flexDirection: 'column',
          overflow: 'hidden',
        }}
      >
        {/* Search Input */}
        <div
          style={{
            padding: '12px 16px',
            borderBottom: '1px solid var(--border-color, #e5e7eb)',
          }}
        >
          <input
            ref={inputRef}
            type="text"
            value={query}
            onChange={e => setQuery(e.target.value)}
            onKeyDown={handleKeyDown}
            placeholder={placeholder}
            style={{
              width: '100%',
              padding: '8px 12px',
              fontSize: '16px',
              border: 'none',
              outline: 'none',
              backgroundColor: 'transparent',
              color: 'var(--text-primary, #1f2937)',
            }}
          />
        </div>

        {/* Commands List */}
        <div
          ref={listRef}
          style={{
            overflowY: 'auto',
            flex: 1,
          }}
        >
          {filteredCommands.length === 0 ? (
            <div
              style={{
                padding: '32px 16px',
                textAlign: 'center',
                color: 'var(--text-secondary, #6b7280)',
              }}
            >
              No commands found
            </div>
          ) : (
            filteredCommands.map((command, index) => (
              <div
                key={command.id}
                onClick={() => handleCommandClick(command)}
                style={{
                  padding: '12px 16px',
                  cursor: 'pointer',
                  backgroundColor:
                    index === selectedIndex
                      ? 'var(--bg-hover, #f3f4f6)'
                      : 'transparent',
                  borderLeft:
                    index === selectedIndex
                      ? '3px solid var(--primary-color, #4f46e5)'
                      : '3px solid transparent',
                  display: 'flex',
                  alignItems: 'center',
                  gap: '12px',
                }}
                onMouseEnter={() => setSelectedIndex(index)}
              >
                {/* Icon */}
                {command.icon && (
                  <span style={{ fontSize: '20px', width: '24px', textAlign: 'center' }}>
                    {command.icon}
                  </span>
                )}

                {/* Content */}
                <div style={{ flex: 1 }}>
                  <div
                    style={{
                      fontWeight: 500,
                      color: 'var(--text-primary, #1f2937)',
                      marginBottom: '2px',
                    }}
                  >
                    {command.title}
                  </div>
                  {command.description && (
                    <div
                      style={{
                        fontSize: '13px',
                        color: 'var(--text-secondary, #6b7280)',
                      }}
                    >
                      {command.description}
                    </div>
                  )}
                </div>

                {/* Shortcut */}
                {command.shortcut && (
                  <div
                    style={{
                      fontSize: '12px',
                      color: 'var(--text-tertiary, #9ca3af)',
                      fontFamily: 'monospace',
                      padding: '2px 8px',
                      backgroundColor: 'var(--bg-secondary, #f9fafb)',
                      borderRadius: '4px',
                    }}
                  >
                    {formatKeyBinding(command.shortcut)}
                  </div>
                )}
              </div>
            ))
          )}
        </div>

        {/* Footer */}
        <div
          style={{
            padding: '8px 16px',
            borderTop: '1px solid var(--border-color, #e5e7eb)',
            fontSize: '12px',
            color: 'var(--text-tertiary, #9ca3af)',
            display: 'flex',
            gap: '16px',
          }}
        >
          <span>↑↓ Navigate</span>
          <span>↵ Select</span>
          <span>Esc Close</span>
        </div>
      </div>
    </div>
  );
}

/**
 * Get default commands for Hemis
 */
export function getDefaultCommands(callbacks: {
  onNewNote?: () => void;
  onSaveNote?: () => void;
  onDeleteNote?: () => void;
  onSearch?: () => void;
  onToggleSidebar?: () => void;
  onToggleTheme?: () => void;
  onExportJSON?: () => void;
  onExportMarkdown?: () => void;
  onShowSettings?: () => void;
  onShowHelp?: () => void;
}): Command[] {
  return [
    // Notes
    {
      id: 'note.new',
      title: 'New Note',
      description: 'Create a new note',
      icon: '📝',
      category: 'Notes',
      shortcut: 'mod+n',
      action: callbacks.onNewNote || (() => {}),
    },
    {
      id: 'note.save',
      title: 'Save Note',
      description: 'Save current note',
      icon: '💾',
      category: 'Notes',
      shortcut: 'mod+s',
      action: callbacks.onSaveNote || (() => {}),
    },
    {
      id: 'note.delete',
      title: 'Delete Note',
      description: 'Delete current note',
      icon: '🗑️',
      category: 'Notes',
      shortcut: 'mod+delete',
      action: callbacks.onDeleteNote || (() => {}),
    },

    // Search & Navigation
    {
      id: 'search.open',
      title: 'Search Notes',
      description: 'Search across all notes',
      icon: '🔍',
      category: 'Navigation',
      shortcut: 'mod+p',
      action: callbacks.onSearch || (() => {}),
    },
    {
      id: 'view.toggleSidebar',
      title: 'Toggle Sidebar',
      description: 'Show or hide the sidebar',
      icon: '📋',
      category: 'View',
      shortcut: 'mod+b',
      action: callbacks.onToggleSidebar || (() => {}),
    },

    // Appearance
    {
      id: 'theme.toggle',
      title: 'Toggle Theme',
      description: 'Switch between light and dark theme',
      icon: '🌓',
      category: 'Appearance',
      shortcut: 'mod+shift+t',
      action: callbacks.onToggleTheme || (() => {}),
    },

    // Export
    {
      id: 'export.json',
      title: 'Export to JSON',
      description: 'Export all notes as JSON',
      icon: '📦',
      category: 'Export',
      action: callbacks.onExportJSON || (() => {}),
    },
    {
      id: 'export.markdown',
      title: 'Export to Markdown',
      description: 'Export all notes as Markdown files',
      icon: '📄',
      category: 'Export',
      action: callbacks.onExportMarkdown || (() => {}),
    },

    // Settings
    {
      id: 'settings.open',
      title: 'Settings',
      description: 'Open settings',
      icon: '⚙️',
      category: 'Settings',
      action: callbacks.onShowSettings || (() => {}),
    },
    {
      id: 'help.shortcuts',
      title: 'Keyboard Shortcuts',
      description: 'Show all keyboard shortcuts',
      icon: '⌨️',
      category: 'Help',
      shortcut: 'mod+/',
      action: callbacks.onShowHelp || (() => {}),
    },
  ];
}
