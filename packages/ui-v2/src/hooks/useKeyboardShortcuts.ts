/**
 * Keyboard shortcuts hook for Hemis UI
 *
 * Provides a centralized keyboard shortcut system with:
 * - Global shortcuts (Cmd/Ctrl+K, Cmd/Ctrl+S, etc.)
 * - Context-aware shortcuts (editor, list, search)
 * - Customizable bindings
 * - Help overlay
 */

import { useEffect, useCallback, useRef, useState } from 'react';

export type ModifierKey = 'ctrl' | 'shift' | 'alt' | 'meta' | 'mod';
export type KeyBinding = string; // e.g., "mod+k", "ctrl+shift+p"

export interface ShortcutHandler {
  key: KeyBinding;
  description: string;
  handler: (event: KeyboardEvent) => void;
  context?: string; // Optional context (e.g., 'editor', 'list')
  enabled?: boolean;
}

export interface ShortcutCategory {
  name: string;
  shortcuts: ShortcutHandler[];
}

/**
 * Parse key binding string into components
 * Examples: "mod+k", "ctrl+shift+p", "escape"
 */
function parseKeyBinding(binding: KeyBinding): {
  modifiers: Set<ModifierKey>;
  key: string;
} {
  const parts = binding.toLowerCase().split('+');
  const key = parts[parts.length - 1];
  const modifiers = new Set<ModifierKey>(
    parts.slice(0, -1) as ModifierKey[]
  );

  return { modifiers, key };
}

/**
 * Check if keyboard event matches key binding
 */
function matchesKeyBinding(event: KeyboardEvent, binding: KeyBinding): boolean {
  const { modifiers, key } = parseKeyBinding(binding);

  // Check key match (normalize key names)
  const eventKey = event.key.toLowerCase();
  const matchesKey = eventKey === key ||
                     (key === 'escape' && eventKey === 'esc') ||
                     (key === 'delete' && eventKey === 'del');

  if (!matchesKey) return false;

  // Check modifiers
  const isMac = navigator.platform.toUpperCase().indexOf('MAC') >= 0;

  const hasCtrl = modifiers.has('ctrl') || (modifiers.has('mod') && !isMac);
  const hasMeta = modifiers.has('meta') || (modifiers.has('mod') && isMac);
  const hasShift = modifiers.has('shift');
  const hasAlt = modifiers.has('alt');

  return (
    (hasCtrl ? event.ctrlKey : !event.ctrlKey) &&
    (hasMeta ? event.metaKey : !event.metaKey) &&
    (hasShift ? event.shiftKey : !event.shiftKey) &&
    (hasAlt ? event.altKey : !event.altKey)
  );
}

/**
 * Main keyboard shortcuts hook
 */
export function useKeyboardShortcuts(
  shortcuts: ShortcutHandler[],
  enabled = true
) {
  const shortcutsRef = useRef(shortcuts);

  // Update shortcuts ref when they change
  useEffect(() => {
    shortcutsRef.current = shortcuts;
  }, [shortcuts]);

  const handleKeyDown = useCallback((event: KeyboardEvent) => {
    if (!enabled) return;

    // Don't trigger shortcuts when typing in inputs (unless explicitly allowed)
    const target = event.target as HTMLElement;
    const isInput =
      target.tagName === 'INPUT' ||
      target.tagName === 'TEXTAREA' ||
      target.isContentEditable;

    for (const shortcut of shortcutsRef.current) {
      if (shortcut.enabled === false) continue;

      if (matchesKeyBinding(event, shortcut.key)) {
        // Allow some shortcuts in input fields (like Escape, Cmd+K)
        const allowInInput = ['escape', 'mod+k', 'mod+p'].includes(shortcut.key);

        if (isInput && !allowInInput) continue;

        event.preventDefault();
        event.stopPropagation();
        shortcut.handler(event);
        break;
      }
    }
  }, [enabled]);

  useEffect(() => {
    window.addEventListener('keydown', handleKeyDown);
    return () => window.removeEventListener('keydown', handleKeyDown);
  }, [handleKeyDown]);
}

/**
 * Get default keyboard shortcuts for Hemis
 */
export function getDefaultShortcuts(callbacks: {
  onOpenCommandPalette?: () => void;
  onNewNote?: () => void;
  onSaveNote?: () => void;
  onSearch?: () => void;
  onToggleSidebar?: () => void;
  onToggleTheme?: () => void;
  onFocusEditor?: () => void;
  onShowHelp?: () => void;
  onCloseDialog?: () => void;
  onDeleteNote?: () => void;
  onNextNote?: () => void;
  onPrevNote?: () => void;
}): ShortcutCategory[] {
  return [
    {
      name: 'General',
      shortcuts: [
        {
          key: 'mod+k',
          description: 'Open command palette',
          handler: callbacks.onOpenCommandPalette || (() => {}),
        },
        {
          key: 'mod+p',
          description: 'Quick search',
          handler: callbacks.onSearch || (() => {}),
        },
        {
          key: 'mod+/',
          description: 'Show keyboard shortcuts',
          handler: callbacks.onShowHelp || (() => {}),
        },
        {
          key: 'escape',
          description: 'Close dialog/modal',
          handler: callbacks.onCloseDialog || (() => {}),
        },
      ],
    },
    {
      name: 'Notes',
      shortcuts: [
        {
          key: 'mod+n',
          description: 'Create new note',
          handler: callbacks.onNewNote || (() => {}),
        },
        {
          key: 'mod+s',
          description: 'Save note',
          handler: callbacks.onSaveNote || (() => {}),
        },
        {
          key: 'mod+delete',
          description: 'Delete note',
          handler: callbacks.onDeleteNote || (() => {}),
        },
      ],
    },
    {
      name: 'Navigation',
      shortcuts: [
        {
          key: 'mod+b',
          description: 'Toggle sidebar',
          handler: callbacks.onToggleSidebar || (() => {}),
        },
        {
          key: 'mod+e',
          description: 'Focus editor',
          handler: callbacks.onFocusEditor || (() => {}),
        },
        {
          key: 'mod+j',
          description: 'Next note',
          handler: callbacks.onNextNote || (() => {}),
        },
        {
          key: 'mod+k',
          description: 'Previous note',
          handler: callbacks.onPrevNote || (() => {}),
        },
      ],
    },
    {
      name: 'Appearance',
      shortcuts: [
        {
          key: 'mod+shift+t',
          description: 'Toggle theme',
          handler: callbacks.onToggleTheme || (() => {}),
        },
      ],
    },
  ];
}

/**
 * Format key binding for display
 */
export function formatKeyBinding(binding: KeyBinding): string {
  const isMac = navigator.platform.toUpperCase().indexOf('MAC') >= 0;
  const parts = binding.split('+').map(part => {
    switch (part.toLowerCase()) {
      case 'mod':
        return isMac ? '⌘' : 'Ctrl';
      case 'ctrl':
        return isMac ? '⌃' : 'Ctrl';
      case 'shift':
        return isMac ? '⇧' : 'Shift';
      case 'alt':
        return isMac ? '⌥' : 'Alt';
      case 'meta':
        return isMac ? '⌘' : 'Win';
      case 'escape':
        return 'Esc';
      case 'delete':
        return 'Del';
      default:
        return part.charAt(0).toUpperCase() + part.slice(1);
    }
  });

  return parts.join(isMac ? '' : '+');
}

/**
 * Hook for keyboard shortcuts help overlay
 */
export function useShortcutHelp(categories: ShortcutCategory[]) {
  const [isOpen, setIsOpen] = useState(false);

  const toggle = useCallback(() => {
    setIsOpen(prev => !prev);
  }, []);

  const open = useCallback(() => {
    setIsOpen(true);
  }, []);

  const close = useCallback(() => {
    setIsOpen(false);
  }, []);

  return { isOpen, toggle, open, close, categories };
}
