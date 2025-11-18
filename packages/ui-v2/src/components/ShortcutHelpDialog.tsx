/**
 * Keyboard Shortcuts Help Dialog
 *
 * Shows all available keyboard shortcuts organized by category
 */

import { formatKeyBinding, ShortcutCategory } from '../hooks/useKeyboardShortcuts';

interface ShortcutHelpDialogProps {
  isOpen: boolean;
  onClose: () => void;
  categories: ShortcutCategory[];
}

export function ShortcutHelpDialog({
  isOpen,
  onClose,
  categories,
}: ShortcutHelpDialogProps) {
  if (!isOpen) return null;

  return (
    <div
      className="shortcut-help-overlay"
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
        alignItems: 'center',
        justifyContent: 'center',
        padding: '20px',
      }}
    >
      <div
        className="shortcut-help-dialog"
        onClick={e => e.stopPropagation()}
        style={{
          backgroundColor: 'var(--bg-primary, #ffffff)',
          borderRadius: '12px',
          boxShadow: '0 20px 48px rgba(0, 0, 0, 0.3)',
          width: '100%',
          maxWidth: '800px',
          maxHeight: '80vh',
          display: 'flex',
          flexDirection: 'column',
          overflow: 'hidden',
        }}
      >
        {/* Header */}
        <div
          style={{
            padding: '24px',
            borderBottom: '1px solid var(--border-color, #e5e7eb)',
            display: 'flex',
            alignItems: 'center',
            justifyContent: 'space-between',
          }}
        >
          <h2
            style={{
              margin: 0,
              fontSize: '24px',
              fontWeight: 600,
              color: 'var(--text-primary, #1f2937)',
            }}
          >
            ⌨️ Keyboard Shortcuts
          </h2>
          <button
            onClick={onClose}
            style={{
              background: 'none',
              border: 'none',
              fontSize: '24px',
              cursor: 'pointer',
              padding: '4px 8px',
              color: 'var(--text-secondary, #6b7280)',
            }}
            aria-label="Close"
          >
            ×
          </button>
        </div>

        {/* Content */}
        <div
          style={{
            padding: '24px',
            overflowY: 'auto',
            flex: 1,
          }}
        >
          {categories.map(category => (
            <div key={category.name} style={{ marginBottom: '32px' }}>
              <h3
                style={{
                  fontSize: '14px',
                  fontWeight: 600,
                  textTransform: 'uppercase',
                  letterSpacing: '0.05em',
                  color: 'var(--text-secondary, #6b7280)',
                  marginBottom: '12px',
                }}
              >
                {category.name}
              </h3>

              <div style={{ display: 'grid', gap: '8px' }}>
                {category.shortcuts
                  .filter(s => s.enabled !== false)
                  .map(shortcut => (
                    <div
                      key={shortcut.key}
                      style={{
                        display: 'flex',
                        alignItems: 'center',
                        justifyContent: 'space-between',
                        padding: '12px',
                        backgroundColor: 'var(--bg-secondary, #f9fafb)',
                        borderRadius: '6px',
                      }}
                    >
                      <span
                        style={{
                          color: 'var(--text-primary, #1f2937)',
                          fontSize: '14px',
                        }}
                      >
                        {shortcut.description}
                      </span>

                      <kbd
                        style={{
                          padding: '4px 12px',
                          backgroundColor: 'var(--bg-primary, #ffffff)',
                          border: '1px solid var(--border-color, #e5e7eb)',
                          borderRadius: '4px',
                          fontSize: '13px',
                          fontFamily: 'monospace',
                          color: 'var(--text-secondary, #6b7280)',
                          boxShadow: '0 1px 2px rgba(0, 0, 0, 0.05)',
                        }}
                      >
                        {formatKeyBinding(shortcut.key)}
                      </kbd>
                    </div>
                  ))}
              </div>
            </div>
          ))}
        </div>

        {/* Footer */}
        <div
          style={{
            padding: '16px 24px',
            borderTop: '1px solid var(--border-color, #e5e7eb)',
            backgroundColor: 'var(--bg-secondary, #f9fafb)',
            fontSize: '13px',
            color: 'var(--text-secondary, #6b7280)',
            textAlign: 'center',
          }}
        >
          Press <kbd style={{
            padding: '2px 6px',
            backgroundColor: 'var(--bg-primary, #ffffff)',
            border: '1px solid var(--border-color, #e5e7eb)',
            borderRadius: '3px',
            fontFamily: 'monospace',
          }}>Esc</kbd> or click outside to close
        </div>
      </div>
    </div>
  );
}
