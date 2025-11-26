import React, { useState, useRef, useEffect } from 'react';
import type { Note } from '../types/hemis';
import { cursorColors } from '../theme/cursor';
import { X as CloseIcon } from 'lucide-react';

interface NoteEditorProps {
  note?: Partial<Note>;
  onSave: (note: Partial<Note>) => void;
  onCancel: () => void;
  suggestedPosition?: { line: number; column: number };
  onSearchNotes?: (query: string) => Promise<Note[]>;
}

export const NoteEditor: React.FC<NoteEditorProps> = ({
  note,
  onSave,
  onCancel,
  onSearchNotes,
}) => {
  const [title, setTitle] = useState(note?.title || '');
  const [content, setContent] = useState(note?.content || '');
  const [color, setColor] = useState<'yellow' | 'pink' | 'blue' | 'green' | 'purple'>(note?.color || 'yellow');
  const [tags, setTags] = useState<string[]>(note?.tags || []);
  const [tagInput, setTagInput] = useState('');

  // Auto-complete state for [[note linking]]
  const [showSuggestions, setShowSuggestions] = useState(false);
  const [suggestions, setSuggestions] = useState<Note[]>([]);
  const [suggestionQuery, setSuggestionQuery] = useState('');
  const [cursorPos, setCursorPos] = useState(0);
  const contentRef = useRef<HTMLTextAreaElement>(null);

  const colors: Array<'yellow' | 'pink' | 'blue' | 'green' | 'purple'> = ['yellow', 'pink', 'blue', 'green', 'purple'];

  // Handle [[ detection for note linking
  const handleContentChange = async (value: string) => {
    setContent(value);

    // Check for [[ pattern for note linking
    const cursorPosition = contentRef.current?.selectionStart || 0;
    const textBeforeCursor = value.slice(0, cursorPosition);
    const linkMatch = textBeforeCursor.match(/\[\[([^\]]*?)$/);

    if (linkMatch && onSearchNotes) {
      const query = linkMatch[1];
      setSuggestionQuery(query);
      setCursorPos(cursorPosition);

      // Search for matching notes
      const results = await onSearchNotes(query);
      setSuggestions(results);
      setShowSuggestions(results.length > 0);
    } else {
      setShowSuggestions(false);
    }
  };

  // Insert note link
  const insertNoteLink = (noteId: number, noteTitle: string) => {
    const beforeCursor = content.slice(0, cursorPos);
    const afterCursor = content.slice(cursorPos);

    // Remove the [[ and partial text
    const beforeLink = beforeCursor.replace(/\[\[([^\]]*?)$/, '');
    const link = `[[${noteTitle}]id://${noteId}]]`;

    const newContent = beforeLink + link + afterCursor;
    setContent(newContent);
    setShowSuggestions(false);

    // Focus back on textarea
    setTimeout(() => {
      if (contentRef.current) {
        contentRef.current.focus();
        const newPos = beforeLink.length + link.length;
        contentRef.current.setSelectionRange(newPos, newPos);
      }
    }, 0);
  };

  const handleAddTag = () => {
    if (tagInput.trim() && !tags.includes(tagInput.trim())) {
      setTags([...tags, tagInput.trim()]);
      setTagInput('');
    }
  };

  const handleRemoveTag = (tag: string) => {
    setTags(tags.filter((t) => t !== tag));
  };

  const handleSubmit = (e: React.FormEvent) => {
    e.preventDefault();
    onSave({
      ...note,
      title: title.trim(),
      content: content.trim(),
      color,
      tags,
    });
  };

  return (
    <div
      className="fixed inset-0 flex items-center justify-center z-50"
      style={{ backgroundColor: 'rgba(0, 0, 0, 0.55)', backdropFilter: 'blur(6px)' }}
    >
      <div
        className="rounded-lg shadow-2xl max-w-2xl w-full mx-4 max-h-[90vh] overflow-hidden flex flex-col border"
        style={{ backgroundColor: cursorColors.panelBg, borderColor: cursorColors.border, color: cursorColors.textPrimary }}
      >
        <div
          className="px-6 py-4 border-b flex items-center justify-between"
          style={{ borderColor: cursorColors.border, backgroundColor: cursorColors.titleBarBg }}
        >
          <h2 className="text-xl font-semibold">
            {note?.id ? 'Edit Note' : 'Create Note'}
          </h2>
          <button
            type="button"
            onClick={onCancel}
            className="p-2 rounded transition-colors"
            style={{ color: cursorColors.textMuted }}
            title="Close"
          >
            <CloseIcon className="w-4 h-4" />
          </button>
        </div>

        <form onSubmit={handleSubmit} className="flex-1 overflow-y-auto p-6 space-y-4">
          <div>
            <label className="block text-sm font-medium mb-2" style={{ color: cursorColors.textSecondary }}>
              Title
            </label>
            <input
              type="text"
              value={title}
              onChange={(e) => setTitle(e.target.value)}
              className="w-full px-3 py-2 rounded-md focus:outline-none"
              style={{
                backgroundColor: cursorColors.inputBg,
                color: cursorColors.textPrimary,
                border: `1px solid ${cursorColors.border}`,
              }}
              placeholder="Note title"
              required
              autoFocus
            />
          </div>

          <div className="relative">
            <label className="block text-sm font-medium mb-2" style={{ color: cursorColors.textSecondary }}>
              Content
              <span className="text-xs ml-2" style={{ color: cursorColors.textMuted }}>
                (Markdown + [[note linking]])
              </span>
            </label>
            <textarea
              ref={contentRef}
              value={content}
              onChange={(e) => handleContentChange(e.target.value)}
              className="w-full px-3 py-2 rounded-md font-mono text-sm focus:outline-none"
              style={{
                backgroundColor: cursorColors.inputBg,
                color: cursorColors.textPrimary,
                border: `1px solid ${cursorColors.border}`,
              }}
              rows={10}
              placeholder="Write your note in Markdown..."
              required
            />

            {showSuggestions && (
              <div
                className="absolute rounded-md shadow-lg mt-1 max-h-48 overflow-y-auto z-10 w-full"
                style={{
                  backgroundColor: cursorColors.sidebarBg,
                  border: `1px solid ${cursorColors.border}`,
                }}
              >
                {suggestions.map((suggestion) => (
                  <div
                    key={suggestion.id}
                    className="px-4 py-2 text-sm cursor-pointer"
                    style={{ color: cursorColors.textPrimary }}
                    onClick={() => insertNoteLink(suggestion.id, suggestion.title)}
                    onMouseEnter={(e) => (e.currentTarget.style.backgroundColor = cursorColors.listHover)}
                    onMouseLeave={(e) => (e.currentTarget.style.backgroundColor = 'transparent')}
                  >
                    {suggestion.title}
                  </div>
                ))}
              </div>
            )}
          </div>

          <div>
            <label className="block text-sm font-medium mb-2" style={{ color: cursorColors.textSecondary }}>
              Color
            </label>
            <div className="flex gap-2">
              {colors.map((c) => (
                <button
                  key={c}
                  type="button"
                  onClick={() => setColor(c)}
                  className="w-8 h-8 rounded-full border-2"
                  style={{
                    borderColor: color === c ? cursorColors.accent : cursorColors.border,
                    backgroundColor:
                      c === 'yellow' ? '#f1b467' :
                      c === 'pink' ? '#e34671' :
                      c === 'blue' ? '#88c0d0' :
                      c === 'green' ? '#3fa266' :
                      '#b48ead',
                    boxShadow: color === c ? '0 0 0 2px rgba(136, 192, 208, 0.35)' : 'none',
                  }}
                  aria-label={`Select ${c} note color`}
                />
              ))}
            </div>
          </div>

          <div>
            <label className="block text-sm font-medium mb-2" style={{ color: cursorColors.textSecondary }}>
              Tags
              <span className="text-xs ml-2" style={{ color: cursorColors.textMuted }}>
                (Use #tag/subtag for hierarchy)
              </span>
            </label>
            <div className="flex gap-2 mb-2">
              <input
                type="text"
                value={tagInput}
                onChange={(e) => setTagInput(e.target.value)}
                onKeyPress={(e) => e.key === 'Enter' && (e.preventDefault(), handleAddTag())}
                className="flex-1 px-3 py-2 rounded-md focus:outline-none"
                style={{
                  backgroundColor: cursorColors.inputBg,
                  color: cursorColors.textPrimary,
                  border: `1px solid ${cursorColors.border}`,
                }}
                placeholder="#tag or #tag/subtag"
              />
              <button
                type="button"
                onClick={handleAddTag}
                className="px-4 py-2 rounded-md text-sm"
                style={{
                  backgroundColor: cursorColors.listActive,
                  color: cursorColors.textPrimary,
                  border: `1px solid ${cursorColors.border}`,
                }}
              >
                Add
              </button>
            </div>
            <div className="flex flex-wrap gap-2">
              {tags.map((tag) => (
                <span
                  key={tag}
                  className="inline-flex items-center gap-1 px-3 py-1 rounded-full text-sm border"
                  style={{
                    backgroundColor: cursorColors.inputBg,
                    color: cursorColors.textPrimary,
                    borderColor: cursorColors.border,
                  }}
                >
                  {tag}
                  <button
                    type="button"
                    onClick={() => handleRemoveTag(tag)}
                    className="p-0.5 rounded"
                    style={{ color: cursorColors.textMuted }}
                  >
                    <CloseIcon className="w-3 h-3" />
                  </button>
                </span>
              ))}
            </div>
          </div>
        </form>

        <div
          className="px-6 py-4 border-t flex justify-end gap-2"
          style={{ borderColor: cursorColors.border, backgroundColor: cursorColors.panelBg }}
        >
          <button
            type="button"
            onClick={onCancel}
            className="px-4 py-2 rounded-md border"
            style={{
              borderColor: cursorColors.border,
              color: cursorColors.textPrimary,
              backgroundColor: 'transparent',
            }}
          >
            Cancel
          </button>
          <button
            type="submit"
            className="px-4 py-2 rounded-md"
            style={{
              backgroundColor: cursorColors.accent,
              color: '#141414',
              border: `1px solid ${cursorColors.accent}`,
            }}
          >
            {note?.id ? 'Update' : 'Create'}
          </button>
        </div>
      </div>
    </div>
  );
};
