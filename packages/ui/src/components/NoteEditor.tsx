import React, { useState, useRef, useEffect } from 'react';
import type { Note } from '../types/hemis';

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
    <div className="fixed inset-0 bg-black bg-opacity-50 flex items-center justify-center z-50">
      <div className="bg-white rounded-lg shadow-xl max-w-2xl w-full mx-4 max-h-[90vh] overflow-hidden flex flex-col">
        {/* Header */}
        <div className="px-6 py-4 border-b">
          <h2 className="text-xl font-semibold">
            {note?.id ? 'Edit Note' : 'Create Note'}
          </h2>
        </div>

        {/* Form */}
        <form onSubmit={handleSubmit} className="flex-1 overflow-y-auto p-6">
          {/* Title */}
          <div className="mb-4">
            <label className="block text-sm font-medium text-gray-700 mb-2">
              Title
            </label>
            <input
              type="text"
              value={title}
              onChange={(e) => setTitle(e.target.value)}
              className="w-full px-3 py-2 border border-gray-300 rounded-md focus:outline-none focus:ring-2 focus:ring-blue-500"
              placeholder="Note title"
              required
              autoFocus
            />
          </div>

          {/* Content with [[linking]] support */}
          <div className="mb-4 relative">
            <label className="block text-sm font-medium text-gray-700 mb-2">
              Content
              <span className="text-xs text-gray-500 ml-2">
                (Supports Markdown. Type [[ to link to other notes)
              </span>
            </label>
            <textarea
              ref={contentRef}
              value={content}
              onChange={(e) => handleContentChange(e.target.value)}
              className="w-full px-3 py-2 border border-gray-300 rounded-md focus:outline-none focus:ring-2 focus:ring-blue-500 font-mono text-sm"
              rows={10}
              placeholder="Write your note in Markdown..."
              required
            />

            {/* Note link suggestions */}
            {showSuggestions && (
              <div className="absolute bg-white border border-gray-300 rounded-md shadow-lg mt-1 max-h-48 overflow-y-auto z-10">
                {suggestions.map((suggestion) => (
                  <div
                    key={suggestion.id}
                    className="px-4 py-2 hover:bg-blue-50 cursor-pointer text-sm"
                    onClick={() => insertNoteLink(suggestion.id, suggestion.title)}
                  >
                    {suggestion.title}
                  </div>
                ))}
              </div>
            )}
          </div>

          {/* Color picker */}
          <div className="mb-4">
            <label className="block text-sm font-medium text-gray-700 mb-2">
              Color
            </label>
            <div className="flex gap-2">
              {colors.map((c) => (
                <button
                  key={c}
                  type="button"
                  onClick={() => setColor(c)}
                  className={`w-8 h-8 rounded-full border-2 ${
                    color === c ? 'border-gray-800' : 'border-gray-300'
                  } bg-${c}-200`}
                  style={{
                    backgroundColor:
                      c === 'yellow' ? '#fef08a' :
                      c === 'pink' ? '#fbcfe8' :
                      c === 'blue' ? '#bfdbfe' :
                      c === 'green' ? '#bbf7d0' :
                      c === 'purple' ? '#e9d5ff' : '#fef08a',
                  }}
                />
              ))}
            </div>
          </div>

          {/* Tags */}
          <div className="mb-4">
            <label className="block text-sm font-medium text-gray-700 mb-2">
              Tags
              <span className="text-xs text-gray-500 ml-2">
                (Use #tag/subtag for hierarchical tags)
              </span>
            </label>
            <div className="flex gap-2 mb-2">
              <input
                type="text"
                value={tagInput}
                onChange={(e) => setTagInput(e.target.value)}
                onKeyPress={(e) => e.key === 'Enter' && (e.preventDefault(), handleAddTag())}
                className="flex-1 px-3 py-2 border border-gray-300 rounded-md focus:outline-none focus:ring-2 focus:ring-blue-500"
                placeholder="#tag or #tag/subtag"
              />
              <button
                type="button"
                onClick={handleAddTag}
                className="px-4 py-2 bg-gray-200 hover:bg-gray-300 rounded-md text-sm"
              >
                Add
              </button>
            </div>
            <div className="flex flex-wrap gap-2">
              {tags.map((tag) => (
                <span
                  key={tag}
                  className="inline-flex items-center gap-1 px-3 py-1 bg-blue-100 text-blue-800 rounded-full text-sm"
                >
                  {tag}
                  <button
                    type="button"
                    onClick={() => handleRemoveTag(tag)}
                    className="hover:text-blue-900"
                  >
                    ×
                  </button>
                </span>
              ))}
            </div>
          </div>
        </form>

        {/* Footer */}
        <div className="px-6 py-4 border-t flex justify-end gap-2">
          <button
            type="button"
            onClick={onCancel}
            className="px-4 py-2 border border-gray-300 rounded-md hover:bg-gray-50"
          >
            Cancel
          </button>
          <button
            onClick={handleSubmit}
            className="px-4 py-2 bg-blue-600 text-white rounded-md hover:bg-blue-700"
          >
            {note?.id ? 'Update' : 'Create'}
          </button>
        </div>
      </div>
    </div>
  );
};
