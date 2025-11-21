import React, { useState, useEffect, useRef } from 'react';
import type { Note } from '../types/hemis';

interface SearchModalProps {
  isOpen: boolean;
  onClose: () => void;
  onSearch: (query: string) => Promise<Note[]>;
  onSelectNote: (note: Note) => void;
}

export const SearchModal: React.FC<SearchModalProps> = ({
  isOpen,
  onClose,
  onSearch,
  onSelectNote,
}) => {
  const [query, setQuery] = useState('');
  const [results, setResults] = useState<Note[]>([]);
  const [loading, setLoading] = useState(false);
  const [selectedIndex, setSelectedIndex] = useState(0);
  const inputRef = useRef<HTMLInputElement>(null);

  // Focus input when modal opens
  useEffect(() => {
    if (isOpen && inputRef.current) {
      inputRef.current.focus();
      setQuery('');
      setResults([]);
      setSelectedIndex(0);
    }
  }, [isOpen]);

  // Handle search
  useEffect(() => {
    if (!query.trim()) {
      setResults([]);
      return;
    }

    const searchTimeout = setTimeout(async () => {
      setLoading(true);
      try {
        const searchResults = await onSearch(query);
        setResults(searchResults);
        setSelectedIndex(0);
      } catch (error) {
        console.error('Search error:', error);
        setResults([]);
      } finally {
        setLoading(false);
      }
    }, 300); // Debounce 300ms

    return () => clearTimeout(searchTimeout);
  }, [query, onSearch]);

  // Handle keyboard navigation
  const handleKeyDown = (e: React.KeyboardEvent) => {
    if (e.key === 'Escape') {
      onClose();
    } else if (e.key === 'ArrowDown') {
      e.preventDefault();
      setSelectedIndex((prev) => Math.min(prev + 1, results.length - 1));
    } else if (e.key === 'ArrowUp') {
      e.preventDefault();
      setSelectedIndex((prev) => Math.max(prev - 1, 0));
    } else if (e.key === 'Enter' && results[selectedIndex]) {
      e.preventDefault();
      onSelectNote(results[selectedIndex]);
      onClose();
    }
  };

  if (!isOpen) return null;

  return (
    <div
      className="fixed inset-0 bg-black bg-opacity-50 flex items-start justify-center pt-20 z-50"
      onClick={onClose}
    >
      <div
        className="bg-white rounded-lg shadow-2xl w-full max-w-2xl mx-4"
        onClick={(e) => e.stopPropagation()}
      >
        {/* Search Input */}
        <div className="border-b p-4">
          <input
            ref={inputRef}
            type="text"
            value={query}
            onChange={(e) => setQuery(e.target.value)}
            onKeyDown={handleKeyDown}
            placeholder="Search notes by title or content..."
            className="w-full px-4 py-3 text-lg border-0 focus:outline-none focus:ring-0"
          />
        </div>

        {/* Results */}
        <div className="max-h-96 overflow-y-auto">
          {loading ? (
            <div className="p-8 text-center text-gray-500">
              <div className="animate-spin inline-block w-6 h-6 border-2 border-gray-300 border-t-blue-500 rounded-full"></div>
              <p className="mt-2">Searching...</p>
            </div>
          ) : results.length === 0 ? (
            <div className="p-8 text-center text-gray-500">
              {query.trim() ? (
                <>
                  <p className="text-lg mb-2">No results found</p>
                  <p className="text-sm">Try a different search term</p>
                </>
              ) : (
                <>
                  <p className="text-lg mb-2">Search your notes</p>
                  <p className="text-sm">Start typing to search by title or content</p>
                </>
              )}
            </div>
          ) : (
            <div className="divide-y">
              {results.map((note, index) => (
                <div
                  key={note.id}
                  className={`p-4 cursor-pointer transition-colors ${
                    index === selectedIndex
                      ? 'bg-blue-50 border-l-4 border-blue-500'
                      : 'hover:bg-gray-50'
                  }`}
                  onClick={() => {
                    onSelectNote(note);
                    onClose();
                  }}
                  onMouseEnter={() => setSelectedIndex(index)}
                >
                  <div className="flex items-start gap-3">
                    {/* Color indicator */}
                    <div
                      className={`w-3 h-3 rounded-full mt-1 flex-shrink-0 ${
                        {
                          yellow: 'bg-yellow-400',
                          pink: 'bg-pink-400',
                          blue: 'bg-blue-400',
                          green: 'bg-green-400',
                          purple: 'bg-purple-400',
                        }[note.color]
                      }`}
                    />
                    <div className="flex-1 min-w-0">
                      <h3 className="font-semibold text-gray-900 truncate">
                        {note.title}
                      </h3>
                      <p className="text-sm text-gray-600 line-clamp-2 mt-1">
                        {note.content}
                      </p>
                      <div className="flex items-center gap-2 mt-2 text-xs text-gray-500">
                        <span>{note.filePath.split('/').pop()}</span>
                        {note.position && (
                          <>
                            <span>•</span>
                            <span>Line {note.position.line}</span>
                          </>
                        )}
                        {note.tags && note.tags.length > 0 && (
                          <>
                            <span>•</span>
                            <span>{note.tags.join(', ')}</span>
                          </>
                        )}
                      </div>
                    </div>
                  </div>
                </div>
              ))}
            </div>
          )}
        </div>

        {/* Footer with hints */}
        <div className="border-t p-3 bg-gray-50 text-xs text-gray-600 flex items-center justify-between">
          <div className="flex items-center gap-4">
            <span>
              <kbd className="px-2 py-1 bg-white border rounded shadow-sm">↑↓</kbd> Navigate
            </span>
            <span>
              <kbd className="px-2 py-1 bg-white border rounded shadow-sm">Enter</kbd> Select
            </span>
            <span>
              <kbd className="px-2 py-1 bg-white border rounded shadow-sm">Esc</kbd> Close
            </span>
          </div>
          {results.length > 0 && (
            <span className="text-gray-500">{results.length} results</span>
          )}
        </div>
      </div>
    </div>
  );
};
