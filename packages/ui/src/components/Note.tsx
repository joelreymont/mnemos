import React, { useState } from 'react';
import ReactMarkdown from 'react-markdown';
import remarkGfm from 'remark-gfm';
import type { Note as NoteType } from '../types/hemis';
import { processNoteLinks } from '../utils/noteLinks';

interface NoteProps {
  note: NoteType;
  onEdit: () => void;
  onDelete: () => void;
  onBacklinkClick?: (noteId: number) => void;
  onNoteLinkClick?: (noteId: number) => void;
  defaultExpanded?: boolean;
}

const NOTE_COLORS = {
  yellow: 'bg-yellow-50 border-yellow-300',
  pink: 'bg-pink-50 border-pink-300',
  blue: 'bg-blue-50 border-blue-300',
  green: 'bg-green-50 border-green-300',
  purple: 'bg-purple-50 border-purple-300',
};

export const Note: React.FC<NoteProps> = ({
  note,
  onEdit,
  onDelete,
  onBacklinkClick,
  onNoteLinkClick,
  defaultExpanded = false,
}) => {
  const [isExpanded, setIsExpanded] = useState(defaultExpanded);
  const colorClass = NOTE_COLORS[note.color] || NOTE_COLORS.yellow;

  // Process note links in content
  const contentWithLinks = onNoteLinkClick
    ? processNoteLinks(note.content, onNoteLinkClick)
    : [note.content];

  return (
    <div className={`border-2 rounded ${colorClass} overflow-hidden`}>
      {/* Note header */}
      <div className="flex items-center justify-between p-3 bg-white bg-opacity-40">
        <h3 className="font-semibold text-sm flex-1 truncate">{note.title}</h3>
        <div className="flex gap-2 ml-2">
          <button
            className="text-gray-600 hover:text-gray-800 text-xs"
            onClick={() => setIsExpanded(!isExpanded)}
            title={isExpanded ? 'Collapse' : 'Expand'}
          >
            {isExpanded ? '▼' : '▶'}
          </button>
          <button
            className="text-blue-600 hover:text-blue-800 text-xs"
            onClick={onEdit}
            title="Edit note"
          >
            ✎
          </button>
          <button
            className="text-red-600 hover:text-red-800 text-xs"
            onClick={onDelete}
            title="Delete note"
          >
            ×
          </button>
        </div>
      </div>

      {/* Expanded content */}
      {isExpanded && (
        <>
          {/* Note content */}
          <div className="p-3 text-sm border-t border-gray-200">
            {contentWithLinks.map((part, idx) => (
              <React.Fragment key={idx}>{part}</React.Fragment>
            ))}
          </div>

          {/* Note metadata */}
          <div className="px-3 py-2 text-xs text-gray-600 border-t border-gray-200 bg-white bg-opacity-20">
            {note.position && (
              <div>Line {note.position.line}</div>
            )}
            {note.filePath && (
              <div className="truncate" title={note.filePath}>
                {note.filePath.split('/').pop()}
              </div>
            )}
          </div>

          {/* Tags */}
          {note.tags && note.tags.length > 0 && (
            <div className="px-3 py-2 border-t border-gray-200 flex flex-wrap gap-1 bg-white bg-opacity-20">
              {note.tags.map((tag) => (
                <span
                  key={tag}
                  className="text-xs px-2 py-0.5 bg-white rounded-full text-gray-700 border border-gray-300"
                >
                  #{tag}
                </span>
              ))}
            </div>
          )}

          {/* Backlinks */}
          {note.backlinks && note.backlinks.length > 0 && (
            <div className="border-t border-gray-200 bg-white bg-opacity-20">
              <div className="px-3 py-2">
                <div className="text-xs font-medium text-gray-700 mb-2">
                  🔗 {note.backlinks.length} {note.backlinks.length === 1 ? 'backlink' : 'backlinks'}
                </div>
                <div className="space-y-1">
                  {note.backlinks.map((backlink) => (
                    <button
                      key={backlink.id}
                      onClick={() => onBacklinkClick?.(backlink.id)}
                      className="w-full text-left px-2 py-1 text-xs bg-white hover:bg-blue-50 rounded border border-gray-200 hover:border-blue-300 transition-colors truncate"
                      title={backlink.title}
                    >
                      {backlink.title}
                    </button>
                  ))}
                </div>
              </div>
            </div>
          )}
        </>
      )}
    </div>
  );
};
