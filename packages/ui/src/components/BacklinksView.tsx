import React from 'react';
import type { Note } from '../types/hemis';

interface BacklinksViewProps {
  note: Note;
  onBacklinkClick: (noteId: number) => void;
}

export const BacklinksView: React.FC<BacklinksViewProps> = ({ note, onBacklinkClick }) => {
  const backlinks = note.backlinks || [];

  if (backlinks.length === 0) {
    return (
      <div className="p-4 text-center">
        <div className="text-gray-400 text-sm">No backlinks</div>
        <div className="text-gray-500 text-xs mt-1">
          No notes link to this one yet
        </div>
      </div>
    );
  }

  return (
    <div className="p-4">
      <div className="text-sm font-medium text-gray-700 mb-3">
        {backlinks.length} {backlinks.length === 1 ? 'note' : 'notes'} linking here
      </div>
      <div className="space-y-2">
        {backlinks.map((backlink) => (
          <button
            key={backlink.id}
            onClick={() => onBacklinkClick(backlink.id)}
            className="w-full text-left px-3 py-2 bg-gray-50 hover:bg-blue-50 rounded border border-gray-200 hover:border-blue-300 transition-colors"
          >
            <div className="flex items-center gap-2">
              <span className="text-xs">🔗</span>
              <span className="text-sm text-gray-800 truncate">
                {backlink.title}
              </span>
            </div>
          </button>
        ))}
      </div>
    </div>
  );
};
