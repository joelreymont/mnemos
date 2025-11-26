import React from 'react';
import type { Note } from '../types/hemis';
import { Link as LinkIcon } from 'lucide-react';
import { cursorColors } from '../theme/cursor';

interface BacklinksViewProps {
  note: Note;
  onBacklinkClick: (noteId: number) => void;
}

export const BacklinksView: React.FC<BacklinksViewProps> = ({ note, onBacklinkClick }) => {
  const backlinks = note.backlinks || [];

  if (backlinks.length === 0) {
    return (
      <div className="p-4 text-center" style={{ color: cursorColors.textSecondary }}>
        <div className="text-sm" style={{ color: cursorColors.textMuted }}>No backlinks</div>
        <div className="text-xs mt-1" style={{ color: cursorColors.textSecondary }}>
          No notes link to this one yet
        </div>
      </div>
    );
  }

  return (
    <div className="p-4">
      <div className="text-sm font-medium mb-3" style={{ color: cursorColors.textPrimary }}>
        {backlinks.length} {backlinks.length === 1 ? 'note' : 'notes'} linking here
      </div>
      <div className="space-y-2">
        {backlinks.map((backlink) => (
          <button
            key={backlink.id}
            onClick={() => onBacklinkClick(backlink.id)}
            className="w-full text-left px-3 py-2 rounded border transition-colors flex items-center gap-2"
            style={{
              backgroundColor: cursorColors.inputBg,
              borderColor: cursorColors.border,
              color: cursorColors.textPrimary,
            }}
          >
            <LinkIcon className="w-4 h-4" style={{ color: cursorColors.textMuted }} />
            <span className="text-sm truncate">
              {backlink.title}
            </span>
          </button>
        ))}
      </div>
    </div>
  );
};
