import React, { useState } from 'react';
import type { Note as NoteType } from '../types/hemis';
import { processNoteLinks } from '../utils/noteLinks';
import { ChevronDown, ChevronRight, Pencil, Trash2 } from 'lucide-react';
import { cursorColors } from '../theme/cursor';

interface NoteProps {
  note: NoteType;
  onEdit: () => void;
  onDelete: () => void;
  onBacklinkClick?: (noteId: number) => void;
  onNoteLinkClick?: (noteId: number) => void;
  defaultExpanded?: boolean;
}

export const Note: React.FC<NoteProps> = ({
  note,
  onEdit,
  onDelete,
  onBacklinkClick,
  onNoteLinkClick,
  defaultExpanded = false,
}) => {
  const [isExpanded, setIsExpanded] = useState(defaultExpanded);
  const accentColors: Record<string, string> = {
    yellow: '#F1B467',
    pink: '#E34671',
    blue: '#88C0D0',
    green: '#3FA266',
    purple: '#B48EAD',
  };
  const accent = accentColors[note.color] || accentColors.yellow;

  // Process note links in content
  const contentWithLinks = onNoteLinkClick
    ? processNoteLinks(note.content, onNoteLinkClick)
    : [note.content];

  return (
    <div
      className="border rounded-md shadow-sm overflow-hidden"
      style={{
        borderColor: cursorColors.border,
        backgroundColor: cursorColors.sidebarBg,
        boxShadow: '0 6px 18px rgba(0, 0, 0, 0.25)',
      }}
    >
      <div
        className="flex items-center justify-between px-3 py-2 relative"
        style={{
          backgroundColor: cursorColors.panelBg,
          borderBottom: `1px solid ${cursorColors.border}`,
        }}
      >
        <span className="absolute left-0 top-0 bottom-0 w-[3px]" style={{ backgroundColor: accent }} />
        <h3 className="font-semibold text-sm flex-1 truncate" style={{ color: cursorColors.textPrimary, paddingLeft: 6 }}>
          {note.title}
        </h3>
        <div className="flex gap-1 ml-2">
          <button
            className="p-1 rounded transition-colors"
            style={{ color: cursorColors.textMuted }}
            onClick={() => setIsExpanded(!isExpanded)}
            title={isExpanded ? 'Collapse' : 'Expand'}
          >
            {isExpanded ? <ChevronDown className="w-4 h-4" /> : <ChevronRight className="w-4 h-4" />}
          </button>
          <button
            className="p-1 rounded transition-colors"
            style={{ color: cursorColors.textMuted }}
            onClick={onEdit}
            title="Edit note"
          >
            <Pencil className="w-4 h-4" />
          </button>
          <button
            className="p-1 rounded transition-colors"
            style={{ color: cursorColors.error }}
            onClick={onDelete}
            title="Delete note"
          >
            <Trash2 className="w-4 h-4" />
          </button>
        </div>
      </div>

      {isExpanded && (
        <>
          <div className="p-3 text-sm" style={{ color: cursorColors.textPrimary }}>
            {contentWithLinks.map((part, idx) => (
              <React.Fragment key={idx}>{part}</React.Fragment>
            ))}
          </div>

          <div
            className="px-3 py-2 text-xs flex gap-3 items-center border-t"
            style={{ color: cursorColors.textSecondary, borderColor: cursorColors.border, backgroundColor: cursorColors.panelBg }}
          >
            {note.position && (
              <div>Line {note.position.line}</div>
            )}
            {note.filePath && (
              <div className="truncate" title={note.filePath}>
                {note.filePath.split('/').pop()}
              </div>
            )}
          </div>

          {note.tags && note.tags.length > 0 && (
            <div
              className="px-3 py-2 border-t flex flex-wrap gap-1"
              style={{ borderColor: cursorColors.border, backgroundColor: cursorColors.panelBg }}
            >
              {note.tags.map((tag) => (
                <span
                  key={tag}
                  className="text-xs px-2 py-0.5 rounded-full border"
                  style={{
                    backgroundColor: cursorColors.inputBg,
                    color: cursorColors.textPrimary,
                    borderColor: cursorColors.border,
                  }}
                >
                  #{tag}
                </span>
              ))}
            </div>
          )}

          {note.backlinks && note.backlinks.length > 0 && (
            <div
              className="border-t"
              style={{ borderColor: cursorColors.border, backgroundColor: cursorColors.panelBg }}
            >
              <div className="px-3 py-2">
                <div className="text-xs font-medium mb-2" style={{ color: cursorColors.textPrimary }}>
                  {note.backlinks.length} {note.backlinks.length === 1 ? 'backlink' : 'backlinks'}
                </div>
                <div className="space-y-1">
                  {note.backlinks.map((backlink) => (
                    <button
                      key={backlink.id}
                      onClick={() => onBacklinkClick?.(backlink.id)}
                      className="w-full text-left px-2 py-1 text-xs rounded border transition-colors truncate"
                      style={{
                        backgroundColor: cursorColors.inputBg,
                        color: cursorColors.textPrimary,
                        borderColor: cursorColors.border,
                      }}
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
