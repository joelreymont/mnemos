import React from 'react';
import { Link as LinkIcon } from 'lucide-react';
import { cursorColors } from '../theme/cursor';

/**
 * Parse note link from format: [[Note Title]id://123]
 * Returns { title, noteId } or null if not a note link
 */
export function parseNoteLink(text: string): { title: string; noteId: number } | null {
  const match = text.match(/^\[\[(.*?)\]id:\/\/(\d+)\]$/);
  if (!match) return null;

  return {
    title: match[1],
    noteId: parseInt(match[2], 10),
  };
}

/**
 * Process note content to replace note links with clickable components
 */
export function processNoteLinks(
  content: string,
  onLinkClick: (noteId: number) => void
): React.ReactNode[] {
  // Match [[Note Title]id://123] pattern
  const linkPattern = /\[\[(.*?)\]id:\/\/(\d+)\]/g;
  const parts: React.ReactNode[] = [];
  let lastIndex = 0;
  let match;

  while ((match = linkPattern.exec(content)) !== null) {
    // Add text before the link
    if (match.index > lastIndex) {
      parts.push(content.substring(lastIndex, match.index));
    }

    // Add the link component
    const title = match[1];
    const noteId = parseInt(match[2], 10);

    parts.push(
      <button
        key={`link-${noteId}-${match.index}`}
        onClick={(e) => {
          e.stopPropagation();
          onLinkClick(noteId);
        }}
        className="inline-flex items-center gap-1 px-2 py-0.5 mx-0.5 rounded border text-sm font-medium transition-colors cursor-pointer"
        title={`Navigate to: ${title}`}
        style={{
          backgroundColor: cursorColors.inputBg,
          color: cursorColors.textPrimary,
          borderColor: cursorColors.border,
        }}
        onMouseEnter={(ev) => {
          ev.currentTarget.style.backgroundColor = cursorColors.listHover;
        }}
        onMouseLeave={(ev) => {
          ev.currentTarget.style.backgroundColor = cursorColors.inputBg;
        }}
      >
        <LinkIcon className="w-3 h-3" style={{ color: cursorColors.textMuted }} />
        <span>{title}</span>
      </button>
    );

    lastIndex = match.index + match[0].length;
  }

  // Add remaining text
  if (lastIndex < content.length) {
    parts.push(content.substring(lastIndex));
  }

  return parts.length > 0 ? parts : [content];
}
