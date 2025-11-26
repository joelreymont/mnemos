import React, { useRef, useState, useEffect } from 'react';
import Editor, { loader } from '@monaco-editor/react';
import { FileCode, X } from 'lucide-react';
import { cn } from '../lib/utils';
import { cursorColors } from '../theme/cursor';

// Configure Monaco to use VS Code themes
loader.init().then(monaco => {
  // VS Code Dark+ inspired theme
  monaco.editor.defineTheme('hemis-dark', {
    base: 'vs-dark',
    inherit: true,
    rules: [
      { token: 'comment', foreground: 'E4E4E45E' },
      { token: 'keyword', foreground: '81A1C1' },
      { token: 'string', foreground: 'E394DC' },
      { token: 'number', foreground: 'EBC88D' },
      { token: 'type', foreground: '87C3FF' },
      { token: 'function', foreground: 'EFB080' },
      { token: 'variable', foreground: 'E4E4E4EB' },
    ],
    colors: {
      'editor.background': cursorColors.editorBg,
      'editor.foreground': cursorColors.textPrimary,
      'editor.lineHighlightBackground': cursorColors.lineHighlight,
      'editor.selectionBackground': cursorColors.selection,
      'editor.selectionHighlightBackground': cursorColors.selectionHighlight,
      'editorCursor.foreground': cursorColors.textPrimary,
      'editorLineNumber.foreground': cursorColors.lineNumber,
      'editorLineNumber.activeForeground': cursorColors.lineNumberActive,
      'editor.selectionHighlightBorder': cursorColors.selectionHighlight,
      'editorIndentGuide.background': cursorColors.border,
      'editorIndentGuide.activeBackground': cursorColors.borderLight,
      'editorGutter.background': cursorColors.gutterBg,
      'scrollbarSlider.background': '#E4E4E411',
      'scrollbarSlider.hoverBackground': '#E4E4E41E',
      'scrollbarSlider.activeBackground': '#E4E4E41E',
      'editorGroupHeader.tabsBackground': cursorColors.titleBarBg,
      'tab.activeBackground': cursorColors.tabActive,
      'tab.inactiveBackground': cursorColors.tabInactive,
      'tab.border': cursorColors.border,
    }
  });

  monaco.editor.defineTheme('hemis-light', {
    base: 'vs',
    inherit: true,
    rules: [],
    colors: {
      'editor.background': '#FFFFFF',
      'editor.foreground': '#000000',
      'editor.lineHighlightBackground': '#F5F5F5',
      'editorLineNumber.foreground': '#237893',
      'editorGutter.background': '#F8F8F8',
    }
  });
});

interface Note {
  id: number;
  title: string;
  content: string;
  color: string;
  position?: { line: number; column: number };
}

interface CodeViewerProps {
  file?: {
    filePath: string;
    content: string;
    language: string;
  };
  notes?: Note[];
  onASTNodeSelect?: (node: any) => void;
  onNoteClick?: (noteId: number) => void;
  darkMode?: boolean;
}

export const CodeViewer: React.FC<CodeViewerProps> = ({
  file,
  notes = [],
  onASTNodeSelect,
  onNoteClick,
  darkMode = true, // Default to dark mode for VS Code feel
}) => {
  const editorRef = useRef<any>(null);
  const notesRef = useRef(notes);
  const [lineNotePositions, setLineNotePositions] = useState<
    Map<number, { top: number; left: number; notes: Note[] }>
  >(new Map());
  const [expandedLine, setExpandedLine] = useState<number | null>(null);

  // Get file name from path
  const getFileName = (path: string) => {
    return path.split('/').pop() || path;
  };

  // Get file icon color based on extension
  const getFileIconColor = (filename: string) => {
    const ext = filename.split('.').pop()?.toLowerCase();
    switch (ext) {
      case 'ts':
      case 'tsx':
        return 'text-blue-400';
      case 'js':
      case 'jsx':
        return 'text-yellow-400';
      case 'json':
        return 'text-yellow-500';
      case 'css':
      case 'scss':
        return 'text-purple-400';
      case 'html':
        return 'text-orange-400';
      case 'md':
        return 'text-gray-400';
      case 'lisp':
        return 'text-red-400';
      default:
        return 'text-gray-400';
    }
  };

  // Calculate note positions grouped by line for collapsed and expanded rendering
  const calculateNotePositions = (editor: any) => {
    const lineMap = new Map<number, { top: number; left: number; notes: Note[] }>();
    const currentNotes = notesRef.current;

    if (!editor || currentNotes.length === 0) {
      return lineMap;
    }

    const scrollTop = editor.getScrollTop();
    const layoutInfo = editor.getLayoutInfo();
    const notesByLine = new Map<number, Note[]>();

    currentNotes.forEach((note) => {
      if (note.position?.line) {
        const line = note.position.line;
        if (!notesByLine.has(line)) {
          notesByLine.set(line, []);
        }
        notesByLine.get(line)!.push(note);
      }
    });

    notesByLine.forEach((lineNotes, line) => {
      lineNotes.sort((a, b) => a.id - b.id);
      try {
        const lineTop = editor.getTopForLineNumber(line);
        const baseTop = Math.max(6, lineTop - scrollTop + 2);
        const baseLeft = Math.max(12, layoutInfo.contentLeft - 22);
        lineMap.set(line, { top: baseTop, left: baseLeft, notes: lineNotes });
      } catch (e) {
        console.error('Error positioning notes for line', line, e);
      }
    });

    return lineMap;
  };

  useEffect(() => {
    notesRef.current = notes;
    if (!editorRef.current) return;
    setLineNotePositions(calculateNotePositions(editorRef.current));
  }, [notes, file]);

  useEffect(() => {
    setExpandedLine(null);
  }, [file?.filePath]);

  const handleEditorDidMount = (editor: any) => {
    editorRef.current = editor;
    setLineNotePositions(calculateNotePositions(editor));

    editor.onDidChangeCursorPosition((e: any) => {
      const position = e.position;
      const model = editor.getModel();
      if (model && onASTNodeSelect) {
        const offset = model.getOffsetAt(position);
        onASTNodeSelect({ line: position.lineNumber, column: position.column, offset });
      }
    });

    editor.onDidScrollChange(() => {
      setLineNotePositions(calculateNotePositions(editor));
    });
  };

  const notePalette: Record<string, { marker: string; border: string; card: string }> = {
    yellow: { marker: '#F1B467', border: '#D2943E', card: '#22180D' },
    pink: { marker: '#E34671', border: '#B80049', card: '#24101A' },
    blue: { marker: '#88C0D0', border: '#81A1C1', card: '#122026' },
    green: { marker: '#3FA266', border: '#2E804F', card: '#0F1F16' },
    purple: { marker: '#B48EAD', border: '#8F6F8A', card: '#1B1621' },
  };

  const getNotePalette = (color: string) => notePalette[color] || notePalette.yellow;

  if (!file) {
    return (
      <div
        className="flex items-center justify-center h-full"
        style={{ backgroundColor: cursorColors.editorBg, color: cursorColors.textSecondary }}
      >
        <div className="text-center">
          <FileCode className="w-16 h-16 mx-auto mb-4" style={{ color: cursorColors.textMuted, opacity: 0.4 }} />
          <p className="text-lg mb-2" style={{ color: cursorColors.textPrimary }}>No file selected</p>
          <p className="text-sm" style={{ color: cursorColors.textSecondary }}>Select a file from the explorer to view its contents</p>
        </div>
      </div>
    );
  }

  return (
    <div
      className="h-full w-full flex flex-col"
      style={{ backgroundColor: cursorColors.editorBg, color: cursorColors.textPrimary }}
    >
      {/* Tab bar - VS Code style */}
      <div
        className="flex items-center border-b"
        style={{
          backgroundColor: cursorColors.tabInactive,
          borderColor: cursorColors.border,
        }}
      >
        <div
          className="flex items-center gap-2 px-3 py-2 border-r"
          style={{
            backgroundColor: cursorColors.tabActive,
            borderColor: cursorColors.border,
            color: cursorColors.textPrimary,
          }}
        >
          <FileCode
            className={cn('w-4 h-4', getFileIconColor(getFileName(file.filePath)))}
            style={{ color: cursorColors.textPrimary }}
          />
          <span className="text-sm">{getFileName(file.filePath)}</span>
          <button
            className="ml-2 p-0.5 rounded transition-colors"
            style={{
              color: cursorColors.textMuted,
            }}
          >
            <X className="w-3.5 h-3.5" />
          </button>
        </div>
      </div>

      {/* Breadcrumb path - VS Code style */}
      <div
        className="px-3 py-1 text-xs font-mono border-b flex items-center gap-1"
        style={{
          backgroundColor: cursorColors.editorBg,
          borderColor: cursorColors.border,
          color: cursorColors.textSecondary,
        }}
      >
        {file.filePath.split('/').map((part, i, arr) => (
          <React.Fragment key={i}>
            <span style={{ color: i === arr.length - 1 ? cursorColors.textPrimary : cursorColors.textSecondary }}>
              {part}
            </span>
            {i < arr.length - 1 && <span style={{ opacity: 0.5 }}>/</span>}
          </React.Fragment>
        ))}
      </div>

      {/* Editor */}
      <div className="flex-1 relative">
        <Editor
          height="100%"
          language={file.language}
          value={file.content}
          theme={darkMode ? 'hemis-dark' : 'hemis-light'}
          options={{
            readOnly: true,
            minimap: {
              enabled: true,
              maxColumn: 80,
              renderCharacters: false,
            },
            fontSize: 14,
            fontFamily: "'Fira Code', 'SF Mono', Menlo, Monaco, 'Courier New', monospace",
            fontLigatures: true,
            lineNumbers: 'on',
            glyphMargin: true,
            folding: true,
            lineDecorationsWidth: 10,
            lineNumbersMinChars: 4,
            renderLineHighlight: 'all',
            scrollBeyondLastLine: false,
            automaticLayout: true,
            padding: { top: 8, bottom: 8 },
            smoothScrolling: true,
            cursorBlinking: 'smooth',
            cursorSmoothCaretAnimation: 'on',
            renderWhitespace: 'selection',
            bracketPairColorization: { enabled: true },
            guides: {
              indentation: true,
              bracketPairs: true,
            },
            scrollbar: {
              verticalScrollbarSize: 12,
              horizontalScrollbarSize: 12,
              useShadows: false,
            },
          }}
          onMount={handleEditorDidMount}
        />

        {/* Note overlays: collapsed markers plus expanded stacks */}
        {Array.from(lineNotePositions.entries()).map(([line, info]) => {
          if (info.top < 0 || info.top > window.innerHeight) {
            return null;
          }
          return (
            <div
              key={line}
              className="absolute flex items-center gap-[4px]"
              style={{ top: info.top, left: info.left, zIndex: 20 }}
            >
              {info.notes.map((note) => {
                const palette = getNotePalette(note.color);
                return (
                  <button
                    key={note.id}
                    type="button"
                    className="w-[12px] h-[8px] rounded-sm border transition-transform focus:outline-none"
                    style={{
                      backgroundColor: palette.marker,
                      borderColor: palette.border,
                      boxShadow: '0 6px 12px rgba(0, 0, 0, 0.35)',
                      transform: expandedLine === line ? 'translateY(-1px)' : 'none',
                    }}
                    title={`${note.title}${note.position?.line ? ` - line ${note.position.line}` : ''}`}
                    onClick={() => setExpandedLine((prev) => (prev === line ? null : line))}
                  />
                );
              })}
            </div>
          );
        })}

        {expandedLine !== null && lineNotePositions.get(expandedLine) && (() => {
          const info = lineNotePositions.get(expandedLine)!;
          if (info.top < 0 || info.top > window.innerHeight) return null;
          return (
            <div
              className="absolute"
              style={{ top: info.top + 12, left: info.left + 6, zIndex: 30 }}
            >
              {info.notes.map((note, idx) => {
                const palette = getNotePalette(note.color);
                return (
                  <div
                    key={note.id}
                    className="w-48 p-3 rounded-md border cursor-pointer select-none"
                    style={{
                      backgroundColor: palette.card,
                      borderColor: palette.border,
                      color: cursorColors.textPrimary,
                      transform: `translate(${idx * 12}px, ${idx * 10}px)`,
                      boxShadow: '0 16px 36px rgba(0, 0, 0, 0.55)',
                    }}
                    onClick={() => onNoteClick?.(note.id)}
                    title={note.title}
                  >
                    <div className="text-sm font-semibold truncate">{note.title}</div>
                    {note.position?.line && (
                      <div className="text-[11px]" style={{ color: cursorColors.textMuted }}>
                        Line {note.position.line}
                      </div>
                    )}
                    <div className="text-[11px] mt-1 line-clamp-2" style={{ color: cursorColors.textSecondary }}>
                      {note.content}
                    </div>
                  </div>
                );
              })}
            </div>
          );
        })()}
      </div>
    </div>
  );
};
