import React, { useRef, useState, useEffect } from 'react';
import Editor from '@monaco-editor/react';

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
}

export const CodeViewer: React.FC<CodeViewerProps> = ({
  file,
  notes = [],
  onASTNodeSelect,
  onNoteClick
}) => {
  const editorRef = useRef<any>(null);
  const [selectedRange, setSelectedRange] = useState<any>(null);
  const [notePositions, setNotePositions] = useState<Map<number, { top: number; left: number; zIndex: number }>>(new Map());

  // Calculate note positions with stacking for notes at the same line
  const calculateNotePositions = (editor: any) => {
    if (!editor || notes.length === 0) return new Map();

    const scrollTop = editor.getScrollTop();
    const layoutInfo = editor.getLayoutInfo();
    const newPositions = new Map();

    // Group notes by line number
    const notesByLine = new Map<number, Note[]>();
    notes.forEach((note) => {
      if (note.position?.line) {
        const line = note.position.line;
        if (!notesByLine.has(line)) {
          notesByLine.set(line, []);
        }
        notesByLine.get(line)!.push(note);
      }
    });

    // Calculate positions with stacking offsets
    notesByLine.forEach((lineNotes) => {
      // Sort notes by ID for consistent stacking order
      lineNotes.sort((a, b) => a.id - b.id);

      lineNotes.forEach((note, stackIndex) => {
        try {
          const lineTop = editor.getTopForLineNumber(note.position!.line);

          // Base position in the gutter area
          const baseTop = lineTop - scrollTop + 40; // +40 for header offset
          const baseLeft = layoutInfo.contentLeft - 60; // Position in gutter

          // Apply stacking offsets (PostIt style: right and down)
          const stackOffsetX = stackIndex * 8; // 8px horizontal offset per note
          const stackOffsetY = stackIndex * 8; // 8px vertical offset per note

          const top = baseTop + stackOffsetY;
          const left = baseLeft + stackOffsetX;
          const zIndex = 20 + stackIndex; // Higher z-index for notes on top

          newPositions.set(note.id, { top, left, zIndex });
        } catch (e) {
          console.error('Error positioning note:', e);
        }
      });
    });

    return newPositions;
  };

  // Calculate note positions when editor or notes change
  useEffect(() => {
    if (!editorRef.current) return;
    setNotePositions(calculateNotePositions(editorRef.current));
  }, [notes, file]);

  const handleEditorDidMount = (editor: any) => {
    editorRef.current = editor;

    // Add selection change listener for AST node selection
    editor.onDidChangeCursorPosition((e: any) => {
      const position = e.position;
      const model = editor.getModel();
      if (model && onASTNodeSelect) {
        // Will integrate with tree-sitter to get AST node at position
        const offset = model.getOffsetAt(position);
        onASTNodeSelect({ line: position.lineNumber, column: position.column, offset });
      }
    });

    // Update note positions on scroll
    editor.onDidScrollChange(() => {
      if (notes.length > 0) {
        setNotePositions(calculateNotePositions(editor));
      }
    });
  };

  const getColorClasses = (color: string) => {
    const colors: Record<string, string> = {
      yellow: 'bg-yellow-200 border-yellow-400',
      pink: 'bg-pink-200 border-pink-400',
      blue: 'bg-blue-200 border-blue-400',
      green: 'bg-green-200 border-green-400',
      purple: 'bg-purple-200 border-purple-400',
    };
    return colors[color] || colors.yellow;
  };

  if (!file) {
    return (
      <div className="flex items-center justify-center h-full text-gray-500">
        <div className="text-center">
          <p className="text-lg mb-2">No file selected</p>
          <p className="text-sm">Select a file from the file browser to view its contents</p>
        </div>
      </div>
    );
  }

  return (
    <div className="h-full w-full relative">
      <div className="absolute top-0 left-0 right-0 bg-gray-100 border-b px-4 py-2 text-sm text-gray-700 font-mono z-10">
        {file.filePath}
      </div>
      <div className="pt-10 h-full">
        <Editor
          height="100%"
          language={file.language}
          value={file.content}
          theme="vs-light"
          options={{
            readOnly: true,
            minimap: { enabled: true },
            fontSize: 13,
            lineNumbers: 'on',
            glyphMargin: true,
            folding: true,
            lineDecorationsWidth: 10,
            lineNumbersMinChars: 4,
            renderLineHighlight: 'all',
            scrollBeyondLastLine: false,
            automaticLayout: true,
          }}
          onMount={handleEditorDidMount}
        />
      </div>

      {/* Note Overlays */}
      {notes.map((note) => {
        const pos = notePositions.get(note.id);
        if (!pos || pos.top < 40 || pos.top > window.innerHeight) return null;

        return (
          <div
            key={note.id}
            className={`absolute w-12 h-12 rounded border-2 cursor-pointer shadow-md hover:shadow-lg transition-all ${getColorClasses(note.color)}`}
            style={{
              top: `${pos.top}px`,
              left: `${pos.left}px`,
              zIndex: pos.zIndex,
            }}
            onClick={() => onNoteClick?.(note.id)}
            title={note.title}
          >
            <div className="w-full h-full flex items-center justify-center text-xs font-bold opacity-60">
              📝
            </div>
          </div>
        );
      })}
    </div>
  );
};
