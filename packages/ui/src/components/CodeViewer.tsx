import React, { useRef, useState, useEffect } from 'react';
import Editor, { loader } from '@monaco-editor/react';
import { FileCode, X } from 'lucide-react';
import { cn } from '../lib/utils';

// Configure Monaco to use VS Code themes
loader.init().then(monaco => {
  // VS Code Dark+ inspired theme
  monaco.editor.defineTheme('hemis-dark', {
    base: 'vs-dark',
    inherit: true,
    rules: [
      { token: 'comment', foreground: '6A9955' },
      { token: 'keyword', foreground: '569CD6' },
      { token: 'string', foreground: 'CE9178' },
      { token: 'number', foreground: 'B5CEA8' },
      { token: 'type', foreground: '4EC9B0' },
      { token: 'function', foreground: 'DCDCAA' },
      { token: 'variable', foreground: '9CDCFE' },
    ],
    colors: {
      'editor.background': '#1E1E1E',
      'editor.foreground': '#D4D4D4',
      'editor.lineHighlightBackground': '#2D2D2D',
      'editor.selectionBackground': '#264F78',
      'editorCursor.foreground': '#AEAFAD',
      'editorLineNumber.foreground': '#858585',
      'editorLineNumber.activeForeground': '#C6C6C6',
      'editor.selectionHighlightBackground': '#ADD6FF26',
      'editorIndentGuide.background': '#404040',
      'editorIndentGuide.activeBackground': '#707070',
      'editorGutter.background': '#1E1E1E',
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
  const [notePositions, setNotePositions] = useState<Map<number, { top: number; left: number; zIndex: number }>>(new Map());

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
      lineNotes.sort((a, b) => a.id - b.id);

      lineNotes.forEach((note, stackIndex) => {
        try {
          const lineTop = editor.getTopForLineNumber(note.position!.line);
          const baseTop = lineTop - scrollTop + 36;
          const baseLeft = layoutInfo.contentLeft - 60;
          const stackOffsetX = stackIndex * 8;
          const stackOffsetY = stackIndex * 8;

          newPositions.set(note.id, {
            top: baseTop + stackOffsetY,
            left: baseLeft + stackOffsetX,
            zIndex: 20 + stackIndex,
          });
        } catch (e) {
          console.error('Error positioning note:', e);
        }
      });
    });

    return newPositions;
  };

  useEffect(() => {
    if (!editorRef.current) return;
    setNotePositions(calculateNotePositions(editorRef.current));
  }, [notes, file]);

  const handleEditorDidMount = (editor: any) => {
    editorRef.current = editor;

    editor.onDidChangeCursorPosition((e: any) => {
      const position = e.position;
      const model = editor.getModel();
      if (model && onASTNodeSelect) {
        const offset = model.getOffsetAt(position);
        onASTNodeSelect({ line: position.lineNumber, column: position.column, offset });
      }
    });

    editor.onDidScrollChange(() => {
      if (notes.length > 0) {
        setNotePositions(calculateNotePositions(editor));
      }
    });
  };

  const getColorClasses = (color: string) => {
    const colors: Record<string, string> = {
      yellow: 'bg-yellow-300/90 border-yellow-500',
      pink: 'bg-pink-300/90 border-pink-500',
      blue: 'bg-blue-300/90 border-blue-500',
      green: 'bg-green-300/90 border-green-500',
      purple: 'bg-purple-300/90 border-purple-500',
    };
    return colors[color] || colors.yellow;
  };

  if (!file) {
    return (
      <div className={cn(
        'flex items-center justify-center h-full',
        darkMode ? 'bg-[#1E1E1E] text-gray-400' : 'bg-white text-gray-500'
      )}>
        <div className="text-center">
          <FileCode className="w-16 h-16 mx-auto mb-4 opacity-20" />
          <p className="text-lg mb-2">No file selected</p>
          <p className="text-sm opacity-60">Select a file from the explorer to view its contents</p>
        </div>
      </div>
    );
  }

  return (
    <div className={cn('h-full w-full flex flex-col', darkMode ? 'bg-[#1E1E1E]' : 'bg-white')}>
      {/* Tab bar - VS Code style */}
      <div className={cn(
        'flex items-center border-b',
        darkMode ? 'bg-[#252526] border-[#3C3C3C]' : 'bg-gray-100 border-gray-200'
      )}>
        <div className={cn(
          'flex items-center gap-2 px-3 py-2 border-r',
          darkMode
            ? 'bg-[#1E1E1E] border-[#3C3C3C] text-gray-200'
            : 'bg-white border-gray-200 text-gray-700'
        )}>
          <FileCode className={cn('w-4 h-4', getFileIconColor(getFileName(file.filePath)))} />
          <span className="text-sm">{getFileName(file.filePath)}</span>
          <button className={cn(
            'ml-2 p-0.5 rounded hover:bg-gray-500/20',
            darkMode ? 'text-gray-400 hover:text-gray-200' : 'text-gray-500 hover:text-gray-700'
          )}>
            <X className="w-3.5 h-3.5" />
          </button>
        </div>
      </div>

      {/* Breadcrumb path - VS Code style */}
      <div className={cn(
        'px-3 py-1 text-xs font-mono border-b flex items-center gap-1',
        darkMode
          ? 'bg-[#1E1E1E] border-[#3C3C3C] text-gray-400'
          : 'bg-gray-50 border-gray-200 text-gray-500'
      )}>
        {file.filePath.split('/').map((part, i, arr) => (
          <React.Fragment key={i}>
            <span className={cn(
              i === arr.length - 1
                ? (darkMode ? 'text-gray-200' : 'text-gray-700')
                : ''
            )}>
              {part}
            </span>
            {i < arr.length - 1 && <span className="opacity-50">/</span>}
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
            fontSize: 13,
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

        {/* Note Overlays */}
        {notes.map((note) => {
          const pos = notePositions.get(note.id);
          if (!pos || pos.top < 36 || pos.top > window.innerHeight) return null;

          return (
            <div
              key={note.id}
              className={cn(
                'absolute w-10 h-10 rounded border-2 cursor-pointer shadow-lg hover:shadow-xl transition-all hover:scale-110',
                getColorClasses(note.color)
              )}
              style={{
                top: `${pos.top}px`,
                left: `${pos.left}px`,
                zIndex: pos.zIndex,
              }}
              onClick={() => onNoteClick?.(note.id)}
              title={note.title}
            >
              <div className="w-full h-full flex items-center justify-center text-xs font-bold text-gray-700">
                📝
              </div>
            </div>
          );
        })}
      </div>
    </div>
  );
};
