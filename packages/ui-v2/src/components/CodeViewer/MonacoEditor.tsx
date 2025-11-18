import React, { useRef, useEffect } from 'react'
import Editor, { OnMount, Monaco } from '@monaco-editor/react'
import * as monaco from 'monaco-editor'
import { ASTRange } from '@/types/ast'

interface MonacoEditorProps {
  value: string
  onChange?: (value: string) => void
  language?: string
  readOnly?: boolean
  filePath?: string
  onSelectRange?: (range: ASTRange) => void
  noteRanges?: Array<{ id: number; range: ASTRange; color: string }>
}

export function MonacoEditor({
  value,
  onChange,
  language = 'javascript',
  readOnly = false,
  filePath,
  onSelectRange,
  noteRanges = [],
}: MonacoEditorProps) {
  const editorRef = useRef<monaco.editor.IStandaloneCodeEditor | null>(null)
  const monacoRef = useRef<Monaco | null>(null)

  const handleEditorDidMount: OnMount = (editor, monaco) => {
    editorRef.current = editor
    monacoRef.current = monaco

    editor.onDidChangeCursorPosition((e) => {
      if (onSelectRange) {
        const position = e.position
        const model = editor.getModel()
        if (model) {
          const range: ASTRange = {
            start: { line: position.lineNumber, column: position.column },
            end: { line: position.lineNumber, column: position.column },
          }
          onSelectRange(range)
        }
      }
    })

    updateNoteDecorations()
  }

  const updateNoteDecorations = () => {
    if (!editorRef.current || !monacoRef.current) return

    const decorations = noteRanges.map((noteRange) => ({
      range: new monacoRef.current!.Range(
        noteRange.range.start.line,
        noteRange.range.start.column,
        noteRange.range.end.line,
        noteRange.range.end.column
      ),
      options: {
        isWholeLine: false,
        className: 'note-highlight',
        glyphMarginClassName: 'note-glyph-margin',
        glyphMarginHoverMessage: { value: `Note ID: ${noteRange.id}` },
        minimap: {
          color: noteRange.color,
          position: monacoRef.current!.editor.MinimapPosition.Inline,
        },
      },
    }))

    editorRef.current.deltaDecorations([], decorations)
  }

  useEffect(() => {
    updateNoteDecorations()
  }, [noteRanges])

  return (
    <div className="relative h-full">
      <Editor
        height="100%"
        defaultLanguage={language}
        value={value}
        onChange={(value) => onChange?.(value || '')}
        onMount={handleEditorDidMount}
        options={{
          readOnly,
          minimap: { enabled: true },
          scrollBeyondLastLine: false,
          fontSize: 14,
          lineNumbers: 'on',
          glyphMargin: true,
          folding: true,
          lineDecorationsWidth: 10,
          lineNumbersMinChars: 3,
        }}
        theme="vs-dark"
      />
      <style>{`
        .note-highlight {
          background-color: rgba(255, 255, 0, 0.1);
          border-bottom: 2px dotted rgba(255, 255, 0, 0.5);
        }
        .note-glyph-margin {
          background-color: #ffa500;
          width: 8px !important;
          border-radius: 50%;
          margin-left: 2px;
        }
      `}</style>
    </div>
  )
}
