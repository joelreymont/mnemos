import { useState } from 'react'
import { Note, ASTRange } from './types/note'
import { FileBrowser } from './components/FileBrowser/FileBrowser'
import { NoteBrowser } from './components/NoteBrowser/NoteBrowser'
import { MonacoEditor } from './components/CodeViewer/MonacoEditor'
import { NoteStack } from './components/Notes/NoteStack'
import { NoteEditor } from './components/Notes/NoteEditor'
import { useNotesApi } from './hooks/useNotesApi'
import { Tabs, TabsContent, TabsList, TabsTrigger } from './components/ui/tabs'

export function IntegratedApp() {
  const [selectedFile, setSelectedFile] = useState<string | null>(null)
  const [fileContent, setFileContent] = useState<string>('')
  const [expandedNotes, setExpandedNotes] = useState<Note[]>([])
  const [editingNote, setEditingNote] = useState<Note | null>(null)
  const [showEditor, setShowEditor] = useState(false)
  const { createNote, updateNote } = useNotesApi()

  const handleFileSelect = async (path: string) => {
    setSelectedFile(path)
    // In a real app, this would fetch the actual file content
    // For now, we'll use sample code
    setFileContent(`// File: ${path}
function example() {
  return "Hello from " + ${JSON.stringify(path)};
}

class MyClass {
  constructor() {
    this.value = 42;
  }

  getValue() {
    return this.value;
  }
}

export { example, MyClass };
`)
  }

  const handleNoteSelect = (note: Note) => {
    const exists = expandedNotes.find((n) => n.id === note.id)
    if (exists) {
      setExpandedNotes(expandedNotes.filter((n) => n.id !== note.id))
    } else {
      setExpandedNotes([...expandedNotes, note])
    }
  }

  const handleCloseNote = (id: number) => {
    setExpandedNotes(expandedNotes.filter((n) => n.id !== id))
  }

  const handleEditNote = (note: Note) => {
    setEditingNote(note)
    setShowEditor(true)
  }

  const handleCreateNote = () => {
    setEditingNote(null)
    setShowEditor(true)
  }

  const handleSaveNote = async (noteData: {
    title: string
    content: string
    color?: string
    tags?: string[]
  }) => {
    try {
      if (editingNote) {
        await updateNote(editingNote.id, noteData)
      } else {
        await createNote({
          ...noteData,
          file_path: selectedFile || undefined,
        })
      }
      setShowEditor(false)
      setEditingNote(null)
    } catch (err) {
      console.error('Failed to save note:', err)
    }
  }

  const handleSelectRange = (range: ASTRange) => {
    // When user selects a range in the editor, open the note editor
    // with the file path and range pre-filled
    console.log('Selected range:', range)
    setEditingNote(null)
    setShowEditor(true)
  }

  return (
    <div className="h-screen flex flex-col bg-background">
      <header className="border-b p-4">
        <div className="flex items-center justify-between">
          <h1 className="text-2xl font-bold">Hemis v2</h1>
          <div className="text-sm text-muted-foreground">
            Second Brain for Your Code
          </div>
        </div>
      </header>

      <div className="flex-1 flex overflow-hidden">
        <div className="w-64 border-r flex-shrink-0">
          <Tabs defaultValue="files" className="h-full flex flex-col">
            <TabsList className="grid w-full grid-cols-2">
              <TabsTrigger value="files">Files</TabsTrigger>
              <TabsTrigger value="notes">Notes</TabsTrigger>
            </TabsList>
            <TabsContent value="files" className="flex-1 overflow-hidden">
              <FileBrowser
                onFileSelect={handleFileSelect}
                onNoteSelect={handleNoteSelect}
              />
            </TabsContent>
            <TabsContent value="notes" className="flex-1 overflow-hidden">
              <NoteBrowser />
            </TabsContent>
          </Tabs>
        </div>

        <div className="flex-1 flex flex-col overflow-hidden">
          <div className="flex-1 relative">
            {selectedFile ? (
              <MonacoEditor
                value={fileContent}
                onChange={(value) => setFileContent(value || '')}
                language="javascript"
                noteRanges={[]}
                onSelectRange={handleSelectRange}
              />
            ) : (
              <div className="h-full flex items-center justify-center text-muted-foreground">
                Select a file to view
              </div>
            )}
          </div>

          {expandedNotes.length > 0 && (
            <div className="border-t p-4 max-h-[40vh] overflow-auto">
              <NoteStack
                notes={expandedNotes}
                onCloseNote={handleCloseNote}
                onEditNote={handleEditNote}
              />
            </div>
          )}
        </div>

        <div className="w-64 border-l flex-shrink-0 p-4 overflow-auto">
          <h2 className="text-lg font-semibold mb-4">Quick Actions</h2>
          <div className="space-y-2">
            <button
              onClick={handleCreateNote}
              className="w-full px-4 py-2 bg-primary text-primary-foreground rounded-md hover:bg-primary/90"
            >
              New Note
            </button>
            {selectedFile && (
              <div className="text-sm text-muted-foreground pt-4 border-t">
                <div className="font-medium mb-2">Current File:</div>
                <div className="break-all">{selectedFile}</div>
              </div>
            )}
          </div>
        </div>
      </div>

      <NoteEditor
        open={showEditor}
        onClose={() => {
          setShowEditor(false)
          setEditingNote(null)
        }}
        onSave={handleSaveNote}
        existingNote={editingNote || undefined}
        initialFilePath={selectedFile || undefined}
      />
    </div>
  )
}
