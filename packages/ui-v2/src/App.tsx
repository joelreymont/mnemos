import React, { useState } from 'react'
import { MonacoEditor } from './components/CodeViewer/MonacoEditor'
import { NoteIndicator } from './components/Notes/NoteIndicator'
import { NoteStack } from './components/Notes/NoteStack'
import { NoteEditor } from './components/Notes/NoteEditor'
import { Button } from './components/ui/button'
import { Card, CardContent, CardHeader, CardTitle } from './components/ui/card'
import { Note, CreateNoteRequest } from './types/note'
import { ASTRange } from './types/ast'
import { Plus, FileText, Search } from 'lucide-react'

const SAMPLE_CODE = `function calculateTotal(items) {
  // Calculate the total price of all items
  return items.reduce((sum, item) => sum + item.price, 0);
}

function applyDiscount(total, discountPercent) {
  // Apply a percentage discount to the total
  const discount = total * (discountPercent / 100);
  return total - discount;
}

class ShoppingCart {
  constructor() {
    this.items = [];
  }

  addItem(item) {
    this.items.push(item);
  }

  getTotal() {
    return calculateTotal(this.items);
  }
}
`

function App() {
  const [code, setCode] = useState(SAMPLE_CODE)
  const [notes, setNotes] = useState<Note[]>([
    {
      id: 1,
      title: 'Algorithm Complexity',
      content: 'This uses `O(n)` time complexity with the reduce function. **Efficient** for small to medium arrays.',
      created_at: new Date().toISOString(),
      updated_at: new Date().toISOString(),
      file_path: '/src/utils.js',
      ast_node_id: 'func-calc-total',
      ast_node_type: 'function_declaration',
      ast_node_range: { start: { line: 1, column: 0 }, end: { line: 4, column: 1 } },
      color: '#EF4444',
    },
    {
      id: 2,
      title: 'Edge Cases',
      content: 'Need to handle:\n- Empty arrays\n- Invalid item prices\n- Null/undefined values',
      created_at: new Date().toISOString(),
      updated_at: new Date().toISOString(),
      file_path: '/src/utils.js',
      ast_node_id: 'func-calc-total',
      ast_node_type: 'function_declaration',
      ast_node_range: { start: { line: 1, column: 0 }, end: { line: 4, column: 1 } },
      color: '#F97316',
    },
    {
      id: 3,
      title: 'Related Functions',
      content: 'This function is used by:\n- [[Shopping Cart Total]id://5]\n- [[Order Summary]id://7]',
      created_at: new Date().toISOString(),
      updated_at: new Date().toISOString(),
      file_path: '/src/utils.js',
      ast_node_id: 'func-calc-total',
      ast_node_type: 'function_declaration',
      ast_node_range: { start: { line: 1, column: 0 }, end: { line: 4, column: 1 } },
      color: '#22C55E',
    },
  ])
  const [expandedNotes, setExpandedNotes] = useState<Note[]>([])
  const [editorOpen, setEditorOpen] = useState(false)
  const [selectedRange, setSelectedRange] = useState<ASTRange | null>(null)

  const handleNoteClick = (note: Note) => {
    setExpandedNotes((prev) => {
      const exists = prev.find((n) => n.id === note.id)
      if (exists) {
        return prev.filter((n) => n.id !== note.id)
      }
      return [...prev, note]
    })
  }

  const handleCloseNote = (noteId: number) => {
    setExpandedNotes((prev) => prev.filter((n) => n.id !== noteId))
  }

  const handleSaveNote = (noteData: CreateNoteRequest) => {
    const newNote: Note = {
      id: Math.max(...notes.map((n) => n.id), 0) + 1,
      title: noteData.title,
      content: noteData.content,
      created_at: new Date().toISOString(),
      updated_at: new Date().toISOString(),
      file_path: noteData.file_path,
      ast_node_id: noteData.ast_node_id,
      ast_node_type: noteData.ast_node_type,
      ast_node_range: noteData.ast_node_range,
      color: noteData.color,
    }
    setNotes((prev) => [...prev, newNote])
  }

  const notesForCurrentFunction = notes.filter(
    (n) => n.ast_node_id === 'func-calc-total'
  )

  return (
    <div className="min-h-screen bg-background flex flex-col">
      <header className="border-b bg-card px-6 py-4">
        <div className="flex items-center justify-between">
          <div>
            <h1 className="text-2xl font-bold">Hemis v2</h1>
            <p className="text-sm text-muted-foreground">
              Second brain for your code
            </p>
          </div>
          <div className="flex gap-2">
            <Button
              variant="outline"
              size="sm"
              onClick={() => console.log('Search notes')}
            >
              <Search className="h-4 w-4 mr-2" />
              Search
            </Button>
            <Button
              size="sm"
              onClick={() => setEditorOpen(true)}
            >
              <Plus className="h-4 w-4 mr-2" />
              New Note
            </Button>
          </div>
        </div>
      </header>

      <div className="flex-1 flex overflow-hidden">
        <aside className="w-64 border-r bg-card p-4 overflow-y-auto">
          <h2 className="text-sm font-semibold mb-4">Files</h2>
          <div className="space-y-1">
            <button className="w-full text-left px-3 py-2 rounded text-sm hover:bg-accent">
              <FileText className="h-4 w-4 inline mr-2" />
              utils.js
            </button>
            <button className="w-full text-left px-3 py-2 rounded text-sm hover:bg-accent text-muted-foreground">
              <FileText className="h-4 w-4 inline mr-2" />
              cart.js
            </button>
            <button className="w-full text-left px-3 py-2 rounded text-sm hover:bg-accent text-muted-foreground">
              <FileText className="h-4 w-4 inline mr-2" />
              checkout.js
            </button>
          </div>

          <h2 className="text-sm font-semibold mt-6 mb-4">Recent Notes</h2>
          <div className="space-y-2">
            {notes.slice(0, 5).map((note) => (
              <button
                key={note.id}
                onClick={() => handleNoteClick(note)}
                className="w-full text-left p-2 rounded text-sm hover:bg-accent"
              >
                <div className="flex items-center gap-2">
                  <div
                    className="w-2 h-2 rounded-sm flex-shrink-0"
                    style={{ backgroundColor: note.color }}
                  />
                  <span className="line-clamp-1">{note.title}</span>
                </div>
              </button>
            ))}
          </div>
        </aside>

        <main className="flex-1 flex flex-col overflow-hidden">
          <div className="flex-1 relative">
            <div className="absolute inset-0">
              <MonacoEditor
                value={code}
                onChange={setCode}
                language="javascript"
                filePath="/src/utils.js"
                onSelectRange={setSelectedRange}
                noteRanges={notes.map((note) => ({
                  id: note.id,
                  range: note.ast_node_range!,
                  color: note.color || '#3B82F6',
                }))}
              />
            </div>

            <div className="absolute top-16 left-4 z-10">
              <Card className="bg-background/95 backdrop-blur">
                <CardHeader className="pb-3">
                  <CardTitle className="text-sm">
                    calculateTotal() function
                  </CardTitle>
                </CardHeader>
                <CardContent className="space-y-2">
                  <div>
                    <div className="text-xs text-muted-foreground mb-1">
                      Notes (collapsed):
                    </div>
                    <NoteIndicator
                      notes={notesForCurrentFunction}
                      onClick={handleNoteClick}
                    />
                  </div>

                  {expandedNotes.length > 0 && (
                    <div>
                      <div className="text-xs text-muted-foreground mb-2">
                        Expanded notes:
                      </div>
                      <NoteStack
                        notes={expandedNotes}
                        onCloseNote={handleCloseNote}
                        onEditNote={(note) => console.log('Edit', note)}
                        onViewBacklinks={(id) => console.log('Backlinks', id)}
                      />
                    </div>
                  )}

                  <Button
                    size="sm"
                    variant="outline"
                    onClick={() => setEditorOpen(true)}
                    className="w-full mt-2"
                  >
                    <Plus className="h-3 w-3 mr-1" />
                    Add Note
                  </Button>
                </CardContent>
              </Card>
            </div>
          </div>

          <div className="border-t bg-card px-4 py-2 text-xs text-muted-foreground">
            Line {selectedRange?.start.line || 1}, Column{' '}
            {selectedRange?.start.column || 1} | {notes.length} notes total
          </div>
        </main>

        <aside className="w-80 border-l bg-card p-4 overflow-y-auto">
          <h2 className="text-sm font-semibold mb-4">Note Details</h2>
          {expandedNotes.length === 0 ? (
            <p className="text-sm text-muted-foreground">
              Click on a note indicator or select a note from the list to view
              details.
            </p>
          ) : (
            <div className="space-y-4">
              {expandedNotes.map((note) => (
                <Card key={note.id}>
                  <CardHeader className="pb-2">
                    <CardTitle className="text-sm">{note.title}</CardTitle>
                  </CardHeader>
                  <CardContent>
                    <div className="text-xs prose prose-sm">
                      <div
                        dangerouslySetInnerHTML={{
                          __html: note.content.replace(/\n/g, '<br/>'),
                        }}
                      />
                    </div>
                    <div className="mt-3 pt-3 border-t text-xs text-muted-foreground">
                      <div>Created: {new Date(note.created_at).toLocaleString()}</div>
                      <div>Updated: {new Date(note.updated_at).toLocaleString()}</div>
                      {note.ast_node_type && (
                        <div className="mt-1">Type: {note.ast_node_type}</div>
                      )}
                    </div>
                  </CardContent>
                </Card>
              ))}
            </div>
          )}
        </aside>
      </div>

      <NoteEditor
        open={editorOpen}
        onClose={() => setEditorOpen(false)}
        onSave={handleSaveNote}
        initialFilePath="/src/utils.js"
        initialAstNodeId="func-calc-total"
      />
    </div>
  )
}

export default App
