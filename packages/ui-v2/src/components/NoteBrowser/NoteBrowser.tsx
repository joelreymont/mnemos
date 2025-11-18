import { useState, useEffect } from 'react'
import { useNotesApi } from '../../hooks/useNotesApi'
import { Note } from '../../types/note'
import { NoteCard } from '../Notes/NoteCard'
import { NoteEditor } from '../Notes/NoteEditor'
import { searchApi, tagsApi } from '../../services/notes-api'
import { TagTree } from '../../types/tag'
import { Input } from '../ui/input'
import { Button } from '../ui/button'
import {
  Select,
  SelectContent,
  SelectItem,
  SelectTrigger,
  SelectValue,
} from '../ui/select'
import { Search, Filter, Tag, FileCode } from 'lucide-react'

export function NoteBrowser() {
  const { notes, loading, error, loadNotes, createNote, updateNote, deleteNote } = useNotesApi()
  const [selectedNote, setSelectedNote] = useState<Note | null>(null)
  const [editingNote, setEditingNote] = useState<Note | null>(null)
  const [showEditor, setShowEditor] = useState(false)
  const [searchQuery, setSearchQuery] = useState('')
  const [filterTag, setFilterTag] = useState<string>('')
  const [filterFile, setFilterFile] = useState<string>('')
  const [tagTree, setTagTree] = useState<TagTree[]>([])
  const [filePaths, setFilePaths] = useState<string[]>([])

  useEffect(() => {
    loadNotes()
    loadTagTree()
  }, [])

  useEffect(() => {
    const paths = Array.from(new Set(notes.map((n) => n.file_path).filter(Boolean)))
    setFilePaths(paths as string[])
  }, [notes])

  const loadTagTree = async () => {
    try {
      const tree = await tagsApi.getTree()
      setTagTree(tree)
    } catch (err) {
      console.error('Failed to load tags:', err)
    }
  }

  const handleSearch = async () => {
    if (searchQuery.trim()) {
      try {
        const results = await searchApi.search(searchQuery, {
          tags: filterTag ? [filterTag] : undefined,
          file_path: filterFile || undefined,
        })
        console.log('Search results:', results)
      } catch (err) {
        console.error('Search failed:', err)
      }
    } else {
      loadNotes({
        tag: filterTag || undefined,
        file_path: filterFile || undefined,
      })
    }
  }

  const handleClearFilters = () => {
    setSearchQuery('')
    setFilterTag('')
    setFilterFile('')
    loadNotes()
  }

  const handleCreateNote = () => {
    setEditingNote(null)
    setShowEditor(true)
  }

  const handleEditNote = (note: Note) => {
    setEditingNote(note)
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
        await createNote(noteData)
      }
      setShowEditor(false)
      setEditingNote(null)
      loadNotes()
    } catch (err) {
      console.error('Failed to save note:', err)
    }
  }

  const handleDeleteNote = async (id: number) => {
    if (confirm('Are you sure you want to delete this note?')) {
      try {
        await deleteNote(id)
        setSelectedNote(null)
        loadNotes()
      } catch (err) {
        console.error('Failed to delete note:', err)
      }
    }
  }

  const flattenTagTree = (tree: TagTree[]): { id: number; path: string }[] => {
    const result: { id: number; path: string }[] = []
    const traverse = (nodes: TagTree[]) => {
      nodes.forEach((node) => {
        result.push({ id: node.id, path: node.path })
        if (node.children) {
          traverse(node.children)
        }
      })
    }
    traverse(tree)
    return result
  }

  const allTags = flattenTagTree(tagTree)

  return (
    <div className="flex flex-col h-full">
      <div className="border-b bg-background p-4 space-y-4">
        <div className="flex items-center justify-between">
          <h2 className="text-2xl font-bold">Notes</h2>
          <Button onClick={handleCreateNote}>Create Note</Button>
        </div>

        <div className="flex gap-2">
          <div className="flex-1 relative">
            <Search className="absolute left-3 top-1/2 transform -translate-y-1/2 h-4 w-4 text-muted-foreground" />
            <Input
              placeholder="Search notes..."
              value={searchQuery}
              onChange={(e) => setSearchQuery(e.target.value)}
              onKeyDown={(e) => e.key === 'Enter' && handleSearch()}
              className="pl-10"
            />
          </div>
          <Button onClick={handleSearch} variant="secondary">
            Search
          </Button>
        </div>

        <div className="flex gap-2">
          <div className="flex-1">
            <Select value={filterTag} onValueChange={setFilterTag}>
              <SelectTrigger>
                <Tag className="h-4 w-4 mr-2" />
                <SelectValue placeholder="Filter by tag" />
              </SelectTrigger>
              <SelectContent>
                <SelectItem value="">All tags</SelectItem>
                {allTags.map((tag) => (
                  <SelectItem key={tag.id} value={tag.path}>
                    {tag.path}
                  </SelectItem>
                ))}
              </SelectContent>
            </Select>
          </div>

          <div className="flex-1">
            <Select value={filterFile} onValueChange={setFilterFile}>
              <SelectTrigger>
                <FileCode className="h-4 w-4 mr-2" />
                <SelectValue placeholder="Filter by file" />
              </SelectTrigger>
              <SelectContent>
                <SelectItem value="">All files</SelectItem>
                {filePaths.map((path) => (
                  <SelectItem key={path} value={path}>
                    {path}
                  </SelectItem>
                ))}
              </SelectContent>
            </Select>
          </div>

          {(searchQuery || filterTag || filterFile) && (
            <Button onClick={handleClearFilters} variant="outline">
              Clear
            </Button>
          )}
        </div>
      </div>

      <div className="flex-1 overflow-auto p-4">
        {loading && (
          <div className="flex items-center justify-center h-32">
            <p className="text-muted-foreground">Loading notes...</p>
          </div>
        )}

        {error && (
          <div className="flex items-center justify-center h-32">
            <p className="text-destructive">Error: {error.message}</p>
          </div>
        )}

        {!loading && !error && notes.length === 0 && (
          <div className="flex flex-col items-center justify-center h-32 space-y-2">
            <p className="text-muted-foreground">No notes found</p>
            <Button onClick={handleCreateNote} variant="outline">
              Create your first note
            </Button>
          </div>
        )}

        <div className="grid grid-cols-1 md:grid-cols-2 lg:grid-cols-3 gap-4">
          {notes.map((note) => (
            <div
              key={note.id}
              className="cursor-pointer"
              onClick={() => setSelectedNote(note)}
            >
              <NoteCard
                note={note}
                onClose={() => {}}
                onEdit={() => handleEditNote(note)}
                onDelete={() => handleDeleteNote(note.id)}
              />
            </div>
          ))}
        </div>
      </div>

      {showEditor && (
        <NoteEditor
          note={editingNote || undefined}
          onSave={handleSaveNote}
          onCancel={() => {
            setShowEditor(false)
            setEditingNote(null)
          }}
        />
      )}

      {selectedNote && !showEditor && (
        <div className="fixed inset-0 bg-black/50 flex items-center justify-center z-50 p-4">
          <div className="max-w-2xl w-full">
            <NoteCard
              note={selectedNote}
              onClose={() => setSelectedNote(null)}
              onEdit={() => handleEditNote(selectedNote)}
              onDelete={() => handleDeleteNote(selectedNote.id)}
              expanded
            />
          </div>
        </div>
      )}
    </div>
  )
}
