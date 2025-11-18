import React, { useState, useRef, useEffect } from 'react'
import { Note, CreateNoteRequest } from '@/types/note'
import { Dialog, DialogContent, DialogHeader, DialogTitle, DialogFooter } from '@/components/ui/dialog'
import { Input } from '@/components/ui/input'
import { Textarea } from '@/components/ui/textarea'
import { Button } from '@/components/ui/button'
import { NoteLinkAutocomplete } from './NoteLinkAutocomplete'

interface NoteEditorProps {
  open: boolean
  onClose: () => void
  onSave: (note: CreateNoteRequest) => void
  existingNote?: Note
  initialFilePath?: string
  initialAstNodeId?: string
}

const DEFAULT_COLORS = [
  '#EF4444', '#F97316', '#EAB308', '#22C55E',
  '#3B82F6', '#6366F1', '#A855F7', '#EC4899'
]

export function NoteEditor({
  open,
  onClose,
  onSave,
  existingNote,
  initialFilePath,
  initialAstNodeId,
}: NoteEditorProps) {
  const [title, setTitle] = useState(existingNote?.title || '')
  const [content, setContent] = useState(existingNote?.content || '')
  const [color, setColor] = useState(existingNote?.color || DEFAULT_COLORS[0])
  const [showAutocomplete, setShowAutocomplete] = useState(false)
  const [autocompletePosition, setAutocompletePosition] = useState({ top: 0, left: 0 })
  const textareaRef = useRef<HTMLTextAreaElement>(null)

  useEffect(() => {
    if (existingNote) {
      setTitle(existingNote.title)
      setContent(existingNote.content)
      setColor(existingNote.color || DEFAULT_COLORS[0])
    }
  }, [existingNote])

  const handleContentChange = (e: React.ChangeEvent<HTMLTextAreaElement>) => {
    const value = e.target.value
    setContent(value)

    const cursorPosition = e.target.selectionStart
    const textBeforeCursor = value.substring(0, cursorPosition)

    if (textBeforeCursor.endsWith('[[')) {
      setShowAutocomplete(true)
      const rect = e.target.getBoundingClientRect()
      setAutocompletePosition({
        top: rect.top + 20,
        left: rect.left + 10,
      })
    } else if (!textBeforeCursor.includes('[[') || textBeforeCursor.includes(']]')) {
      setShowAutocomplete(false)
    }
  }

  const handleSelectNote = (note: Note) => {
    if (textareaRef.current) {
      const cursorPos = textareaRef.current.selectionStart
      const textBefore = content.substring(0, cursorPos)
      const textAfter = content.substring(cursorPos)
      const lastBracketIndex = textBefore.lastIndexOf('[[')

      const newContent =
        content.substring(0, lastBracketIndex) +
        `[[${note.title}]id://${note.id}]` +
        textAfter

      setContent(newContent)
      setShowAutocomplete(false)

      setTimeout(() => {
        textareaRef.current?.focus()
      }, 0)
    }
  }

  const handleSave = () => {
    const noteData: CreateNoteRequest = {
      title,
      content,
      color,
      file_path: initialFilePath,
      ast_node_id: initialAstNodeId,
    }
    onSave(noteData)
    handleClose()
  }

  const handleClose = () => {
    setTitle('')
    setContent('')
    setColor(DEFAULT_COLORS[0])
    setShowAutocomplete(false)
    onClose()
  }

  return (
    <>
      <Dialog open={open} onOpenChange={handleClose}>
        <DialogContent className="sm:max-w-[600px]">
          <DialogHeader>
            <DialogTitle>
              {existingNote ? 'Edit Note' : 'Create Note'}
            </DialogTitle>
          </DialogHeader>

          <div className="space-y-4 py-4">
            <div className="space-y-2">
              <label className="text-sm font-medium">Title</label>
              <Input
                value={title}
                onChange={(e) => setTitle(e.target.value)}
                placeholder="Note title"
              />
            </div>

            <div className="space-y-2">
              <label className="text-sm font-medium">Content</label>
              <Textarea
                ref={textareaRef}
                value={content}
                onChange={handleContentChange}
                placeholder="Write your note in markdown. Use [[ to link to other notes."
                className="min-h-[200px] font-mono text-sm"
              />
              <p className="text-xs text-muted-foreground">
                Tip: Type [[ to search and link to other notes
              </p>
            </div>

            <div className="space-y-2">
              <label className="text-sm font-medium">Color</label>
              <div className="flex gap-2">
                {DEFAULT_COLORS.map((c) => (
                  <button
                    key={c}
                    onClick={() => setColor(c)}
                    className="w-8 h-8 rounded border-2 transition-all hover:scale-110"
                    style={{
                      backgroundColor: c,
                      borderColor: color === c ? '#000' : 'transparent',
                    }}
                    aria-label={`Select color ${c}`}
                  />
                ))}
              </div>
            </div>
          </div>

          <DialogFooter>
            <Button variant="outline" onClick={handleClose}>
              Cancel
            </Button>
            <Button onClick={handleSave} disabled={!title.trim()}>
              {existingNote ? 'Update' : 'Create'}
            </Button>
          </DialogFooter>
        </DialogContent>
      </Dialog>

      {showAutocomplete && (
        <NoteLinkAutocomplete
          position={autocompletePosition}
          onSelect={handleSelectNote}
          onClose={() => setShowAutocomplete(false)}
        />
      )}
    </>
  )
}
