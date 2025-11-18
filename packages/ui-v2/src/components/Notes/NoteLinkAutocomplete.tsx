import React, { useState, useEffect } from 'react'
import { Note } from '@/types/note'
import { Card } from '@/components/ui/card'
import { Input } from '@/components/ui/input'

interface NoteLinkAutocompleteProps {
  position: { top: number; left: number }
  onSelect: (note: Note) => void
  onClose: () => void
}

export function NoteLinkAutocomplete({
  position,
  onSelect,
  onClose,
}: NoteLinkAutocompleteProps) {
  const [query, setQuery] = useState('')
  const [notes, setNotes] = useState<Note[]>([])
  const [selectedIndex, setSelectedIndex] = useState(0)

  useEffect(() => {
    const handleKeyDown = (e: KeyboardEvent) => {
      if (e.key === 'Escape') {
        onClose()
      } else if (e.key === 'ArrowDown') {
        e.preventDefault()
        setSelectedIndex((prev) => Math.min(prev + 1, notes.length - 1))
      } else if (e.key === 'ArrowUp') {
        e.preventDefault()
        setSelectedIndex((prev) => Math.max(prev - 1, 0))
      } else if (e.key === 'Enter' && notes.length > 0) {
        e.preventDefault()
        onSelect(notes[selectedIndex])
      }
    }

    window.addEventListener('keydown', handleKeyDown)
    return () => window.removeEventListener('keydown', handleKeyDown)
  }, [notes, selectedIndex, onClose, onSelect])

  useEffect(() => {
    if (query.length > 0) {
      fetchNotes(query)
    } else {
      fetchRecentNotes()
    }
  }, [query])

  const fetchNotes = async (searchQuery: string) => {
    try {
      const response = await fetch(`/api/search?q=${encodeURIComponent(searchQuery)}&limit=10`)
      const data = await response.json()
      setNotes(data.notes || [])
    } catch (error) {
      console.error('Error fetching notes:', error)
      setNotes([])
    }
  }

  const fetchRecentNotes = async () => {
    try {
      const response = await fetch('/api/notes?limit=10')
      const data = await response.json()
      setNotes(data.notes || [])
    } catch (error) {
      console.error('Error fetching recent notes:', error)
      setNotes([])
    }
  }

  return (
    <Card
      className="fixed z-50 w-80 max-h-80 overflow-y-auto p-2 shadow-lg"
      style={{ top: position.top, left: position.left }}
    >
      <Input
        value={query}
        onChange={(e) => setQuery(e.target.value)}
        placeholder="Search notes..."
        className="mb-2"
        autoFocus
      />
      <div className="space-y-1">
        {notes.length === 0 ? (
          <div className="p-2 text-sm text-muted-foreground text-center">
            No notes found
          </div>
        ) : (
          notes.map((note, index) => (
            <button
              key={note.id}
              onClick={() => onSelect(note)}
              className={`w-full text-left p-2 rounded text-sm transition-colors ${
                index === selectedIndex
                  ? 'bg-accent text-accent-foreground'
                  : 'hover:bg-accent/50'
              }`}
            >
              <div className="font-medium">{note.title}</div>
              <div className="text-xs text-muted-foreground line-clamp-1">
                {note.content}
              </div>
            </button>
          ))
        )}
      </div>
    </Card>
  )
}
