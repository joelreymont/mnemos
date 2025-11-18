import React from 'react'
import { Note } from '@/types/note'
import { NoteCard } from './NoteCard'
import { cn } from '@/lib/utils'

interface NoteStackProps {
  notes: Note[]
  onCloseNote?: (noteId: number) => void
  onEditNote?: (note: Note) => void
  onViewBacklinks?: (noteId: number) => void
  className?: string
}

export function NoteStack({
  notes,
  onCloseNote,
  onEditNote,
  onViewBacklinks,
  className,
}: NoteStackProps) {
  if (notes.length === 0) return null

  return (
    <div className={cn('relative', className)}>
      {notes.map((note, index) => {
        const zIndex = notes.length - index
        const offsetY = index * 4
        const offsetX = index * 2

        return (
          <div
            key={note.id}
            className="absolute transition-all duration-200 hover:z-50"
            style={{
              top: `${offsetY}px`,
              left: `${offsetX}px`,
              zIndex,
            }}
          >
            <NoteCard
              note={note}
              onClose={onCloseNote ? () => onCloseNote(note.id) : undefined}
              onEdit={onEditNote ? () => onEditNote(note) : undefined}
              onViewBacklinks={onViewBacklinks ? () => onViewBacklinks(note.id) : undefined}
              style={{
                boxShadow: `${index * 2}px ${index * 2 + 4}px ${index * 4 + 8}px rgba(0, 0, 0, ${0.1 + index * 0.05})`,
              }}
            />
          </div>
        )
      })}
    </div>
  )
}
