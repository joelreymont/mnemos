import React from 'react'
import { Note } from '@/types/note'
import { Tooltip, TooltipContent, TooltipProvider, TooltipTrigger } from '@/components/ui/tooltip'
import { cn } from '@/lib/utils'

interface NoteIndicatorProps {
  notes: Note[]
  onClick: (note: Note) => void
  className?: string
}

export function NoteIndicator({ notes, onClick, className }: NoteIndicatorProps) {
  if (notes.length === 0) return null

  return (
    <div className={cn('flex items-center gap-0.5 py-1', className)}>
      <TooltipProvider>
        {notes.map((note) => (
          <Tooltip key={note.id}>
            <TooltipTrigger asChild>
              <button
                onClick={() => onClick(note)}
                className="w-2 h-2 rounded-sm transition-transform hover:scale-125 focus:outline-none focus:ring-2 focus:ring-ring focus:ring-offset-1"
                style={{ backgroundColor: note.color || '#3B82F6' }}
                aria-label={`Note: ${note.title}`}
              />
            </TooltipTrigger>
            <TooltipContent>
              <p className="font-medium">{note.title}</p>
              <p className="text-xs text-muted-foreground mt-1">
                Click to expand
              </p>
            </TooltipContent>
          </Tooltip>
        ))}
      </TooltipProvider>
    </div>
  )
}
