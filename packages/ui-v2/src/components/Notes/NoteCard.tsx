import React from 'react'
import { Note } from '@/types/note'
import { Card, CardContent, CardHeader, CardTitle } from '@/components/ui/card'
import { Button } from '@/components/ui/button'
import { X, Edit, Link } from 'lucide-react'
import { cn } from '@/lib/utils'
import MarkdownIt from 'markdown-it'

const md = new MarkdownIt()

interface NoteCardProps {
  note: Note
  onClose?: () => void
  onEdit?: () => void
  onViewBacklinks?: () => void
  className?: string
  style?: React.CSSProperties
}

export function NoteCard({
  note,
  onClose,
  onEdit,
  onViewBacklinks,
  className,
  style,
}: NoteCardProps) {
  const renderContent = (content: string) => {
    const html = md.render(content)
    return <div dangerouslySetInnerHTML={{ __html: html }} />
  }

  return (
    <Card
      className={cn('w-[280px] shadow-lg', className)}
      style={{
        backgroundColor: note.color || '#FFFFFF',
        ...style,
      }}
    >
      <CardHeader className="p-3 pb-2">
        <div className="flex items-start justify-between gap-2">
          <CardTitle className="text-sm font-semibold line-clamp-2">
            {note.title}
          </CardTitle>
          <div className="flex items-center gap-1">
            {onEdit && (
              <Button
                variant="ghost"
                size="icon"
                className="h-6 w-6"
                onClick={onEdit}
              >
                <Edit className="h-3 w-3" />
              </Button>
            )}
            {onViewBacklinks && (
              <Button
                variant="ghost"
                size="icon"
                className="h-6 w-6"
                onClick={onViewBacklinks}
              >
                <Link className="h-3 w-3" />
              </Button>
            )}
            {onClose && (
              <Button
                variant="ghost"
                size="icon"
                className="h-6 w-6"
                onClick={onClose}
              >
                <X className="h-3 w-3" />
              </Button>
            )}
          </div>
        </div>
      </CardHeader>
      <CardContent className="p-3 pt-0">
        <div className="prose prose-sm max-w-none text-xs">
          {renderContent(note.content)}
        </div>
        {note.file_path && (
          <div className="mt-2 pt-2 border-t text-xs text-muted-foreground">
            {note.file_path}
            {note.ast_node_type && ` (${note.ast_node_type})`}
          </div>
        )}
      </CardContent>
    </Card>
  )
}
