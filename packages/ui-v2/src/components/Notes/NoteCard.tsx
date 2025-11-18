import React from 'react'
import { Note } from '@/types/note'
import { Card, CardContent, CardHeader, CardTitle } from '@/components/ui/card'
import { Button } from '@/components/ui/button'
import { X, Edit, Link, Trash2 } from 'lucide-react'
import { cn } from '@/lib/utils'
import MarkdownIt from 'markdown-it'

const md = new MarkdownIt()

interface NoteCardProps {
  note: Note
  onClose?: () => void
  onEdit?: () => void
  onDelete?: () => void
  onViewBacklinks?: () => void
  expanded?: boolean
  className?: string
  style?: React.CSSProperties
}

export function NoteCard({
  note,
  onClose,
  onEdit,
  onDelete,
  onViewBacklinks,
  expanded = false,
  className,
  style,
}: NoteCardProps) {
  const renderContent = (content: string) => {
    const html = md.render(content)
    return <div dangerouslySetInnerHTML={{ __html: html }} />
  }

  const formatDate = (dateStr: string) => {
    const date = new Date(dateStr)
    return date.toLocaleDateString() + ' ' + date.toLocaleTimeString()
  }

  return (
    <Card
      className={cn(expanded ? 'w-full' : 'w-[280px]', 'shadow-lg', className)}
      style={{
        backgroundColor: note.color || '#FFFFFF',
        ...style,
      }}
    >
      <CardHeader className="p-3 pb-2">
        <div className="flex items-start justify-between gap-2">
          <CardTitle className={cn('font-semibold', expanded ? 'text-lg' : 'text-sm line-clamp-2')}>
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
            {onDelete && (
              <Button
                variant="ghost"
                size="icon"
                className="h-6 w-6 hover:text-destructive"
                onClick={onDelete}
              >
                <Trash2 className="h-3 w-3" />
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
        {expanded && (
          <div className="text-xs text-muted-foreground mt-2 space-y-1">
            <div>Created: {formatDate(note.created_at)}</div>
            <div>Updated: {formatDate(note.updated_at)}</div>
          </div>
        )}
      </CardHeader>
      <CardContent className="p-3 pt-0">
        <div className={cn('prose max-w-none', expanded ? 'prose-base' : 'prose-sm text-xs')}>
          {renderContent(note.content)}
        </div>
        {note.file_path && (
          <div className="mt-2 pt-2 border-t text-xs text-muted-foreground">
            <div className="font-medium">File: {note.file_path}</div>
            {note.ast_node_type && (
              <div className="mt-1">
                Node: {note.ast_node_type}
                {note.ast_node_range && (
                  <span className="ml-2">
                    (L{note.ast_node_range.start.line}:{note.ast_node_range.start.column} - L{note.ast_node_range.end.line}:{note.ast_node_range.end.column})
                  </span>
                )}
              </div>
            )}
          </div>
        )}
      </CardContent>
    </Card>
  )
}
