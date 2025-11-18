import { useState, useEffect } from 'react'
import { Note } from '../../types/note'
import { ASTNode } from '../../types/ast'
import { notesApi, astApi } from '../../services/notes-api'
import { Input } from '../ui/input'
import { Button } from '../ui/button'
import {
  FileCode,
  ChevronRight,
  ChevronDown,
  StickyNote,
  Folder,
  FolderOpen,
  Search,
} from 'lucide-react'
import { cn } from '@/lib/utils'

interface FileNode {
  name: string
  path: string
  type: 'file' | 'directory'
  children?: FileNode[]
  noteCount?: number
}

interface FileBrowserProps {
  onFileSelect?: (path: string) => void
  onNoteSelect?: (note: Note) => void
}

export function FileBrowser({ onFileSelect, onNoteSelect }: FileBrowserProps) {
  const [files, setFiles] = useState<FileNode[]>([])
  const [expandedDirs, setExpandedDirs] = useState<Set<string>>(new Set())
  const [selectedFile, setSelectedFile] = useState<string | null>(null)
  const [fileNotes, setFileNotes] = useState<Note[]>([])
  const [fileAST, setFileAST] = useState<ASTNode | null>(null)
  const [searchQuery, setSearchQuery] = useState('')
  const [loading, setLoading] = useState(false)

  useEffect(() => {
    loadFilesFromNotes()
  }, [])

  const loadFilesFromNotes = async () => {
    try {
      const allNotes = await notesApi.list()
      const filePaths = Array.from(
        new Set(allNotes.map((n) => n.file_path).filter(Boolean))
      ) as string[]

      const fileTree = buildFileTree(filePaths, allNotes)
      setFiles(fileTree)
    } catch (err) {
      console.error('Failed to load files:', err)
    }
  }

  const buildFileTree = (paths: string[], notes: Note[]): FileNode[] => {
    const root: { [key: string]: FileNode } = {}

    paths.forEach((path) => {
      const parts = path.split('/')
      let current = root

      parts.forEach((part, index) => {
        const isLast = index === parts.length - 1
        const fullPath = parts.slice(0, index + 1).join('/')

        if (!current[part]) {
          const noteCount = notes.filter((n) => n.file_path === fullPath).length
          current[part] = {
            name: part,
            path: fullPath,
            type: isLast ? 'file' : 'directory',
            children: isLast ? undefined : ({} as any),
            noteCount: isLast ? noteCount : undefined,
          }
        }

        if (!isLast) {
          current = current[part].children as any
        }
      })
    })

    const convertToArray = (obj: any): FileNode[] => {
      return Object.values(obj).map((node: any) => {
        if (node.children) {
          return {
            ...node,
            children: convertToArray(node.children),
          }
        }
        return node
      })
    }

    return convertToArray(root)
  }

  const toggleDirectory = (path: string) => {
    const newExpanded = new Set(expandedDirs)
    if (newExpanded.has(path)) {
      newExpanded.delete(path)
    } else {
      newExpanded.add(path)
    }
    setExpandedDirs(newExpanded)
  }

  const handleFileClick = async (path: string) => {
    setSelectedFile(path)
    setLoading(true)

    try {
      const notes = await notesApi.list({ file_path: path })
      setFileNotes(notes)

      try {
        const parseResult = await astApi.parse(path, 'javascript')
        setFileAST(parseResult.ast)
      } catch (err) {
        console.error('Failed to parse file:', err)
        setFileAST(null)
      }

      onFileSelect?.(path)
    } catch (err) {
      console.error('Failed to load file notes:', err)
    } finally {
      setLoading(false)
    }
  }

  const filterFiles = (nodes: FileNode[], query: string): FileNode[] => {
    if (!query) return nodes

    return nodes
      .map((node) => {
        if (node.type === 'file') {
          return node.name.toLowerCase().includes(query.toLowerCase()) ? node : null
        } else {
          const filteredChildren = node.children
            ? filterFiles(node.children, query)
            : []
          if (filteredChildren.length > 0) {
            return { ...node, children: filteredChildren }
          }
          return null
        }
      })
      .filter(Boolean) as FileNode[]
  }

  const renderFileTree = (nodes: FileNode[], depth: number = 0) => {
    return nodes.map((node) => (
      <div key={node.path}>
        <div
          className={cn(
            'flex items-center gap-2 py-1 px-2 hover:bg-accent cursor-pointer rounded-sm text-sm',
            selectedFile === node.path && 'bg-accent'
          )}
          style={{ paddingLeft: `${depth * 16 + 8}px` }}
          onClick={() => {
            if (node.type === 'directory') {
              toggleDirectory(node.path)
            } else {
              handleFileClick(node.path)
            }
          }}
        >
          {node.type === 'directory' ? (
            <>
              {expandedDirs.has(node.path) ? (
                <ChevronDown className="h-4 w-4 text-muted-foreground" />
              ) : (
                <ChevronRight className="h-4 w-4 text-muted-foreground" />
              )}
              {expandedDirs.has(node.path) ? (
                <FolderOpen className="h-4 w-4 text-blue-500" />
              ) : (
                <Folder className="h-4 w-4 text-blue-500" />
              )}
            </>
          ) : (
            <>
              <div className="w-4" />
              <FileCode className="h-4 w-4 text-muted-foreground" />
            </>
          )}
          <span className="flex-1">{node.name}</span>
          {node.noteCount !== undefined && node.noteCount > 0 && (
            <div className="flex items-center gap-1 text-xs text-muted-foreground">
              <StickyNote className="h-3 w-3" />
              <span>{node.noteCount}</span>
            </div>
          )}
        </div>
        {node.type === 'directory' &&
          expandedDirs.has(node.path) &&
          node.children &&
          renderFileTree(node.children, depth + 1)}
      </div>
    ))
  }

  const filteredFiles = filterFiles(files, searchQuery)

  return (
    <div className="flex flex-col h-full">
      <div className="border-b p-4 space-y-3">
        <h2 className="text-lg font-semibold">Files</h2>
        <div className="relative">
          <Search className="absolute left-3 top-1/2 transform -translate-y-1/2 h-4 w-4 text-muted-foreground" />
          <Input
            placeholder="Search files..."
            value={searchQuery}
            onChange={(e) => setSearchQuery(e.target.value)}
            className="pl-10"
          />
        </div>
      </div>

      <div className="flex-1 overflow-auto">
        <div className="p-2">
          {filteredFiles.length > 0 ? (
            renderFileTree(filteredFiles)
          ) : (
            <div className="text-center py-8 text-muted-foreground text-sm">
              {searchQuery ? 'No files found' : 'No files with notes'}
            </div>
          )}
        </div>
      </div>

      {selectedFile && (
        <div className="border-t p-4 max-h-[40vh] overflow-auto">
          <h3 className="text-sm font-semibold mb-2">Notes in {selectedFile}</h3>
          {loading ? (
            <div className="text-sm text-muted-foreground">Loading...</div>
          ) : fileNotes.length > 0 ? (
            <div className="space-y-2">
              {fileNotes.map((note) => (
                <div
                  key={note.id}
                  className="p-2 border rounded-sm hover:bg-accent cursor-pointer"
                  onClick={() => onNoteSelect?.(note)}
                >
                  <div className="flex items-start justify-between gap-2">
                    <div className="flex-1">
                      <div className="font-medium text-sm">{note.title}</div>
                      {note.ast_node_type && (
                        <div className="text-xs text-muted-foreground mt-1">
                          {note.ast_node_type}
                          {note.ast_node_range && (
                            <span className="ml-1">
                              (L{note.ast_node_range.start.line}:
                              {note.ast_node_range.start.column})
                            </span>
                          )}
                        </div>
                      )}
                    </div>
                    <div
                      className="w-3 h-3 rounded-sm"
                      style={{ backgroundColor: note.color || '#3B82F6' }}
                    />
                  </div>
                </div>
              ))}
            </div>
          ) : (
            <div className="text-sm text-muted-foreground">No notes in this file</div>
          )}

          {fileAST && (
            <div className="mt-4 pt-4 border-t">
              <h3 className="text-sm font-semibold mb-2">AST Summary</h3>
              <div className="text-xs text-muted-foreground">
                Parsed {fileAST.children?.length || 0} top-level nodes
              </div>
            </div>
          )}
        </div>
      )}
    </div>
  )
}
