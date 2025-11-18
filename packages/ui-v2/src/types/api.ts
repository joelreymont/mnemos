import { Note, CreateNoteRequest, UpdateNoteRequest } from './note'
import { Tag, TagTree } from './tag'
import { ParseResult, ASTNode } from './ast'

export interface APIResponse<T = unknown> {
  success: boolean
  data?: T
  error?: string
}

export interface NotesAPI {
  create(request: CreateNoteRequest): Promise<Note>
  get(id: number): Promise<Note>
  update(id: number, request: UpdateNoteRequest): Promise<Note>
  delete(id: number): Promise<void>
  list(filters?: NoteFilters): Promise<Note[]>
  getBacklinks(id: number): Promise<Note[]>
}

export interface NoteFilters {
  file_path?: string
  tag?: string
  search?: string
}

export interface ASTAPI {
  parse(file_path: string, language: string): Promise<ParseResult>
  getNodeInfo(file_path: string, position: { line: number; column: number }): Promise<ASTNode>
}

export interface TagsAPI {
  create(path: string): Promise<Tag>
  getTree(): Promise<TagTree[]>
  getNotes(tagId: number): Promise<Note[]>
}

export interface SearchAPI {
  search(query: string, options?: SearchOptions): Promise<Note[]>
}

export interface SearchOptions {
  tags?: string[]
  file_path?: string
}
