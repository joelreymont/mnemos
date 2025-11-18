export interface Note {
  id: number
  title: string
  content: string
  created_at: string
  updated_at: string
  file_path?: string
  ast_node_id?: string
  ast_node_type?: string
  ast_node_range?: ASTRange
  color?: string
}

export interface ASTRange {
  start: {
    line: number
    column: number
  }
  end: {
    line: number
    column: number
  }
}

export interface NoteLink {
  id: number
  source_note_id: number
  target_note_id: number
  created_at: string
}

export interface CreateNoteRequest {
  title: string
  content: string
  file_path?: string
  ast_node_id?: string
  ast_node_type?: string
  ast_node_range?: ASTRange
  color?: string
}

export interface UpdateNoteRequest {
  title?: string
  content?: string
  color?: string
}

export interface NoteWithBacklinks extends Note {
  backlinks: Note[]
}
