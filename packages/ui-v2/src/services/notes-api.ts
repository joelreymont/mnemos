import { Note, CreateNoteRequest, UpdateNoteRequest } from '../types/note'
import { ASTNode, ParseResult } from '../types/ast'
import { Tag, TagTree } from '../types/tag'

const API_BASE_URL = '/api'

interface JSONRPCRequest {
  jsonrpc: '2.0'
  method: string
  params: any
  id: number
}

interface JSONRPCResponse<T = any> {
  jsonrpc: '2.0'
  id: number
  result?: T
  error?: {
    code: number
    message: string
  }
}

let requestId = 0

async function rpcCall<T>(method: string, params: any = {}): Promise<T> {
  const request: JSONRPCRequest = {
    jsonrpc: '2.0',
    method,
    params,
    id: ++requestId,
  }

  const response = await fetch(API_BASE_URL, {
    method: 'POST',
    headers: {
      'Content-Type': 'application/json',
    },
    body: JSON.stringify(request),
  })

  if (!response.ok) {
    throw new Error(`HTTP error: ${response.status}`)
  }

  const jsonResponse: JSONRPCResponse<T> = await response.json()

  if (jsonResponse.error) {
    throw new Error(jsonResponse.error.message)
  }

  return jsonResponse.result!
}

export const notesApi = {
  async create(request: CreateNoteRequest): Promise<Note> {
    const result = await rpcCall<{ success: boolean; note: Note }>('notes.create', request)
    if (!result.success) {
      throw new Error('Failed to create note')
    }
    return result.note
  },

  async get(id: number): Promise<Note> {
    const result = await rpcCall<{ success: boolean; note: Note }>('notes.get', { id })
    if (!result.success) {
      throw new Error('Note not found')
    }
    return result.note
  },

  async update(id: number, request: UpdateNoteRequest): Promise<Note> {
    const result = await rpcCall<{ success: boolean; note: Note }>('notes.update', {
      id,
      ...request,
    })
    if (!result.success) {
      throw new Error('Failed to update note')
    }
    return result.note
  },

  async delete(id: number): Promise<void> {
    const result = await rpcCall<{ success: boolean }>('notes.delete', { id })
    if (!result.success) {
      throw new Error('Failed to delete note')
    }
  },

  async list(filters?: {
    file_path?: string
    tag?: string
    search?: string
    limit?: number
    offset?: number
  }): Promise<Note[]> {
    const result = await rpcCall<{ success: boolean; notes: Note[] }>('notes.list', filters || {})
    if (!result.success) {
      throw new Error('Failed to list notes')
    }
    return result.notes
  },

  async getBacklinks(id: number): Promise<Note[]> {
    const result = await rpcCall<{ success: boolean; backlinks: Note[] }>('notes.backlinks', { id })
    if (!result.success) {
      throw new Error('Failed to get backlinks')
    }
    return result.backlinks
  },
}

export const astApi = {
  async parse(file_path: string, language: string = 'javascript'): Promise<ParseResult> {
    const result = await rpcCall<{
      success: boolean
      ast: ASTNode
      language: string
      file_path: string
    }>('ast.parse', { file_path, language })
    if (!result.success) {
      throw new Error('Failed to parse file')
    }
    return {
      ast: result.ast,
      language: result.language,
      file_path: result.file_path,
    }
  },

  async getNodeInfo(
    file_path: string,
    position: { line: number; column: number },
    language: string = 'javascript'
  ): Promise<ASTNode> {
    const result = await rpcCall<{ success: boolean; node: ASTNode }>('ast.nodeInfo', {
      file_path,
      line: position.line,
      column: position.column,
      language,
    })
    if (!result.success) {
      throw new Error('Node not found')
    }
    return result.node
  },
}

export const tagsApi = {
  async create(path: string): Promise<Tag> {
    const result = await rpcCall<{ success: boolean; tag: Tag }>('tags.create', { path })
    if (!result.success) {
      throw new Error('Failed to create tag')
    }
    return result.tag
  },

  async getTree(): Promise<TagTree[]> {
    const result = await rpcCall<{ success: boolean; tree: TagTree[] }>('tags.tree', {})
    if (!result.success) {
      throw new Error('Failed to get tag tree')
    }
    return result.tree
  },

  async getNotes(tagId: number, includeChildren: boolean = false): Promise<Note[]> {
    const result = await rpcCall<{ success: boolean; notes: Note[] }>('tags.notes', {
      tag_id: tagId,
      include_children: includeChildren,
    })
    if (!result.success) {
      throw new Error('Failed to get notes for tag')
    }
    return result.notes
  },
}

export const searchApi = {
  async search(
    query: string,
    options?: {
      tags?: string[]
      file_path?: string
      limit?: number
      offset?: number
    }
  ): Promise<Note[]> {
    const result = await rpcCall<{ success: boolean; notes: Note[] }>('search.notes', {
      q: query,
      ...options,
    })
    if (!result.success) {
      throw new Error('Search failed')
    }
    return result.notes
  },

  async getSuggestions(prefix: string, limit: number = 10): Promise<Note[]> {
    const result = await rpcCall<{ success: boolean; suggestions: Note[] }>('search.suggestions', {
      prefix,
      limit,
    })
    if (!result.success) {
      throw new Error('Failed to get suggestions')
    }
    return result.suggestions
  },
}
