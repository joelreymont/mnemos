export interface Tag {
  id: number
  path: string
  level: number
  parent_id?: number
}

export interface TagTree extends Tag {
  children: TagTree[]
}

export interface NoteTag {
  note_id: number
  tag_id: number
}

export function parseTagPath(path: string): string[] {
  return path.split('/').filter(Boolean)
}

export function buildTagPath(segments: string[]): string {
  return segments.join('/')
}
