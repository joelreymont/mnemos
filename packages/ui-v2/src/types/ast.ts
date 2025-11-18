export interface ASTNode {
  id: string
  type: string
  range: ASTRange
  text?: string
  children?: ASTNode[]
}

export interface ASTRange {
  start: Position
  end: Position
}

export interface Position {
  line: number
  column: number
}

export interface ParseResult {
  ast: ASTNode
  language: string
  file_path: string
}
