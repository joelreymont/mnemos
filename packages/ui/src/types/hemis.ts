// Type definitions for Hemis

export interface Note {
  id: number;
  title: string;
  content: string;
  color: 'yellow' | 'pink' | 'blue' | 'green' | 'purple';
  filePath: string;
  astNodeId?: string;
  position?: {
    line: number;
    column: number;
  };
  createdAt: string;
  updatedAt: string;
  tags?: string[];
  linkedNotes?: Array<{ id: number; title: string }>;
  backlinks?: Array<{ id: number; title: string }>;
}

export interface FileNode {
  name: string;
  path: string;
  relativePath: string;
  isDirectory: boolean;
  language?: string;
  children?: FileNode[];
}

export interface FileContent {
  filePath: string;
  content: string;
  language: string;
  size: number;
}

export interface ASTNode {
  type: string;
  nodeId: string;
  text?: string;
  range: {
    start: { line: number; column: number };
    end: { line: number; column: number };
  };
}
