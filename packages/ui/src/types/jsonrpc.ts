// JSON-RPC 2.0 types for Hemis

export interface JsonRpcRequest {
  jsonrpc: '2.0';
  id: number | string;
  method: string;
  params?: Record<string, any>;
}

export interface JsonRpcResponse<T = any> {
  jsonrpc: '2.0';
  id: number | string;
  result?: T;
  error?: JsonRpcError;
}

export interface JsonRpcError {
  code: number;
  message: string;
  data?: any;
}

export interface StreamingChunk {
  chunk?: string;
  done: boolean;
}

// Hemis-specific types

export interface ProjectInfo {
  id: string;
  name: string;
  path: string;
  files?: number;
}

export interface SearchResult {
  file: string;
  line: number;
  column: number;
  content: string;
}

export interface ToolInfo {
  name: string;
  description: string;
  schema: Record<string, any>;
}

export interface CommandResult {
  content?: string;
  chunk?: string;
  done?: boolean;
  data?: any;
}
