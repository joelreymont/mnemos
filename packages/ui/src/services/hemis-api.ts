// HTTP-based JSON-RPC client for Hemis backend
declare global {
  interface Window {
    __LAURI__?: {
      invoke: (command: string, args?: any) => Promise<any>;
    };
    HEMIS?: {
      callBackend: (payload: { method: string; params?: any }) => Promise<any>;
      health: () => Promise<any>;
      getLogs: (count?: number) => Promise<any>;
      getState: () => Promise<any>;
      eval: (form: string) => Promise<any>;
      setLogLevel: (level: string) => Promise<any>;
      backendUrl: string;
      slynkPort: number;
    };
  }
}

// Initialize HEMIS from __LAURI__ bridge if available (embedded mode)
// This runs immediately when the module loads
function initHemisFromLauri(): void {
  if (typeof window === 'undefined') return;
  if (window.HEMIS) return; // Already initialized
  if (!window.__LAURI__) return; // Not in Lauri environment

  console.log('[Hemis] Initializing HEMIS bridge from __LAURI__');

  window.HEMIS = {
    callBackend: (payload: { method: string; params?: any }) => {
      return window.__LAURI__!.invoke('backend.call', payload);
    },
    health: () => {
      return window.__LAURI__!.invoke('backend.health', {});
    },
    getLogs: (count?: number) => {
      return window.__LAURI__!.invoke('debug.logs', { count: count || 50 });
    },
    getState: () => {
      return window.__LAURI__!.invoke('debug.state', {});
    },
    eval: (form: string) => {
      return window.__LAURI__!.invoke('debug.eval', { form });
    },
    setLogLevel: (level: string) => {
      return window.__LAURI__!.invoke('debug.setLogLevel', { level });
    },
    backendUrl: 'embedded://hemis',
    slynkPort: 4008,
  };

  console.log('[Hemis] HEMIS bridge initialized from __LAURI__');
}

// Run initialization immediately
initHemisFromLauri();

interface JsonRpcRequest {
  jsonrpc: '2.0';
  method: string;
  params?: any;
  id: number | string;
}

interface JsonRpcResponse<T = any> {
  jsonrpc: '2.0';
  result?: T;
  error?: {
    code: number;
    message: string;
  };
  id: number | string;
}

export class HemisApiClient {
  private url: string;
  private requestId = 0;

  constructor(url: string = 'http://127.0.0.1:7777/api/') {
    this.url = url;
  }

  private async call<T = any>(method: string, params?: any): Promise<T> {
    const request: JsonRpcRequest = {
      jsonrpc: '2.0',
      method,
      params: params || {},
      id: ++this.requestId,
    };

    const useEmbedded = typeof window !== 'undefined' && window.HEMIS;

    try {
      if (useEmbedded) {
        const data = await window.HEMIS!.callBackend({
          method: request.method,
          params: request.params,
        });
        if (data?.error) {
          throw new Error(
            `JSON-RPC error ${data.error.code ?? ''}: ${data.error.message ?? data.error}`
          );
        }
        return (data?.result ?? data) as T;
      }

      const response = await fetch(this.url, {
        method: 'POST',
        headers: {
          'Content-Type': 'application/json',
        },
        body: JSON.stringify(request),
      });

      const data: JsonRpcResponse<T> = await response.json();

      if (data.error) {
        throw new Error(`JSON-RPC error ${data.error.code}: ${data.error.message}`);
      }

      return data.result!;
    } catch (error) {
      console.error(`[Hemis API] Error calling ${method}:`, error);
      throw error;
    }
  }

  // Notes API
  async createNote(params: {
    title: string;
    content: string;
    color?: string;
    filePath: string;
    astNodeId?: string;
    position?: { line: number; column: number };
    tags?: string[];
  }) {
    return this.call('notes.create', params);
  }

  async updateNote(params: {
    id: number;
    title?: string;
    content?: string;
    color?: string;
    tags?: string[];
  }) {
    return this.call('notes.update', params);
  }

  async deleteNote(id: number) {
    return this.call('notes.delete', { id });
  }

  async getNote(id: number) {
    return this.call('notes.get', { id });
  }

  async listNotes(params?: {
    filePath?: string;
    astNodeId?: string;
    tag?: string;
    limit?: number;
    offset?: number;
  }) {
    return this.call('notes.list', params);
  }

  async searchNotes(query: string) {
    return this.call('notes.search', { query });
  }

  async getBacklinks(noteId: number) {
    return this.call('notes.backlinks', { noteId });
  }

  async updateNoteTitle(id: number, newTitle: string) {
    return this.call('notes.updateTitle', { id, newTitle });
  }

  // Files API
  async listFiles(params: {
    projectPath: string;
    pattern?: string;
    recursive?: boolean;
  }) {
    return this.call('files.list', params);
  }

  async readFile(filePath: string) {
    return this.call('files.read', { filePath });
  }

  async parseFile(params: { filePath: string; content?: string }) {
    return this.call('files.parse', params);
  }

  // AST API
  async getNodeAt(params: {
    filePath: string;
    line: number;
    column: number;
  }) {
    return this.call('ast.nodeAt', params);
  }

  async getNodeById(params: { nodeId: string; filePath: string }) {
    return this.call('ast.nodeById', params);
  }

  // Health check
  async healthCheck() {
    try {
      if (typeof window !== 'undefined' && window.HEMIS) {
        const res = await window.HEMIS.health();
        if (res?.status === 'ok') return true;
        if (res?.jsonrpc === '2.0' && res?.result?.status === 'ok') return true;
        return false;
      }
      const response = await fetch(this.url.replace('/api/', '/health'));
      if (!response.ok) return false;
      const data = await response.json();
      return data.status === 'ok';
    } catch {
      return false;
    }
  }
}

// Export singleton instance
export const hemisApi = new HemisApiClient();
