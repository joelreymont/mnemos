// High-level API for Hemis backend

import { JsonRpcClient } from './jsonrpc';
import type { ProjectInfo, ToolInfo, CommandResult } from '../types/jsonrpc';

export class HemisAPI {
  private client: JsonRpcClient;

  constructor(url?: string) {
    this.client = new JsonRpcClient(url);
  }

  /**
   * Get the underlying JSON-RPC client
   */
  getClient(): JsonRpcClient {
    return this.client;
  }

  /**
   * Connect to the backend
   */
  async connect(): Promise<void> {
    return this.client.connect();
  }

  /**
   * Disconnect from the backend
   */
  disconnect(): void {
    this.client.disconnect();
  }

  /**
   * Check if connected
   */
  isConnected(): boolean {
    return this.client.isConnected();
  }

  // =========================================================================
  // Project Management
  // =========================================================================

  /**
   * Open a project
   */
  async openProject(path: string): Promise<ProjectInfo> {
    return this.client.request('project.open', { path });
  }

  /**
   * Get current project info
   */
  async getProjectInfo(): Promise<ProjectInfo> {
    return this.client.request('project.info');
  }

  // =========================================================================
  // Tools
  // =========================================================================

  /**
   * List available tools
   */
  async listTools(): Promise<ToolInfo[]> {
    const result = await this.client.request<{ tools: ToolInfo[] }>('tools/list');
    return result.tools;
  }

  /**
   * Call a tool directly
   */
  async callTool(name: string, args: Record<string, any>): Promise<any> {
    return this.client.request('tools/call', { name, arguments: args });
  }

  // =========================================================================
  // Commands (via Router)
  // =========================================================================

  /**
   * Send a command to the router
   */
  async sendCommand(query: string): Promise<CommandResult> {
    return this.client.request('command', { query });
  }

  /**
   * Send a streaming command (for LLM responses)
   */
  async sendCommandStreaming(
    query: string,
    onChunk: (chunk: string) => void
  ): Promise<void> {
    return this.client.requestStreaming('command', { query }, onChunk);
  }

  // =========================================================================
  // File Operations
  // =========================================================================

  /**
   * Read a file
   */
  async readFile(path: string): Promise<string> {
    const result = await this.client.request<{ content: string }>(
      'tools/call',
      { name: 'file/read', arguments: { path } }
    );
    return result.content;
  }

  /**
   * List files in a directory
   */
  async listFiles(path: string): Promise<string[]> {
    const result = await this.client.request<{ files: string[] }>(
      'tools/call',
      { name: 'file/list', arguments: { path } }
    );
    return result.files;
  }

  // =========================================================================
  // Search
  // =========================================================================

  /**
   * Search for code
   */
  async searchCode(query: string): Promise<any> {
    return this.sendCommand(`search for ${query}`);
  }

  /**
   * Lookup a symbol
   */
  async lookupSymbol(symbol: string): Promise<any> {
    return this.sendCommand(`lookup ${symbol}`);
  }

  // =========================================================================
  // AI Queries
  // =========================================================================

  /**
   * Ask the AI to explain something
   */
  async explain(target: string, onChunk?: (chunk: string) => void): Promise<any> {
    const query = `explain ${target}`;
    if (onChunk) {
      return this.sendCommandStreaming(query, onChunk);
    } else {
      return this.sendCommand(query);
    }
  }

  /**
   * Generic AI query
   */
  async ask(question: string, onChunk?: (chunk: string) => void): Promise<any> {
    if (onChunk) {
      return this.sendCommandStreaming(question, onChunk);
    } else {
      return this.sendCommand(question);
    }
  }

  // =========================================================================
  // Utility
  // =========================================================================

  /**
   * Ping the server
   */
  async ping(): Promise<{ message: string; timestamp: number }> {
    return this.client.request('ping');
  }
}

// Singleton instance
let apiInstance: HemisAPI | null = null;

/**
 * Get the singleton API instance
 */
export function getAPI(url?: string): HemisAPI {
  if (!apiInstance) {
    apiInstance = new HemisAPI(url);
  }
  return apiInstance;
}
