/**
 * Hemis API Client for Mobile
 *
 * Shared API client that works with both mobile and web
 */

import axios, { AxiosInstance } from 'axios';
import AsyncStorage from '@react-native-async-storage/async-storage';

export interface Note {
  id: number;
  title: string;
  content: string;
  tags: string[];
  createdAt: number;
  updatedAt: number;
}

export interface CreateNoteParams {
  title: string;
  content: string;
  tags?: string[];
}

export interface SearchParams {
  query: string;
  tags?: string[];
  limit?: number;
  offset?: number;
}

export class HemisAPIClient {
  private client: AxiosInstance;
  private baseURL: string;
  private requestIdCounter = 0;

  constructor(baseURL: string = 'http://localhost:7777') {
    this.baseURL = baseURL;
    this.client = axios.create({
      baseURL: `${baseURL}/api/v1`,
      headers: {
        'Content-Type': 'application/json',
      },
      timeout: 10000,
    });
  }

  /**
   * Make JSON-RPC 2.0 request
   */
  private async rpc<T>(method: string, params: any = {}): Promise<T> {
    const id = ++this.requestIdCounter;

    try {
      const response = await this.client.post('', {
        jsonrpc: '2.0',
        method,
        params,
        id,
      });

      if (response.data.error) {
        throw new Error(response.data.error.message || 'RPC Error');
      }

      return response.data.result as T;
    } catch (error) {
      if (axios.isAxiosError(error)) {
        throw new Error(`API Error: ${error.message}`);
      }
      throw error;
    }
  }

  /**
   * Create a new note
   */
  async createNote(params: CreateNoteParams): Promise<Note> {
    const result = await this.rpc<any>('notes.create', params);
    return this.parseNote(result);
  }

  /**
   * Get a note by ID
   */
  async getNote(id: number): Promise<Note> {
    const result = await this.rpc<any>('notes.get', { id });
    return this.parseNote(result);
  }

  /**
   * Update a note
   */
  async updateNote(id: number, updates: Partial<CreateNoteParams>): Promise<Note> {
    const result = await this.rpc<any>('notes.update', { id, ...updates });
    return this.parseNote(result);
  }

  /**
   * Delete a note
   */
  async deleteNote(id: number): Promise<boolean> {
    const result = await this.rpc<any>('notes.delete', { id });
    return result.success;
  }

  /**
   * List all notes
   */
  async listNotes(limit?: number, offset?: number): Promise<Note[]> {
    const result = await this.rpc<any>('notes.list', { limit, offset });
    return (result.notes || []).map((n: any) => this.parseNote(n));
  }

  /**
   * Search notes
   */
  async searchNotes(params: SearchParams): Promise<Note[]> {
    const result = await this.rpc<any>('search.notes', params);
    return (result.results || []).map((n: any) => this.parseNote(n));
  }

  /**
   * Get server health
   */
  async health(): Promise<{ status: string }> {
    try {
      const response = await axios.get(`${this.baseURL}/health`);
      return response.data;
    } catch {
      return { status: 'unhealthy' };
    }
  }

  /**
   * Parse note from API response
   */
  private parseNote(data: any): Note {
    return {
      id: data.id,
      title: data.title || '',
      content: data.content || '',
      tags: data.tags || [],
      createdAt: data.created_at || data.createdAt || Date.now(),
      updatedAt: data.updated_at || data.updatedAt || Date.now(),
    };
  }
}

/**
 * Offline cache for notes
 */
export class OfflineCache {
  private static CACHE_KEY = '@hemis:notes';
  private static PENDING_KEY = '@hemis:pending';

  /**
   * Save notes to cache
   */
  static async saveNotes(notes: Note[]): Promise<void> {
    await AsyncStorage.setItem(this.CACHE_KEY, JSON.stringify(notes));
  }

  /**
   * Load notes from cache
   */
  static async loadNotes(): Promise<Note[]> {
    const data = await AsyncStorage.getItem(this.CACHE_KEY);
    return data ? JSON.parse(data) : [];
  }

  /**
   * Add pending operation (for offline sync)
   */
  static async addPending(operation: any): Promise<void> {
    const pending = await this.loadPending();
    pending.push(operation);
    await AsyncStorage.setItem(this.PENDING_KEY, JSON.stringify(pending));
  }

  /**
   * Load pending operations
   */
  static async loadPending(): Promise<any[]> {
    const data = await AsyncStorage.getItem(this.PENDING_KEY);
    return data ? JSON.parse(data) : [];
  }

  /**
   * Clear pending operations
   */
  static async clearPending(): Promise<void> {
    await AsyncStorage.removeItem(this.PENDING_KEY);
  }
}

// Singleton instance
export const api = new HemisAPIClient();
