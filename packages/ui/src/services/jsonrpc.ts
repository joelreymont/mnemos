// JSON-RPC WebSocket client for Hemis

import type {
  JsonRpcRequest,
  JsonRpcResponse,
  JsonRpcError,
} from '../types/jsonrpc';

export type MessageHandler = (response: JsonRpcResponse) => void;
export type ErrorHandler = (error: Error) => void;

export class JsonRpcClient {
  private ws: WebSocket | null = null;
  private url: string;
  private requestId = 0;
  private pending = new Map<number | string, MessageHandler>();
  private reconnectDelay = 1000;
  private maxReconnectDelay = 30000;
  private reconnectAttempts = 0;
  private isIntentionallyClosed = false;

  // Event handlers
  public onConnected?: () => void;
  public onDisconnected?: () => void;
  public onError?: ErrorHandler;

  constructor(url: string = 'ws://localhost:8080/rpc') {
    this.url = url;
  }

  /**
   * Connect to the WebSocket server
   */
  connect(): Promise<void> {
    return new Promise((resolve, reject) => {
      try {
        this.isIntentionallyClosed = false;
        this.ws = new WebSocket(this.url);

        this.ws.onopen = () => {
          console.log('[JSON-RPC] Connected to', this.url);
          this.reconnectAttempts = 0;
          this.reconnectDelay = 1000;
          this.onConnected?.();
          resolve();
        };

        this.ws.onmessage = (event) => {
          this.handleMessage(event.data);
        };

        this.ws.onerror = (error) => {
          console.error('[JSON-RPC] WebSocket error:', error);
          const err = new Error('WebSocket connection error');
          this.onError?.(err);
          reject(err);
        };

        this.ws.onclose = () => {
          console.log('[JSON-RPC] Disconnected');
          this.onDisconnected?.();
          this.ws = null;

          // Attempt to reconnect unless intentionally closed
          if (!this.isIntentionallyClosed) {
            this.scheduleReconnect();
          }
        };
      } catch (error) {
        reject(error);
      }
    });
  }

  /**
   * Close the WebSocket connection
   */
  disconnect(): void {
    this.isIntentionallyClosed = true;
    if (this.ws) {
      this.ws.close();
      this.ws = null;
    }
    this.pending.clear();
  }

  /**
   * Check if connected
   */
  isConnected(): boolean {
    return this.ws !== null && this.ws.readyState === WebSocket.OPEN;
  }

  /**
   * Send a JSON-RPC request
   */
  async request<T = any>(
    method: string,
    params?: Record<string, any>
  ): Promise<T> {
    if (!this.isConnected()) {
      throw new Error('Not connected to server');
    }

    const id = ++this.requestId;
    const request: JsonRpcRequest = {
      jsonrpc: '2.0',
      id,
      method,
      params,
    };

    return new Promise((resolve, reject) => {
      this.pending.set(id, (response) => {
        if (response.error) {
          reject(new JsonRpcError(response.error));
        } else {
          resolve(response.result);
        }
      });

      this.send(request);
    });
  }

  /**
   * Send a streaming request (for LLM responses)
   */
  async requestStreaming(
    method: string,
    params: Record<string, any>,
    onChunk: (chunk: string) => void
  ): Promise<void> {
    if (!this.isConnected()) {
      throw new Error('Not connected to server');
    }

    const id = ++this.requestId;
    const request: JsonRpcRequest = {
      jsonrpc: '2.0',
      id,
      method,
      params: { ...params, stream: true },
    };

    return new Promise((resolve, reject) => {
      this.pending.set(id, (response) => {
        if (response.error) {
          reject(new JsonRpcError(response.error));
        } else if (response.result) {
          const { chunk, done } = response.result;
          if (chunk) {
            onChunk(chunk);
          }
          if (done) {
            resolve();
          }
        }
      });

      this.send(request);
    });
  }

  /**
   * Send a raw JSON-RPC request
   */
  private send(request: JsonRpcRequest): void {
    if (!this.ws || this.ws.readyState !== WebSocket.OPEN) {
      throw new Error('WebSocket is not open');
    }

    const message = JSON.stringify(request);
    this.ws.send(message);
  }

  /**
   * Handle incoming message
   */
  private handleMessage(data: string): void {
    try {
      const response: JsonRpcResponse = JSON.parse(data);

      // Call the pending handler
      const handler = this.pending.get(response.id);
      if (handler) {
        handler(response);

        // Remove handler if done (not streaming)
        if (!response.result?.done === false) {
          this.pending.delete(response.id);
        }
      }
    } catch (error) {
      console.error('[JSON-RPC] Failed to parse message:', error);
      this.onError?.(error as Error);
    }
  }

  /**
   * Schedule a reconnection attempt
   */
  private scheduleReconnect(): void {
    const delay = Math.min(
      this.reconnectDelay * Math.pow(2, this.reconnectAttempts),
      this.maxReconnectDelay
    );

    console.log(`[JSON-RPC] Reconnecting in ${delay}ms (attempt ${this.reconnectAttempts + 1})`);

    setTimeout(() => {
      this.reconnectAttempts++;
      this.connect().catch((error) => {
        console.error('[JSON-RPC] Reconnection failed:', error);
      });
    }, delay);
  }
}

/**
 * JSON-RPC error class
 */
export class JsonRpcError extends Error {
  code: number;
  data?: any;

  constructor(error: { code: number; message: string; data?: any }) {
    super(error.message);
    this.name = 'JsonRpcError';
    this.code = error.code;
    this.data = error.data;
  }
}
