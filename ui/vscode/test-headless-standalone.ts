#!/usr/bin/env node

/**
 * Standalone headless test for explain-region functionality
 *
 * This script demonstrates TRUE HEADLESS testing on macOS:
 * - No VSCode launch
 * - No Electron windows
 * - Direct RPC communication with backend
 * - Can be run from command line or CI
 *
 * Usage:
 *   export HEMIS_BACKEND=/path/to/hemis
 *   npx ts-node test-headless-standalone.ts
 */

import * as path from 'path';
import * as fs from 'fs';
import * as os from 'os';
import * as net from 'net';
import { spawn } from 'child_process';

// Simple RPC client
class TestRpcClient {
  private socket: net.Socket | null = null;
  private requestId = 0;
  private pending: Map<number, { resolve: (v: any) => void; reject: (e: Error) => void }> = new Map();
  private buffer = '';

  constructor(
    private hemisDir: string,
    private backendPath: string
  ) {}

  private getSocketPath(): string {
    return path.join(this.hemisDir, 'hemis.sock');
  }

  private socketExists(): boolean {
    return fs.existsSync(this.getSocketPath());
  }

  async startServer(): Promise<void> {
    if (!fs.existsSync(this.hemisDir)) {
      fs.mkdirSync(this.hemisDir, { recursive: true });
    }

    const env: Record<string, string | undefined> = { ...process.env };
    env['HEMIS_DIR'] = this.hemisDir;
    env['HEMIS_DB_PATH'] = path.join(this.hemisDir, 'hemis.db');

    const logPath = path.join(this.hemisDir, 'hemis.log');
    const logFd = fs.openSync(logPath, 'a');

    const proc = spawn(this.backendPath, ['--serve'], {
      detached: true,
      stdio: ['ignore', logFd, logFd],
      env,
    });

    proc.unref();
    fs.closeSync(logFd);
  }

  async waitForSocket(timeoutMs: number): Promise<boolean> {
    const deadline = Date.now() + timeoutMs;
    while (Date.now() < deadline) {
      if (this.socketExists()) {
        return true;
      }
      await new Promise(resolve => setTimeout(resolve, 100));
    }
    return false;
  }

  async connect(): Promise<void> {
    return new Promise((resolve, reject) => {
      this.socket = net.createConnection(this.getSocketPath());

      this.socket.on('connect', () => {
        resolve();
      });

      this.socket.on('data', (data: Buffer) => {
        this.onData(data.toString());
      });

      this.socket.on('error', (err) => {
        reject(err);
      });

      this.socket.on('close', () => {
        this.socket = null;
      });
    });
  }

  async start(): Promise<void> {
    if (this.socketExists()) {
      try {
        await this.connect();
        return;
      } catch {
        // Socket exists but can't connect, start server
      }
    }

    await this.startServer();
    if (!await this.waitForSocket(5000)) {
      throw new Error('Server failed to create socket');
    }
    await new Promise(resolve => setTimeout(resolve, 100));
    await this.connect();
  }

  async request<T>(method: string, params: object = {}): Promise<T> {
    if (!this.socket) {
      throw new Error('Not connected');
    }

    return new Promise((resolve, reject) => {
      const id = ++this.requestId;
      const request = {
        jsonrpc: '2.0',
        method,
        params,
        id,
      };

      this.pending.set(id, { resolve, reject });

      const body = JSON.stringify(request);
      const message = `Content-Length: ${Buffer.byteLength(body)}\r\n\r\n${body}`;
      this.socket!.write(message);
    });
  }

  private onData(data: string): void {
    this.buffer += data;

    while (true) {
      const headerEnd = this.buffer.indexOf('\r\n\r\n');
      if (headerEnd === -1) {
        break;
      }

      const header = this.buffer.substring(0, headerEnd);
      const match = header.match(/Content-Length:\s*(\d+)/i);
      if (!match) {
        this.buffer = this.buffer.substring(headerEnd + 4);
        continue;
      }

      const length = parseInt(match[1], 10);
      const bodyStart = headerEnd + 4;
      const bodyEnd = bodyStart + length;

      if (this.buffer.length < bodyEnd) {
        break;
      }

      const body = this.buffer.substring(bodyStart, bodyEnd);
      this.buffer = this.buffer.substring(bodyEnd);

      try {
        const response = JSON.parse(body);
        const pending = this.pending.get(response.id);
        if (pending) {
          this.pending.delete(response.id);
          if (response.error) {
            pending.reject(new Error(response.error.message));
          } else {
            pending.resolve(response.result);
          }
        }
      } catch {
        // Ignore parse errors
      }
    }
  }

  disconnect(): void {
    if (this.socket) {
      this.socket.end();
      this.socket = null;
    }
  }

  async shutdown(): Promise<void> {
    if (this.socket) {
      try {
        await this.request('shutdown');
      } catch {
        // Ignore shutdown errors
      }
      this.disconnect();
    }
  }
}

async function main() {
  console.log('🧪 Hemis Headless Explain-Region Test');
  console.log('=====================================\n');

  // Find backend
  const backendPath = process.env['HEMIS_BACKEND'] ||
                      path.join(__dirname, '../../../target/release/hemis');

  if (!fs.existsSync(backendPath)) {
    console.error('❌ Backend not found at:', backendPath);
    console.error('   Set HEMIS_BACKEND environment variable');
    process.exit(1);
  }

  console.log('✅ Backend found:', backendPath);

  // Create temp directory
  const testDir = fs.mkdtempSync(path.join(os.tmpdir(), 'hemis-headless-test-'));
  console.log('✅ Test directory:', testDir);

  const client = new TestRpcClient(testDir, backendPath);

  try {
    // Start backend
    console.log('\n📡 Starting backend...');
    await client.start();
    console.log('✅ Backend started');

    // Create test file
    const testFile = path.join(testDir, 'example.rs');
    const testCode = `fn fibonacci(n: u32) -> u32 {
    if n <= 1 {
        return n;
    }
    fibonacci(n - 1) + fibonacci(n - 2)
}

fn main() {
    let result = fibonacci(10);
    println!("Fibonacci(10) = {}", result);
}`;
    fs.writeFileSync(testFile, testCode);
    console.log('✅ Created test file');

    // Test 1: Basic explain-region
    console.log('\n🔍 Test 1: Explain region (lines 1-5)');
    const result1 = await client.request<any>('hemis/explain-region', {
      file: testFile,
      startLine: 1,
      endLine: 5,
      projectRoot: testDir,
    });
    console.log('✅ Got response');
    console.log('   Content preview:');
    const preview = result1.content?.split('\n').slice(0, 5).join('\n   ') || 'No content';
    console.log('   ' + preview);

    // Test 2: Different range
    console.log('\n🔍 Test 2: Explain region (lines 7-10)');
    const result2 = await client.request<any>('hemis/explain-region', {
      file: testFile,
      startLine: 7,
      endLine: 10,
      projectRoot: testDir,
    });
    console.log('✅ Got response');
    if (result2.content?.includes('main')) {
      console.log('✅ Content includes "main" function');
    }

    // Test 3: Create a note
    console.log('\n📝 Test 3: Create a note');
    const note = await client.request<any>('notes/create', {
      file: testFile,
      projectRoot: testDir,
      line: 1,
      column: 0,
      text: 'This is a recursive fibonacci implementation',
      content: testCode,
    });
    console.log('✅ Note created:', note.id);

    // Test 4: List notes
    console.log('\n📋 Test 4: List notes');
    const notes = await client.request<any>('notes/list-for-file', {
      file: testFile,
      projectRoot: testDir,
      includeStale: true,
    });
    const noteCount = Array.isArray(notes) ? notes.length : (notes.notes?.length || 0);
    console.log('✅ Found', noteCount, 'note(s)');

    console.log('\n✨ All tests passed!');
    console.log('\n🎯 Key Achievement: NO WINDOWS APPEARED!');
    console.log('   This is truly headless testing on macOS.');

  } catch (err) {
    console.error('\n❌ Test failed:', err);
    process.exit(1);
  } finally {
    // Cleanup
    console.log('\n🧹 Cleaning up...');
    await client.shutdown();
    await new Promise(resolve => setTimeout(resolve, 200));
    fs.rmSync(testDir, { recursive: true, force: true });
    console.log('✅ Cleanup complete');
  }
}

main().catch(err => {
  console.error('Fatal error:', err);
  process.exit(1);
});
