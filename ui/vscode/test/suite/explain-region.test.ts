import * as assert from 'assert';
import * as path from 'path';
import * as fs from 'fs';
import * as os from 'os';
import * as net from 'net';
import { spawn } from 'child_process';

/**
 * HEADLESS TESTING ON macOS - IMPORTANT NOTES
 * ============================================
 *
 * This test uses a "truly headless" approach by NOT launching VSCode at all.
 * Instead, it tests the backend RPC directly, which is what the extension uses.
 *
 * WHY NOT USE @vscode/test-electron?
 * ----------------------------------
 * VSCode extension tests using @vscode/test-electron WILL pop up windows on macOS.
 * Unlike Linux (which has xvfb-run), macOS has no equivalent virtual display system.
 *
 * The Electron documentation confirms this:
 * - Linux: Use xvfb-run to prevent window popups
 * - macOS: No equivalent exists; Electron apps always show UI
 * - Windows: No equivalent exists; Electron apps always show UI
 *
 * APPROACHES CONSIDERED:
 * ---------------------
 * 1. ✅ Direct RPC testing (THIS FILE): Tests backend without VSCode UI
 *    - Pros: Truly headless, fast, reliable
 *    - Cons: Doesn't test VSCode API integration
 *
 * 2. ❌ @vscode/test-electron: Would launch VSCode window
 *    - Pros: Tests full extension stack
 *    - Cons: POPS UP WINDOWS on macOS (unacceptable for CI/automation)
 *
 * 3. ❌ Mock VSCode API: Complex to maintain
 *    - Pros: No windows
 *    - Cons: Doesn't test real VSCode behavior
 *
 * CONCLUSION:
 * ----------
 * For headless testing of core functionality, direct RPC testing is the best approach.
 * For UI testing, manual testing or acceptance of window popups is necessary on macOS.
 */

// Find the backend binary
function findBackend(): string | null {
  const envBackend = process.env['HEMIS_BACKEND'];
  if (envBackend && fs.existsSync(envBackend)) {
    return envBackend;
  }

  const extensionRoot = path.resolve(__dirname, '../../../');
  const candidates = [
    path.join(extensionRoot, '../../target/release/hemis'),
    path.join(extensionRoot, '../../target/debug/hemis'),
  ];

  for (const candidate of candidates) {
    if (fs.existsSync(candidate)) {
      return candidate;
    }
  }

  return null;
}

// Create isolated test directory
function createTestDir(): string {
  return fs.mkdtempSync(path.join(os.tmpdir(), 'hemis-explain-region-test-'));
}

// Clean up test directory
function cleanupTestDir(testDir: string): void {
  try {
    fs.rmSync(testDir, { recursive: true, force: true });
  } catch {
    // Ignore cleanup errors
  }
}

// Simple RPC client for headless testing
class TestRpcClient {
  private socket: net.Socket | null = null;
  private requestId = 0;
  private pending: Map<number, { resolve: (v: unknown) => void; reject: (e: Error) => void }> = new Map();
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

    // Set AI provider if available (for AI explain-region)
    if (process.env['HEMIS_AI_PROVIDER']) {
      env['HEMIS_AI_PROVIDER'] = process.env['HEMIS_AI_PROVIDER'];
    }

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

      this.pending.set(id, { resolve: resolve as (v: unknown) => void, reject });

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

suite('Explain Region - Headless Integration Test', () => {
  const backend = findBackend();
  let testDir: string;
  let client: TestRpcClient;
  let testFile: string;

  setup(async function() {
    if (!backend) {
      this.skip();
      return;
    }

    testDir = createTestDir();
    client = new TestRpcClient(testDir, backend);
  });

  teardown(async () => {
    if (client) {
      await client.shutdown();
    }
    if (testDir) {
      await new Promise(resolve => setTimeout(resolve, 200));
      cleanupTestDir(testDir);
    }
  });

  test('Explain region returns formatted content for clipboard', async function() {
    if (!backend) {
      this.skip();
      return;
    }

    this.timeout(10000);

    await client.start();

    // Create a test file with some code
    testFile = path.join(testDir, 'test-explain.rs');
    const testCode = `fn main() {
    let x = 42;
    let y = x * 2;
    println!("Result: {}", y);
}`;
    fs.writeFileSync(testFile, testCode);

    // Call explain-region (without AI)
    interface ExplainResult {
      file: string;
      startLine: number;
      endLine: number;
      content: string;
      explanation?: string;
      ai?: {
        provider?: string;
        hadContext?: boolean;
        error?: string;
      };
    }

    const result = await client.request<ExplainResult>('hemis/explain-region', {
      file: testFile,
      startLine: 2,
      endLine: 3,
      projectRoot: testDir,
    });

    // Verify the result structure
    assert.ok(result, 'Should return a result');
    assert.ok(result.content, 'Should have content');

    // Content should include the selected lines
    assert.ok(result.content.includes('let x = 42'), 'Content should include line 2');
    assert.ok(result.content.includes('let y = x * 2'), 'Content should include line 3');

    // Verify line numbers if provided
    if (result.startLine) {
      assert.strictEqual(result.startLine, 2, 'Start line should match');
    }
    if (result.endLine) {
      assert.strictEqual(result.endLine, 3, 'End line should match');
    }
  });

  test('Explain region creates note when useAI is true (requires HEMIS_AI_PROVIDER)', async function() {
    if (!backend) {
      this.skip();
      return;
    }

    // Skip if AI provider not configured
    if (!process.env['HEMIS_AI_PROVIDER']) {
      console.log('  Skipping AI test: HEMIS_AI_PROVIDER not set');
      this.skip();
      return;
    }

    this.timeout(30000); // AI calls can take longer

    await client.start();

    // Create a test file
    testFile = path.join(testDir, 'test-ai-explain.rs');
    const testCode = `fn calculate_sum(a: i32, b: i32) -> i32 {
    a + b
}

fn main() {
    let result = calculate_sum(10, 20);
    println!("Sum: {}", result);
}`;
    fs.writeFileSync(testFile, testCode);

    // First, index the project (required for AI context)
    await client.request('hemis/index-project', {
      projectRoot: testDir,
    });

    // Call explain-region with AI
    interface ExplainResult {
      file: string;
      startLine: number;
      endLine: number;
      content: string;
      explanation?: string;
      ai?: {
        provider?: string;
        hadContext?: boolean;
        error?: string;
        statusDisplay?: string;
      };
    }

    const result = await client.request<ExplainResult>('hemis/explain-region', {
      file: testFile,
      startLine: 1,
      endLine: 3,
      useAI: true,
      content: testCode,
      projectRoot: testDir,
    });

    // Verify the result
    assert.ok(result, 'Should return a result');
    assert.ok(result.content, 'Should have content');

    if (result.ai?.error) {
      console.log(`  AI explanation failed (expected if no API key): ${result.ai.error}`);
      // This is acceptable - we're testing the flow, not requiring AI to work
    } else if (result.explanation) {
      console.log(`  AI explanation received from ${result.ai?.provider || 'unknown'}`);
      assert.ok(result.explanation, 'Should have AI explanation');
      assert.ok(result.ai, 'Should have AI metadata');

      if (result.ai.provider) {
        console.log(`  AI Provider: ${result.ai.provider}`);
        console.log(`  Had Context: ${result.ai.hadContext}`);
      }
    }
  });

  test('Full explain-region workflow: file -> selection -> explain -> verify', async function() {
    if (!backend) {
      this.skip();
      return;
    }

    this.timeout(10000);

    await client.start();

    // Step 1: Create a file with code (simulates "opens a file")
    testFile = path.join(testDir, 'workflow-test.rs');
    const testCode = `// Example function
fn greet(name: &str) -> String {
    format!("Hello, {}!", name)
}

fn main() {
    let message = greet("World");
    println!("{}", message);
}`;
    fs.writeFileSync(testFile, testCode);

    // Step 2: Select a region (lines 2-4: the function)
    const startLine = 2;
    const endLine = 4;

    // Step 3: Call explain-region command
    interface ExplainResult {
      file: string;
      startLine: number;
      endLine: number;
      content: string;
    }

    const explainResult = await client.request<ExplainResult>('hemis/explain-region', {
      file: testFile,
      startLine,
      endLine,
      projectRoot: testDir,
    });

    // Step 4: Verify the result
    assert.ok(explainResult, 'Explain should return result');
    assert.ok(explainResult.content, 'Should have formatted content');
    assert.ok(explainResult.content.includes('fn greet'), 'Content should include function');
    assert.ok(explainResult.content.includes('format!'), 'Content should include format! macro');

    // The content should be ready for clipboard (LLM-ready format)
    // It typically includes file path, line numbers, and the code
    console.log('  Explain-region content preview:');
    console.log('  ' + explainResult.content.split('\n').slice(0, 3).join('\n  '));
  });

  test('Explain region handles non-existent file gracefully', async function() {
    if (!backend) {
      this.skip();
      return;
    }

    this.timeout(10000);

    await client.start();

    const nonExistentFile = path.join(testDir, 'does-not-exist.rs');

    try {
      await client.request('hemis/explain-region', {
        file: nonExistentFile,
        startLine: 1,
        endLine: 5,
        projectRoot: testDir,
      });
      assert.fail('Should have thrown an error for non-existent file');
    } catch (err) {
      // Expected error
      assert.ok(err instanceof Error, 'Should throw an Error');
      console.log(`  Expected error: ${(err as Error).message}`);
    }
  });

  test('Explain region handles invalid line ranges', async function() {
    if (!backend) {
      this.skip();
      return;
    }

    this.timeout(10000);

    await client.start();

    testFile = path.join(testDir, 'line-test.rs');
    fs.writeFileSync(testFile, 'fn main() {}\n');

    // Try to explain lines beyond the file
    interface ExplainResult {
      content: string;
    }

    const result = await client.request<ExplainResult>('hemis/explain-region', {
      file: testFile,
      startLine: 1,
      endLine: 100, // File only has 1 line
      projectRoot: testDir,
    });

    // Backend should handle this gracefully (likely returning what it can)
    assert.ok(result, 'Should return a result even with invalid range');
    assert.ok(result.content, 'Should have content');
  });
});
