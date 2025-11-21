// electron.cjs
// Electron main process for Hemis

const { app, BrowserWindow, dialog } = require('electron');
const path = require('path');
const { spawn } = require('child_process');
const http = require('http');

let mainWindow = null;
let backendProcess = null;
const BACKEND_PORT = 7777;
const BACKEND_HOST = '127.0.0.1';

// Determine if we're in development or production
const isDev = process.env.NODE_ENV === 'development' || !app.isPackaged;

// Get backend binary path
function getBackendPath() {
  if (isDev) {
    // In development, use the backend from the source tree
    // electron.cjs is in packages/ui/, so go up one level to packages/ then into backend/
    return path.join(__dirname, '../backend/hemis-backend');
  } else {
    // In production, backend is bundled in Resources
    return path.join(process.resourcesPath, 'backend', 'hemis-backend');
  }
}

// Check if backend is responding
function checkBackend(retries = 30) {
  return new Promise((resolve, reject) => {
    let attempts = 0;

    const check = () => {
      attempts++;
      const req = http.get(`http://${BACKEND_HOST}:${BACKEND_PORT}/health`, (res) => {
        if (res.statusCode === 200) {
          console.log('Backend is ready!');
          resolve();
        } else {
          if (attempts < retries) {
            setTimeout(check, 500);
          } else {
            reject(new Error('Backend failed to start'));
          }
        }
      });

      req.on('error', () => {
        if (attempts < retries) {
          setTimeout(check, 500);
        } else {
          reject(new Error('Backend failed to start'));
        }
      });
    };

    check();
  });
}

// Start the backend server
async function startBackend() {
  const backendPath = getBackendPath();

  console.log('[Hemis] Starting backend...');
  console.log('[Hemis] Backend path:', backendPath);
  console.log('[Hemis] __dirname:', __dirname);
  console.log('[Hemis] isDev:', isDev);
  console.log('[Hemis] app.isPackaged:', app.isPackaged);

  if (!require('fs').existsSync(backendPath)) {
    console.error('[Hemis] ERROR: Backend binary not found!');
    console.error('[Hemis] Looked at:', backendPath);
    console.error('[Hemis] Directory contents:');
    try {
      const dir = path.dirname(backendPath);
      console.error('[Hemis] Parent directory:', dir);
      if (require('fs').existsSync(dir)) {
        const files = require('fs').readdirSync(dir);
        console.error('[Hemis] Files in directory:', files);
      } else {
        console.error('[Hemis] Parent directory does not exist!');
      }
    } catch (e) {
      console.error('[Hemis] Could not list directory:', e.message);
    }
    throw new Error(`Backend binary not found at: ${backendPath}`);
  }

  console.log('[Hemis] Backend binary found, starting...');

  // Set environment variables
  const env = {
    ...process.env,
    HEMIS_SERVER_PORT: BACKEND_PORT.toString(),
    HEMIS_SERVER_HOST: BACKEND_HOST,
    HEMIS_ENV: 'production',
    HEMIS_LOG_LEVEL: 'info',
    DYLD_LIBRARY_PATH: '/opt/homebrew/lib:/usr/local/lib',
  };

  // Spawn the backend process
  backendProcess = spawn(backendPath, [], {
    env,
    stdio: ['ignore', 'pipe', 'pipe'],
  });

  backendProcess.stdout.on('data', (data) => {
    console.log('[Backend OUT]', data.toString().trim());
  });

  backendProcess.stderr.on('data', (data) => {
    console.error('[Backend ERR]', data.toString().trim());
  });

  backendProcess.on('error', (err) => {
    console.error('[Hemis] Failed to start backend process:', err);
    console.error('[Hemis] Error details:', {
      code: err.code,
      path: err.path,
      syscall: err.syscall,
      message: err.message
    });
    dialog.showErrorBox('Backend Error', `Failed to start Hemis backend: ${err.message}`);
    app.quit();
  });

  backendProcess.on('exit', (code, signal) => {
    console.log(`[Hemis] Backend process exited with code ${code}, signal ${signal}`);
    if (code !== 0 && !app.isQuitting) {
      console.error('[Hemis] Backend crashed unexpectedly!');
      dialog.showErrorBox('Backend Crashed', 'The Hemis backend has stopped unexpectedly.');
      app.quit();
    }
  });

  console.log('[Hemis] Backend process spawned, PID:', backendProcess.pid);
  console.log('[Hemis] Waiting for backend to be ready...');

  // Wait for backend to be ready
  try {
    await checkBackend();
    console.log('[Hemis] Backend is ready and responding!');
  } catch (err) {
    console.error('[Hemis] Backend health check failed:', err.message);
    throw new Error('Backend failed to start: ' + err.message);
  }
}

// Stop the backend server
function stopBackend() {
  if (backendProcess && !backendProcess.killed) {
    console.log('Stopping backend...');
    backendProcess.kill();
    backendProcess = null;
  }
}

// Create the main window
function createWindow() {
  mainWindow = new BrowserWindow({
    width: 1400,
    height: 900,
    minWidth: 1000,
    minHeight: 600,
    title: 'Hemis',
    webPreferences: {
      nodeIntegration: false,
      contextIsolation: true,
    },
  });

  // Load the app
  if (isDev) {
    // In development, load from Vite dev server
    mainWindow.loadURL('http://localhost:5173');
    mainWindow.webContents.openDevTools();
  } else {
    // In production, load from built files
    mainWindow.loadFile(path.join(__dirname, 'dist', 'index.html'));
  }

  mainWindow.on('closed', () => {
    mainWindow = null;
  });
}

// App lifecycle
app.whenReady().then(async () => {
  try {
    console.log('[Hemis] ========================================');
    console.log('[Hemis] Hemis Application Starting...');
    console.log('[Hemis] Version: 0.1.0');
    console.log('[Hemis] Node:', process.version);
    console.log('[Hemis] Electron:', process.versions.electron);
    console.log('[Hemis] Chrome:', process.versions.chrome);
    console.log('[Hemis] Platform:', process.platform);
    console.log('[Hemis] Arch:', process.arch);
    console.log('[Hemis] CWD:', process.cwd());
    console.log('[Hemis] ========================================');

    await startBackend();
    createWindow();

    app.on('activate', () => {
      if (BrowserWindow.getAllWindows().length === 0) {
        console.log('[Hemis] Creating new window on activate');
        createWindow();
      }
    });
  } catch (err) {
    console.error('[Hemis] FATAL ERROR during startup:', err);
    console.error('[Hemis] Stack:', err.stack);
    dialog.showErrorBox('Startup Error', err.message);
    app.quit();
  }
});

app.on('window-all-closed', () => {
  if (process.platform !== 'darwin') {
    app.quit();
  }
});

app.on('before-quit', () => {
  app.isQuitting = true;
  stopBackend();
});

app.on('will-quit', () => {
  stopBackend();
});
