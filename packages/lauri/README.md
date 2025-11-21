# Lauri - Tauri-Inspired Desktop App Framework for Common Lisp

A lightweight desktop application framework for Common Lisp that uses native webviews (WKWebView on macOS) instead of Electron.

## Overview

Lauri provides:
- Native window management using Cocoa/AppKit
- WKWebView integration for rendering web UIs
- Bidirectional JavaScript ↔ Lisp communication bridge
- Lightweight alternative to Electron (20MB vs 165MB)
- Full access to macOS native APIs

## Architecture

```
┌─────────────────────────────────────────┐
│         Your App (Native)               │
├─────────────────────────────────────────┤
│  Lauri Runtime (Common Lisp)            │
│  ┌───────────────────────────────────┐  │
│  │  WKWebView (macOS)                │  │
│  │  ┌─────────────────────────────┐  │  │
│  │  │  Your Web Frontend          │  │  │
│  │  │  (HTML/CSS/JavaScript)      │  │  │
│  │  └─────────────────────────────┘  │  │
│  │                                   │  │
│  │  JavaScript ←→ Lisp Bridge       │  │
│  └───────────────────────────────────┘  │
│                                         │
│  Your Lisp Backend                      │
└─────────────────────────────────────────┘
```

## Installation

Load via ASDF/Quicklisp:

```lisp
(asdf:load-system :lauri)
```

## Quick Start

Create a simple app:

```lisp
(require :asdf)
(asdf:load-system :lauri)

(in-package :lauri)

;; Register a handler
(register-handler "greet"
  (lambda (args)
    (let ((name (getf args :|name| "World")))
      (format nil "Hello, ~A from Lisp!" name))))

;; Create and run app
(create-app :name "My App"
            :window-title "Hello Lauri"
            :width 800
            :height 600
            :url "file:///path/to/index.html")

(run-app)
```

In your JavaScript:

```javascript
// Call Lisp from JavaScript
const response = await window.__LAURI__.invoke('greet', { name: 'Alice' });
console.log(response); // "Hello, Alice from Lisp!"
```

## API Reference

### Application Lifecycle

- `(create-app &key name window-title width height url enable-dev-tools)` - Create application
- `(run-app)` - Start event loop (blocks until quit)
- `(quit-app)` - Quit application
- `(on-ready function)` - Register ready callback
- `(on-close function)` - Register close callback

### Window Management

- `(create-window &key title width height url ...)` - Create window
- `(show-window window)` - Show window
- `(close-window window)` - Close window
- `(set-window-title window title)` - Set title
- `(set-window-size window width height)` - Resize window
- `(window-load-url window url)` - Load URL

### JavaScript Bridge

- `(register-handler command function)` - Register Lisp handler
- `(unregister-handler command)` - Unregister handler
- `(call-js window function-name args)` - Call JavaScript from Lisp
- `(eval-js window code)` - Evaluate JavaScript code

JavaScript API:

```javascript
// Invoke Lisp handler (returns Promise)
window.__LAURI__.invoke(command, args)
```

## Example: Ping-Pong

Lisp side:

```lisp
(register-handler "ping"
  (lambda (args)
    (declare (ignore args))
    "pong"))
```

JavaScript side:

```javascript
const result = await window.__LAURI__.invoke('ping', {});
console.log(result); // "pong"
```

## Running the Test App

```bash
cd packages/lauri
sbcl --load test-app.lisp
```

This will open a window with buttons to test the bridge functionality.

## Building Standalone Apps

See the build script in `../../scripts/build-lauri-app.sh` for creating distributable .app bundles.

## Comparison with Electron

| Feature | Lauri | Electron |
|---------|-------|----------|
| App size | ~20 MB | ~165 MB |
| Memory | Lightweight (shared webview) | Heavy (bundled Chromium) |
| Startup | Fast | Slower |
| Platform | macOS (WKWebView) | Cross-platform |
| Updates | System webview auto-updates | Must ship new Chromium |
| Native integration | Direct Objective-C access | Limited IPC |

## Supported Platforms

Currently: macOS 10.15+

Planned: Linux (WebKitGTK), Windows (WebView2)

## Requirements

- macOS 10.15 or later
- SBCL (or other Common Lisp implementation)
- CFFI, Jonathan, Bordeaux-threads, Alexandria

## License

MIT

## Credits

Inspired by Tauri (Rust-based desktop framework)
