# Lauri Implementation Plan

**Goal:** Replace Electron with a Tauri-like webview solution powered by Common Lisp

**Status:** Planning Phase
**Date:** 2025-11-21

---

## Why Lauri over Electron?

### Electron Issues

- **Size:** ~150MB framework (Chromium bundle)
- **Memory:** Heavy memory footprint
- **Resources:** Bundles entire Chromium browser
- **Updates:** Need to ship new Chromium with each release

### Lauri Benefits

- **Size:** ~5-10MB (uses system webview)
- **Memory:** Lightweight (system webview is shared)
- **Native:** Better macOS integration
- **Updates:** System manages webview updates
- **Performance:** Faster startup

---

## Architecture Overview

```
┌─────────────────────────────────────────┐
│         Hemis.app (Native)              │
├─────────────────────────────────────────┤
│  Lauri Runtime (Common Lisp)            │
│  ┌───────────────────────────────────┐  │
│  │  WKWebView (macOS)                │  │
│  │  ┌─────────────────────────────┐  │  │
│  │  │  React Frontend            │  │  │
│  │  │  (localhost or file://)    │  │  │
│  │  └─────────────────────────────┘  │  │
│  │                                   │  │
│  │  JavaScript ←→ Lisp Bridge       │  │
│  └───────────────────────────────────┘  │
│                                         │
│  Hemis Backend (SBCL)                   │
│  - JSON-RPC Server                      │
│  - Database (SQLite)                    │
│  - Parser (Tree-sitter)                 │
└─────────────────────────────────────────┘
```

---

## Implementation Options

### Option 1: Full Lauri Framework (Recommended)

**Build a complete Tauri-like framework in Common Lisp**

**Components:**
1. **Lauri Core** - Window management, webview hosting
2. **Lauri Bridge** - JS ↔ Lisp communication
3. **Lauri CLI** - Build/package tools
4. **Lauri API** - High-level application API

**Pros:**
- Reusable for other projects
- Clean architecture
- Full control
- Can distribute as library

**Cons:**
- More upfront work
- Need to design API

### Option 2: Hemis-Specific Webview (Faster)

**Just add webview support to current Hemis**

**Components:**
1. Single webview host in `packages/backend`
2. Minimal JS bridge
3. Keep current build system

**Pros:**
- Faster to implement
- Simpler
- Works for current needs

**Cons:**
- Not reusable
- Harder to maintain
- Less clean

---

## Recommended: Option 1 (Lauri Framework)

Build it properly once, reuse forever.

---

## Phase 1: Lauri Core (Week 1)

### 1.1 Create Lauri Package

```bash
mkdir -p packages/lauri/src
cd packages/lauri
```

**Files:**
- `lauri.asd` - System definition
- `src/package.lisp` - Package exports
- `src/window.lisp` - Window management
- `src/webview.lisp` - WKWebView bindings
- `src/bridge.lisp` - JS ↔ Lisp bridge
- `src/app.lisp` - Application lifecycle

### 1.2 macOS Objective-C/Swift Bindings

**Option A: Use existing CFFI bindings**
- `objc-lisp-bridge` - Existing library
- Direct CFFI calls to Objective-C runtime

**Option B: Create minimal Swift wrapper**
- Small Swift framework
- Expose C API to Lisp
- Load as dynamic library

**Recommended: Option A (CFFI)**

### 1.3 Core API Design

```lisp
;; Application
(lauri:create-app
  :name "Hemis"
  :window-title "Hemis - Second Brain"
  :width 1400
  :height 900
  :url "http://localhost:5173")  ; or file://

;; Window Management
(lauri:create-window &key title width height url)
(lauri:show-window window)
(lauri:close-window window)

;; JavaScript Bridge
(lauri:register-handler "notesCreate" #'handle-notes-create)
(lauri:call-js window "updateUI" '(:status "ready"))

;; Lifecycle
(lauri:on-ready #'on-app-ready)
(lauri:on-close #'on-app-close)
(lauri:run-app)
```

---

## Phase 2: JavaScript Bridge (Week 1)

### 2.1 Communication Protocol

**Lisp → JavaScript:**
```javascript
// Injected into webview
window.__LAURI__ = {
  invoke: async (cmd, args) => {
    // Send to Lisp via webkit.messageHandlers
    return webkit.messageHandlers.lauri.postMessage({
      cmd, args, id: generateId()
    });
  }
};
```

**JavaScript → Lisp:**
```lisp
(defmethod handle-message ((message js-message))
  (let* ((cmd (getf message :cmd))
         (args (getf message :args))
         (handler (gethash cmd *handlers*)))
    (when handler
      (funcall handler args))))
```

### 2.2 TypeScript Bindings

```typescript
// packages/ui/src/services/lauri.ts
export const lauri = {
  async invoke<T>(cmd: string, args?: any): Promise<T> {
    return window.__LAURI__.invoke(cmd, args);
  }
};

// Usage
const notes = await lauri.invoke('notes.list', { limit: 10 });
```

---

## Phase 3: Build System (Week 2)

### 3.1 Build Standalone Binary

```bash
# Build Lauri + Hemis as single binary
sbcl --load build-lauri-app.lisp
```

**Output:** `Hemis.app/Contents/MacOS/Hemis`

### 3.2 Bundle Frontend

```bash
# Build React frontend
cd packages/ui && npm run build

# Bundle into app
cp -r dist/ Hemis.app/Contents/Resources/frontend/
```

### 3.3 App Bundle Structure

```
Hemis.app/
├── Contents/
│   ├── Info.plist
│   ├── MacOS/
│   │   └── Hemis                # Lauri + Hemis binary
│   └── Resources/
│       ├── frontend/            # React app
│       │   ├── index.html
│       │   ├── assets/
│       │   └── ...
│       ├── icon.icns
│       └── notes.db
```

### 3.4 Info.plist

```xml
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "...">
<plist version="1.0">
<dict>
    <key>CFBundleName</key>
    <string>Hemis</string>
    <key>CFBundleIdentifier</key>
    <string>com.hemis.app</string>
    <key>CFBundleVersion</key>
    <string>0.1.0</string>
    <key>CFBundleExecutable</key>
    <string>Hemis</string>
    <key>LSMinimumSystemVersion</key>
    <string>10.15</string>
    <key>CFBundleIconFile</key>
    <string>icon.icns</string>
</dict>
</plist>
```

---

## Phase 4: Migration (Week 2-3)

### 4.1 Update Hemis to Use Lauri

**Before (Electron):**
```javascript
// electron.cjs
const { app, BrowserWindow } = require('electron');
```

**After (Lauri):**
```lisp
;; hemis-app.lisp
(defun start-hemis ()
  (lauri:create-app
    :name "Hemis"
    :window-title "Hemis - Second Brain"
    :width 1400
    :height 900
    :url "file:///frontend/index.html")

  (lauri:register-handler "notes.create" #'handle-notes-create)
  (lauri:register-handler "notes.list" #'handle-notes-list)
  ;; ... more handlers

  (lauri:run-app))
```

### 4.2 Update Frontend API Client

**Before:**
```typescript
// Uses JSON-RPC to http://localhost:7777
const response = await fetch('http://127.0.0.1:7777/api/', { ... });
```

**After:**
```typescript
// Uses Lauri bridge
const notes = await lauri.invoke('notes.list', {});
```

### 4.3 Remove Electron Dependencies

```bash
npm uninstall electron electron-builder concurrently wait-on
rm packages/ui/electron.cjs
```

---

## Implementation Timeline

### Week 1: Core Framework
- [ ] Day 1-2: Set up Lauri package structure
- [ ] Day 3-4: Implement WKWebView bindings
- [ ] Day 5-6: Build JS bridge
- [ ] Day 7: Testing and docs

### Week 2: Integration
- [ ] Day 1-2: Build system for standalone binary
- [ ] Day 3-4: App bundle packaging
- [ ] Day 5-6: Migrate Hemis to Lauri
- [ ] Day 7: Testing

### Week 3: Polish
- [ ] Day 1-2: Performance optimization
- [ ] Day 3-4: Error handling improvements
- [ ] Day 5: Documentation
- [ ] Day 6-7: Testing and bug fixes

---

## Technical Challenges

### Challenge 1: Objective-C Bindings

**Solution:** Use `objc-lisp-bridge` or direct CFFI

```lisp
;; Example: Create WKWebView
(cffi:defcfun ("WKWebViewAlloc" wk-webview-alloc) :pointer)
(cffi:defcfun ("WKWebViewInit" wk-webview-init) :pointer
  (webview :pointer)
  (frame :pointer)
  (config :pointer))
```

### Challenge 2: Message Passing

**Solution:** Use WebKit's `webkit.messageHandlers`

```javascript
webkit.messageHandlers.lauri.postMessage({ cmd: 'ping' });
```

```lisp
(defmethod receive-message ((msg string))
  (let ((data (jonathan:parse msg)))
    (handle-command data)))
```

### Challenge 3: Building Standalone Binary

**Solution:** SBCL's `save-lisp-and-die` with `:executable t`

```lisp
(sb-ext:save-lisp-and-die "Hemis"
  :toplevel #'main
  :executable t
  :compression t)
```

---

## Libraries & Dependencies

### Common Lisp
- `cffi` - Foreign function interface
- `objc-lisp-bridge` - Objective-C bindings (optional)
- `jonathan` - JSON parsing
- `sqlite` - Database
- `cl-ppcre` - Regex

### System
- macOS 10.15+ (for WKWebView)
- Xcode command line tools (for code signing)

---

## Size Comparison

### Current (Electron)
- Electron framework: ~150 MB
- Backend binary: ~13 MB
- Frontend: ~200 KB
- **Total:** ~165 MB

### Future (Lauri)
- Lauri + Hemis binary: ~15-20 MB
- Frontend: ~200 KB
- System WKWebView: 0 MB (built-in)
- **Total:** ~20 MB

**88% size reduction!**

---

## Migration Strategy

### Option A: Big Bang (Recommended)
1. Build complete Lauri framework
2. Switch Hemis to Lauri in one PR
3. Remove Electron entirely

**Pros:** Clean break, no hybrid state
**Cons:** Longer development time

### Option B: Gradual
1. Build Lauri alongside Electron
2. Add `--use-lauri` flag
3. Test both in parallel
4. Eventually remove Electron

**Pros:** Lower risk, can test
**Cons:** More complex, maintain both

---

## Next Steps

1. **Decide on timeline:** Full Lauri or quick prototype?
2. **Choose implementation:** Option A (framework) or Option B (minimal)?
3. **Set up package:** Create `packages/lauri/`
4. **Research bindings:** Test CFFI with WKWebView
5. **Build prototype:** Simple window with "Hello World"

---

## Quick Prototype (This Weekend)

To validate the approach:

```bash
# 1. Create minimal Lauri
mkdir -p packages/lauri/src
cd packages/lauri

# 2. Create simple window opener
# Just prove WKWebView works from Lisp

# 3. Load a simple HTML page
echo "<h1>Hello from Lauri!</h1>" > test.html

# 4. Test it
sbcl --load test-lauri.lisp
```

---

## Resources

- **Tauri Architecture:** https://tauri.app/v1/references/architecture/
- **WKWebView Docs:** https://developer.apple.com/documentation/webkit/wkwebview
- **objc-lisp-bridge:** https://github.com/fiddlerwoaroof/objc-lisp-bridge
- **CFFI Manual:** https://common-lisp.net/project/cffi/manual/

---

## Questions to Answer

1. **Do we build full Lauri framework or minimal integration?**
   - Recommendation: Full framework (reusable, cleaner)

2. **Do we use objc-lisp-bridge or raw CFFI?**
   - Recommendation: Try objc-lisp-bridge first, fallback to CFFI

3. **Do we bundle frontend or serve via HTTP?**
   - Recommendation: Bundle (simpler, no localhost server needed)

4. **Timeline: 1 week or 3 weeks?**
   - Recommendation: 2 weeks (realistic for quality work)

---

**Ready to start?** Let's build a quick prototype to validate the WKWebView approach!
