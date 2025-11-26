# Screen Capture Tool Implementation Plan

## Goal

Implement a screen capture tool built into Hemis that allows Claude (via MCP) to see what the application screen looks like. This enables visual debugging and verification of UI changes.

## Architecture Overview

The screen capture tool will:
1. Capture screenshots using macOS native APIs (CGWindowListCreateImage)
2. Save images to a temporary location
3. Expose the functionality via:
   - MCP tool (for Claude Code to use)
   - Lauri bridge handler (for frontend to use)
   - Backend API handler (for HTTP access)

## Implementation Steps

### Step 1: Create Screenshot Module in Lauri

**File:** `packages/lauri/src/screenshot.lisp`

Create Lisp bindings for macOS screen capture APIs:

```lisp
;; CoreGraphics screen capture functions:
;; - CGWindowListCreateImage: Capture screen region or specific window
;; - CGImageDestinationCreateWithURL: Save to file
;; - CGImageDestinationAddImage: Add image to destination
;; - CGImageDestinationFinalize: Write the file

;; Key functions to implement:
;; - capture-screen: Capture entire screen or region
;; - capture-window: Capture specific window by ID
;; - capture-app-window: Capture the Hemis app window
;; - save-image-to-file: Save CGImage to PNG file
```

Key macOS APIs to bind:
- `CGWindowListCreateImage` - Creates image from window list
- `CGImageDestinationCreateWithURL` - Creates image destination for saving
- `CGImageDestinationAddImage` - Adds image to destination
- `CGImageDestinationFinalize` - Writes the file
- `CGMainDisplayID` - Gets main display ID
- `CGDisplayBounds` - Gets display bounds

### Step 2: Add Screenshot Handler to Lauri Bridge

**File:** `packages/lauri/hemis-app.lisp` (modify)

Register a new bridge handler:

```lisp
(register-handler "screenshot.capture"
  (lambda (args)
    (let* ((output-path (or (getf args :|path|)
                            (default-screenshot-path)))
           (target (or (getf args :|target|) "screen"))) ; "screen", "window", or "app"
      (capture-and-save target output-path))))
```

### Step 3: Add MCP Tool

**File:** `packages/mcp/mcp-server.lisp` (modify)

Add a new MCP tool:

```lisp
(defmcp-tool "screenshot" (args)
  "Capture a screenshot of the screen or Hemis window.
   Args: {\"target\": \"screen\"|\"app\", \"path\": string (optional)}"
  '(:type "object"
    :properties (("target" . (:type "string"
                              :description "What to capture: screen or app"))
                 ("path" . (:type "string"
                            :description "Output file path (optional)")))
    :required ())
  ...)
```

### Step 4: Add Backend API Handler (Optional)

**File:** `packages/backend/src/server/screenshot-handlers.lisp` (new)

Add JSON-RPC handler for HTTP access:

```lisp
;; Handler: screenshot.capture
;; Returns: { "path": "/path/to/screenshot.png", "timestamp": "..." }
```

### Step 5: Update ASDF System Definitions

**Files to modify:**
- `packages/lauri/lauri.asd` - Add screenshot module
- `packages/backend/hemis.asd` - Add screenshot handlers (if implementing backend handler)

### Step 6: Add Tests

**File:** `packages/lauri/tests/test-screenshot.lisp` (new)

Test the screenshot functionality:
- Test screen capture saves valid PNG
- Test app window capture
- Test error handling for invalid paths

## Technical Details

### macOS Screen Capture API Bindings

```lisp
;; CGWindowListCreateImage signature:
;; CGImageRef CGWindowListCreateImage(
;;   CGRect screenBounds,
;;   CGWindowListOption listOption,
;;   CGWindowID windowID,
;;   CGWindowImageOption imageOption
;; );

;; Constants needed:
;; kCGWindowListOptionAll = 0
;; kCGWindowListOptionOnScreenOnly = (1 << 0)
;; kCGWindowListOptionOnScreenAboveWindow = (1 << 1)
;; kCGWindowListOptionOnScreenBelowWindow = (1 << 2)
;; kCGWindowListOptionIncludingWindow = (1 << 3)
;; kCGWindowListExcludeDesktopElements = (1 << 4)

;; kCGWindowImageDefault = 0
;; kCGWindowImageBoundsIgnoreFraming = (1 << 0)
;; kCGWindowImageShouldBeOpaque = (1 << 1)
;; kCGWindowImageOnlyShadows = (1 << 2)
;; kCGWindowImageBestResolution = (1 << 3)
;; kCGWindowImageNominalResolution = (1 << 4)
```

### Screenshot Storage

Default location: `~/.hemis/screenshots/`
Filename format: `screenshot-YYYY-MM-DD-HHMMSS.png`

### Response Format

```json
{
  "ok": true,
  "path": "/Users/joel/.hemis/screenshots/screenshot-2025-11-26-143022.png",
  "width": 1280,
  "height": 800,
  "timestamp": "2025-11-26T14:30:22"
}
```

## File Changes Summary

| File | Action | Description |
|------|--------|-------------|
| `packages/lauri/src/screenshot.lisp` | Create | macOS screen capture bindings |
| `packages/lauri/lauri.asd` | Modify | Add screenshot module to system |
| `packages/lauri/hemis-app.lisp` | Modify | Add screenshot bridge handler |
| `packages/mcp/mcp-server.lisp` | Modify | Add screenshot MCP tool |
| `packages/lauri/src/package.lisp` | Modify | Export screenshot functions |

## Dependencies

- CoreGraphics framework (already loaded via ApplicationServices)
- ImageIO framework (for PNG writing)

## Testing Plan

1. Unit test: `capture-screen` returns valid CGImageRef
2. Unit test: `save-image-to-file` creates valid PNG
3. Integration test: MCP tool returns valid response
4. Integration test: Bridge handler works from frontend

## Security Considerations

- macOS requires screen recording permission for CGWindowListCreateImage
- First capture attempt will trigger system permission dialog
- App needs to be added to System Preferences > Privacy > Screen Recording

## Estimated Effort

- Screenshot module: ~150 lines
- Bridge/MCP integration: ~50 lines
- Tests: ~50 lines
- Total: ~250 lines of code
