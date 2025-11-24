# macOS App Launch - Final Status & Findings

## ✓ Major Progress Achieved

### 1. Process Transformation ✓
Successfully implemented `TransformProcessType` API:
```
[Lauri] GetCurrentProcess result: 0
[Lauri] TransformProcessType result: 0
[Lauri] Successfully transformed process to foreground application
```
- Process now reports as `type="Foreground"`
- Both API calls return success (0)

### 2. CoreGraphics Connection ✓
Successfully obtained CGS connection ID:
```
[Lauri] CGS Main Connection ID: 2081091
[Lauri] CGS connection established successfully
```
- `CGSMainConnectionID()` returns valid connection ID
- Connection exists in the system

### 3. Window Creation ✓
All window creation code executes successfully:
```
[Lauri] Creating window: Hemis (1280x800)
[Lauri] Window created successfully
[Lauri] Window shown and ordered front
```
- No errors in NSWindow creation
- No errors in WKWebView setup
- No Objective-C exceptions

### 4. Launch Services Registration ✓
App properly registers when launched via `open` command:
```
"HemisLauri" ASN:0x0-0x557456f: (in front)
    bundleID="com.hemis.lauri"
    bundle path="/tmp/HemisLauri.app"
    type="Foreground"
```
- Recognized as proper app bundle
- Marked as "(in front)"
- Correct bundle ID and type

## ✗ Remaining Issue

### Window Not Visible
Despite all successful operations, **the window does not appear on screen or in the dock**.

### Evidence
- `lsappinfo info` shows `!cgsConnection` (disconnected state)
- No window appears in System Events application process list
- No WKWebView XPC processes spawn
- Window cannot be found via accessibility APIs

### Root Cause Hypothesis
The issue appears to be that while we:
1. ✓ Have a CGS connection ID
2. ✓ Create NSWindow successfully
3. ✓ Transform to Foreground type

The NSWindow is **not actually being rendered/displayed** by the WindowServer. Possible causes:
1. **NSWindow-CGS binding issue**: The window might not be properly associating itself with the CGS connection
2. **SBCL runtime interference**: The Common Lisp runtime might be preventing proper AppKit initialization
3. **Missing AppKit initialization**: Despite TransformProcessType, some critical AppKit setup step is missing
4. **macOS security**: WindowServer might be blocking windows from CLI-launched SBCL processes

## Code Changes Made

### Modified Files
1. **packages/lauri/src/cocoa.lisp**
   - Added ApplicationServices framework loading
   - Added `GetCurrentProcess` and `TransformProcessType` bindings
   - Added `CGSMainConnectionID` binding
   - Added error checking and status reporting

2. **packages/lauri/hemis-app.lisp**
   - Added early `transform-to-foreground-application()` call
   - Added `establish-cgs-connection()` call
   - Both called immediately after framework loading

3. **scripts/launch-lauri-gui.sh**
   - Created app bundle wrapper with proper Info.plist
   - Uses `open` command for proper system integration

## Current Best Launch Method

```bash
./scripts/launch-lauri-gui.sh
```

This creates a proper .app bundle and launches via `open`, giving best system integration.

## What Works
✓ App compiles and runs
✓ Process transforms to Foreground
✓ CGS connection ID obtained
✓ Window creation APIs succeed
✓ CFRunLoop keeps app alive
✓ Launch Services registration
✓ No crashes or exceptions

## What Doesn't Work
✗ Window never appears on screen
✗ App doesn't appear in Dock
✗ No WindowServer rendering
✗ CGS connection not properly registered with lsappinfo

## Next Steps for Investigation

### 1. Test with Minimal Example
Create minimal C/Objective-C program to isolate if this is SBCL-specific:
```c
#include <Cocoa/Cocoa.h>
int main() {
    TransformProcessType(&psn, kProcessTransformToForegroundApplication);
    [NSApplication sharedApplication];
    NSWindow *window = [[NSWindow alloc] init...];
    [window makeKeyAndOrderFront:nil];
    [[NSApplication sharedApplication] run];
}
```

### 2. Check WindowServer Permissions
```bash
# Check TCC database
sudo sqlite3 /Library/Application\ Support/com.apple.TCC/TCC.db \
  "SELECT * FROM access WHERE service='kTCCServiceAccessibility'"

# Check for WindowServer errors
log show --predicate 'subsystem == "com.apple.windowserver"' --last 1m
```

### 3. Try Alternative SBCL Launch
Test if issue is SBCL-specific by:
- Building standalone executable
- Using different Common Lisp implementation (CCL)
- Loading SBCL as library from native launcher

### 4. Inspect Window State Directly
Use MCP server (as user suggested) to inspect live Lisp state:
```lisp
;; Check if window pointer is valid
(cffi:null-pointer-p (window-nswindow *window*))

;; Check window properties
(ns-window-is-visible (window-nswindow *window*))

;; Try forcing window to show
(@ (window-nswindow *window*) :makeKeyAndOrderFront: (cffi:null-pointer))
(@ (window-nswindow *window*) :orderFrontRegardless)
```

### 5. Compare with Working Lauri Examples
Check if other Lauri framework users have encountered this issue, or if there are working examples we can reference.

## Test Commands

```bash
# Check if app is running
ps aux | grep sbcl | grep hemis-app

# Check Launch Services registration
lsappinfo list | grep -i hemis

# Check CGS connection
lsappinfo info <ASN_NUMBER>

# View logs
tail -f /tmp/lauri-cgs-test.log

# Kill app
pkill -f "sbcl.*hemis-app"
```

## Summary

We've successfully implemented all the low-level macOS APIs needed for CLI-to-GUI transformation:
- ✓ ApplicationServices framework loaded
- ✓ Process transformation working
- ✓ CGS connection obtained
- ✓ Window creation succeeds

However, there's a final missing piece preventing the actual window from being rendered by the WindowServer. This likely requires either:
1. A deeper understanding of AppKit initialization requirements
2. An alternative architecture (native launcher + SBCL library)
3. Investigation into SBCL/CFFI-specific AppKit limitations
4. Direct debugging via MCP server to inspect live Objective-C objects

The foundation is solid - we're very close to a working solution.
