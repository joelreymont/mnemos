# macOS App Launch Issue - Status Report

## Problem
Lauri app launches but window doesn't appear on screen or in dock.

## Root Cause
App has no CoreGraphics connection (`!cgsConnection`) despite successful process transformation.

## What We've Tried

### 1. TransformProcessType API (✓ Partially Working)
- Added ApplicationServices framework loading
- Call `GetCurrentProcess` + `TransformProcessType` at load time
- **Result**: Both APIs return 0 (success), process type changes to "Foreground"
- **But**: Still no CGS connection established

### 2. Timing of Transformation
- Initially called in `create-app` (too late)
- Moved to `hemis-app.lisp` at package load time (current)
- **Result**: Same issue - no CGS connection

### 3. App Bundle Approach
- Created proper .app bundle with Info.plist
- Launched via `open` command
- **Result**: App registers with Launch Services but still no window

### 4. Activation Attempts
- Set activation policy to Regular (0)
- Called `activateIgnoringOtherApps`
- Called `NSRunningApplication activateWithOptions`
- Manually ordered windows front
- **Result**: All execute without error, but window still invisible

## Current State

```
lsappinfo list output:
123) "sbcl" ASN:0x0-0x556355e:
    bundleID=[ NULL ]
    bundle path="/opt/homebrew/Cellar/sbcl/2.5.9/libexec/bin/sbcl"
    pid = 68044 !signalled type="Foreground" flavor=2
    !cgsConnection  <-- THIS IS THE PROBLEM
```

The `!cgsConnection` flag means the app hasn't established a connection to the CoreGraphics window server, which is required to display windows.

## Attempted Solutions

### ✓ TransformProcessType
- **Status**: Successfully implemented
- **Result**: Process now reports as "Foreground" type
- **Issue**: Still no CGS connection established

### ✗ NSApplicationLoad
- **Status**: Attempted but caused crash
- **Result**: App crashes with "unrecognized selector" error when calling NSApplication methods
- **Reason**: NSApplicationLoad seems to break the Objective-C selector handling in our runtime
- **Decision**: Removed for now

### ⚠️ App Bundle with `open` Command
- **Status**: Partially working
- **Result**: App registers with Launch Services but still no window
- **Issue**: Same CGS connection problem persists

## Root Cause Analysis

The core issue is that **TransformProcessType succeeds** but **doesn't establish a CoreGraphics connection**. This is unexpected behavior - on traditional macOS apps, transforming to Foreground should automatically connect to the window server.

Possible explanations:
1. **Modern macOS restriction**: TransformProcessType may be deprecated/neutered on recent macOS versions
2. **Timing issue**: CGS connection might require additional initialization after transformation
3. **Security restriction**: WindowServer might be blocking the connection due to sandboxing or TCC
4. **SBCL-specific issue**: The Common Lisp runtime might interfere with normal Cocoa initialization

## Remaining Options

### 1. Explicit CGS Connection (High Priority)
Try calling undocumented CoreGraphics private APIs:
```lisp
(cffi:defcfun ("CGSMainConnectionID" cgs-main-connection-id) :uint32)
(cffi:defcfun ("CGSSetConnectionProperty" cgs-set-connection-property) :int
  (connection :uint32) (key :pointer) (value :pointer))
```

### 2. Check WindowServer Logs
```bash
log show --predicate 'subsystem == "com.apple.WindowServer"' --last 5m
```

### 3. Test Minimal C/Objective-C Example
Create minimal test to isolate if this is SBCL-specific or a general issue with CLI-launched apps.

### 4. Alternative Architecture
Consider using a thin native launcher that establishes the GUI connection, then loads SBCL as a library.

## Files Modified

- `packages/lauri/src/cocoa.lisp` - Added ApplicationServices framework and TransformProcessType with error checking
- `packages/lauri/src/app.lisp` - Removed transformation call (moved earlier)
- `packages/lauri/hemis-app.lisp` - Added early transformation call at load time
- `scripts/launch-lauri-gui.sh` - Created app bundle launcher

## Next Steps

1. Try `NSApplicationLoad()` approach
2. Investigate CGS private APIs if needed
3. Check Console.app for WindowServer errors
4. Consider MCP server to inspect live Lisp state
5. Test with simple minimal Cocoa example to isolate issue

## Test Commands

```bash
# Launch app
./scripts/run-lauri-app-dev.sh > /tmp/lauri.log 2>&1 &

# Check if running
ps aux | grep sbcl | grep hemis-app

# Check app registration
lsappinfo list | grep -A 5 sbcl

# Check for dock appearance
osascript -e 'tell application "System Events" to get name of every application process' | tr ',' '\n' | grep -i sbcl

# Check logs
tail -f /tmp/lauri.log
```

## Log Evidence

TransformProcessType succeeds:
```
[Lauri] GetCurrentProcess result: 0
[Lauri] TransformProcessType result: 0
[Lauri] Successfully transformed process to foreground application
```

Window creation appears successful:
```
[Lauri] Creating window: Hemis (1280x800)
[Lauri] Window created successfully
[Lauri] Window shown and ordered front
```

But no visible result - window never appears.
