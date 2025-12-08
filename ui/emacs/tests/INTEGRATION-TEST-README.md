# Hemis Emacs Integration Test - Truly Headless

## Overview

This integration test demonstrates the full Hemis note-taking flow in **truly headless** batch mode, without any GUI or display requirements. It can run on macOS, Linux, or CI environments without X11/display servers.

## Test File

- **Location**: `/Users/joel/Work/hemis-emacs-test/ui/emacs/tests/hemis-integration-test.el`
- **Runner Script**: `/Users/joel/Work/hemis-emacs-test/ui/emacs/tests/run-integration-test.sh`

## What It Tests

The integration test (`hemis-integration-test-explain-region-flow`) validates:

1. **Backend Connection**: Starts the Hemis backend daemon and establishes JSON-RPC connection
2. **Test Environment Setup**: Creates isolated temp directory with test Rust file
3. **Note Creation**: Creates a note via `hemis-add-note`
4. **Note Verification**: Verifies the note exists via RPC (`notes/list-for-file`)
5. **Note Retrieval**: Fetches the note by ID via `hemis-get-note`
6. **Explain Region**: Tests the `hemis-explain-region` function (gracefully handles failures)
7. **Cleanup**: Properly shuts down backend and cleans up temp files

## Requirements

1. **Emacs**: Any recent version with `--batch` mode support
2. **Backend Binary**: Built with `cargo build --release -p backend`
3. **No Display**: Works without X11, Wayland, or macOS window server
4. **Optional**: `HEMIS_AI_PROVIDER=claude` for AI features (not required for test to pass)

## How to Run

### Quick Start

```bash
# From repository root
cd /Users/joel/Work/hemis-emacs-test

# Build backend (if not already built)
cargo build --release -p backend

# Run the test
./ui/emacs/tests/run-integration-test.sh
```

### Manual Execution

```bash
# Build backend first
cargo build --release -p backend

# Run in batch mode
export HEMIS_BACKEND="$(pwd)/target/release/hemis"
export HEMIS_REPO_ROOT="$(pwd)"
export HEMIS_AI_PROVIDER=claude  # Optional

emacs --batch -Q \
    -L ui/emacs \
    -l ui/emacs/tests/hemis-integration-test.el
```

## Test Output

Successful test output:

```
==========================================
Running Hemis Integration Test
==========================================

=== Starting hemis-integration-test-explain-region-flow ===
Test directory: /var/folders/.../hemis-integration-XXXXXX
Backend binary: /Users/joel/Work/hemis-emacs-test/target/release/hemis

--- Step 1: Creating test file ---
✓ Created test file: /var/folders/.../test.rs

--- Step 2: Opening test file in buffer ---
✓ Opened buffer: test.rs

--- Step 3: Starting backend and connecting ---
✓ Backend connection established

--- Step 4: Verifying backend connection ---
✓ Backend version: ...

--- Step 5: Checking initial note count ---
Initial note count: 0

--- Step 6: Creating a test note ---
✓ Created note with ID: ...

--- Step 7: Verifying note via RPC ---
✓ Note count is now 1 (was 0)
✓ Successfully retrieved note via hemis-get-note

--- Step 8: Testing explain-region ---
✓ hemis-explain-region completed

--- Step 9: Listing all notes ---
✓ Successfully listed notes

=== Test completed successfully ===

✓✓✓ ALL TESTS PASSED ✓✓✓

--- Cleanup ---
✓ Disconnected from backend
✓ Cleaned up test directory

   passed  1/1  hemis-integration-test-explain-region-flow
```

## Key Features

### Truly Headless Operation

- Uses `emacs --batch` mode (no GUI)
- No `display-buffer`, `pop-to-buffer`, or window management
- Works without X11, Wayland, or macOS window server
- Suitable for CI/CD pipelines

### Isolated Test Environment

- Each test run uses a unique temp directory
- Separate Hemis database and socket per test
- No interference with existing Hemis installations
- Complete cleanup on success or failure

### RPC Verification

- Tests actual backend communication, not mocks
- Verifies notes are created in the database
- Validates JSON-RPC protocol implementation
- Ensures end-to-end flow works correctly

## Implementation Details

### Test Architecture

The test uses the standard ERT framework (`ert-deftest`) but is designed for batch mode:

1. **Setup Phase**: Creates temp directory, starts backend daemon
2. **Test Phase**: Performs operations and verifies via RPC
3. **Cleanup Phase**: Shuts down backend, removes temp files (runs even on failure)

### Synchronization

The test includes proper synchronization:

```elisp
(hemis-integration-test--wait-for
    (lambda () (and hemis--conn (jsonrpc-running-p hemis--conn)))
    10
    "Backend connection established")
```

This ensures the backend is ready before proceeding with tests.

### Error Handling

- Gracefully handles partial failures (e.g., explain-region without AI provider)
- Provides detailed diagnostic messages
- Ensures cleanup runs even if tests fail

## Troubleshooting

### Backend Binary Not Found

```
Error: Backend binary not found at: .../target/release/hemis
Run: cargo build --release -p backend
```

**Solution**: Build the backend first with `cargo build --release -p backend`

### Connection Timeout

```
✗ Timeout waiting for: Backend connection established
```

**Possible causes**:
- Backend failed to start (check log in temp directory)
- Socket permissions issue
- Port/socket already in use

**Solution**: Check `~/.hemis/hemis.log` or the test temp directory log

### Test Fails with "Wrong type argument"

This usually means the backend RPC response format doesn't match expectations. The test is designed to gracefully handle this for optional features like explain-region.

## Integration with CI/CD

This test is perfect for CI environments:

```yaml
# Example GitHub Actions workflow
- name: Run Hemis Emacs Integration Test
  run: |
    cargo build --release -p backend
    ./ui/emacs/tests/run-integration-test.sh
```

No display server or GUI mocking required!

## Future Enhancements

Potential improvements:

1. Test more RPC endpoints (search, backlinks, etc.)
2. Add AI-powered explanation tests (with mock API)
3. Test concurrent connection scenarios
4. Validate event notifications
5. Test error recovery and reconnection

## Conclusion

This truly headless integration test validates the core Hemis Emacs package functionality without requiring any GUI or display. It's fast, reliable, and suitable for automated testing environments.

Test Status: **✅ PASSING**
