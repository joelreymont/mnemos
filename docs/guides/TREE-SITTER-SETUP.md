# Tree-Sitter Setup Guide for Hemis

Tree-sitter provides advanced code parsing capabilities for Hemis. While optional, it enables more accurate AST-based features.

## Quick Setup (Recommended)

### Prerequisites

1. **Install tree-sitter via Homebrew:**
   ```bash
   brew install tree-sitter
   ```

2. **Install Common Lisp grammar (optional but recommended):**
   ```bash
   # The grammar should already be installed if you followed Hemis setup
   # Check if it exists:
   ls /opt/homebrew/lib/libtree-sitter-commonlisp.dylib
   ```

### Option 1: Automated Setup with sudo (Recommended)

Run the provided setup script:

```bash
cd /path/to/hemis
sudo ./scripts/setup-tree-sitter.sh
```

This script will:
- Create `/usr/local/lib` directory if needed
- Create symlinks from `/usr/local/lib` to Homebrew libraries
- Verify the setup

### Option 2: Manual Setup without sudo

If you can't use sudo, configure CFFI to look in Homebrew directories:

1. **Edit your `~/.sbclrc` file** (create if it doesn't exist):
   ```lisp
   ;;; Configure CFFI for Homebrew tree-sitter
   (ql:quickload :cffi :silent t)
   (pushnew #p"/opt/homebrew/lib/" cffi:*foreign-library-directories* :test #'equal)
   (pushnew #p"/usr/local/lib/" cffi:*foreign-library-directories* :test #'equal)
   ```

2. **Restart SBCL** for changes to take effect

### Option 3: macOS Library Path (Less Reliable)

On some macOS versions, you can set library search paths:

```bash
# Add to your ~/.zshrc or ~/.bashrc
export DYLD_FALLBACK_LIBRARY_PATH="/opt/homebrew/lib:$DYLD_FALLBACK_LIBRARY_PATH"
```

**Note:** This may not work on newer macOS versions due to System Integrity Protection (SIP).

## Verification

After setup, verify tree-sitter is working:

### Test 1: Load cl-tree-sitter

```bash
sbcl --eval "(ql:quickload :cl-tree-sitter)" --quit
```

You should see no errors. If you see "Unable to load foreign library" errors, the setup didn't work.

### Test 2: Start Hemis and Check Logs

```bash
./scripts/hemis-start.sh
tail -f ~/.hemis/logs/hemis.log | grep -i tree-sitter
```

You should see:
```
[Hemis] Registered tree-sitter language: COMMONLISP (tree-sitter-commonlisp)
```

If you see:
```
[WARN] Tree-sitter is not initialized
[WARN] Failed to initialize tree-sitter languages
```

Then tree-sitter libraries weren't found.

### Test 3: API Test

```bash
curl -X POST http://127.0.0.1:7777/api/ \
  -H "Content-Type: application/json" \
  -d '{
    "jsonrpc": "2.0",
    "method": "ast.nodeAt",
    "params": {
      "filePath": "/path/to/some/file.lisp",
      "line": 1,
      "column": 0
    },
    "id": 1
  }'
```

If tree-sitter is working, you'll get an AST node response. If not, you'll get a graceful fallback message.

## Troubleshooting

### Error: "Unable to load foreign library (TREE-SITTER)"

**Cause:** cl-tree-sitter can't find `libtree-sitter.dylib`

**Solutions:**
1. Verify tree-sitter is installed: `brew list tree-sitter`
2. Check library exists: `ls -la /opt/homebrew/lib/libtree-sitter.dylib`
3. Run setup script: `sudo ./scripts/setup-tree-sitter.sh`
4. Check symlink: `ls -la /usr/local/lib/libtree-sitter.dylib`

### Error: "Failed to register tree-sitter language"

**Cause:** Grammar library not found

**Solution:** Install language grammars:
```bash
# For Common Lisp (if not already installed)
# You may need to build from source or install via other means
ls /opt/homebrew/lib/libtree-sitter-*.dylib
```

### Symlinks Break After Homebrew Update

If you update tree-sitter via Homebrew, symlinks may point to old versions.

**Solution:** Re-run the setup script:
```bash
sudo ./scripts/setup-tree-sitter.sh
```

### System Integrity Protection (SIP) Issues

On macOS, SIP may prevent `DYLD_LIBRARY_PATH` from working.

**Solution:** Use Option 1 (symlinks) or Option 2 (CFFI configuration) instead.

## Fallback Behavior

If tree-sitter is not available, Hemis automatically falls back to line-based positioning:

- ✅ Notes still work
- ✅ File browsing still works
- ✅ All core features functional
- ❌ No AST-based node identification
- ❌ Less precise code position tracking

The fallback is seamless - users won't notice except in advanced scenarios.

## Language Support

Tree-sitter supports many languages. To add support for a language:

1. **Install the grammar:**
   ```bash
   # Example for JavaScript
   npm install tree-sitter-javascript
   # Build and install .dylib to /opt/homebrew/lib/
   ```

2. **Register in Hemis:**
   Edit `packages/backend/src/parser/tree-sitter.lisp`:
   ```lisp
   (defun initialize-ts-languages ()
     (register-ts-language :commonlisp "tree-sitter-commonlisp")
     (register-ts-language :javascript "tree-sitter-javascript")  ; Add this
     (register-ts-language :python "tree-sitter-python")          ; And this
     ...)
   ```

3. **Restart Hemis**

## Performance Notes

Tree-sitter parsing is fast but not instant:

- **Small files (< 1000 lines):** < 10ms
- **Medium files (1000-5000 lines):** 10-50ms
- **Large files (5000+ lines):** 50-200ms

Hemis caches parsed ASTs to minimize re-parsing.

## Additional Resources

- [Tree-sitter Website](https://tree-sitter.github.io/)
- [cl-tree-sitter GitHub](https://github.com/death/cl-tree-sitter)
- [Tree-sitter Language Grammars](https://github.com/tree-sitter)

---

**Need Help?** Check the [Hemis Documentation](../../README.md) or open an issue on GitHub.
