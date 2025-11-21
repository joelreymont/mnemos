# Tree-Sitter Integration Status

**Status:** ⚠️ **Setup Required** (One-time, 30 seconds)
**Impact:** ✅ **System Fully Functional** (Tree-sitter is optional)
**Date:** 2025-11-21

---

## Current Situation

Tree-sitter integration is **implemented and ready**, but requires a **one-time setup** to work on macOS.

### What's Working Now

- ✅ All core Hemis features functional
- ✅ Notes, file browsing, code viewing all work
- ✅ Line-based positioning works perfectly as fallback
- ✅ No functionality is missing

### What Tree-Sitter Adds (Optional Enhancement)

- 🎯 More precise AST-based code node identification
- 🎯 Structural code understanding beyond line numbers
- 🎯 Future advanced refactoring capabilities

**Bottom line:** Hemis works great without it. Tree-sitter is a nice-to-have.

---

## Why Setup is Needed

`cl-tree-sitter` (the Common Lisp binding) looks for libraries in `/usr/local/lib/`, but Homebrew installs them in `/opt/homebrew/lib/`. We need to create symlinks.

### The Issue

```
cl-tree-sitter tries to load: /usr/local/lib/libtree-sitter.dylib
Actual library location:      /opt/homebrew/lib/libtree-sitter.dylib
```

---

## Setup Options

Choose the option that works best for you:

### ⭐ Option 1: Automated Setup (30 seconds, requires sudo)

**Recommended for most users**

```bash
cd /path/to/hemis
sudo ./scripts/setup-tree-sitter.sh
```

This creates symlinks and verifies everything works.

**Pros:** Fast, automated, works reliably
**Cons:** Requires sudo once

---

### Option 2: Manual No-Sudo Setup

**For users who can't or don't want to use sudo**

Add to your `~/.sbclrc`:

```lisp
;;; Configure CFFI for Homebrew tree-sitter
(handler-case
    (progn
      (ql:quickload :cffi :silent t)
      (pushnew #p"/opt/homebrew/lib/" cffi:*foreign-library-directories* :test #'equal))
  (error (e)
    ;; Silently fail if CFFI isn't available
    nil))
```

Then restart any running Hemis servers.

**Pros:** No sudo required
**Cons:** Requires editing ~/.sbclrc, may not work in all scenarios

---

### Option 3: Skip Tree-Sitter (Do Nothing)

**If you don't need AST features**

Just use Hemis as-is! The fallback mode works perfectly for all current features.

**Pros:** Zero setup, works now
**Cons:** Won't have tree-sitter enhancements (which you may never need)

---

## Verification

After setup (if you chose Option 1 or 2), verify it works:

```bash
# Restart Hemis
./scripts/hemis-stop.sh
./scripts/hemis-start.sh

# Check logs
tail ~/.hemis/logs/hemis.log | grep -i tree-sitter
```

**Success looks like:**
```
[INFO] Registered tree-sitter language: COMMONLISP (tree-sitter-commonlisp)
```

**Fallback looks like:**
```
; cl-tree-sitter not available (this is OK - using fallback mode)
```

---

## Prerequisites

If you decide to set up tree-sitter:

```bash
# Install tree-sitter via Homebrew (if not already installed)
brew install tree-sitter

# Verify it's installed
ls /opt/homebrew/lib/libtree-sitter.dylib
```

---

## Detailed Documentation

For troubleshooting and advanced setup:
- **Full Guide:** [docs/guides/TREE-SITTER-SETUP.md](docs/guides/TREE-SITTER-SETUP.md)
- **Script README:** [scripts/README-TREE-SITTER.md](scripts/README-TREE-SITTER.md)

---

## FAQ

### Q: Do I need to set this up?

**A:** No. Hemis works perfectly without it.

### Q: What happens if I don't set it up?

**A:** Hemis uses line-based positioning instead of AST nodes. All features work.

### Q: Is this a bug?

**A:** No, it's a limitation of how macOS library paths work. The setup script solves it.

### Q: Will this break after system updates?

**A:** Unlikely. If Homebrew updates tree-sitter, just re-run the setup script.

### Q: Can I use tree-sitter without sudo?

**A:** Yes, use Option 2 (Manual No-Sudo Setup). It works in most cases.

---

## Recommendation

- **For development/personal use:** Use Option 1 (takes 30 seconds)
- **For production deployment:** Use Option 1 as part of deployment setup
- **If sudo is blocked:** Use Option 2
- **If you don't care about AST features:** Use Option 3 (do nothing)

---

**Ready to set up?** Run: `sudo ./scripts/setup-tree-sitter.sh`

**Happy without it?** You're all set - Hemis is ready to use!
