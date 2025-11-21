# Tree-Sitter Setup Scripts

This directory contains scripts for setting up tree-sitter integration with Hemis.

## setup-tree-sitter.sh

Creates symlinks so cl-tree-sitter can find Homebrew-installed tree-sitter libraries.

### Usage

```bash
sudo ./scripts/setup-tree-sitter.sh
```

### What it Does

1. Checks if tree-sitter is installed via Homebrew
2. Creates `/usr/local/lib` directory (if needed)
3. Creates symlinks:
   - `/usr/local/lib/libtree-sitter.dylib` → `/opt/homebrew/lib/libtree-sitter.dylib`
   - `/usr/local/lib/libtree-sitter-commonlisp.dylib` → `/opt/homebrew/lib/libtree-sitter-commonlisp.dylib`
4. Verifies symlinks are working

### Requirements

- **sudo access** (required to create `/usr/local/lib` and symlinks)
- **Homebrew** with tree-sitter installed (`brew install tree-sitter`)

### Alternative: No-sudo Setup

If you can't or don't want to use sudo, see [TREE-SITTER-SETUP.md](../docs/guides/TREE-SITTER-SETUP.md#option-2-manual-setup-without-sudo) for alternative configuration methods.

## Troubleshooting

### "Permission denied" when creating /usr/local/lib

**Solution:** Run with sudo: `sudo ./scripts/setup-tree-sitter.sh`

### "tree-sitter not found in Homebrew"

**Solution:** Install tree-sitter first: `brew install tree-sitter`

### Symlinks break after Homebrew update

**Solution:** Re-run the script: `sudo ./scripts/setup-tree-sitter.sh`

## Verification

After running the script, verify tree-sitter works:

```bash
# Start Hemis
./scripts/hemis-start.sh

# Check logs
tail -f ~/.hemis/logs/hemis.log | grep -i tree-sitter
```

You should see: "Registered tree-sitter language: COMMONLISP"

## More Information

See the complete guide: [docs/guides/TREE-SITTER-SETUP.md](../docs/guides/TREE-SITTER-SETUP.md)
