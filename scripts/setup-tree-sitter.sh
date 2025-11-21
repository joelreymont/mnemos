#!/usr/bin/env bash
# setup-tree-sitter.sh - Set up tree-sitter libraries for Hemis
#
# This script creates symlinks so that cl-tree-sitter can find the
# Homebrew-installed tree-sitter libraries.
#
# Usage: sudo ./scripts/setup-tree-sitter.sh

set -e

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"

# Colors for output
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
RED='\033[0;31m'
NC='\033[0m' # No Color

log_info() {
    echo -e "${GREEN}[INFO]${NC} $1"
}

log_warn() {
    echo -e "${YELLOW}[WARN]${NC} $1"
}

log_error() {
    echo -e "${RED}[ERROR]${NC} $1"
}

# Check if running with sudo
if [ "$EUID" -ne 0 ]; then
    log_error "This script must be run with sudo"
    echo ""
    echo "Usage: sudo ./scripts/setup-tree-sitter.sh"
    echo ""
    echo "This script creates symlinks in /usr/local/lib for tree-sitter libraries."
    exit 1
fi

# Check if tree-sitter is installed via Homebrew
if [ ! -f "/opt/homebrew/lib/libtree-sitter.dylib" ]; then
    log_error "tree-sitter not found in Homebrew"
    echo ""
    echo "Please install tree-sitter first:"
    echo "  brew install tree-sitter"
    exit 1
fi

log_info "Found tree-sitter in Homebrew"

# Create /usr/local/lib if it doesn't exist
if [ ! -d "/usr/local/lib" ]; then
    log_info "Creating /usr/local/lib directory..."
    mkdir -p /usr/local/lib
fi

# Create symlinks
log_info "Creating symlinks..."

# Main tree-sitter library
if [ -f "/usr/local/lib/libtree-sitter.dylib" ]; then
    log_warn "Removing existing /usr/local/lib/libtree-sitter.dylib"
    rm -f /usr/local/lib/libtree-sitter.dylib
fi
ln -sf /opt/homebrew/lib/libtree-sitter.dylib /usr/local/lib/libtree-sitter.dylib
log_info "Created symlink: /usr/local/lib/libtree-sitter.dylib -> /opt/homebrew/lib/libtree-sitter.dylib"

# Common Lisp grammar (if available)
if [ -f "/opt/homebrew/lib/libtree-sitter-commonlisp.dylib" ]; then
    if [ -f "/usr/local/lib/libtree-sitter-commonlisp.dylib" ]; then
        log_warn "Removing existing /usr/local/lib/libtree-sitter-commonlisp.dylib"
        rm -f /usr/local/lib/libtree-sitter-commonlisp.dylib
    fi
    ln -sf /opt/homebrew/lib/libtree-sitter-commonlisp.dylib /usr/local/lib/libtree-sitter-commonlisp.dylib
    log_info "Created symlink: /usr/local/lib/libtree-sitter-commonlisp.dylib -> /opt/homebrew/lib/libtree-sitter-commonlisp.dylib"
else
    log_warn "Common Lisp grammar not found in Homebrew"
    log_warn "You may need to install it separately"
fi

# Verify symlinks
log_info "Verifying symlinks..."
if [ -L "/usr/local/lib/libtree-sitter.dylib" ] && [ -e "/usr/local/lib/libtree-sitter.dylib" ]; then
    log_info "✓ libtree-sitter.dylib is correctly linked"
else
    log_error "✗ libtree-sitter.dylib link is broken"
    exit 1
fi

if [ -f "/opt/homebrew/lib/libtree-sitter-commonlisp.dylib" ]; then
    if [ -L "/usr/local/lib/libtree-sitter-commonlisp.dylib" ] && [ -e "/usr/local/lib/libtree-sitter-commonlisp.dylib" ]; then
        log_info "✓ libtree-sitter-commonlisp.dylib is correctly linked"
    else
        log_error "✗ libtree-sitter-commonlisp.dylib link is broken"
        exit 1
    fi
fi

echo ""
log_info "✅ Tree-sitter setup complete!"
echo ""
echo "You can now start the Hemis server with tree-sitter support:"
echo "  ./scripts/hemis-start.sh"
echo ""
echo "To verify tree-sitter is working, check the logs:"
echo "  tail -f ~/.hemis/logs/hemis.log | grep tree-sitter"
echo ""
