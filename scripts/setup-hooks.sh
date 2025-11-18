#!/usr/bin/env bash
#
# Setup git hooks for Hemis
#
# This script installs git hooks for code quality checks

set -e

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_ROOT="$(cd "$SCRIPT_DIR/.." && pwd)"
HOOKS_DIR="$PROJECT_ROOT/.git/hooks"

echo "Setting up git hooks..."

# Create hooks directory if it doesn't exist
mkdir -p "$HOOKS_DIR"

# Install pre-commit hook
if [ -f "$SCRIPT_DIR/pre-commit" ]; then
    cp "$SCRIPT_DIR/pre-commit" "$HOOKS_DIR/pre-commit"
    chmod +x "$HOOKS_DIR/pre-commit"
    echo "✓ Installed pre-commit hook"
else
    echo "✗ pre-commit script not found"
    exit 1
fi

# Create commit-msg hook for conventional commits (optional)
cat > "$HOOKS_DIR/commit-msg" <<'EOF'
#!/usr/bin/env bash
#
# Validate commit message format
#
# Enforces conventional commits format:
#   <type>: <subject>
#
# Types: feat, fix, docs, style, refactor, test, chore

commit_msg_file=$1
commit_msg=$(cat "$commit_msg_file")

# Skip merge commits
if echo "$commit_msg" | grep -qE "^Merge"; then
    exit 0
fi

# Check format
if ! echo "$commit_msg" | grep -qE "^(feat|fix|docs|style|refactor|test|chore|perf|ci|build|revert)(\(.+\))?: .{1,}"; then
    echo "ERROR: Commit message does not follow conventional commits format"
    echo ""
    echo "Format: <type>: <subject>"
    echo ""
    echo "Types:"
    echo "  feat:     New feature"
    echo "  fix:      Bug fix"
    echo "  docs:     Documentation changes"
    echo "  style:    Code style changes (formatting, etc)"
    echo "  refactor: Code refactoring"
    echo "  test:     Test changes"
    echo "  chore:    Build/tool changes"
    echo "  perf:     Performance improvements"
    echo "  ci:       CI/CD changes"
    echo ""
    echo "Example: feat: Add keyboard shortcuts support"
    echo ""
    echo "To skip this check: git commit --no-verify"
    exit 1
fi
EOF

chmod +x "$HOOKS_DIR/commit-msg"
echo "✓ Installed commit-msg hook"

echo ""
echo "Git hooks installed successfully!"
echo ""
echo "Pre-commit checks will run automatically before each commit."
echo "To skip: git commit --no-verify"
echo ""
echo "To skip tests: export HEMIS_SKIP_TESTS=1"
