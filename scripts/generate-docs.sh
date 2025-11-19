#!/usr/bin/env bash
#
# Generate API Documentation
#
# Usage: ./scripts/generate-docs.sh [output-dir]

set -e

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_ROOT="$(dirname "$SCRIPT_DIR")"
OUTPUT_DIR="${1:-$PROJECT_ROOT/docs/api}"

echo "Generating API documentation..."
echo "Output directory: $OUTPUT_DIR"

cd "$PROJECT_ROOT/packages/backend-v2"

sbcl --noinform --non-interactive \
     --eval "(require :asdf)" \
     --eval "(asdf:load-system :hemis-v2)" \
     --eval "(hemis-v2/dev/doc-generator:generate-api-docs :output-dir \"$OUTPUT_DIR\")" \
     --quit

echo ""
echo "Documentation generated successfully!"
echo ""
echo "Files created:"
echo "  - $OUTPUT_DIR/API.md (Markdown)"
echo "  - $OUTPUT_DIR/api.html (HTML)"
echo "  - $OUTPUT_DIR/openapi.json (OpenAPI 3.0)"
echo ""
echo "View documentation:"
echo "  Markdown: cat $OUTPUT_DIR/API.md"
echo "  HTML: open $OUTPUT_DIR/api.html"
echo "  OpenAPI: open https://editor.swagger.io/ (paste openapi.json)"
