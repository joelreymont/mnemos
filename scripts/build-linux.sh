#!/bin/bash
# build-linux.sh - Build Hemis for Linux distribution

set -e

# Colors
CYAN='\033[0;36m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
RED='\033[0;31m'
NC='\033[0m'

echo -e "${CYAN}╔════════════════════════════════════════╗${NC}"
echo -e "${CYAN}║   Building Hemis for Linux             ║${NC}"
echo -e "${CYAN}╚════════════════════════════════════════╝${NC}"
echo ""

# Get script directory
SCRIPT_DIR="$( cd "$( dirname "${BASH_SOURCE[0]}" )" && pwd )"
PROJECT_ROOT="$( cd "$SCRIPT_DIR/.." && pwd )"
DIST_DIR="$PROJECT_ROOT/dist"
LINUX_DIR="$DIST_DIR/hemis-linux"

# Step 1: Clean previous build
echo -e "${CYAN}1. Cleaning previous build...${NC}"
rm -rf "$LINUX_DIR"
rm -f "$PROJECT_ROOT/packages/backend-v2/hemis"
echo -e "${GREEN}✓ Cleaned${NC}"
echo ""

# Step 2: Create distribution structure
echo -e "${CYAN}2. Creating distribution structure...${NC}"
mkdir -p "$LINUX_DIR/bin"
mkdir -p "$LINUX_DIR/static"
mkdir -p "$LINUX_DIR/data"
echo -e "${GREEN}✓ Structure created${NC}"
echo ""

# Step 3: Build backend binary
echo -e "${CYAN}3. Building SBCL binary...${NC}"
cd "$PROJECT_ROOT/packages/backend-v2"

if ! command -v sbcl &> /dev/null; then
    echo -e "${RED}✗ SBCL not found${NC}"
    echo -e "${YELLOW}Install with: sudo apt-get install sbcl${NC}"
    exit 1
fi

if [ ! -d ~/quicklisp ]; then
    echo -e "${RED}✗ Quicklisp not found at ~/quicklisp${NC}"
    echo -e "${YELLOW}Install from: https://www.quicklisp.org/beta/${NC}"
    exit 1
fi

echo "  Loading Hemis v2 system..."
sbcl --non-interactive \
     --eval '(load "~/quicklisp/setup.lisp")' \
     --eval '(push #P"./" asdf:*central-registry*)' \
     --eval '(ql:quickload :hemis-v2 :silent t)' \
     --load "$PROJECT_ROOT/packages/backend-v2/build-binary.lisp" \
     2>&1 | grep -E "(Loading|Building|Saving)" || true

if [ ! -f "hemis" ]; then
    echo -e "${RED}✗ Failed to build binary${NC}"
    exit 1
fi

echo -e "${GREEN}✓ Binary built ($(du -h hemis | cut -f1))${NC}"
echo ""

# Step 4: Copy binary to distribution
echo -e "${CYAN}4. Copying binary...${NC}"
cp hemis "$LINUX_DIR/bin/"
chmod +x "$LINUX_DIR/bin/hemis"
echo -e "${GREEN}✓ Binary copied${NC}"
echo ""

# Step 5: Build frontend
echo -e "${CYAN}5. Building frontend...${NC}"
cd "$PROJECT_ROOT/packages/ui-v2"

if ! command -v npm &> /dev/null; then
    echo -e "${RED}✗ npm not found${NC}"
    exit 1
fi

npm run build > /dev/null 2>&1
echo -e "${GREEN}✓ Frontend built${NC}"
echo ""

# Step 6: Copy frontend to distribution
echo -e "${CYAN}6. Copying frontend...${NC}"
cp -r dist/* "$LINUX_DIR/static/"
echo -e "${GREEN}✓ Frontend copied ($(du -sh $LINUX_DIR/static | cut -f1))${NC}"
echo ""

# Step 7: Create launcher script
echo -e "${CYAN}7. Creating launcher script...${NC}"
cat > "$LINUX_DIR/hemis" << 'LAUNCHER_EOF'
#!/bin/bash
# Hemis launcher script

# Get the directory where this script is located
DIR="$( cd "$( dirname "${BASH_SOURCE[0]}" )" && pwd )"

# Set environment variables
export HEMIS_STATIC="$DIR/static"
export HEMIS_DB="${HEMIS_DB:-$DIR/data/hemis.db}"
export HEMIS_PORT="${HEMIS_PORT:-7777}"

# Run the binary
exec "$DIR/bin/hemis" "$@"
LAUNCHER_EOF

chmod +x "$LINUX_DIR/hemis"
echo -e "${GREEN}✓ Launcher created${NC}"
echo ""

# Step 8: Create README
echo -e "${CYAN}8. Creating README...${NC}"
cat > "$LINUX_DIR/README.txt" << 'README_EOF'
Hemis - Second Brain for Code
==============================

Quick Start:
  ./hemis

This will start the server on http://localhost:7777
Open that URL in your browser to use Hemis.

Options:
  HEMIS_PORT=8080 ./hemis          # Use custom port
  HEMIS_DB=/path/to/db ./hemis     # Use custom database

Commands:
  ./hemis --help                    # Show help
  ./hemis --version                 # Show version

Data:
  Database: data/hemis.db (created automatically)
  Static files: static/

Stop:
  Press Ctrl+C in the terminal

Documentation:
  See README_LINUX.md for full documentation

Enjoy using Hemis!
README_EOF

echo -e "${GREEN}✓ README created${NC}"
echo ""

# Step 9: Create tarball
echo -e "${CYAN}9. Creating tarball...${NC}"
cd "$DIST_DIR"
tar -czf hemis-linux-x86_64.tar.gz hemis-linux/
echo -e "${GREEN}✓ Tarball created ($(du -h hemis-linux-x86_64.tar.gz | cut -f1))${NC}"
echo ""

# Summary
echo -e "${GREEN}╔════════════════════════════════════════╗${NC}"
echo -e "${GREEN}║   Hemis Linux build completed!        ║${NC}"
echo -e "${GREEN}╚════════════════════════════════════════╝${NC}"
echo ""
echo -e "Distribution directory: ${CYAN}$LINUX_DIR${NC}"
echo -e "Tarball: ${CYAN}$DIST_DIR/hemis-linux-x86_64.tar.gz${NC}"
echo -e "Size: ${CYAN}$(du -sh $LINUX_DIR | cut -f1)${NC}"
echo ""
echo "To test:"
echo -e "  ${CYAN}cd $LINUX_DIR${NC}"
echo -e "  ${CYAN}./hemis${NC}"
echo ""
echo "To distribute:"
echo -e "  ${CYAN}$DIST_DIR/hemis-linux-x86_64.tar.gz${NC}"
echo ""
