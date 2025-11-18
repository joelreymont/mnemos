#!/bin/bash
# generate-icons.sh - Generate icon files in various formats and sizes

set -e

# Colors
CYAN='\033[0;36m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
RED='\033[0;31m'
NC='\033[0m'

echo -e "${CYAN}╔════════════════════════════════════════╗${NC}"
echo -e "${CYAN}║   Generating Hemis Icons              ║${NC}"
echo -e "${CYAN}╚════════════════════════════════════════╝${NC}"
echo ""

# Get script directory
SCRIPT_DIR="$( cd "$( dirname "${BASH_SOURCE[0]}" )" && pwd )"
PROJECT_ROOT="$( cd "$SCRIPT_DIR/.." && pwd )"
ICONS_DIR="$PROJECT_ROOT/resources/icons"
SVG_SOURCE="$ICONS_DIR/hemis.svg"

# Check if SVG exists
if [ ! -f "$SVG_SOURCE" ]; then
    echo -e "${RED}✗ SVG source not found at $SVG_SOURCE${NC}"
    exit 1
fi

echo -e "${CYAN}Source SVG: ${YELLOW}$SVG_SOURCE${NC}"
echo ""

# Check if we have the required tools
HAS_CONVERT=false
HAS_RSVG=false
HAS_SIPS=false

if command -v convert &> /dev/null; then
    HAS_CONVERT=true
    echo -e "${GREEN}✓ ImageMagick (convert) available${NC}"
elif command -v rsvg-convert &> /dev/null; then
    HAS_RSVG=true
    echo -e "${GREEN}✓ rsvg-convert available${NC}"
elif command -v sips &> /dev/null && [[ "$OSTYPE" == "darwin"* ]]; then
    HAS_SIPS=true
    echo -e "${GREEN}✓ macOS sips available${NC}"
else
    echo -e "${YELLOW}⚠ No conversion tools found${NC}"
    echo -e "${YELLOW}Install one of:${NC}"
    echo "  - ImageMagick: brew install imagemagick (macOS) or sudo apt-get install imagemagick (Linux)"
    echo "  - librsvg: brew install librsvg (macOS) or sudo apt-get install librsvg2-bin (Linux)"
    echo ""
    echo -e "${YELLOW}Skipping icon generation...${NC}"
    exit 0
fi

echo ""

# Function to convert SVG to PNG
convert_svg_to_png() {
    local size=$1
    local output=$2

    if [ "$HAS_CONVERT" = true ]; then
        convert -background none -density 300 -resize "${size}x${size}" "$SVG_SOURCE" "$output"
    elif [ "$HAS_RSVG" = true ]; then
        rsvg-convert -w "$size" -h "$size" "$SVG_SOURCE" -o "$output"
    elif [ "$HAS_SIPS" = true ]; then
        # For macOS, first convert to PNG at high res, then resize
        rsvg-convert -w 1024 -h 1024 "$SVG_SOURCE" -o "$ICONS_DIR/temp.png" 2>/dev/null || \
            convert -background none -density 300 -resize "1024x1024" "$SVG_SOURCE" "$ICONS_DIR/temp.png"
        sips -z "$size" "$size" "$ICONS_DIR/temp.png" --out "$output" >/dev/null
        rm -f "$ICONS_DIR/temp.png"
    fi

    if [ -f "$output" ]; then
        echo -e "${GREEN}✓ Generated ${size}x${size} PNG${NC}"
    else
        echo -e "${RED}✗ Failed to generate ${size}x${size} PNG${NC}"
    fi
}

# Generate PNG files at various sizes
echo -e "${CYAN}Generating PNG files...${NC}"
convert_svg_to_png 512 "$ICONS_DIR/hemis-512.png"
convert_svg_to_png 256 "$ICONS_DIR/hemis-256.png"
convert_svg_to_png 128 "$ICONS_DIR/hemis-128.png"
convert_svg_to_png 64 "$ICONS_DIR/hemis-64.png"
convert_svg_to_png 32 "$ICONS_DIR/hemis-32.png"
convert_svg_to_png 16 "$ICONS_DIR/hemis-16.png"

echo ""

# Generate .icns for macOS (if on macOS and have iconutil)
if [[ "$OSTYPE" == "darwin"* ]] && command -v iconutil &> /dev/null; then
    echo -e "${CYAN}Generating macOS .icns file...${NC}"

    # Create iconset directory
    ICONSET_DIR="$ICONS_DIR/hemis.iconset"
    mkdir -p "$ICONSET_DIR"

    # Generate required sizes for icns
    # Note: icns requires specific naming convention
    convert_svg_to_png 16 "$ICONSET_DIR/icon_16x16.png"
    convert_svg_to_png 32 "$ICONSET_DIR/icon_16x16@2x.png"
    convert_svg_to_png 32 "$ICONSET_DIR/icon_32x32.png"
    convert_svg_to_png 64 "$ICONSET_DIR/icon_32x32@2x.png"
    convert_svg_to_png 128 "$ICONSET_DIR/icon_128x128.png"
    convert_svg_to_png 256 "$ICONSET_DIR/icon_128x128@2x.png"
    convert_svg_to_png 256 "$ICONSET_DIR/icon_256x256.png"
    convert_svg_to_png 512 "$ICONSET_DIR/icon_256x256@2x.png"
    convert_svg_to_png 512 "$ICONSET_DIR/icon_512x512.png"
    convert_svg_to_png 1024 "$ICONSET_DIR/icon_512x512@2x.png"

    # Create .icns file
    iconutil -c icns "$ICONSET_DIR" -o "$ICONS_DIR/hemis.icns"

    if [ -f "$ICONS_DIR/hemis.icns" ]; then
        echo -e "${GREEN}✓ Generated hemis.icns${NC}"
        # Clean up iconset directory
        rm -rf "$ICONSET_DIR"
    else
        echo -e "${RED}✗ Failed to generate .icns file${NC}"
    fi

    echo ""
fi

# Generate .ico for Windows (if we have convert)
if [ "$HAS_CONVERT" = true ]; then
    echo -e "${CYAN}Generating Windows .ico file...${NC}"

    # Windows ICO should contain multiple sizes
    convert "$ICONS_DIR/hemis-16.png" \
            "$ICONS_DIR/hemis-32.png" \
            "$ICONS_DIR/hemis-64.png" \
            "$ICONS_DIR/hemis-128.png" \
            "$ICONS_DIR/hemis-256.png" \
            "$ICONS_DIR/hemis.ico"

    if [ -f "$ICONS_DIR/hemis.ico" ]; then
        echo -e "${GREEN}✓ Generated hemis.ico${NC}"
    else
        echo -e "${RED}✗ Failed to generate .ico file${NC}"
    fi

    echo ""
fi

# Summary
echo -e "${GREEN}╔════════════════════════════════════════╗${NC}"
echo -e "${GREEN}║   Icon generation complete!            ║${NC}"
echo -e "${GREEN}╚════════════════════════════════════════╝${NC}"
echo ""
echo -e "Generated files in: ${CYAN}$ICONS_DIR${NC}"
echo ""
ls -lh "$ICONS_DIR" | grep -E "hemis\.(svg|png|icns|ico)" | awk '{print "  " $9 " (" $5 ")"}'
echo ""
