#!/bin/bash
# Build the Lauri Cocoa helper library for ARM64 struct passing
set -e
cd "$(dirname "$0")"

echo "Building liblauri-cocoa-helper.dylib..."

clang -dynamiclib -o liblauri-cocoa-helper.dylib \
    -framework Foundation -framework AppKit -framework WebKit \
    -arch arm64 \
    -mmacosx-version-min=11.0 \
    lauri-cocoa-helper.m

echo "Built liblauri-cocoa-helper.dylib successfully"
ls -la liblauri-cocoa-helper.dylib
