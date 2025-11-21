#!/bin/bash

# Run the Lauri test application
# This launches a simple demo window to test the framework

set -e

echo "Starting Lauri test application..."
echo ""

cd "$(dirname "$0")"

# Run with SBCL
sbcl --noinform \
     --load test-app.lisp

echo ""
echo "Test application ended."
