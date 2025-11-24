#!/bin/bash

# Run the Lauri test application
# This launches a simple demo window to test the framework

set -e

echo "Starting Lauri test application..."
echo ""

cd "$(dirname "$0")"

# Run with SBCL, ensuring ASDF can find the Lauri system in this directory
sbcl --noinform \
     --eval "(require :asdf)" \
     --eval "(push (uiop:getcwd) asdf:*central-registry*)" \
     --load test-app.lisp

echo ""
echo "Test application ended."
