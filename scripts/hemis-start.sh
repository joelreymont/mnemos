#!/usr/bin/env bash
# hemis-start.sh - Start Hemis backend server

set -e

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_ROOT="$(cd "$SCRIPT_DIR/.." && pwd)"
BACKEND_DIR="$PROJECT_ROOT/packages/backend"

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

# Check if SBCL is installed
if ! command -v sbcl &> /dev/null; then
    log_error "SBCL not found. Please install SBCL first."
    exit 1
fi

# Configuration
HEMIS_ENV="${HEMIS_ENV:-development}"
HEMIS_SERVER_PORT="${HEMIS_SERVER_PORT:-7777}"
HEMIS_SERVER_HOST="${HEMIS_SERVER_HOST:-127.0.0.1}"
HEMIS_LOG_LEVEL="${HEMIS_LOG_LEVEL:-info}"

log_info "Starting Hemis backend server..."
log_info "Environment: $HEMIS_ENV"
log_info "Server: http://$HEMIS_SERVER_HOST:$HEMIS_SERVER_PORT"
log_info "Log level: $HEMIS_LOG_LEVEL"

# Create necessary directories
mkdir -p ~/.hemis/logs
mkdir -p ~/.hemis/cache

# Set PID file location
PID_FILE="$HOME/.hemis/hemis.pid"

# Check if already running
if [ -f "$PID_FILE" ]; then
    PID=$(cat "$PID_FILE")
    if ps -p "$PID" > /dev/null 2>&1; then
        log_warn "Hemis is already running (PID: $PID)"
        exit 1
    else
        log_warn "Removing stale PID file"
        rm -f "$PID_FILE"
    fi
fi

# Export configuration
export HEMIS_ENV
export HEMIS_SERVER_PORT
export HEMIS_SERVER_HOST
export HEMIS_LOG_LEVEL

# Set up tree-sitter library path for macOS (Homebrew)
if [ -d "/opt/homebrew/lib" ]; then
    export DYLD_LIBRARY_PATH="/opt/homebrew/lib:${DYLD_LIBRARY_PATH:-}"
    log_info "Tree-sitter library path: /opt/homebrew/lib"
elif [ -d "/usr/local/lib" ]; then
    export DYLD_LIBRARY_PATH="/usr/local/lib:${DYLD_LIBRARY_PATH:-}"
fi

# Change to backend directory
cd "$BACKEND_DIR"

# Start server
if [ "$1" = "--foreground" ]; then
    log_info "Starting in foreground mode..."
    sbcl --eval "(load \"~/quicklisp/setup.lisp\")" \
         --eval "(asdf:load-asd \"$BACKEND_DIR/hemis.asd\")" \
         --eval "(ql:quickload :hemis)" \
         --eval "(hemis.server:start-server :port $HEMIS_SERVER_PORT :host \"$HEMIS_SERVER_HOST\")" \
         --eval "(loop (sleep 1))"
else
    log_info "Starting in background mode..."
    nohup sbcl --disable-debugger \
         --eval "(load \"~/quicklisp/setup.lisp\")" \
         --eval "(asdf:load-asd \"$BACKEND_DIR/hemis.asd\")" \
         --eval "(ql:quickload :hemis)" \
         --eval "(hemis.server:start-server :port $HEMIS_SERVER_PORT :host \"$HEMIS_SERVER_HOST\")" \
         --eval "(loop (sleep 1))" > ~/.hemis/logs/hemis.log 2>&1 &
    echo $! > "$PID_FILE"
    log_info "Server started (PID: $(cat $PID_FILE))"
    log_info "Logs: ~/.hemis/logs/hemis.log"

    # Wait a moment and check if it's still running
    sleep 2
    if ps -p $(cat "$PID_FILE") > /dev/null 2>&1; then
        log_info "Server is running successfully"
    else
        log_error "Server failed to start. Check logs: ~/.hemis/logs/hemis.log"
        rm -f "$PID_FILE"
        exit 1
    fi
fi
