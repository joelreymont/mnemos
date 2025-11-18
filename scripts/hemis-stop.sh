#!/usr/bin/env bash
# hemis-stop.sh - Stop Hemis backend server

set -e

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

# Set PID file location
PID_FILE="$HOME/.hemis/hemis.pid"

# Check if PID file exists
if [ ! -f "$PID_FILE" ]; then
    log_warn "Hemis is not running (no PID file found)"
    exit 0
fi

# Read PID
PID=$(cat "$PID_FILE")

# Check if process is running
if ! ps -p "$PID" > /dev/null 2>&1; then
    log_warn "Process $PID is not running (removing stale PID file)"
    rm -f "$PID_FILE"
    exit 0
fi

log_info "Stopping Hemis server (PID: $PID)..."

# Try graceful shutdown first (SIGTERM)
kill -TERM "$PID" 2>/dev/null || true

# Wait for process to exit (max 10 seconds)
for i in {1..10}; do
    if ! ps -p "$PID" > /dev/null 2>&1; then
        log_info "Server stopped gracefully"
        rm -f "$PID_FILE"
        exit 0
    fi
    sleep 1
done

# If still running, force kill (SIGKILL)
log_warn "Server did not stop gracefully, forcing shutdown..."
kill -KILL "$PID" 2>/dev/null || true
sleep 1

if ! ps -p "$PID" > /dev/null 2>&1; then
    log_info "Server stopped forcefully"
    rm -f "$PID_FILE"
    exit 0
else
    log_error "Failed to stop server (PID: $PID)"
    exit 1
fi
