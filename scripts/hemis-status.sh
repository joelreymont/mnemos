#!/usr/bin/env bash
# hemis-status.sh - Check Hemis backend server status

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

echo "=== Hemis Server Status ==="
echo

# Check if PID file exists
if [ ! -f "$PID_FILE" ]; then
    log_error "Status: NOT RUNNING (no PID file)"
    exit 1
fi

# Read PID
PID=$(cat "$PID_FILE")

# Check if process is running
if ! ps -p "$PID" > /dev/null 2>&1; then
    log_error "Status: NOT RUNNING (stale PID file)"
    echo "PID file exists but process $PID is not running"
    exit 1
fi

# Get process information
log_info "Status: RUNNING"
echo "PID: $PID"
echo "User: $(ps -p $PID -o user=)"
echo "Started: $(ps -p $PID -o lstart=)"
echo "CPU: $(ps -p $PID -o %cpu=)%"
echo "Memory: $(ps -p $PID -o %mem=)%"
echo

# Check configuration
if [ -n "$HEMIS_ENV" ]; then
    echo "Environment: $HEMIS_ENV"
fi
if [ -n "$HEMIS_SERVER_PORT" ]; then
    echo "Port: $HEMIS_SERVER_PORT"
fi
if [ -n "$HEMIS_SERVER_HOST" ]; then
    echo "Host: $HEMIS_SERVER_HOST"
fi
echo

# Check log file
LOG_FILE="$HOME/.hemis/logs/hemis.log"
if [ -f "$LOG_FILE" ]; then
    echo "Log file: $LOG_FILE"
    echo "Log size: $(du -h "$LOG_FILE" | cut -f1)"
    echo
    echo "Recent log entries:"
    tail -n 5 "$LOG_FILE"
fi

exit 0
