# Installation

Comprehensive installation guide for all platforms and deployment scenarios.

## System Requirements

### Minimum Requirements
- **CPU**: 2 cores
- **RAM**: 2 GB
- **Disk**: 500 MB + database storage
- **OS**: Linux, macOS, or Windows (WSL2)

### Recommended Requirements
- **CPU**: 4+ cores
- **RAM**: 4+ GB
- **Disk**: 5+ GB for larger databases
- **OS**: Linux (Ubuntu 22.04+) or macOS (12+)

## Platform-Specific Installation

### Linux (Ubuntu/Debian)

```bash
# Install SBCL
sudo apt update
sudo apt install sbcl

# Install Quicklisp
curl -O https://beta.quicklisp.org/quicklisp.lisp
sbcl --load quicklisp.lisp \
     --eval "(quicklisp-quickstart:install)" \
     --eval "(ql:add-to-init-file)" \
     --quit

# Install SQLite with FTS5
sudo apt install sqlite3 libsqlite3-dev

# Install Node.js 18+
curl -fsSL https://deb.nodesource.com/setup_18.x | sudo -E bash -
sudo apt install nodejs

# Clone and install Hemis
git clone https://github.com/joelreymont/hemis.git
cd hemis
./bin/hemis setup
```

### macOS

```bash
# Install Homebrew if not already installed
/bin/bash -c "$(curl -fsSL https://raw.githubusercontent.com/Homebrew/install/HEAD/install.sh)"

# Install SBCL
brew install sbcl

# Install Quicklisp
curl -O https://beta.quicklisp.org/quicklisp.lisp
sbcl --load quicklisp.lisp \
     --eval "(quicklisp-quickstart:install)" \
     --eval "(ql:add-to-init-file)" \
     --quit

# Install SQLite (usually pre-installed)
brew install sqlite

# Install Node.js
brew install node@18

# Clone and install Hemis
git clone https://github.com/joelreymont/hemis.git
cd hemis
./bin/hemis setup
```

### Windows (WSL2)

```bash
# Enable WSL2 (PowerShell as Administrator)
wsl --install -d Ubuntu-22.04

# Inside WSL, follow Linux installation steps
# Then access Hemis from Windows browser at localhost
```

## Installation Methods

### Method 1: Development Installation

For active development and customization:

```bash
git clone https://github.com/joelreymont/hemis.git
cd hemis

# Install backend dependencies
cd packages/backend-v2
sbcl --eval "(ql:quickload :hemis-v2)" --quit

# Install frontend dependencies
cd ../ui-v2
npm install

# Run in development mode
cd ../..
./bin/hemis dev
```

**Pros:**
- Full source access
- Hot reloading
- Easy to customize

**Cons:**
- Requires more dependencies
- Not optimized for production

### Method 2: Production Build

For production deployment:

```bash
git clone https://github.com/joelreymont/hemis.git
cd hemis

# Build backend binary
cd packages/backend-v2
./build.sh

# Build frontend assets
cd ../ui-v2
npm run build

# Start production server
cd ../..
./bin/hemis start --production
```

**Pros:**
- Optimized performance
- Smaller footprint
- Production-ready

**Cons:**
- No hot reloading
- Requires rebuild for changes

### Method 3: Docker Installation

For containerized deployment:

```bash
# Pull and run
docker run -d \
  -p 7777:7777 \
  -v hemis-data:/app/data \
  -v hemis-config:/app/config \
  --name hemis \
  joelreymont/hemis:latest

# Or use docker-compose
curl -O https://raw.githubusercontent.com/joelreymont/hemis/main/docker-compose.yml
docker-compose up -d
```

**Pros:**
- Isolated environment
- Easy updates
- Consistent deployment

**Cons:**
- Docker overhead
- Limited customization

### Method 4: From Release Binary

For quick installation without building:

```bash
# Download latest release
curl -L https://github.com/joelreymont/hemis/releases/latest/download/hemis-linux-amd64.tar.gz \
  -o hemis.tar.gz

# Extract
tar -xzf hemis.tar.gz
cd hemis

# Run
./hemis start
```

## Post-Installation Setup

### Initialize Database

```bash
# Create database and run migrations
./bin/hemis db migrate

# Verify
sqlite3 data/hemis.db ".tables"
# Should show: notes, tags, note_tags, backlinks, schema_migrations
```

### Configure Environment

Create `.env` file:

```bash
# Server
HEMIS_PORT=7777
HEMIS_HOST=0.0.0.0

# Database
HEMIS_DB_PATH=./data/hemis.db

# Logging
HEMIS_LOG_LEVEL=info
HEMIS_LOG_FILE=./logs/hemis.log

# CORS
HEMIS_ENABLE_CORS=true
HEMIS_CORS_ORIGINS=http://localhost:5173,http://localhost:3000

# Performance
HEMIS_MAX_CONNECTIONS=100
HEMIS_CACHE_SIZE=1000

# Features
HEMIS_ENABLE_TELEMETRY=true
HEMIS_ENABLE_PLUGINS=true
```

### Start Services

```bash
# Start backend
./bin/hemis start

# In another terminal, start frontend (development)
cd packages/ui-v2
npm run dev

# Or serve built frontend (production)
cd packages/ui-v2
npm run preview
```

### Verify Installation

```bash
# Health check
curl http://localhost:7777/health

# Create test note
curl -X POST http://localhost:7777/api/v1 \
  -H "Content-Type: application/json" \
  -d '{
    "jsonrpc": "2.0",
    "method": "notes.create",
    "params": {
      "title": "Test Note",
      "content": "Hello Hemis!",
      "tags": ["test"]
    },
    "id": 1
  }'

# List notes
curl -X POST http://localhost:7777/api/v1 \
  -H "Content-Type: application/json" \
  -d '{
    "jsonrpc": "2.0",
    "method": "notes.list",
    "params": {},
    "id": 2
  }'
```

## Optional Components

### Mobile App

```bash
cd packages/mobile

# Install dependencies
npm install

# iOS
cd ios && pod install && cd ..
npm run ios

# Android
npm run android
```

### Plugins

```bash
# Install example plugins
./bin/hemis plugin install plugins/example-logger.lisp
./bin/hemis plugin install plugins/example-formatter.lisp

# Enable plugins
./bin/hemis plugin enable logger
./bin/hemis plugin enable formatter
```

## Updating

### From Git

```bash
cd hemis
git pull origin main

# Update backend
cd packages/backend-v2
sbcl --eval "(ql:quickload :hemis-v2)" --quit

# Update frontend
cd ../ui-v2
npm install
npm run build

# Restart
cd ../..
./bin/hemis restart
```

### From Docker

```bash
docker pull joelreymont/hemis:latest
docker-compose down
docker-compose up -d
```

## Uninstallation

```bash
# Stop services
./bin/hemis stop

# Remove data (optional)
rm -rf data/

# Remove configuration (optional)
rm -rf config/

# Remove entire installation
cd ..
rm -rf hemis/
```

## Troubleshooting

### Common Issues

**SBCL not found:**
```bash
which sbcl
# If not found, install SBCL
```

**Quicklisp not configured:**
```bash
sbcl --eval "(ql:quickload :quicklisp)" --quit
# Should succeed without errors
```

**Port already in use:**
```bash
# Find process using port 7777
lsof -i :7777
kill -9 <PID>

# Or use different port
HEMIS_PORT=8888 ./bin/hemis start
```

**Database locked:**
```bash
# Stop all Hemis processes
./bin/hemis stop
killall sbcl

# Remove lock file
rm -f data/hemis.db-lock
```

## Next Steps

- [Quick Start Guide →](/guide/quickstart)
- [Configuration →](/guide/configuration)
- [CLI Reference →](/guide/cli)
