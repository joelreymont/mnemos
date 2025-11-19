# Getting Started

Welcome to Hemis! This guide will help you get up and running quickly.

## What is Hemis?

Hemis is a local-first, LLM-powered developer tool that acts as a second brain for your codebase. It allows you to:

- Take structured notes on code with AST-level precision
- Search semantically across your entire codebase
- Organize knowledge with flexible tagging
- Extend functionality with plugins

## Prerequisites

Before installing Hemis, ensure you have:

### For Backend (Common Lisp)
- **SBCL** 2.3.11 or later
- **Quicklisp** package manager
- SQLite 3.35+ (with FTS5 support)

### For Frontend (TypeScript)
- **Node.js** 18+ and npm
- Modern web browser

### Optional
- **Docker** for containerized deployment
- **React Native** for mobile app

## Installation

### Option 1: From Source (Recommended)

```bash
# Clone the repository
git clone https://github.com/joelreymont/hemis.git
cd hemis

# Install backend dependencies via Quicklisp
cd packages/backend-v2
sbcl --eval "(ql:quickload :hemis-v2)" --quit

# Install frontend dependencies
cd ../ui-v2
npm install

# Build frontend
npm run build
```

### Option 2: Using Docker

```bash
# Pull the image
docker pull joelreymont/hemis:latest

# Run the container
docker run -d \
  -p 7777:7777 \
  -p 5173:5173 \
  -v hemis-data:/app/data \
  --name hemis \
  joelreymont/hemis:latest
```

### Option 3: Using the CLI Tool

```bash
# Clone and use the unified CLI
git clone https://github.com/joelreymont/hemis.git
cd hemis

# Start in development mode
./bin/hemis dev

# Or use individual commands
./bin/hemis start    # Start server
./bin/hemis ui       # Start UI in dev mode
```

## First Run

### Start the Backend

```bash
cd packages/backend-v2

# Option 1: Using SBCL REPL
sbcl
* (ql:quickload :hemis-v2)
* (hemis-v2:start-server)

# Option 2: Using the CLI
cd ../..
./bin/hemis start
```

The server will start on `http://localhost:7777`.

### Start the Frontend

```bash
# In a new terminal
cd packages/ui-v2
npm run dev
```

The UI will be available at `http://localhost:5173`.

### Verify Installation

Check that everything is working:

```bash
# Health check
curl http://localhost:7777/health

# Expected response:
# {"status":"ok","version":"2.0.0"}
```

## Quick Tour

### 1. Create Your First Note

1. Open the UI at `http://localhost:5173`
2. Click "New Note"
3. Add a title and content
4. Optionally add tags (comma-separated)
5. Click "Save"

### 2. Search Notes

Use the search bar to find notes:
- **Simple search**: Type keywords
- **Tag filter**: Click tags to filter
- **Advanced search**: Use the search screen for filters

### 3. Attach to Code (AST)

To attach a note to specific code:
1. Include code location in your note
2. Use the format: `file:line` or `file:start-end`
3. Hemis will parse and link to the AST node

Example:
```
src/main.lisp:42

This function handles authentication.
```

## Configuration

Hemis can be configured via environment variables or config file.

### Environment Variables

```bash
# Backend configuration
export HEMIS_PORT=7777
export HEMIS_DB_PATH=./data/hemis.db
export HEMIS_LOG_LEVEL=info

# Start server
./bin/hemis start
```

### Configuration File

Create `config/hemis.conf`:

```lisp
(:port 7777
 :db-path "./data/hemis.db"
 :log-level :info
 :enable-cors t
 :cors-origins ["http://localhost:5173"]
 :max-upload-size 10485760  ; 10MB
 :enable-telemetry t)
```

Load with:
```bash
./bin/hemis start --config config/hemis.conf
```

## Next Steps

Now that Hemis is running:

1. **[Installation →](/guide/installation)** - Detailed installation options
2. **[Quick Start →](/guide/quickstart)** - Step-by-step tutorial
3. **[Creating Notes →](/guide/creating-notes)** - Learn note-taking best practices
4. **[API Reference →](/api/overview)** - Explore the API
5. **[Plugin Development →](/plugins/overview)** - Extend Hemis

## Troubleshooting

### Backend won't start

Check SBCL and Quicklisp installation:
```bash
sbcl --version
sbcl --eval "(ql:where-is-system :hemis-v2)" --quit
```

### Frontend build fails

Clear cache and reinstall:
```bash
cd packages/ui-v2
rm -rf node_modules package-lock.json
npm install
```

### Database errors

Initialize a fresh database:
```bash
./bin/hemis db migrate
```

### Port already in use

Change the port:
```bash
HEMIS_PORT=8888 ./bin/hemis start
```

## Getting Help

- 📖 [Read the full documentation](/guide/installation)
- 🐛 [Report bugs](https://github.com/joelreymont/hemis/issues)
- 💬 [Ask questions](https://github.com/joelreymont/hemis/discussions)
- 📧 [Email support](mailto:joel@reymont.com)
