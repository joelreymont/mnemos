# Getting Started with Hemis v2

Quick start guide for Hemis v2 development and testing.

## Overview

Hemis v2 is a complete rewrite focusing on:
- Clean architecture (Common Lisp backend + React frontend)
- AST-linked notes system
- HTTP/JSON-RPC API
- Production-ready testing infrastructure

## Prerequisites

### Required
- **Node.js 18+** - For frontend development
- **npm** - Package manager

### Optional (for backend development)
- **SBCL** - Steel Bank Common Lisp
- **Quicklisp** - Common Lisp package manager

## Installation

### Quick Install

```bash
# Install frontend dependencies (always required)
make install
```

### Full Install (with backend)

If you have SBCL and Quicklisp installed:

```bash
make install-backend  # Install Common Lisp dependencies
make install-frontend # Install Node.js dependencies
```

### Installing SBCL

**Ubuntu/Debian:**
```bash
sudo apt-get install sbcl
```

**macOS:**
```bash
brew install sbcl
```

**Quicklisp:**
```bash
curl -O https://beta.quicklisp.org/quicklisp.lisp
sbcl --load quicklisp.lisp
# In REPL:
(quicklisp-quickstart:install)
(ql:add-to-init-file)
(quit)
```

## Development

### Start Full Stack

```bash
make dev
```

This starts:
1. Backend server on http://localhost:7777
2. Frontend dev server on http://localhost:3000

Then open http://localhost:3000 in your browser.

### Start Services Separately

**Backend only:**
```bash
make start-backend-bg  # Background mode
# or
make start-backend     # Foreground mode
```

**Frontend only:**
```bash
make dev-frontend
```

### Stop Services

```bash
make stop-backend
```

## Testing

### Quick Validation (No SBCL required)

```bash
make quick-test
```

This runs:
- Backend structure validation
- TypeScript type checking

### Full Test Suite

```bash
make test
```

Runs all available tests:
- Backend structure validation ✓
- TypeScript type checking ✓
- Backend unit tests (if SBCL available)
- Frontend build test ✓

### Individual Test Suites

```bash
make validate-backend  # Check backend structure
make check-types       # Check TypeScript types
make test-backend      # Run backend unit tests (requires SBCL)
make test-frontend     # Run frontend tests
make build-frontend    # Test production build
```

### API Integration Tests

Requires running backend:

```bash
# Terminal 1: Start backend
make start-backend-bg

# Terminal 2: Run API tests
make test-api
```

## Building

### Production Build

```bash
make build
```

Output: `packages/ui-v2/dist/`

### Build Artifacts

- `dist/index.html` - Entry point
- `dist/assets/*.js` - JavaScript bundle (~400 KB, 145 KB gzipped)
- `dist/assets/*.css` - Styles (~24 KB, 5 KB gzipped)

## Common Tasks

### Check Project Status

```bash
make status
```

Shows:
- SBCL installation status
- Server running status
- Node.js version
- Dependencies status
- Build status
- Database status

### Show Project Info

```bash
make info
```

Shows:
- Current branch
- Current commit
- Package locations
- Documentation links
- Quick start commands

### View All Commands

```bash
make help
```

## Makefile Command Reference

### Installation
| Command | Description |
|---------|-------------|
| `make install` | Install all dependencies |
| `make install-frontend` | Install frontend dependencies |
| `make install-backend` | Install backend dependencies (requires SBCL) |

### Testing
| Command | Description |
|---------|-------------|
| `make test` | Run all available tests |
| `make quick-test` | Quick validation (structure + types) |
| `make validate-backend` | Validate backend structure |
| `make check-types` | Check TypeScript types |
| `make test-backend` | Run backend unit tests (requires SBCL) |
| `make test-frontend` | Run frontend tests |
| `make test-api` | Run API integration tests |
| `make test-all` | Run all tests including integration |

### Build
| Command | Description |
|---------|-------------|
| `make build` | Build all packages |
| `make build-frontend` | Build frontend for production |

### Development
| Command | Description |
|---------|-------------|
| `make dev` | Start full development environment |
| `make dev-frontend` | Start frontend dev server |
| `make start-backend` | Start backend server (foreground) |
| `make start-backend-bg` | Start backend server (background) |
| `make stop-backend` | Stop backend server |
| `make restart-backend` | Restart backend server |

### Cleanup
| Command | Description |
|---------|-------------|
| `make clean` | Clean build artifacts |
| `make clean-frontend` | Clean frontend artifacts |
| `make clean-backend` | Clean backend artifacts |
| `make clean-all` | Clean everything including dependencies |

### Utilities
| Command | Description |
|---------|-------------|
| `make status` | Show project status |
| `make info` | Show project information |
| `make logs-backend` | Show backend server logs |

### CI/CD
| Command | Description |
|---------|-------------|
| `make ci` | Run CI pipeline (no backend tests) |
| `make ci-full` | Run full CI pipeline with all tests |

## Environment Variables

### Backend

- `HEMIS_PORT` - Server port (default: 7777)
- `HEMIS_DB` - Database path (default: hemis.db)

**Example:**
```bash
HEMIS_PORT=8000 make start-backend
```

### Frontend

Configured in `packages/ui-v2/vite.config.ts`:
- Dev server port (default: 3000)
- API proxy (points to backend)

## Troubleshooting

### "SBCL not found"

The backend requires SBCL. You can:
1. Install SBCL (see Installation section above)
2. Continue with frontend-only development
3. Run validation without backend tests: `make quick-test`

### "Port 7777 already in use"

```bash
make stop-backend          # Stop existing server
# or
HEMIS_PORT=8000 make start-backend  # Use different port
```

### "Module not found" (Frontend)

```bash
make clean-all   # Clean everything
make install     # Reinstall dependencies
```

### Backend tests fail

Make sure SBCL and Quicklisp are installed:
```bash
sbcl --version   # Check SBCL
ls ~/quicklisp   # Check Quicklisp
```

### Frontend won't start

```bash
cd packages/ui-v2
npm ci           # Clean install
npm run dev      # Try directly
```

## Project Structure

```
hemis/
├── Makefile                  # Build automation (START HERE)
├── GETTING_STARTED_V2.md     # This file
├── INTEGRATION_GUIDE.md      # Detailed setup guide
├── HEADLESS_TESTING.md       # Testing documentation
├── SESSION_CONTEXT.md        # Development context
│
├── packages/backend-v2/      # Backend (Common Lisp)
│   ├── src/                  # Source code
│   │   ├── notes/            # Note storage & linking
│   │   ├── ast/              # AST parsing
│   │   ├── tags/             # Tag system
│   │   └── api/              # JSON-RPC API
│   ├── tests/                # Test suite (50+ tests)
│   ├── hemis-v2.asd          # ASDF system definition
│   ├── start-server.lisp     # Server startup
│   ├── validate-structure.sh # Structure validator
│   └── test-backend.sh       # Test runner
│
└── packages/ui-v2/           # Frontend (React)
    ├── src/                  # Source code
    │   ├── components/       # React components
    │   ├── hooks/            # React hooks
    │   ├── services/         # API clients
    │   └── types/            # TypeScript types
    ├── dist/                 # Production build
    ├── package.json          # Dependencies
    └── vite.config.ts        # Vite configuration
```

## Next Steps

1. **Start developing:**
   ```bash
   make dev
   ```

2. **Read the guides:**
   - `INTEGRATION_GUIDE.md` - Complete setup and API docs
   - `HEADLESS_TESTING.md` - Testing guide
   - `SESSION_CONTEXT.md` - Development history

3. **Explore the code:**
   - Backend: `packages/backend-v2/src/`
   - Frontend: `packages/ui-v2/src/`
   - Tests: `packages/backend-v2/tests/`

4. **Run tests:**
   ```bash
   make test
   ```

5. **Build for production:**
   ```bash
   make build
   ```

## Development Workflow

1. **Start services:** `make dev`
2. **Make changes** to code
3. **Test changes:** `make quick-test`
4. **Run full tests:** `make test`
5. **Build production:** `make build`

## Getting Help

- `make help` - Show all Makefile commands
- `make status` - Check project status
- `make info` - Show project information
- Read `INTEGRATION_GUIDE.md` for detailed docs
- Read `HEADLESS_TESTING.md` for testing guide

## Tips

- Use `make quick-test` during development (fast)
- Use `make test` before committing (comprehensive)
- Use `make ci` in CI/CD pipelines (no SBCL required)
- Use `make status` to diagnose issues
- Backend logs: `make logs-backend`

## Performance

- Backend tests: ~10 seconds
- Frontend type check: ~10 seconds
- Frontend build: ~8-10 seconds
- Total test time: ~30-50 seconds

## What's Working

✅ **Backend (Common Lisp)**
- SQLite database with FTS5 search
- Note CRUD operations
- Two-way note linking
- Hierarchical tags
- JavaScript AST parsing
- JSON-RPC API (13 methods)
- HTTP server with CORS
- 50+ passing tests

✅ **Frontend (React + TypeScript)**
- IntegratedApp with 3-panel layout
- NoteBrowser with filtering
- FileBrowser with tree view
- Monaco Editor integration
- Note creation/editing
- Production build working

✅ **Integration**
- HTTP/JSON-RPC communication
- API client with full type safety
- Development proxy configured
- API integration test suite

✅ **Testing & CI**
- Structure validation (no SBCL)
- Type checking
- Unit tests (with SBCL)
- Integration tests
- Production build validation
- Makefile automation

## Quick Reference Card

**Start everything:** `make dev`
**Run all tests:** `make test`
**Quick test:** `make quick-test`
**Check status:** `make status`
**Stop backend:** `make stop-backend`
**Clean build:** `make clean && make build`
**Get help:** `make help`

---

**Happy coding! 🚀**

For more details, see:
- [INTEGRATION_GUIDE.md](INTEGRATION_GUIDE.md) - Complete setup guide
- [HEADLESS_TESTING.md](HEADLESS_TESTING.md) - Testing documentation
- [SESSION_CONTEXT.md](SESSION_CONTEXT.md) - Development context
