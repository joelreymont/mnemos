# Hemis v2 - Headless Testing Guide

Complete guide for testing Hemis v2 backend and frontend without a GUI.

## Overview

This guide covers testing the entire Hemis v2 stack in headless/CI environments:
- Backend structure validation
- Backend unit tests (requires SBCL)
- Frontend type checking
- Frontend build validation
- API integration tests (requires running backend)
- End-to-end testing

## Prerequisites

### Backend Testing
- **Required**: SBCL (Steel Bank Common Lisp)
- **Required**: Quicklisp package manager
- **Optional**: cloc (for code statistics)

```bash
# Ubuntu/Debian
sudo apt-get install sbcl

# macOS
brew install sbcl

# Quicklisp
curl -O https://beta.quicklisp.org/quicklisp.lisp
sbcl --load quicklisp.lisp
# Then follow Quicklisp installation prompts
```

### Frontend Testing
- **Required**: Node.js 18+
- **Required**: npm

```bash
# Ubuntu/Debian
curl -fsSL https://deb.nodesource.com/setup_18.x | sudo -E bash -
sudo apt-get install -y nodejs

# macOS
brew install node
```

## Quick Start

### Complete Test Suite

Run all tests at once (requires both SBCL and Node.js):

```bash
# From project root
./run-all-tests.sh
```

### Individual Test Suites

**1. Backend Structure Validation** (no SBCL required)
```bash
cd packages/backend-v2
./validate-structure.sh
```

**2. Backend Unit Tests** (requires SBCL)
```bash
cd packages/backend-v2
./test-backend.sh
```

**3. Frontend Type Checking**
```bash
cd packages/ui-v2
npm run type-check
```

**4. Frontend Build**
```bash
cd packages/ui-v2
npm run build
```

**5. API Integration Tests** (requires running backend)
```bash
# Terminal 1: Start backend
cd packages/backend-v2
./start-server.lisp

# Terminal 2: Run API tests
./test-api-integration.sh
```

## Backend Testing

### Structure Validation

Validates backend file structure and syntax without requiring SBCL:

```bash
cd packages/backend-v2
./validate-structure.sh
```

**What it checks:**
- ASDF system definition exists and has dependencies
- All package files exist
- All source modules exist (notes, AST, tags, API)
- All test files exist
- Server startup script exists and is executable
- Environment variables configured
- Balanced parentheses in all Lisp files
- Documentation strings present
- Error handling blocks present

**Output:**
```
===================================
Hemis v2 Backend Structure Validation
===================================

1. Checking ASDF system definition...
✓ hemis-v2.asd
  ↳ Dependencies defined
  ↳ Hunchentoot dependency found
  ↳ SQLite dependency found

2. Checking package structure...
✓ src/notes/package.lisp
...

===================================
All checks passed! ✓
===================================
```

### Unit Tests

Runs comprehensive backend tests using SBCL and FiveAM:

```bash
cd packages/backend-v2
./test-backend.sh
```

**Test Coverage:**
1. System loading
2. Unit test suite execution
3. Database initialization
4. Note CRUD operations
5. AST parsing
6. JSON-RPC API calls
7. HTTP server startup/shutdown

**Example output:**
```
===================================
Hemis v2 Backend Headless Test
===================================

1. Loading Hemis v2 system...
✓ System loaded successfully

2. Running unit tests...
✓ All tests passed

3. Testing database initialization...
✓ Database initialized

...

===================================
All tests passed! ✓
===================================
```

### HTTP Server Testing

Test the HTTP server independently:

```bash
# Start server
cd packages/backend-v2
HEMIS_PORT=7778 HEMIS_DB=":memory:" ./start-server.lisp

# In another terminal
curl http://localhost:7778/health
# Expected: {"status":"ok","timestamp":...}
```

## Frontend Testing

### TypeScript Type Checking

Check for type errors:

```bash
cd packages/ui-v2
npx tsc --noEmit
```

**What it checks:**
- Type correctness
- Import/export consistency
- Interface compliance
- Type inference issues

**Note:** Warnings about unused variables (TS6133) are non-critical.

### Production Build

Build the frontend for production:

```bash
cd packages/ui-v2
npm run build
```

**Output:**
```
vite v5.4.21 building for production...
transforming...
✓ 1601 modules transformed.
rendering chunks...
dist/index.html                   0.48 kB
dist/assets/index-DzCLTY1i.css   23.83 kB
dist/assets/index-DUoY7v5N.js   399.28 kB
✓ built in 8.71s
```

**Build artifacts:** `packages/ui-v2/dist/`

### Serving Production Build

Test the production build locally:

```bash
cd packages/ui-v2
npm run preview
```

Accesses at: http://localhost:4173

## API Integration Testing

Test the complete HTTP/JSON-RPC API:

### Prerequisites

Backend must be running:

```bash
cd packages/backend-v2
./start-server.lisp
```

### Run Tests

```bash
# From project root
./test-api-integration.sh
```

### Custom API URL

```bash
HEMIS_API_URL=http://localhost:8000 ./test-api-integration.sh
```

### Test Coverage

The integration test script validates:

1. **Health Check** - Server availability
2. **notes.create** - Create note with links
3. **notes.get** - Retrieve note by ID
4. **notes.update** - Update note content
5. **notes.list** - List all notes
6. **search.notes** - Full-text search
7. **ast.parse** - AST parsing
8. **tags.create** - Create hierarchical tag
9. **tags.tree** - Get tag hierarchy
10. **notes.backlinks** - Get note backlinks
11. **notes.delete** - Delete note (cleanup)

### Manual API Testing

Test individual endpoints:

```bash
# Create note
curl -X POST http://localhost:7777/api \
  -H "Content-Type: application/json" \
  -d '{
    "jsonrpc": "2.0",
    "method": "notes.create",
    "params": {
      "title": "Test Note",
      "content": "Test content"
    },
    "id": 1
  }'

# Health check
curl http://localhost:7777/health

# Search notes
curl -X POST http://localhost:7777/api \
  -H "Content-Type: application/json" \
  -d '{
    "jsonrpc": "2.0",
    "method": "search.notes",
    "params": {"q": "test"},
    "id": 2
  }'
```

## Continuous Integration

### GitHub Actions Example

```yaml
name: Hemis v2 Tests

on: [push, pull_request]

jobs:
  backend:
    runs-on: ubuntu-latest
    steps:
      - uses: actions/checkout@v3

      - name: Install SBCL
        run: sudo apt-get install -y sbcl

      - name: Install Quicklisp
        run: |
          curl -O https://beta.quicklisp.org/quicklisp.lisp
          sbcl --non-interactive --load quicklisp.lisp \
            --eval '(quicklisp-quickstart:install)'

      - name: Validate structure
        run: cd packages/backend-v2 && ./validate-structure.sh

      - name: Run backend tests
        run: cd packages/backend-v2 && ./test-backend.sh

  frontend:
    runs-on: ubuntu-latest
    steps:
      - uses: actions/checkout@v3

      - name: Setup Node.js
        uses: actions/setup-node@v3
        with:
          node-version: '18'

      - name: Install dependencies
        run: cd packages/ui-v2 && npm ci

      - name: Type check
        run: cd packages/ui-v2 && npx tsc --noEmit

      - name: Build
        run: cd packages/ui-v2 && npm run build

  integration:
    runs-on: ubuntu-latest
    needs: [backend, frontend]
    steps:
      - uses: actions/checkout@v3

      - name: Install SBCL
        run: sudo apt-get install -y sbcl

      - name: Setup Quicklisp
        run: |
          curl -O https://beta.quicklisp.org/quicklisp.lisp
          sbcl --non-interactive --load quicklisp.lisp \
            --eval '(quicklisp-quickstart:install)'

      - name: Start backend
        run: cd packages/backend-v2 && ./start-server.lisp &
        env:
          HEMIS_PORT: 7777
          HEMIS_DB: ":memory:"

      - name: Wait for backend
        run: sleep 5

      - name: Run API tests
        run: ./test-api-integration.sh
```

### GitLab CI Example

```yaml
stages:
  - validate
  - test
  - integrate

validate-backend:
  stage: validate
  script:
    - cd packages/backend-v2
    - ./validate-structure.sh

test-backend:
  stage: test
  before_script:
    - apt-get update && apt-get install -y sbcl
    - curl -O https://beta.quicklisp.org/quicklisp.lisp
    - sbcl --non-interactive --load quicklisp.lisp --eval '(quicklisp-quickstart:install)'
  script:
    - cd packages/backend-v2
    - ./test-backend.sh

test-frontend:
  stage: test
  image: node:18
  before_script:
    - cd packages/ui-v2
    - npm ci
  script:
    - npx tsc --noEmit
    - npm run build

integration-tests:
  stage: integrate
  before_script:
    - apt-get update && apt-get install -y sbcl
  script:
    - cd packages/backend-v2 && ./start-server.lisp &
    - sleep 5
    - ./test-api-integration.sh
```

## Docker Testing

### Build Test Container

```dockerfile
# Dockerfile.test
FROM ubuntu:22.04

RUN apt-get update && apt-get install -y \
    sbcl \
    curl \
    nodejs \
    npm \
    && rm -rf /var/lib/apt/lists/*

# Install Quicklisp
RUN curl -O https://beta.quicklisp.org/quicklisp.lisp && \
    sbcl --non-interactive --load quicklisp.lisp \
      --eval '(quicklisp-quickstart:install)'

WORKDIR /app
COPY . .

# Install frontend dependencies
WORKDIR /app/packages/ui-v2
RUN npm ci

WORKDIR /app

# Run tests
CMD ["bash", "-c", "cd packages/backend-v2 && ./validate-structure.sh && ./test-backend.sh && cd ../ui-v2 && npm run build && cd ../.. && ./test-api-integration.sh"]
```

### Run Tests in Docker

```bash
docker build -f Dockerfile.test -t hemis-v2-test .
docker run hemis-v2-test
```

## Troubleshooting

### SBCL Not Found

**Error:** `sbcl: command not found`

**Solution:**
```bash
# Ubuntu/Debian
sudo apt-get install sbcl

# macOS
brew install sbcl

# Or download from http://www.sbcl.org/platform-table.html
```

### Quicklisp Not Installed

**Error:** `Quicklisp not found`

**Solution:**
```bash
curl -O https://beta.quicklisp.org/quicklisp.lisp
sbcl --load quicklisp.lisp
# In SBCL REPL:
(quicklisp-quickstart:install)
(ql:add-to-init-file)
(quit)
```

### Backend Server Won't Start

**Error:** `Address already in use`

**Solution:**
```bash
# Check what's using port 7777
lsof -i :7777

# Use a different port
HEMIS_PORT=8000 ./start-server.lisp
```

### Frontend Build Fails

**Error:** `Module not found`

**Solution:**
```bash
cd packages/ui-v2
rm -rf node_modules package-lock.json
npm install
npm run build
```

### API Tests Fail

**Error:** `Server is not running`

**Solution:**
```bash
# Ensure backend is running
cd packages/backend-v2
./start-server.lisp

# In another terminal, run tests
./test-api-integration.sh
```

## Performance Metrics

### Expected Test Times

- Backend structure validation: < 1 second
- Backend unit tests: 5-10 seconds
- Frontend type check: 10-15 seconds
- Frontend build: 8-12 seconds
- API integration tests: 5-10 seconds

**Total test time:** ~30-50 seconds

### Build Sizes

- Frontend production build: ~400 KB JS, ~24 KB CSS
- Gzipped: ~145 KB JS, ~5 KB CSS

## Best Practices

1. **Always run structure validation first** - catches basic issues quickly
2. **Run tests in isolation** - backend and frontend can run independently
3. **Use in-memory database for tests** - faster and no cleanup needed
4. **Monitor test times** - slow tests indicate performance issues
5. **Run integration tests last** - requires full stack running
6. **Use CI/CD** - automate testing on every commit
7. **Test production builds** - catch build-specific issues

## Next Steps

After successful headless testing:

1. **Deploy to staging** - Test in production-like environment
2. **Run E2E tests** - Use Playwright or Cypress
3. **Performance testing** - Load test the API
4. **Security audit** - Check for vulnerabilities
5. **Monitor in production** - Set up logging and alerts

## Resources

- Backend tests: `packages/backend-v2/tests/`
- Test scripts: Root directory (`*.sh`)
- Integration guide: `INTEGRATION_GUIDE.md`
- CI examples: `.github/workflows/` (if added)

## Support

For issues with testing:
1. Check this guide's troubleshooting section
2. Verify all prerequisites are installed
3. Review test script output for specific errors
4. Check logs in `packages/backend-v2/*.log` (if any)
5. Report issues with full error messages
