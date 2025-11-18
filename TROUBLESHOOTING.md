# Troubleshooting Guide

Common issues and solutions for Hemis v2.

## Table of Contents

- [Installation Issues](#installation-issues)
- [Backend Issues](#backend-issues)
- [Frontend Issues](#frontend-issues)
- [Tree-sitter Issues](#tree-sitter-issues)
- [Performance Issues](#performance-issues)
- [Database Issues](#database-issues)
- [Development Issues](#development-issues)
- [Platform-Specific Issues](#platform-specific-issues)

## Installation Issues

### SBCL Not Found

**Error**: `SBCL not found` or `sbcl: command not found`

**Solution**:
```bash
# macOS
brew install sbcl

# Ubuntu/Debian
sudo apt-get update
sudo apt-get install sbcl

# Arch Linux
sudo pacman -S sbcl

# From source
wget http://prdownloads.sourceforge.net/sbcl/sbcl-2.3.11-x86-64-linux-binary.tar.bz2
tar -xjf sbcl-2.3.11-x86-64-linux-binary.tar.bz2
cd sbcl-2.3.11-x86-64-linux
sudo ./install.sh
```

**Verify installation**:
```bash
sbcl --version
# Should output: SBCL 2.3.11 or similar
```

---

### Quicklisp Installation Failed

**Error**: `Failed to load quicklisp` or `Quicklisp not found`

**Solution**:
```bash
# Download and install Quicklisp
curl -O https://beta.quicklisp.org/quicklisp.lisp
sbcl --load quicklisp.lisp \
     --eval "(quicklisp-quickstart:install)" \
     --eval "(ql:add-to-init-file)" \
     --quit
```

**Verify**:
```bash
sbcl --eval "(ql:quickload :alexandria)" --quit
# Should load without errors
```

---

### Node.js Not Found

**Error**: `Node.js not found` or `npm: command not found`

**Solution**:
```bash
# macOS
brew install node

# Ubuntu/Debian
curl -fsSL https://deb.nodesource.com/setup_20.x | sudo -E bash -
sudo apt-get install -y nodejs

# Or use nvm (recommended)
curl -o- https://raw.githubusercontent.com/nvm-sh/nvm/v0.39.0/install.sh | bash
source ~/.bashrc
nvm install 20
nvm use 20
```

**Verify**:
```bash
node --version  # Should be v18+ or v20+
npm --version   # Should be 9+ or 10+
```

---

### npm install Fails

**Error**: `npm ERR! code ERESOLVE` or dependency conflicts

**Solution**:
```bash
cd packages/ui-v2
rm -rf node_modules package-lock.json
npm install --legacy-peer-deps
```

**If still failing**:
```bash
# Clear npm cache
npm cache clean --force
npm install
```

---

## Backend Issues

### Port 7777 Already in Use

**Error**: `Port 7777 already in use` or `Address already in use`

**Solution 1** - Kill existing process:
```bash
# Find process
lsof -i :7777
# or
netstat -tulpn | grep 7777

# Kill process (replace PID)
kill -9 <PID>
```

**Solution 2** - Use different port:
```bash
export HEMIS_PORT=8888
make start-backend
```

**Solution 3** - Stop via Makefile:
```bash
make stop-backend
```

---

### Backend Won't Start

**Error**: `Failed to start backend` or crashes immediately

**Diagnosis**:
```bash
# Check logs
tail -f packages/backend-v2/backend.log

# Test manually
cd packages/backend-v2
sbcl --load start-server.lisp
# Check error output
```

**Common causes**:

1. **Database locked**:
   ```bash
   rm packages/backend-v2/hemis.db-journal
   ```

2. **Missing dependencies**:
   ```bash
   sbcl --eval "(ql:quickload :hemis-v2)" --quit
   ```

3. **Permission issues**:
   ```bash
   chmod +x packages/backend-v2/start-server.lisp
   ```

---

### Database Errors

**Error**: `Database error` or `SQLite error`

**Solution 1** - Rebuild database:
```bash
cd packages/backend-v2
rm hemis.db
make start-backend  # Will recreate
```

**Solution 2** - Check corruption:
```bash
sqlite3 packages/backend-v2/hemis.db "PRAGMA integrity_check;"
# Should output: ok
```

**Solution 3** - Backup and restore:
```bash
# Backup
sqlite3 hemis.db ".backup hemis-backup.db"

# Restore
mv hemis.db hemis-broken.db
mv hemis-backup.db hemis.db
```

---

### JSON-RPC Errors

**Error**: `Invalid JSON-RPC request` or `Method not found`

**Check request format**:
```bash
curl -X POST http://localhost:7777/api/v1 \
  -H "Content-Type: application/json" \
  -d '{
    "jsonrpc": "2.0",
    "method": "notes.create",
    "params": {"title": "Test"},
    "id": 1
  }'
```

**Expected response**:
```json
{
  "jsonrpc": "2.0",
  "result": {"id": 1, "title": "Test"},
  "id": 1
}
```

**Common issues**:
- Missing `jsonrpc: "2.0"` field
- Missing or incorrect `id` field
- Invalid method name
- Wrong parameter format

---

## Frontend Issues

### Frontend Won't Start

**Error**: `Failed to start dev server` or `Vite error`

**Solution**:
```bash
cd packages/ui-v2
rm -rf node_modules dist .vite
npm install
npm run dev
```

---

### TypeScript Errors

**Error**: Type errors during build or development

**Solution 1** - Check TypeScript version:
```bash
cd packages/ui-v2
npm list typescript
# Should be 5.0+
```

**Solution 2** - Clean build:
```bash
rm -rf dist node_modules/.vite
npm run build
```

**Solution 3** - Update dependencies:
```bash
npm update
```

---

### Monaco Editor Not Loading

**Error**: Blank editor or console errors about Monaco

**Solution**:
```bash
# Check Monaco CDN
curl -I https://cdn.jsdelivr.net/npm/monaco-editor/

# Use local Monaco (in package.json):
npm install monaco-editor
```

---

### API Connection Failed

**Error**: `Network error` or `Failed to fetch` in console

**Check**:
1. Backend is running: `curl http://localhost:7777/health`
2. CORS headers (if needed)
3. Firewall settings

**Solution**:
```bash
# Verify backend
make status

# Restart services
make stop-backend
make start-backend-bg
make dev-frontend
```

---

## Tree-sitter Issues

### Tree-sitter Library Not Found

**Error**: `Failed to load tree-sitter library` or `libtree-sitter.so: not found`

**Solution**:
```bash
# macOS
brew install tree-sitter

# Ubuntu/Debian
sudo apt-get install libtree-sitter-dev

# From source
git clone https://github.com/tree-sitter/tree-sitter.git
cd tree-sitter
make
sudo make install
sudo ldconfig  # Linux only
```

**Verify**:
```bash
# Linux
ldconfig -p | grep tree-sitter

# macOS
ls /usr/local/lib | grep tree-sitter
```

---

### Parser Library Not Found

**Error**: `Failed to register parser: tree-sitter-python` or similar

**Solution** - Compile parser:
```bash
# Python parser example
git clone https://github.com/tree-sitter/tree-sitter-python.git
cd tree-sitter-python
gcc -shared -o tree-sitter-python.so -fPIC src/parser.c src/scanner.cc -I./src -lstdc++
sudo cp tree-sitter-python.so /usr/local/lib/

# Update library cache
sudo ldconfig  # Linux
sudo update_dyld_shared_cache  # macOS (may require reboot)
```

**See complete instructions**: [TREE_SITTER.md](TREE_SITTER.md)

---

### Parsing Fails for Specific Language

**Error**: `Failed to parse file` or `Parse error`

**Diagnosis**:
```lisp
;; Test parser manually
(hemis-v2.ast.tree-sitter:parse-string
  :python
  "def hello(): pass")
```

**Solutions**:

1. **Check language is registered**:
   ```lisp
   hemis-v2.ast.tree-sitter:*supported-languages*
   ```

2. **Verify parser compilation**:
   ```bash
   file /usr/local/lib/tree-sitter-python.so
   # Should show: ELF 64-bit LSB shared object
   ```

3. **Use fallback parser**:
   ```lisp
   (hemis-v2.ast:parse-file "file.py")  ; Uses regex parser
   ```

---

## Performance Issues

### Slow Parsing

**Symptom**: Parsing takes >1 second per file

**Solutions**:

1. **Enable caching**:
   ```lisp
   (hemis-v2.cache:initialize-caches :ast-size 5000)
   (hemis-v2.ast.tree-sitter:parse-with-cache "file.py")
   ```

2. **Check cache stats**:
   ```lisp
   (hemis-v2.cache:print-cache-stats)
   ```

3. **Increase cache size** in config:
   ```json
   {
     "performance": {
       "cacheSize": 5000,
       "enableCaching": true
     }
   }
   ```

---

### Slow Search

**Symptom**: Search takes >1 second

**Solutions**:

1. **Check indices**:
   ```sql
   SELECT * FROM sqlite_master WHERE type='index';
   ```

2. **Rebuild indices**:
   ```sql
   DROP INDEX idx_notes_file_path;
   DROP INDEX idx_notes_ast_node_id;
   CREATE INDEX idx_notes_file_path ON notes(file_path);
   CREATE INDEX idx_notes_ast_node_id ON notes(ast_node_id);
   ```

3. **Enable search caching**:
   ```lisp
   (hemis-v2.cache:initialize-caches :search-size 1000)
   ```

---

### High Memory Usage

**Symptom**: Backend uses >1GB RAM

**Solutions**:

1. **Reduce cache sizes**:
   ```json
   {
     "performance": {
       "cacheSize": 500
     }
   }
   ```

2. **Check for memory leaks**:
   ```lisp
   (room)  ; In SBCL REPL
   ```

3. **Restart backend periodically**

---

## Database Issues

### Database Locked

**Error**: `Database is locked` or `SQLITE_BUSY`

**Solution**:
```bash
# Close all connections
make stop-backend

# Remove journal file
rm packages/backend-v2/hemis.db-journal

# Enable WAL mode (concurrent reads)
sqlite3 packages/backend-v2/hemis.db "PRAGMA journal_mode=WAL;"
```

---

### Database Corrupted

**Error**: `Database disk image is malformed`

**Solution 1** - Dump and restore:
```bash
cd packages/backend-v2
sqlite3 hemis.db ".dump" > dump.sql
rm hemis.db
sqlite3 hemis.db < dump.sql
```

**Solution 2** - Use backup:
```bash
# If you have backups in ~/.hemis/backups/
cp ~/.hemis/backups/hemis-YYYY-MM-DD.db packages/backend-v2/hemis.db
```

---

### Missing Tables

**Error**: `No such table: notes` or similar

**Solution** - Recreate schema:
```bash
# Stop backend
make stop-backend

# Remove database
rm packages/backend-v2/hemis.db

# Restart (will recreate)
make start-backend
```

---

## Development Issues

### Hot Reload Not Working

**Symptom**: Changes not reflected after editing files

**Solutions**:

1. **Check hot reload is enabled**:
   ```lisp
   (hemis-v2.dev.hot-reload:hot-reload-status)
   ```

2. **Start with hot reload**:
   ```bash
   make hot-reload
   ```

3. **Manual reload**:
   ```lisp
   (hemis-v2.dev.hot-reload:reload-system)
   ```

---

### Linting Fails

**Error**: `Linting failed` or compilation errors

**Solution**:
```bash
# Run linter manually
./scripts/dev-tools.sh lint

# Fix Common Lisp issues
sbcl --eval "(ql:quickload :hemis-v2)" --quit

# Fix JavaScript issues
cd packages/ui-v2
npm run lint --fix
```

---

### Tests Fail

**Error**: Test suite fails

**Diagnosis**:
```bash
# Run tests with verbose output
make test-backend

# Run specific test
sbcl --eval "(ql:quickload :hemis-v2/tests)" \
     --eval "(hemis-v2/tests:run-tests :verbose t)" \
     --quit
```

**Common fixes**:
- Ensure database is not locked
- Check test fixtures exist
- Verify test data is clean

---

## Platform-Specific Issues

### macOS

#### Code Signing Issues

**Error**: `Code signing failed` or app won't open

**Solution**:
```bash
# Remove quarantine attribute
xattr -dr com.apple.quarantine dist/Hemis.app

# Self-sign for development
codesign -s - -f --deep dist/Hemis.app
```

---

#### Gatekeeper Blocks App

**Error**: `"Hemis.app" can't be opened because it is from an unidentified developer`

**Solution**:
1. Right-click app → Open
2. Or: System Preferences → Security & Privacy → Allow
3. Or: `spctl --add dist/Hemis.app`

---

### Linux

#### Missing Libraries

**Error**: `error while loading shared libraries`

**Solution**:
```bash
# Update library cache
sudo ldconfig

# Check missing dependencies
ldd /usr/local/lib/tree-sitter-python.so
# Should show all dependencies resolved
```

---

#### Permission Denied

**Error**: `Permission denied` when running scripts

**Solution**:
```bash
chmod +x scripts/*.sh
chmod +x packages/backend-v2/start-server.lisp
```

---

### Windows (WSL)

#### File Watcher Issues

**Error**: Hot reload not detecting changes

**Solution**:
```bash
# Increase inotify limit
echo fs.inotify.max_user_watches=524288 | sudo tee -a /etc/sysctl.conf
sudo sysctl -p
```

---

## Getting Help

If you're still experiencing issues:

1. **Check logs**:
   ```bash
   tail -f packages/backend-v2/backend.log
   ```

2. **Enable debug logging**:
   ```json
   {
     "logging": {
       "level": "debug"
     }
   }
   ```

3. **Check project status**:
   ```bash
   make status
   ```

4. **Review recent commits**:
   ```bash
   git log --oneline -10
   ```

5. **Report issue** on GitHub with:
   - Error message
   - Steps to reproduce
   - System info (OS, SBCL version, Node version)
   - Relevant logs

---

## Preventive Measures

### Regular Maintenance

```bash
# Clean build artifacts
make clean-all

# Update dependencies
cd packages/ui-v2 && npm update
sbcl --eval "(ql:update-all-dists)" --quit

# Run full test suite
make test-all

# Check for issues
make dev-all
```

### Backups

```bash
# Backup database
sqlite3 packages/backend-v2/hemis.db ".backup backups/hemis-$(date +%Y-%m-%d).db"

# Backup configuration
cp ~/.config/hemis/config.json backups/config-$(date +%Y-%m-%d).json
```

### Monitoring

```bash
# Check backend health
curl http://localhost:7777/health

# Monitor resources
top -p $(lsof -ti:7777)

# Watch logs
make logs-backend
```

---

## Quick Reference

### Health Checks

```bash
# Backend
curl http://localhost:7777/health

# Database
sqlite3 packages/backend-v2/hemis.db "SELECT COUNT(*) FROM notes;"

# Frontend
curl http://localhost:3000

# Tree-sitter
ls /usr/local/lib/tree-sitter-*.so
```

### Restart Everything

```bash
make stop-backend
make stop-dev
make clean
make install
make develop
```

### Reset to Clean State

```bash
# WARNING: This deletes all data!
make clean-all
rm -rf packages/backend-v2/hemis.db
rm -rf ~/.hemis/
make install
make develop
```
