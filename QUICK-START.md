# Hemis Quick Start Guide

**Get up and running with Hemis in 5 minutes!**

---

## What is Hemis?

Hemis is a **local-first, AI-powered code intelligence tool** that helps you:
- 🔍 Search and understand your codebase semantically
- 🧠 Ask questions about your code in natural language
- 📝 Annotate code with notes and track relationships
- 🔗 Navigate symbols and dependencies
- 💬 Chat with an AI that understands your code

**All data stays on your machine.** No cloud dependencies.

---

## Prerequisites

You need:
- **SBCL** 2.2.9+ ([Install](http://www.sbcl.org/))
- **Node.js** 18+ ([Install](https://nodejs.org/))
- **Docker** (optional, for containerized deployment)

**Optional:**
- Local LLM (Ollama, llama-server, or MLX)

---

## Installation Methods

### Option 1: Quick Start (Standalone)

```bash
# Clone the repository
git clone https://github.com/hemis/hemis.git
cd hemis

# Start the server
./scripts/hemis-start.sh

# Check status
./scripts/hemis-status.sh

# The server is now running at http://localhost:7777
```

### Option 2: Docker (Recommended for Production)

```bash
# Build and run
docker-compose up -d

# Check logs
docker-compose logs -f hemis

# The server is now running at http://localhost:7777
```

### Option 3: Systemd Service (Linux Production)

```bash
# Install as a system service
sudo cp deployment/hemis.service /etc/systemd/system/
sudo systemctl daemon-reload
sudo systemctl enable hemis
sudo systemctl start hemis

# Check status
sudo systemctl status hemis
```

---

## Configuration

Hemis is configured via environment variables:

```bash
# Server settings
export HEMIS_SERVER_PORT=7777
export HEMIS_SERVER_HOST=0.0.0.0

# LLM settings (optional)
export HEMIS_LLM_ENGINE=ollama
export HEMIS_LLM_MODEL=qwen2.5-coder:7b
export HEMIS_LLM_HOST=127.0.0.1
export HEMIS_LLM_PORT=11434

# Logging
export HEMIS_LOG_LEVEL=info  # debug, info, warn, error
```

Or create `~/.hemis/config.toml`:

```toml
[server]
port = "7777"
host = "0.0.0.0"

[llm]
engine = "ollama"
model = "qwen2.5-coder:7b"
host = "127.0.0.1"
port = "11434"

[log]
level = "info"
```

---

## Basic Usage

### 1. Index Your First Project

```bash
# Via API (when server is running)
curl -X POST http://localhost:7777/api/index/project \
  -H "Content-Type: application/json" \
  -d '{
    "path": "/path/to/your/project",
    "languages": ["lisp", "python", "javascript"]
  }'
```

### 2. Search Code

```bash
# Search by symbol name
curl http://localhost:7777/api/search?q=parse-config

# Search by file
curl http://localhost:7777/api/search?file=config.lisp
```

### 3. Ask Questions (with LLM)

```bash
curl -X POST http://localhost:7777/api/chat \
  -H "Content-Type: application/json" \
  -d '{
    "message": "How does the configuration system work?",
    "context": "project:/path/to/your/project"
  }'
```

### 4. Get Symbol Information

```bash
curl http://localhost:7777/api/symbol/load-config
```

---

## Health Check

Verify the server is running:

```bash
curl http://localhost:7777/health

# Response:
# {
#   "status": "ok",
#   "uptime": 3600,
#   "version": "0.1.0"
# }
```

---

## Common Operations

### Start/Stop Server

```bash
# Standalone
./scripts/hemis-start.sh
./scripts/hemis-status.sh
./scripts/hemis-stop.sh

# Docker
docker-compose up -d
docker-compose down

# Systemd
sudo systemctl start hemis
sudo systemctl stop hemis
sudo systemctl restart hemis
```

### View Logs

```bash
# Standalone
tail -f ~/.hemis/logs/hemis.log

# Docker
docker-compose logs -f

# Systemd
sudo journalctl -u hemis -f
```

### Run Tests

```bash
# Run all test suites (172 tests)
./scripts/verify-all-tests.sh

# Run specific test suite
cd packages/backend
sbcl --script test-core.lisp
sbcl --script test-performance.lisp
sbcl --script test-security.lisp
```

---

## Performance Tuning

### Cache Configuration

Hemis uses three global caches:
- **Symbol Cache**: 1000 entries, 5-minute TTL
- **File Cache**: 2000 entries, 5-minute TTL
- **Query Cache**: 2000 entries, 5-minute TTL

Adjust in code at `packages/backend/src/core/performance.lisp`.

### Rate Limits

Default limits (per client):
- **API**: 100 requests/minute
- **Search**: 20 requests/minute
- **Indexing**: 10 requests/minute

Configure in `packages/backend/src/core/security.lisp`.

### Memory Usage

Typical memory usage:
- **Small projects** (< 1000 files): ~200-400 MB
- **Medium projects** (1000-5000 files): ~400-800 MB
- **Large projects** (5000+ files): ~800 MB - 2 GB

---

## Troubleshooting

### Server Won't Start

**Check if port is in use:**
```bash
sudo lsof -i:7777
```

**Check logs:**
```bash
tail -f ~/.hemis/logs/hemis.log
```

**Verify SBCL:**
```bash
sbcl --version
```

### High Memory Usage

**Check current usage:**
```bash
ps aux | grep sbcl
```

**Restart server:**
```bash
./scripts/hemis-stop.sh
./scripts/hemis-start.sh
```

### Connection Refused

**Verify server is running:**
```bash
./scripts/hemis-status.sh
```

**Test local connection:**
```bash
curl http://localhost:7777/health
```

**Check firewall:**
```bash
sudo ufw status
```

---

## Next Steps

### Documentation
- **[DEPLOYMENT.md](deployment/DEPLOYMENT.md)** - Full deployment guide (570 lines)
- **[README.md](README.md)** - Project overview
- **[PROJECT-COMPLETION.md](PROJECT-COMPLETION.md)** - Complete project summary

### Advanced Topics
- Setting up LLM integration
- Creating custom workflows
- Extending with plugins
- Performance monitoring
- Security hardening

### Development
- **[docs/guides/HEADLESS-TESTING.md](docs/guides/HEADLESS-TESTING.md)** - Testing guide
- **[IMPLEMENTATION-PLAN.md](IMPLEMENTATION-PLAN.md)** - Development roadmap
- **[SESSION-STATE.md](SESSION-STATE.md)** - Development history

---

## Getting Help

### Common Questions

**Q: Do I need a GPU for the LLM?**
A: No, LLM integration is optional. Hemis works without it for code indexing and search.

**Q: What languages are supported?**
A: Currently Lisp, Python, JavaScript, TypeScript, Go, and Rust (via Tree-sitter).

**Q: Can I use it offline?**
A: Yes! Everything runs locally. No internet required.

**Q: How much disk space does it need?**
A: ~500 MB for the application + storage for indexed projects (varies by project size).

**Q: Is it secure?**
A: Yes. Includes input validation, path protection, rate limiting, and runs sandboxed.

### Support

- **Documentation**: [docs/](docs/)
- **Issues**: GitHub Issues
- **Community**: Discord (coming soon)

---

## Quick Reference

### Important Directories
```
~/.hemis/               # Hemis home directory
~/.hemis/logs/          # Log files
~/.hemis/cache/         # Index cache
~/.hemis/config.toml    # Configuration file
```

### Important URLs (when server is running)
```
http://localhost:7777/health          # Health check
http://localhost:7777/api/projects    # List projects
http://localhost:7777/api/search      # Search endpoint
http://localhost:7777/api/symbol/*    # Symbol lookup
http://localhost:7777/api/chat        # AI chat
```

### Environment Variables
```
HEMIS_ENV               # Environment (development, staging, production)
HEMIS_SERVER_PORT       # Server port (default: 7777)
HEMIS_SERVER_HOST       # Server host (default: 127.0.0.1)
HEMIS_LOG_LEVEL         # Log level (debug, info, warn, error)
HEMIS_LLM_ENGINE        # LLM engine (ollama, llama-server, mlx)
HEMIS_LLM_MODEL         # LLM model name
```

---

## Performance Benchmarks

Based on internal testing:

| Operation | Small Project | Large Project |
|-----------|--------------|---------------|
| Initial Index | ~5 seconds | ~30 seconds |
| Search | < 50ms | < 200ms |
| Symbol Lookup | < 10ms | < 50ms |
| Cache Hit Rate | ~85% | ~75% |

**System:** 4-core CPU, 8GB RAM, SSD

---

## What's Next?

Once you have Hemis running:

1. **Index your first project** - Start understanding your codebase
2. **Try semantic search** - Find code by what it does, not just its name
3. **Set up LLM integration** (optional) - Enable AI-powered code analysis
4. **Explore the API** - Build custom tools on top of Hemis
5. **Join the community** - Share feedback and feature requests

---

**Happy coding with Hemis!** 🚀

---

**Last Updated:** 2025-11-18
**Version:** 0.1.0 (Production Ready)
**Status:** ✅ All 7 Phases Complete
