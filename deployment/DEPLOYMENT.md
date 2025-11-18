# Hemis Deployment Guide

This guide covers deploying Hemis in production environments.

## Table of Contents

1. [Prerequisites](#prerequisites)
2. [Configuration](#configuration)
3. [Deployment Methods](#deployment-methods)
   - [Standalone Server](#standalone-server)
   - [Systemd Service](#systemd-service)
   - [Docker](#docker)
4. [Monitoring & Logging](#monitoring--logging)
5. [Security](#security)
6. [Troubleshooting](#troubleshooting)

---

## Prerequisites

### System Requirements

- **OS**: Linux (Ubuntu 20.04+ recommended) or macOS
- **CPU**: 2+ cores recommended
- **RAM**: 2GB minimum, 4GB+ recommended
- **Disk**: 1GB for application, additional space for indexes and logs

### Software Requirements

- **SBCL** 2.2.9 or later
- **Git** (for source deployment)
- **curl** (for health checks)

Optional:
- **Docker** 20.10+ (for containerized deployment)
- **systemd** (for service management)

---

## Configuration

### Environment Variables

Hemis uses environment variables for configuration. All variables are prefixed with `HEMIS_`.

#### Core Settings

```bash
# Environment profile (development, staging, production)
export HEMIS_ENV=production

# Server configuration
export HEMIS_SERVER_PORT=7777
export HEMIS_SERVER_HOST=0.0.0.0

# Logging
export HEMIS_LOG_LEVEL=info  # debug, info, warn, error
export HEMIS_LOG_FILE=/var/log/hemis/hemis.log
```

#### LLM Configuration

```bash
# LLM engine (ollama, llama-server, mlx)
export HEMIS_LLM_ENGINE=ollama
export HEMIS_LLM_MODEL=qwen2.5-coder:7b
export HEMIS_LLM_HOST=127.0.0.1
export HEMIS_LLM_PORT=11434
```

#### Indexing Configuration

```bash
# Languages to index (comma-separated)
export HEMIS_INDEX_LANGUAGES=lisp,python,javascript,typescript

# Directories to exclude (comma-separated)
export HEMIS_INDEX_EXCLUDE=node_modules,.git,dist,build
```

### Configuration File

Alternatively, create a configuration file at `~/.hemis/config.toml` or `/etc/hemis/hemis.env`:

```toml
[llm]
engine = "ollama"
model = "qwen2.5-coder:7b"
host = "127.0.0.1"
port = "11434"

[server]
port = "7777"
host = "0.0.0.0"

[index]
languages = "lisp,python,javascript,typescript"
exclude = "node_modules,.git,dist,build"

[log]
level = "info"
file = "/var/log/hemis/hemis.log"
```

---

## Deployment Methods

### 1. Standalone Server

#### Installation

```bash
# Clone repository
git clone https://github.com/hemis/hemis.git
cd hemis

# Install to /opt/hemis (or your preferred location)
sudo mkdir -p /opt/hemis
sudo cp -r . /opt/hemis/
sudo chown -R $USER:$USER /opt/hemis

# Create log directory
sudo mkdir -p /var/log/hemis
sudo chown -R $USER:$USER /var/log/hemis
```

#### Start Server

```bash
# Start in foreground (for testing)
./scripts/hemis-start.sh --foreground

# Start in background
./scripts/hemis-start.sh

# Check status
./scripts/hemis-status.sh

# Stop server
./scripts/hemis-stop.sh
```

---

### 2. Systemd Service

#### Installation

```bash
# Copy service file
sudo cp deployment/hemis.service /etc/systemd/system/

# Create hemis user
sudo useradd -r -s /bin/false hemis

# Set up directories
sudo mkdir -p /var/log/hemis /var/run/hemis
sudo chown hemis:hemis /var/log/hemis /var/run/hemis

# Install application
sudo cp -r . /opt/hemis
sudo chown -R hemis:hemis /opt/hemis

# Reload systemd
sudo systemctl daemon-reload
```

#### Configuration

Edit `/etc/hemis/hemis.env`:

```bash
HEMIS_ENV=production
HEMIS_SERVER_PORT=7777
HEMIS_SERVER_HOST=0.0.0.0
HEMIS_LOG_LEVEL=info
```

#### Service Management

```bash
# Start service
sudo systemctl start hemis

# Enable on boot
sudo systemctl enable hemis

# Check status
sudo systemctl status hemis

# View logs
sudo journalctl -u hemis -f

# Restart service
sudo systemctl restart hemis

# Stop service
sudo systemctl stop hemis
```

---

### 3. Docker

#### Build Image

```bash
# Build from source
docker build -t hemis:latest .

# Or pull from registry (when available)
docker pull hemis/hemis:latest
```

#### Run Container

```bash
# Run with default settings
docker run -d \
  --name hemis \
  -p 7777:7777 \
  -v hemis-data:/home/hemis/.hemis \
  hemis:latest

# Run with custom environment
docker run -d \
  --name hemis \
  -p 7777:7777 \
  -e HEMIS_ENV=production \
  -e HEMIS_LOG_LEVEL=info \
  -v hemis-data:/home/hemis/.hemis \
  -v /var/log/hemis:/var/log/hemis \
  hemis:latest

# Check logs
docker logs -f hemis

# Stop container
docker stop hemis

# Remove container
docker rm hemis
```

#### Docker Compose

Create `docker-compose.yml`:

```yaml
version: '3.8'

services:
  hemis:
    image: hemis:latest
    container_name: hemis
    restart: unless-stopped
    ports:
      - "7777:7777"
    environment:
      - HEMIS_ENV=production
      - HEMIS_SERVER_PORT=7777
      - HEMIS_SERVER_HOST=0.0.0.0
      - HEMIS_LOG_LEVEL=info
    volumes:
      - hemis-data:/home/hemis/.hemis
      - ./logs:/var/log/hemis
    healthcheck:
      test: ["CMD", "curl", "-f", "http://localhost:7777/health"]
      interval: 30s
      timeout: 3s
      retries: 3
      start_period: 5s

volumes:
  hemis-data:
```

Run with Docker Compose:

```bash
docker-compose up -d
docker-compose logs -f
docker-compose down
```

---

## Monitoring & Logging

### Health Checks

Hemis provides health check endpoints for monitoring:

```bash
# Check if server is running
curl http://localhost:7777/health

# Response (200 OK):
{
  "status": "ok",
  "uptime": 3600,
  "version": "0.1.0"
}
```

### Logs

Log files are located at:
- Standalone: `~/.hemis/logs/hemis.log`
- Systemd: View with `journalctl -u hemis`
- Docker: `docker logs hemis`

Configure log levels:
- `debug`: Detailed debugging information
- `info`: General operational messages (default)
- `warn`: Warning messages
- `error`: Error messages only

### Performance Metrics

Hemis includes built-in performance monitoring:

```bash
# View performance report (via API)
curl http://localhost:7777/api/performance/report
```

Metrics tracked:
- Request counts and latency
- Cache hit rates
- Memory usage
- Error rates

---

## Security

### Network Security

1. **Firewall Configuration**
   ```bash
   # Allow Hemis port
   sudo ufw allow 7777/tcp

   # Restrict to specific IPs (recommended)
   sudo ufw allow from 192.168.1.0/24 to any port 7777
   ```

2. **Reverse Proxy** (Recommended for production)

   Use nginx or Apache as a reverse proxy with SSL:

   ```nginx
   server {
       listen 443 ssl http2;
       server_name hemis.example.com;

       ssl_certificate /etc/ssl/certs/hemis.crt;
       ssl_certificate_key /etc/ssl/private/hemis.key;

       location / {
           proxy_pass http://localhost:7777;
           proxy_set_header Host $host;
           proxy_set_header X-Real-IP $remote_addr;
           proxy_set_header X-Forwarded-For $proxy_add_x_forwarded_for;
           proxy_set_header X-Forwarded-Proto $scheme;
       }
   }
   ```

### Application Security

1. **Rate Limiting**: Built-in rate limiters protect against abuse
   - API: 100 requests/minute per client
   - Search: 20 requests/minute per client
   - Indexing: 10 requests/minute per client

2. **Input Validation**: All inputs are validated before processing

3. **Path Traversal Protection**: File operations are sandboxed

4. **Secrets Management**: Use environment variables for sensitive data
   ```bash
   export HEMIS_SECRET_API_KEY=your-secret-key
   ```

---

## Troubleshooting

### Server Won't Start

1. **Check if port is already in use:**
   ```bash
   sudo lsof -i:7777
   ```

2. **Check logs for errors:**
   ```bash
   tail -f ~/.hemis/logs/hemis.log
   # or
   sudo journalctl -u hemis -n 50
   ```

3. **Verify SBCL installation:**
   ```bash
   sbcl --version
   ```

### High Memory Usage

1. **Check current usage:**
   ```bash
   ps aux | grep sbcl
   ```

2. **Review indexed projects:**
   - Large codebases consume more memory
   - Consider excluding unnecessary directories

3. **Restart server periodically:**
   ```bash
   sudo systemctl restart hemis
   ```

### Performance Issues

1. **Enable performance monitoring:**
   ```bash
   export HEMIS_LOG_LEVEL=debug
   ```

2. **Check cache hit rates:**
   - Low cache hits may indicate configuration issues

3. **Review concurrent requests:**
   - High concurrency may require resource tuning

### Connection Refused

1. **Verify server is running:**
   ```bash
   ./scripts/hemis-status.sh
   ```

2. **Check firewall rules:**
   ```bash
   sudo ufw status
   ```

3. **Test local connection:**
   ```bash
   curl http://localhost:7777/health
   ```

### Docker-Specific Issues

1. **Container exits immediately:**
   ```bash
   docker logs hemis
   ```

2. **Port binding fails:**
   ```bash
   # Check if port is in use
   sudo lsof -i:7777

   # Use different port
   docker run -p 8888:7777 hemis:latest
   ```

3. **Volume permissions:**
   ```bash
   # Fix ownership
   sudo chown -R 1000:1000 /path/to/volume
   ```

---

## Backup & Recovery

### Data to Backup

1. **Indexes**: `~/.hemis/cache/`
2. **Configuration**: `~/.hemis/config.toml`
3. **Notes**: `~/.hemis/notes/`
4. **Logs**: `~/.hemis/logs/` (optional)

### Backup Script

```bash
#!/bin/bash
BACKUP_DIR="/backup/hemis/$(date +%Y%m%d)"
mkdir -p "$BACKUP_DIR"

# Backup data
tar -czf "$BACKUP_DIR/hemis-data.tar.gz" ~/.hemis/

# Keep last 7 days
find /backup/hemis/ -type d -mtime +7 -exec rm -rf {} \;
```

### Recovery

```bash
# Extract backup
tar -xzf hemis-data.tar.gz -C ~/

# Restart server
sudo systemctl restart hemis
```

---

## Upgrading

### Standalone

```bash
# Stop server
./scripts/hemis-stop.sh

# Backup current version
sudo cp -r /opt/hemis /opt/hemis.backup

# Pull updates
cd /opt/hemis
git pull

# Restart server
./scripts/hemis-start.sh
```

### Systemd

```bash
# Stop service
sudo systemctl stop hemis

# Update application
cd /opt/hemis
sudo -u hemis git pull

# Restart service
sudo systemctl start hemis
```

### Docker

```bash
# Pull new image
docker pull hemis/hemis:latest

# Stop and remove old container
docker stop hemis
docker rm hemis

# Start new container
docker run -d --name hemis -p 7777:7777 -v hemis-data:/home/hemis/.hemis hemis:latest
```

---

## Support

- **Documentation**: https://hemis.dev/docs
- **Issues**: https://github.com/hemis/hemis/issues
- **Community**: https://discord.gg/hemis

---

**Last Updated**: 2025-11-18
**Version**: 1.0.0
