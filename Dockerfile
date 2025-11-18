# Hemis Backend Dockerfile
# Multi-stage build for production deployment

# Stage 1: Builder
FROM ubuntu:22.04 AS builder

# Install build dependencies
RUN apt-get update && apt-get install -y \
    sbcl \
    curl \
    git \
    build-essential \
    && rm -rf /var/lib/apt/lists/*

# Install Quicklisp
RUN curl -O https://beta.quicklisp.org/quicklisp.lisp && \
    sbcl --load quicklisp.lisp \
         --eval '(quicklisp-quickstart:install)' \
         --eval '(ql:add-to-init-file)' \
         --quit

# Create app directory
WORKDIR /app

# Copy source code
COPY packages/backend /app/backend
COPY packages/mcp /app/mcp

# Load dependencies (this will download and compile them)
RUN cd /app/backend && \
    sbcl --eval '(require :asdf)' \
         --eval '(push #P"/app/backend/" asdf:*central-registry*)' \
         --eval '(asdf:load-system :hemis)' \
         --quit || true

# Stage 2: Runtime
FROM ubuntu:22.04

# Install runtime dependencies only
RUN apt-get update && apt-get install -y \
    sbcl \
    curl \
    ca-certificates \
    && rm -rf /var/lib/apt/lists/*

# Create non-root user
RUN useradd -m -u 1000 -s /bin/bash hemis

# Copy Quicklisp and dependencies from builder
COPY --from=builder /root/quicklisp /home/hemis/quicklisp
COPY --from=builder /root/.sbclrc /home/hemis/.sbclrc

# Copy application
COPY --from=builder /app /app

# Copy scripts
COPY scripts /app/scripts
RUN chmod +x /app/scripts/*.sh

# Create necessary directories
RUN mkdir -p /var/log/hemis /var/run/hemis /home/hemis/.hemis && \
    chown -R hemis:hemis /var/log/hemis /var/run/hemis /home/hemis/.hemis /app

# Switch to non-root user
USER hemis
WORKDIR /app/backend

# Environment variables
ENV HEMIS_ENV=production
ENV HEMIS_SERVER_PORT=7777
ENV HEMIS_SERVER_HOST=0.0.0.0
ENV HEMIS_LOG_LEVEL=info

# Expose port
EXPOSE 7777

# Health check
HEALTHCHECK --interval=30s --timeout=3s --start-period=5s --retries=3 \
    CMD curl -f http://localhost:7777/health || exit 1

# Start server
CMD ["/app/scripts/hemis-start.sh", "--foreground"]
