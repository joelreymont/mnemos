#!/bin/bash
# Docker Build Script for Hemis
# Builds optimized production images with layer caching

set -e

# Colors for output
RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
NC='\033[0m' # No Color

# Configuration
REGISTRY=${REGISTRY:-""}
VERSION=${VERSION:-"latest"}
BUILD_ARGS=""

# Functions
log_info() {
    echo -e "${GREEN}[INFO]${NC} $1"
}

log_warn() {
    echo -e "${YELLOW}[WARN]${NC} $1"
}

log_error() {
    echo -e "${RED}[ERROR]${NC} $1"
}

build_image() {
    local component=$1
    local dockerfile=$2
    local image_name=$3

    log_info "Building $component..."

    # Build with BuildKit for better caching
    DOCKER_BUILDKIT=1 docker build \
        -f "$dockerfile" \
        -t "$image_name:$VERSION" \
        $BUILD_ARGS \
        .

    # Tag as latest if not a specific version
    if [ "$VERSION" != "latest" ]; then
        docker tag "$image_name:$VERSION" "$image_name:latest"
    fi

    log_info "$component build complete"
}

push_image() {
    local image_name=$1

    if [ -n "$REGISTRY" ]; then
        local full_name="$REGISTRY/$image_name"
        docker tag "$image_name:$VERSION" "$full_name:$VERSION"
        docker tag "$image_name:latest" "$full_name:latest"

        log_info "Pushing $full_name:$VERSION..."
        docker push "$full_name:$VERSION"
        docker push "$full_name:latest"
    else
        log_warn "No registry specified, skipping push"
    fi
}

show_stats() {
    local image_name=$1
    log_info "Image statistics for $image_name:"
    docker images "$image_name" --format "table {{.Repository}}\t{{.Tag}}\t{{.Size}}"
}

# Main script
main() {
    log_info "Starting Hemis Docker build"
    log_info "Version: $VERSION"

    # Build backend
    build_image "Backend" "docker/Dockerfile.backend" "hemis-backend"
    show_stats "hemis-backend"

    # Build frontend
    build_image "Frontend" "docker/Dockerfile.frontend" "hemis-frontend"
    show_stats "hemis-frontend"

    # Push images if registry is configured
    if [ -n "$REGISTRY" ]; then
        push_image "hemis-backend"
        push_image "hemis-frontend"
    fi

    log_info "Build complete!"
    log_info "To run: docker-compose -f docker-compose.prod.yml up -d"
}

# Parse arguments
while [[ $# -gt 0 ]]; do
    case $1 in
        --version)
            VERSION="$2"
            shift 2
            ;;
        --registry)
            REGISTRY="$2"
            shift 2
            ;;
        --no-cache)
            BUILD_ARGS="--no-cache"
            shift
            ;;
        --help)
            echo "Usage: $0 [options]"
            echo ""
            echo "Options:"
            echo "  --version VERSION   Set version tag (default: latest)"
            echo "  --registry REGISTRY Set registry to push to"
            echo "  --no-cache          Build without cache"
            echo "  --help              Show this help"
            exit 0
            ;;
        *)
            log_error "Unknown option: $1"
            exit 1
            ;;
    esac
done

main
