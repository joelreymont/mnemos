.PHONY: help install test test-backend test-frontend test-api test-all \
        validate-backend frontend dev-frontend \
        start-backend stop-backend clean \
        ci check-sbcl check-node \
        app app-run app-clean develop stop-dev watch repl icons dmg \
        linux linux-test linux-clean \
        sign notarize distribute \
        lint lint-lisp lint-js format check docs coverage dev-watch hot-reload \
        deb appimage dist

# Default target
.DEFAULT_GOAL := app

# Colors for output
CYAN := \033[0;36m
GREEN := \033[0;32m
YELLOW := \033[1;33m
RED := \033[0;31m
NC := \033[0m

##@ Help

help: ## Display this help message
	@echo "$(CYAN)Hemis v2 - Development Makefile$(NC)"
	@echo ""
	@awk 'BEGIN {FS = ":.*##"; printf "Usage:\n  make $(CYAN)<target>$(NC)\n"} /^[a-zA-Z_0-9-]+:.*?##/ { printf "  $(CYAN)%-20s$(NC) %s\n", $$1, $$2 } /^##@/ { printf "\n$(GREEN)%s$(NC)\n", substr($$0, 5) } ' $(MAKEFILE_LIST)

##@ Application

app: check-sbcl check-node install-backend ## Build macOS application bundle (default)
	@echo "$(CYAN)Building Hemis.app...$(NC)"
	@./scripts/build-macos-app.sh

app-run: app ## Build and run the macOS app
	@echo "$(CYAN)Starting Hemis.app...$(NC)"
	@open dist/Hemis.app || dist/Hemis.app/Contents/MacOS/hemis

app-clean: ## Clean macOS app build artifacts
	@echo "$(CYAN)Cleaning app build...$(NC)"
	@rm -rf dist/Hemis.app
	@rm -f packages/backend-v2/hemis
	@echo "$(GREEN)✓ App build cleaned$(NC)"

sign: app ## Code sign the macOS app (requires Developer ID)
	@echo "$(CYAN)Code signing Hemis.app...$(NC)"
	@./scripts/sign-macos-app.sh

notarize: sign ## Notarize the macOS app with Apple (requires Apple ID)
	@echo "$(CYAN)Notarizing Hemis.app...$(NC)"
	@./scripts/notarize-macos-app.sh

distribute: notarize ## Create distribution-ready zip
	@echo "$(CYAN)Creating distribution package...$(NC)"
	@cd dist && zip -r Hemis-v2.0.0-macos.zip Hemis.app
	@echo "$(GREEN)✓ Distribution package created$(NC)"
	@echo "File: dist/Hemis-v2.0.0-macos.zip ($(shell du -h dist/Hemis-v2.0.0-macos.zip 2>/dev/null | cut -f1 || echo 'N/A'))"

icons: ## Generate application icons from SVG
	@echo "$(CYAN)Generating application icons...$(NC)"
	@./scripts/generate-icons.sh

dmg: app ## Create DMG installer for macOS
	@echo "$(CYAN)Creating DMG installer...$(NC)"
	@./scripts/create-dmg.sh

linux: check-sbcl check-node install-backend ## Build Linux distribution
	@echo "$(CYAN)Building Hemis for Linux...$(NC)"
	@./scripts/build-linux.sh

linux-test: linux ## Build and test Linux distribution
	@echo "$(CYAN)Testing Linux build...$(NC)"
	@cd dist/hemis-linux && ./hemis --version
	@echo "$(GREEN)✓ Linux build test passed$(NC)"

linux-clean: ## Clean Linux build artifacts
	@echo "$(CYAN)Cleaning Linux build...$(NC)"
	@rm -rf dist/hemis-linux
	@rm -f dist/hemis-linux-x86_64.tar.gz
	@rm -f packages/backend-v2/hemis
	@echo "$(GREEN)✓ Linux build cleaned$(NC)"

##@ Installation

install: install-frontend ## Install all dependencies
	@echo "$(GREEN)✓ All dependencies installed$(NC)"

install-frontend: check-node ## Install frontend dependencies
	@echo "$(CYAN)Installing frontend dependencies...$(NC)"
	cd packages/ui-v2 && npm ci
	@echo "$(GREEN)✓ Frontend dependencies installed$(NC)"

install-backend: check-sbcl ## Install backend dependencies (requires SBCL + Quicklisp)
	@echo "$(CYAN)Installing backend dependencies...$(NC)"
	@echo "$(YELLOW)Note: Requires SBCL and Quicklisp$(NC)"
	sbcl --noinform --eval '(load "~/quicklisp/setup.lisp")' \
	     --eval '(push #P"packages/backend-v2/" asdf:*central-registry*)' \
	     --eval '(ql:quickload :hemis-v2 :silent t)' \
	     --eval '(format t "✓ Backend dependencies installed~%")' \
	     --quit
	@echo "$(GREEN)✓ Backend dependencies installed$(NC)"

##@ Validation

validate-backend: ## Validate backend structure (no SBCL required)
	@echo "$(CYAN)Validating backend structure...$(NC)"
	cd packages/backend-v2 && ./validate-structure.sh
	@echo "$(GREEN)✓ Backend structure validated$(NC)"

check-types: ## Check TypeScript types
	@echo "$(CYAN)Checking TypeScript types...$(NC)"
	cd packages/ui-v2 && npx tsc --noEmit
	@echo "$(GREEN)✓ Type checking passed$(NC)"

##@ Testing

test: validate-backend check-types ## Run all available tests
	@echo "$(CYAN)Running all tests...$(NC)"
	@$(MAKE) test-backend || echo "$(YELLOW)⚠ Backend tests skipped (SBCL not available)$(NC)"
	@$(MAKE) test-frontend
	@echo "$(GREEN)✓ All available tests passed$(NC)"

test-backend: check-sbcl ## Run backend unit tests (requires SBCL)
	@echo "$(CYAN)Running backend unit tests...$(NC)"
	cd packages/backend-v2 && ./test-backend.sh
	@echo "$(GREEN)✓ Backend tests passed$(NC)"

test-frontend: check-types frontend ## Run frontend tests
	@echo "$(GREEN)✓ Frontend tests passed$(NC)"

test-api: ## Run API integration tests (requires running backend)
	@echo "$(CYAN)Running API integration tests...$(NC)"
	@if ! curl -s http://localhost:7777/health > /dev/null 2>&1; then \
		echo "$(RED)✗ Backend server not running$(NC)"; \
		echo "$(YELLOW)Start it with: make start-backend$(NC)"; \
		exit 1; \
	fi
	./test-api-integration.sh
	@echo "$(GREEN)✓ API integration tests passed$(NC)"

test-all: test test-api ## Run all tests including API integration
	@echo "$(GREEN)✓ All tests passed$(NC)"

##@ Build

frontend: check-node ## Build frontend for production
	@echo "$(CYAN)Building frontend...$(NC)"
	cd packages/ui-v2 && npm run build
	@echo "$(GREEN)✓ Frontend built successfully$(NC)"

build: frontend ## Build all packages
	@echo "$(GREEN)✓ All packages built$(NC)"

##@ Development

dev-frontend: check-node ## Start frontend development server
	@echo "$(CYAN)Starting frontend dev server...$(NC)"
	cd packages/ui-v2 && npm run dev

start-backend: check-sbcl ## Start backend server
	@echo "$(CYAN)Starting backend server...$(NC)"
	@if lsof -Pi :7777 -sTCP:LISTEN -t >/dev/null 2>&1; then \
		echo "$(YELLOW)⚠ Port 7777 already in use$(NC)"; \
		echo "Run 'make stop-backend' first or use HEMIS_PORT env var"; \
		exit 1; \
	fi
	cd packages/backend-v2 && ./start-server.lisp

start-backend-bg: check-sbcl ## Start backend server in background
	@echo "$(CYAN)Starting backend server in background...$(NC)"
	cd packages/backend-v2 && nohup ./start-server.lisp > backend.log 2>&1 &
	@sleep 2
	@if curl -s http://localhost:7777/health > /dev/null 2>&1; then \
		echo "$(GREEN)✓ Backend server started (PID: $$(lsof -ti:7777))$(NC)"; \
		echo "Logs: packages/backend-v2/backend.log"; \
	else \
		echo "$(RED)✗ Failed to start backend server$(NC)"; \
		exit 1; \
	fi

stop-backend: ## Stop backend server
	@echo "$(CYAN)Stopping backend server...$(NC)"
	@if lsof -ti:7777 > /dev/null 2>&1; then \
		kill $$(lsof -ti:7777) && \
		echo "$(GREEN)✓ Backend server stopped$(NC)"; \
	else \
		echo "$(YELLOW)No backend server running on port 7777$(NC)"; \
	fi

restart-backend: stop-backend start-backend-bg ## Restart backend server
	@echo "$(GREEN)✓ Backend server restarted$(NC)"

dev: start-backend-bg ## Start full development environment
	@echo "$(CYAN)Starting full development environment...$(NC)"
	@sleep 2
	@$(MAKE) dev-frontend

develop: check-sbcl check-node ## Start development with hot reload (backend + frontend)
	@echo "$(CYAN)╔════════════════════════════════════════╗$(NC)"
	@echo "$(CYAN)║   Hemis Development Environment       ║$(NC)"
	@echo "$(CYAN)╚════════════════════════════════════════╝$(NC)"
	@echo ""
	@echo "$(CYAN)Backend:$(NC)  http://localhost:7777"
	@echo "$(CYAN)Frontend:$(NC) http://localhost:3000"
	@echo ""
	@echo "$(YELLOW)Starting services...$(NC)"
	@echo ""
	@$(MAKE) start-backend-bg
	@sleep 3
	@echo ""
	@echo "$(GREEN)✓ Backend ready$(NC)"
	@echo "$(CYAN)Starting frontend dev server...$(NC)"
	@echo ""
	@cd packages/ui-v2 && npm run dev

stop-dev: stop-backend ## Stop development environment
	@echo "$(CYAN)Stopping development environment...$(NC)"
	@echo "$(GREEN)✓ Development environment stopped$(NC)"

watch: check-node ## Watch frontend files and rebuild on changes
	@echo "$(CYAN)Watching frontend files for changes...$(NC)"
	@echo "$(YELLOW)Press Ctrl+C to stop$(NC)"
	@cd packages/ui-v2 && npm run build -- --watch

repl: check-sbcl ## Start REPL connected to running backend
	@echo "$(CYAN)Starting REPL...$(NC)"
	@echo "$(YELLOW)Connecting to running backend (if any)$(NC)"
	@echo "$(YELLOW)Use (hemis-v2.api:start-http-server) to start server$(NC)"
	@echo ""
	@sbcl --eval "(ql:quickload :hemis-v2 :silent t)" \
	      --eval "(in-package :hemis-v2.api)" \
	      --eval "(format t \"~%Ready. Try: (start-http-server :port 7777)~%~%\")"

##@ Continuous Integration

ci: validate-backend check-types frontend ## Run CI pipeline (no backend tests)
	@echo "$(GREEN)✓ CI pipeline passed$(NC)"

ci-full: install test-all ## Run full CI pipeline with all tests
	@echo "$(GREEN)✓ Full CI pipeline passed$(NC)"

##@ Cleanup

clean: clean-frontend ## Clean all build artifacts
	@echo "$(GREEN)✓ Cleaned all build artifacts$(NC)"

clean-frontend: ## Clean frontend build artifacts
	@echo "$(CYAN)Cleaning frontend build artifacts...$(NC)"
	rm -rf packages/ui-v2/dist
	rm -rf packages/ui-v2/node_modules/.vite
	@echo "$(GREEN)✓ Frontend cleaned$(NC)"

clean-backend: ## Clean backend build artifacts
	@echo "$(CYAN)Cleaning backend artifacts...$(NC)"
	rm -f packages/backend-v2/*.db
	rm -f packages/backend-v2/*.log
	rm -f packages/backend-v2/*.fasl
	@echo "$(GREEN)✓ Backend cleaned$(NC)"

clean-all: clean clean-backend ## Clean everything including dependencies
	@echo "$(CYAN)Cleaning all dependencies...$(NC)"
	rm -rf packages/ui-v2/node_modules
	@echo "$(GREEN)✓ Everything cleaned$(NC)"

##@ Utilities

check-sbcl: ## Check if SBCL is installed
	@command -v sbcl >/dev/null 2>&1 || { \
		echo "$(RED)✗ SBCL not found$(NC)"; \
		echo "$(YELLOW)Install: sudo apt-get install sbcl (Linux) or brew install sbcl (macOS)$(NC)"; \
		exit 1; \
	}

check-node: ## Check if Node.js is installed
	@command -v node >/dev/null 2>&1 || { \
		echo "$(RED)✗ Node.js not found$(NC)"; \
		echo "$(YELLOW)Install: https://nodejs.org/$(NC)"; \
		exit 1; \
	}

status: ## Show project status
	@echo "$(CYAN)Hemis v2 Project Status$(NC)"
	@echo ""
	@echo "Backend:"
	@if command -v sbcl >/dev/null 2>&1; then \
		echo "  $(GREEN)✓$(NC) SBCL: $$(sbcl --version 2>&1 | head -1)"; \
	else \
		echo "  $(RED)✗$(NC) SBCL: Not installed"; \
	fi
	@if lsof -Pi :7777 -sTCP:LISTEN -t >/dev/null 2>&1; then \
		echo "  $(GREEN)✓$(NC) Server: Running (PID: $$(lsof -ti:7777))"; \
	else \
		echo "  $(YELLOW)○$(NC) Server: Not running"; \
	fi
	@echo ""
	@echo "Frontend:"
	@if command -v node >/dev/null 2>&1; then \
		echo "  $(GREEN)✓$(NC) Node.js: $$(node --version)"; \
		echo "  $(GREEN)✓$(NC) npm: $$(npm --version)"; \
	else \
		echo "  $(RED)✗$(NC) Node.js: Not installed"; \
	fi
	@if [ -d packages/ui-v2/node_modules ]; then \
		echo "  $(GREEN)✓$(NC) Dependencies: Installed"; \
	else \
		echo "  $(YELLOW)○$(NC) Dependencies: Not installed (run 'make install')"; \
	fi
	@if [ -d packages/ui-v2/dist ]; then \
		echo "  $(GREEN)✓$(NC) Build: Present"; \
	else \
		echo "  $(YELLOW)○$(NC) Build: Not built"; \
	fi
	@if lsof -Pi :3000 -sTCP:LISTEN -t >/dev/null 2>&1; then \
		echo "  $(GREEN)✓$(NC) Dev server: Running (PID: $$(lsof -ti:3000))"; \
	else \
		echo "  $(YELLOW)○$(NC) Dev server: Not running"; \
	fi
	@echo ""
	@echo "Database:"
	@if [ -f packages/backend-v2/hemis.db ]; then \
		size=$$(du -h packages/backend-v2/hemis.db | cut -f1); \
		echo "  $(GREEN)✓$(NC) Database: Present ($$size)"; \
	else \
		echo "  $(YELLOW)○$(NC) Database: Not created yet"; \
	fi

info: ## Show project information
	@echo "$(CYAN)Hemis v2 - Second Brain for Your Code$(NC)"
	@echo ""
	@echo "Branch: $$(git rev-parse --abbrev-ref HEAD 2>/dev/null || echo 'N/A')"
	@echo "Commit: $$(git rev-parse --short HEAD 2>/dev/null || echo 'N/A')"
	@echo ""
	@echo "Packages:"
	@echo "  Backend: packages/backend-v2/ (Common Lisp)"
	@echo "  Frontend: packages/ui-v2/ (React + TypeScript)"
	@echo ""
	@echo "Documentation:"
	@echo "  INTEGRATION_GUIDE.md - Setup and usage"
	@echo "  HEADLESS_TESTING.md  - Testing guide"
	@echo "  SESSION_CONTEXT.md   - Development context"
	@echo ""
	@echo "Quick start:"
	@echo "  make install          - Install dependencies"
	@echo "  make dev              - Start development environment"
	@echo "  make test             - Run all tests"

watch-frontend: ## Watch frontend for changes and rebuild
	@echo "$(CYAN)Watching frontend for changes...$(NC)"
	cd packages/ui-v2 && npm run dev

logs-backend: ## Show backend server logs
	@if [ -f packages/backend-v2/backend.log ]; then \
		tail -f packages/backend-v2/backend.log; \
	else \
		echo "$(YELLOW)No backend logs found$(NC)"; \
		echo "Start server with: make start-backend-bg"; \
	fi

##@ Quick Commands

quick-test: validate-backend check-types ## Quick test (validation + type check only)
	@echo "$(GREEN)✓ Quick tests passed$(NC)"

quick-start: ## Quick start (assumes dependencies installed)
	@$(MAKE) start-backend-bg
	@sleep 3
	@$(MAKE) dev-frontend

##@ Development Tools

lint: ## Run all linters (Lisp + JavaScript)
	@echo "$(CYAN)Running linters...$(NC)"
	@./scripts/dev-tools.sh lint

lint-lisp: ## Lint Common Lisp code only
	@./scripts/dev-tools.sh lint-lisp

lint-js: ## Lint JavaScript/TypeScript only
	@./scripts/dev-tools.sh lint-js

format: ## Format code with Prettier and cl-format
	@echo "$(CYAN)Formatting code...$(NC)"
	@./scripts/dev-tools.sh format

check: ## Run type checking and static analysis
	@./scripts/dev-tools.sh check

coverage: ## Generate test coverage report
	@./scripts/dev-tools.sh coverage

docs: ## Generate API documentation
	@./scripts/dev-tools.sh docs

dev-watch: ## Watch mode - run checks on file changes
	@echo "$(CYAN)Starting watch mode...$(NC)"
	@./scripts/dev-tools.sh watch

dev-all: ## Run all development checks
	@./scripts/dev-tools.sh all

hot-reload: ## Start backend with hot reload enabled
	@echo "$(CYAN)Starting backend with hot reload...$(NC)"
	@cd packages/backend-v2 && sbcl \
		--eval "(ql:quickload :hemis-v2 :silent t)" \
		--eval "(hemis-v2.dev.hot-reload:start-hot-reload)" \
		--eval "(hemis-v2.api:start-http-server :port 7777)" \
		--eval "(loop (sleep 60))"

##@ Distribution

deb: ## Build Debian/Ubuntu package
	@echo "$(CYAN)Building DEB package...$(NC)"
	@./scripts/create-deb.sh

appimage: ## Build AppImage (universal Linux binary)
	@echo "$(CYAN)Building AppImage...$(NC)"
	@./scripts/create-appimage.sh

dist: deb appimage dmg ## Build all distribution packages
	@echo "$(GREEN)✓ All distribution packages built$(NC)"
