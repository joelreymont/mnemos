# Hemis v2 Improvements Plan

**Created:** 2025-11-18
**Status:** In Progress
**Branch:** claude/hemis-second-brain-015pCzukLuhho1hpijeKLQpC

This document outlines comprehensive improvements to Hemis v2, organized by priority and implementation phase.

## Overview

Hemis v2 is currently functional with core features implemented. This plan addresses:
- Core functionality improvements (tree-sitter)
- Distribution and packaging
- Developer experience
- Production readiness
- Performance and security

## Phase 6: Core Improvements & Quick Wins

### 6.1: Quick Wins (Week 1) ✅ IN PROGRESS

**Goal:** High-impact, easy-to-implement improvements

#### 6.1.1: Application Icons
- [ ] Create icon assets (512x512, 256x256, 128x128, 64x64, 32x32, 16x16)
- [ ] Generate .icns for macOS
- [ ] Generate .ico for Windows (future)
- [ ] Add icon to macOS app bundle
- [ ] Update Info.plist with icon reference

**Files:**
```
resources/icons/hemis-512.png
resources/icons/hemis.icns
resources/icons/hemis.ico
scripts/generate-icons.sh
```

#### 6.1.2: Database Performance
- [ ] Add indices for common queries
- [ ] Benchmark before/after
- [ ] Document performance improvements

**SQL to add:**
```sql
CREATE INDEX idx_notes_file_path ON notes(file_path);
CREATE INDEX idx_notes_ast_node_id ON notes(ast_node_id);
CREATE INDEX idx_note_links_source ON note_links(source_note_id);
CREATE INDEX idx_note_links_target ON note_links(target_note_id);
CREATE INDEX idx_tags_path ON tags(path);
```

#### 6.1.3: Strict TypeScript
- [ ] Re-enable noUnusedLocals
- [ ] Re-enable noUnusedParameters
- [ ] Fix all type warnings
- [ ] Add stricter type checking

**Files:**
- packages/ui-v2/tsconfig.json

#### 6.1.4: Desktop Integration Files
- [ ] Create .desktop file for Linux
- [ ] Add to Linux distribution
- [ ] Document installation

**Files:**
- deployment/hemis.desktop

#### 6.1.5: Makefile Enhancements
- [ ] Add `make watch` - watch mode with auto-rebuild
- [ ] Add `make repl` - REPL connected to server
- [ ] Add `make coverage` - test coverage report

### 6.2: Error Handling & Recovery (Week 1-2)

**Goal:** Production-grade error handling

#### 6.2.1: Structured Error Responses
- [ ] Define error code constants
- [ ] Create error response formatter
- [ ] Add user-friendly error messages
- [ ] Implement error logging

**Files:**
```
packages/backend-v2/src/core/errors.lisp (new)
```

**Error codes:**
- 1000-1999: Database errors
- 2000-2999: API errors
- 3000-3999: AST parsing errors
- 4000-4999: File system errors
- 5000-5999: Validation errors

#### 6.2.2: Retry Logic
- [ ] Add exponential backoff
- [ ] Implement retry for transient failures
- [ ] Add circuit breaker pattern
- [ ] Configure retry limits

**Files:**
```
packages/backend-v2/src/core/retry.lisp (new)
```

#### 6.2.3: Enhanced HTTP Error Handling
- [ ] Return proper HTTP status codes
- [ ] Add error context to responses
- [ ] Implement error middleware
- [ ] Add request ID tracking

**Files:**
- packages/backend-v2/src/api/http-server.lisp (update)

### 6.3: Logging & Observability (Week 2)

**Goal:** Production-ready logging and monitoring

#### 6.3.1: Structured Logging
- [ ] Implement log levels (DEBUG, INFO, WARN, ERROR, FATAL)
- [ ] Add structured logging with JSON format
- [ ] Implement log rotation
- [ ] Add module-specific loggers

**Files:**
```
packages/backend-v2/src/logging/logger.lisp (new)
packages/backend-v2/src/logging/formatters.lisp (new)
packages/backend-v2/src/logging/handlers.lisp (new)
```

#### 6.3.2: Log Management
- [ ] Create log directory structure
- [ ] Implement log rotation (daily, size-based)
- [ ] Add log retention policy
- [ ] Configure separate log files (access, error, app)

**Log structure:**
```
~/.hemis/logs/
├── access.log
├── error.log
├── app.log
└── archive/
    ├── access-2025-11-17.log.gz
    └── error-2025-11-17.log.gz
```

#### 6.3.3: Request/Response Logging
- [ ] Log all API requests
- [ ] Log response times
- [ ] Log errors with context
- [ ] Add request ID for tracing

## Phase 7: Tree-sitter Integration (Week 2-3)

**Goal:** Replace regex-based parsing with proper tree-sitter

### 7.1: Tree-sitter Setup
- [ ] Research Common Lisp tree-sitter bindings
- [ ] Install cl-tree-sitter or create FFI bindings
- [ ] Add to ASDF system dependencies
- [ ] Add language grammars to distribution

### 7.2: Parser Implementation
- [ ] Replace packages/backend-v2/src/ast/parser.lisp
- [ ] Implement tree-sitter-based parsing
- [ ] Support multiple languages (JS, TS, Python, Go, Rust, Lisp)
- [ ] Add incremental parsing support

### 7.3: AST Node Tracking
- [ ] Update AST node structure
- [ ] Improve change detection
- [ ] Add node position tracking
- [ ] Implement efficient re-parsing

### 7.4: Testing
- [ ] Add tests for each language
- [ ] Test incremental parsing
- [ ] Benchmark performance vs regex
- [ ] Test AST node re-attachment

**Files:**
```
packages/backend-v2/src/ast/parser.lisp (replace)
packages/backend-v2/src/ast/tree-sitter.lisp (new)
packages/backend-v2/src/ast/languages/ (new directory)
packages/backend-v2/tests/test-tree-sitter.lisp (new)
```

## Phase 8: Configuration Management (Week 3)

**Goal:** Flexible, user-friendly configuration

### 8.1: Configuration File Support
- [ ] Implement TOML parser or use library
- [ ] Define configuration schema
- [ ] Add config file locations (~/.config/hemis/, /etc/hemis/)
- [ ] Implement config merging (system → user → env vars)

**Config locations (in priority order):**
1. Environment variables (highest priority)
2. ~/.config/hemis/config.toml (user config)
3. /etc/hemis/config.toml (system config)
4. Built-in defaults (lowest priority)

### 8.2: Configuration Schema
```toml
[server]
port = 7777
host = "localhost"
max_connections = 100

[database]
path = "~/.hemis/hemis.db"
backup_interval = 3600  # seconds
backup_count = 7        # keep 7 backups

[logging]
level = "info"
file = "~/.hemis/logs/hemis.log"
max_size = "10MB"
max_age = 7  # days

[ui]
theme = "dark"
monaco_theme = "vs-dark"
font_size = 14

[performance]
cache_size = 1000
parse_timeout = 5000  # ms
```

### 8.3: Configuration Management
- [ ] Create config module
- [ ] Add config validation
- [ ] Implement hot reload
- [ ] Add CLI for config management

**Files:**
```
packages/backend-v2/src/config/manager.lisp (new)
packages/backend-v2/src/config/schema.lisp (new)
packages/backend-v2/src/config/validator.lisp (new)
```

## Phase 9: Distribution Packaging (Week 3-4)

**Goal:** Professional distribution across platforms

### 9.1: macOS Distribution
- [ ] Create DMG installer
- [ ] Add background image
- [ ] Add Applications symlink
- [ ] Test installation flow

**Files:**
```
scripts/create-dmg.sh (new)
resources/dmg-background.png (new)
```

**Makefile targets:**
```bash
make dmg              # Create DMG installer
make dmg-notarized    # Create and notarize DMG
```

### 9.2: Linux Packages

#### Debian/Ubuntu (.deb)
- [ ] Create debian/ directory structure
- [ ] Write control file
- [ ] Add postinst/postrm scripts
- [ ] Build .deb package

**Files:**
```
deployment/debian/control
deployment/debian/postinst
deployment/debian/postrm
deployment/debian/hemis.service
scripts/build-deb.sh (new)
```

#### Fedora/RHEL (.rpm)
- [ ] Create .spec file
- [ ] Build RPM package
- [ ] Test on Fedora/CentOS

**Files:**
```
deployment/hemis.spec (new)
scripts/build-rpm.sh (new)
```

#### AppImage
- [ ] Create AppImage recipe
- [ ] Build universal Linux binary
- [ ] Test on multiple distributions

**Files:**
```
deployment/AppImageBuilder.yml (new)
scripts/build-appimage.sh (new)
```

### 9.3: Package Distribution
- [ ] Set up GitHub Releases
- [ ] Add automatic release notes
- [ ] Document installation for each format
- [ ] Add checksums for verification

## Phase 10: Performance Optimizations (Week 4)

**Goal:** Optimize for production use

### 10.1: Database Optimizations
- [x] Add indices (from Phase 6.1.2)
- [ ] Implement connection pooling
- [ ] Add query caching
- [ ] Optimize FTS5 queries

### 10.2: Caching Layer
- [ ] Implement LRU cache
- [ ] Cache parsed ASTs
- [ ] Cache search results
- [ ] Cache tag hierarchies
- [ ] Add cache statistics

**Files:**
```
packages/backend-v2/src/cache/lru.lisp (new)
packages/backend-v2/src/cache/manager.lisp (new)
```

### 10.3: Backend Optimizations
- [ ] Profile hot paths
- [ ] Optimize JSON serialization
- [ ] Reduce allocations
- [ ] Add pooling for frequently allocated objects

### 10.4: Frontend Optimizations
- [ ] Code splitting
- [ ] Lazy loading for components
- [ ] Optimize bundle size
- [ ] Add service worker for caching

## Phase 11: Security Enhancements (Week 5)

**Goal:** Production-ready security

### 11.1: Input Validation
- [ ] Validate all API inputs
- [ ] Add input sanitization
- [ ] Implement request size limits
- [ ] Add rate limiting per endpoint

**Files:**
```
packages/backend-v2/src/security/validation.lisp (new)
packages/backend-v2/src/security/rate-limiting.lisp (new)
```

### 11.2: Content Security
- [ ] Add Content Security Policy headers
- [ ] Implement XSS prevention
- [ ] Add SQL injection tests (verify parameterized queries)
- [ ] Review path traversal prevention

### 11.3: HTTPS Support
- [ ] Add HTTPS support option
- [ ] Generate self-signed certificates
- [ ] Document certificate setup
- [ ] Add certificate validation

## Phase 12: Developer Experience (Week 5-6)

**Goal:** Make development easier and more productive

### 12.1: Development Tools
- [ ] Add `make watch` with auto-rebuild
- [ ] Add `make repl` for interactive development
- [ ] Add `make debug` with debugger
- [ ] Add `make profile` for performance profiling

### 12.2: Hot Reload
- [ ] Implement backend hot reload via REPL
- [ ] Document SLIME/SLY setup
- [ ] Add development overlay
- [ ] Add error overlay in UI

### 12.3: API Documentation
- [ ] Generate API documentation from code
- [ ] Create interactive API playground
- [ ] Add request/response examples
- [ ] Document all endpoints

**Files:**
```
docs/API_REFERENCE.md (new)
packages/ui-v2/src/components/ApiPlayground.tsx (new)
```

### 12.4: Code Quality
- [ ] Add sblint for Common Lisp linting
- [ ] Add ESLint configuration
- [ ] Add Prettier for formatting
- [ ] Add pre-commit hooks

**Files:**
```
.sblintrc (new)
.eslintrc.json (new)
.prettierrc (new)
.pre-commit-config.yaml (new)
```

## Phase 13: UI/UX Improvements (Week 6)

**Goal:** Better user experience

### 13.1: Keyboard Shortcuts
- [ ] Implement command palette (Ctrl+K)
- [ ] Add shortcuts for common actions
- [ ] Document keyboard shortcuts
- [ ] Add shortcuts overlay (?)

### 13.2: Theme Support
- [ ] Add dark/light theme toggle
- [ ] Implement custom color schemes
- [ ] Add theme persistence
- [ ] Match system theme

### 13.3: Editor Enhancements
- [ ] Add split panes
- [ ] Add multiple tabs
- [ ] Add breadcrumb navigation
- [ ] Add minimap
- [ ] Improve search highlighting

### 13.4: Note Improvements
- [ ] Add note preview on hover
- [ ] Improve note colors
- [ ] Add drag-and-drop
- [ ] Add note templates

## Phase 14: Documentation & Testing (Week 7)

**Goal:** Complete documentation and testing

### 14.1: Documentation
- [ ] Create CONTRIBUTING.md
- [ ] Create ARCHITECTURE.md
- [ ] Update API_REFERENCE.md
- [ ] Create TROUBLESHOOTING.md
- [ ] Create PERFORMANCE.md
- [ ] Create SECURITY.md

### 14.2: Testing
- [ ] Add E2E tests
- [ ] Add performance tests
- [ ] Add security tests
- [ ] Improve test coverage to 80%+

### 14.3: CI/CD
- [ ] Set up GitHub Actions
- [ ] Add automated testing
- [ ] Add automated builds
- [ ] Add automated releases

## Phase 15: Backup & Data Safety (Week 8)

**Goal:** Protect user data

### 15.1: Backup System
- [ ] Implement automatic backups
- [ ] Add backup scheduling
- [ ] Add backup compression
- [ ] Add backup restoration

### 15.2: Export/Import
- [ ] Export to Markdown
- [ ] Export to JSON
- [ ] Import from Markdown
- [ ] Import from other formats

### 15.3: Sync Support
- [ ] Git-based sync
- [ ] Conflict resolution
- [ ] Sync status UI
- [ ] Document sync workflow

## Implementation Schedule

### Week 1: Quick Wins + Error Handling
- Icons, database indices, strict TypeScript
- Error handling and recovery
- Desktop integration files

### Week 2: Logging + Tree-sitter Start
- Structured logging
- Log management
- Begin tree-sitter integration

### Week 3: Tree-sitter + Configuration
- Complete tree-sitter integration
- Configuration management
- Begin distribution packaging

### Week 4: Distribution + Performance
- DMG, DEB, AppImage
- Performance optimizations
- Caching layer

### Week 5: Security + DevEx
- Security enhancements
- Developer experience tools
- Code quality improvements

### Week 6: UI/UX + Testing
- UI/UX improvements
- Documentation updates
- Testing improvements

### Week 7: Testing + CI/CD
- Complete test coverage
- Set up CI/CD
- Security auditing

### Week 8: Backup + Polish
- Backup system
- Export/import
- Final polish and bug fixes

## Success Criteria

- [ ] All high-priority items complete
- [ ] Tree-sitter integration working
- [ ] Professional distribution packages
- [ ] 80%+ test coverage
- [ ] Complete documentation
- [ ] Production-ready security
- [ ] Excellent developer experience

## Tracking

Progress tracked in:
- This document (IMPROVEMENTS_PLAN.md)
- SESSION_CONTEXT.md (session updates)
- Git commits (incremental progress)
- TodoWrite tool (daily tasks)

## Notes

- Focus on incremental commits
- Test each change thoroughly
- Document as we go
- Keep backwards compatibility where possible
- Get user feedback early and often
