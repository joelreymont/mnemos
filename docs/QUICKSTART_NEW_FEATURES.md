# Quick Start Guide - New Production Features

This guide helps you get started with Hemis's new production-ready features including automated testing, monitoring, release management, plugins, and CI/CD.

## Table of Contents

1. [Pre-commit Hooks](#pre-commit-hooks)
2. [Integration Testing](#integration-testing)
3. [Monitoring & Telemetry](#monitoring--telemetry)
4. [Release Management](#release-management)
5. [Plugin Development](#plugin-development)
6. [CI/CD Pipeline](#cicd-pipeline)

## Pre-commit Hooks

### Setup

Hooks are automatically installed when you run npm install in the UI package:

```bash
cd packages/ui-v2
npm install
```

Or install manually:

```bash
./scripts/setup-hooks.sh
```

### What Gets Checked

Every commit triggers 5 validation stages:

1. **Lisp Compilation** - Verifies backend code compiles
2. **TypeScript Linting** - Runs ESLint with auto-fix
3. **Type Checking** - Validates TypeScript types
4. **Format Checking** - Ensures Prettier formatting
5. **Quick Tests** - Runs tests if test files modified

### Skipping Hooks

For urgent commits (use sparingly):

```bash
# Skip all hooks
git commit --no-verify -m "fix: urgent hotfix"

# Skip only tests
export HEMIS_SKIP_TESTS=1
git commit -m "feat: new feature"
```

### Commit Message Format

All commits must follow conventional commits:

```
<type>: <subject>

Types:
  feat:     New feature
  fix:      Bug fix
  docs:     Documentation
  style:    Code style (no functional changes)
  refactor: Refactoring
  test:     Tests
  chore:    Maintenance
  perf:     Performance improvement
  ci:       CI/CD changes
```

**Examples:**
```bash
git commit -m "feat: add plugin marketplace"
git commit -m "fix: resolve memory leak in cache"
git commit -m "docs: update API documentation"
```

## Integration Testing

### Running Tests

**Backend Integration Tests:**
```bash
cd packages/backend-v2
sbcl --eval "(asdf:test-system :hemis-v2/integration-tests)"
```

**End-to-End Tests:**
```bash
./tests/integration/e2e-tests.sh
```

### Test Coverage

Integration tests cover:
- Server health checks
- Note CRUD operations
- Search functionality
- Rate limiting
- Caching behavior
- Backup and restore
- Import/export

### Writing New Tests

Add tests to `tests/integration/api-tests.lisp`:

```lisp
(test create-custom-test
  "Test description"
  (let ((result (make-json-rpc-request "method.name" params)))
    (is (equal (cdr (assoc :success result)) t))))
```

## Monitoring & Telemetry

### Recording Metrics

**Counter - Track occurrences:**
```lisp
(hemis-v2/monitoring:record-metric "api.requests" 1 :type :counter :labels '(:endpoint "/notes"))
```

**Gauge - Current value:**
```lisp
(hemis-v2/monitoring:record-metric "cache.size" 1024 :type :gauge)
```

**Timing - Duration:**
```lisp
(hemis-v2/monitoring:record-timing "db.query" 45.2 :labels '(:table "notes"))
```

### Performance Macros

**Time a block:**
```lisp
(hemis-v2/monitoring:with-timing ("expensive-operation")
  (perform-expensive-computation))
```

**Track request:**
```lisp
(hemis-v2/monitoring:with-request-tracking ("api.notes.create")
  (create-note ...))
```

### Viewing Metrics

**Get specific metric:**
```lisp
(hemis-v2/monitoring:get-metrics "api.requests")
```

**Aggregate metrics:**
```lisp
(hemis-v2/monitoring:aggregate-metrics "api.requests" :sum)
(hemis-v2/monitoring:aggregate-metrics "db.query" :avg)
```

**Health checks:**
```lisp
(hemis-v2/monitoring:get-health-status)
;; Returns: (:status :healthy :checks ((:database . :healthy) ...))
```

### Custom Health Checks

```lisp
(hemis-v2/monitoring:register-health-check
  :custom-service
  (lambda ()
    (if (service-is-up)
        :healthy
        :unhealthy)))
```

## Release Management

### Quick Release (Interactive)

```bash
./scripts/quick-release.sh
```

Prompts you to select:
- Patch release (0.1.0 → 0.1.1)
- Minor release (0.1.0 → 0.2.0)
- Major release (0.1.0 → 1.0.0)
- Dry run (preview changes)

### Direct Release

```bash
# Patch release (bug fixes)
./scripts/release.sh patch

# Minor release (new features, backwards compatible)
./scripts/release.sh minor

# Major release (breaking changes)
./scripts/release.sh major
```

### Dry Run

Preview what will happen without making changes:

```bash
DRY_RUN=1 ./scripts/release.sh patch
```

### Release Options

```bash
# Skip tests (not recommended)
SKIP_TESTS=1 ./scripts/release.sh patch

# Skip push (create locally only)
SKIP_PUSH=1 ./scripts/release.sh patch

# Create GitHub release
export GITHUB_TOKEN="your_token"
./scripts/release.sh patch
```

### What Happens During a Release

1. Validates repository state (clean tree, correct branch)
2. Runs tests (unless skipped)
3. Calculates new version
4. Updates VERSION, hemis-v2.asd, package.json
5. Generates/updates CHANGELOG.md from commits
6. Creates git commit and tag
7. Pushes to remote
8. Creates GitHub release (if token provided)

### Manual Version Bump

```bash
./scripts/bump-version.sh 1.2.3
```

### Manual Changelog Generation

```bash
./scripts/generate-changelog.sh 1.2.3
```

## Plugin Development

### Creating a Plugin

**Generate template:**
```lisp
(hemis-v2/plugins:create-plugin-template "my-plugin" "plugins/")
```

**Or create manually:**

```lisp
(in-package #:hemis-v2/plugins)

(define-plugin my-plugin
  :version "1.0.0"
  :author "Your Name"
  :description "What this plugin does"

  ;; React to events with hooks
  :hooks ((:after-note-create .
           (on-hook :after-note-create (note-id note-data)
             (plugin-info-log "Note created: ~A" note-id))))

  ;; Add custom commands
  :commands (("my-command" .
              (define-command my-command ()
                "Command description"
                (plugin-info-log "Executing my command")
                t)))

  ;; Configuration
  :config (:enabled t :setting1 "value")

  ;; Lifecycle hooks
  :init (lambda ()
          (plugin-info-log "Plugin initialized"))

  :cleanup (lambda ()
             (plugin-info-log "Plugin cleanup")))
```

### Available Hooks

- `:before-note-create` - Before creating a note
- `:after-note-create` - After creating a note
- `:before-note-update` - Before updating a note
- `:after-note-update` - After updating a note
- `:before-note-delete` - Before deleting a note
- `:after-note-delete` - After deleting a note
- `:ast-element-attached` - When AST element attached
- `:note-search` - Extend search functionality
- `:note-render` - Transform note for display
- `:tag-created` - After tag creation
- `:server-start` - When server starts
- `:server-stop` - When server stops

### Loading Plugins

**Via Lisp:**
```lisp
(hemis-v2/plugins:load-plugin-from-file "plugins/my-plugin.lisp")
(hemis-v2/plugins:enable-plugin 'my-plugin)
```

**Via API:**
```bash
curl -X POST http://localhost:7777/api/v1 \
  -H "Content-Type: application/json" \
  -d '{
    "jsonrpc": "2.0",
    "method": "plugins.load",
    "params": {"filepath": "plugins/my-plugin.lisp"},
    "id": 1
  }'
```

### Plugin API

**Logging:**
```lisp
(plugin-info-log "Info message")
(plugin-warn-log "Warning")
(plugin-error-log "Error")
```

**Data persistence:**
```lisp
(save-plugin-data 'my-plugin 'key data)
(load-plugin-data 'my-plugin 'key default-value)
```

**Configuration:**
```lisp
(get-plugin-config 'my-plugin :setting-name)
(set-plugin-config 'my-plugin :setting-name value)
```

### Example Plugins

Three example plugins are included:

1. **Logger** (`plugins/example-logger.lisp`)
   - Logs all note operations
   - Tracks statistics
   - Commands: `logger:stats`, `logger:clear`

2. **Formatter** (`plugins/example-formatter.lisp`)
   - Auto-formats markdown content
   - Adds timestamps
   - Commands: `format:enable`, `format:disable`, `format:status`

3. **Auto-Tagging** (`plugins/example-tagging.lisp`)
   - Suggests tags based on content
   - Tracks tag usage
   - Commands: `tags:suggest`, `tags:popular`, `tags:add-keyword`

### Managing Plugins via API

**List all plugins:**
```bash
curl -X POST http://localhost:7777/api/v1 \
  -d '{"jsonrpc":"2.0","method":"plugins.list","id":1}'
```

**Get plugin info:**
```bash
curl -X POST http://localhost:7777/api/v1 \
  -d '{"jsonrpc":"2.0","method":"plugins.info","params":{"name":"example-logger"},"id":1}'
```

**Execute command:**
```bash
curl -X POST http://localhost:7777/api/v1 \
  -d '{"jsonrpc":"2.0","method":"plugins.execute","params":{"command":"logger:stats"},"id":1}'
```

## CI/CD Pipeline

### Workflows

Three GitHub Actions workflows are configured:

#### 1. CI Workflow (`.github/workflows/ci.yml`)

**Triggers:** Push or PR to main/master/develop

**Jobs:**
- Lint backend (Common Lisp compilation)
- Lint frontend (ESLint, TypeScript, Prettier)
- Test backend (unit + integration tests)
- Test frontend
- Build backend (executable binary)
- Build frontend (production bundle)

**Artifacts:** Backend binary + frontend dist (7 days retention)

#### 2. Release Workflow (`.github/workflows/release.yml`)

**Triggers:** Tag push matching `v*` (e.g., v1.0.0)

**Jobs:**
- Create GitHub release with changelog
- Build Linux backend binary
- Build macOS backend binary
- Build frontend bundle
- Create source archive
- Upload all as release assets

#### 3. PR Workflow (`.github/workflows/pr.yml`)

**Triggers:** PR opened/updated

**Jobs:**
- Validate PR title (conventional commits)
- Check PR description exists
- Warn on large PRs (>1000 lines)

### Triggering CI

**Push to main:**
```bash
git push origin main
```

**Create a release:**
```bash
# Use release script (recommended)
./scripts/release.sh patch

# Or manual tag
git tag v1.0.0
git push origin v1.0.0
```

### Viewing Results

1. Go to GitHub repository
2. Click "Actions" tab
3. View workflow runs and logs

### Local Testing with act

Install [act](https://github.com/nektos/act):

```bash
# macOS
brew install act

# Linux
curl https://raw.githubusercontent.com/nektos/act/master/install.sh | sudo bash
```

Run workflows locally:

```bash
# Run CI workflow
act push

# Run specific job
act -j lint-backend

# Run PR workflow
act pull_request
```

## Troubleshooting

### Pre-commit Hook Fails

**Issue:** Linting fails
**Solution:** Fix linting errors or run `npm run lint:fix`

**Issue:** Tests fail
**Solution:** Fix tests or temporarily skip: `HEMIS_SKIP_TESTS=1 git commit`

### Release Script Fails

**Issue:** "Working tree is not clean"
**Solution:** Commit or stash changes

**Issue:** Tests fail
**Solution:** Fix tests or skip: `SKIP_TESTS=1 ./scripts/release.sh patch`

### Plugin Won't Load

**Issue:** Syntax error
**Solution:** Test with `sbcl --load plugins/my-plugin.lisp`

**Issue:** Plugin not in list
**Solution:** Check loaded: `(hemis-v2/plugins:list-plugins)`

### CI Workflow Fails

**Issue:** SBCL installation fails
**Solution:** Check SBCL version in workflow, verify download URL

**Issue:** npm install fails
**Solution:** Verify package-lock.json is committed

## Next Steps

- **Explore example plugins** in `plugins/` directory
- **Read documentation** in `scripts/README.md`, `plugins/README.md`, `.github/workflows/README.md`
- **Run tests** to ensure everything works
- **Create your first plugin** using the template generator
- **Set up CI/CD** by pushing to GitHub

## Resources

- [Scripts Documentation](../scripts/README.md)
- [Plugin Development Guide](../plugins/README.md)
- [CI/CD Documentation](../.github/workflows/README.md)
- [CHANGELOG.md](../CHANGELOG.md) - Version history
