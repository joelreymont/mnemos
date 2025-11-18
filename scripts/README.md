# Hemis Scripts

This directory contains automation scripts for development, testing, and releases.

## Release Automation

### Quick Release (Recommended)

The easiest way to create a release:

```bash
./scripts/quick-release.sh
```

This interactive script will:
- Show current version
- Let you choose release type (patch/minor/major)
- Preview the new version
- Confirm before proceeding
- Run the full release process

### Manual Release

For more control, use the release script directly:

```bash
# Patch release (0.1.0 → 0.1.1)
./scripts/release.sh patch

# Minor release (0.1.0 → 0.2.0)
./scripts/release.sh minor

# Major release (0.1.0 → 1.0.0)
./scripts/release.sh major
```

### Dry Run

Test the release process without making changes:

```bash
DRY_RUN=1 ./scripts/release.sh patch
```

### Skip Tests

Release without running tests (not recommended):

```bash
SKIP_TESTS=1 ./scripts/release.sh patch
```

### Skip Push

Create release commit and tag locally without pushing:

```bash
SKIP_PUSH=1 ./scripts/release.sh patch
```

### GitHub Release

To automatically create a GitHub release, set the `GITHUB_TOKEN` environment variable:

```bash
export GITHUB_TOKEN="your_token_here"
./scripts/release.sh patch
```

## Release Process

The release script performs these steps:

1. **Validates repository state**
   - Checks for clean working tree
   - Verifies branch (main/master/claude/*)
   - Ensures no uncommitted changes

2. **Runs tests** (unless `SKIP_TESTS=1`)
   - Backend tests with SBCL
   - Frontend tests (if implemented)

3. **Determines version**
   - Reads current version from VERSION file
   - Calculates new version based on bump type

4. **Updates version files**
   - VERSION
   - packages/backend-v2/hemis-v2.asd
   - packages/ui-v2/package.json

5. **Generates changelog**
   - Extracts commits since last tag
   - Categorizes by conventional commit type
   - Updates CHANGELOG.md

6. **Creates commit and tag**
   - Stages all version-related files
   - Creates commit: "chore: Release vX.Y.Z"
   - Creates annotated tag: "vX.Y.Z"

7. **Pushes to remote** (unless `SKIP_PUSH=1`)
   - Pushes commit to current branch
   - Pushes tag

8. **Creates GitHub release** (if `GITHUB_TOKEN` set)
   - Extracts changelog section for this version
   - Creates release with notes

## Utility Scripts

### Bump Version

Update version in all files without full release process:

```bash
./scripts/bump-version.sh 1.2.3
```

Updates:
- VERSION
- hemis-v2.asd
- package.json

### Generate Changelog

Generate or update CHANGELOG.md from git commits:

```bash
./scripts/generate-changelog.sh 1.2.3
```

Categorizes commits by type:
- `feat:` → Added
- `fix:` → Fixed
- `refactor:` → Changed
- `perf:` → Performance
- `docs:` → Documentation
- `test:` → Tests

## Git Hooks

### Setup Hooks

Install pre-commit and commit-msg hooks:

```bash
./scripts/setup-hooks.sh
```

This is automatically run by `npm install` in packages/ui-v2.

### Pre-commit Hook

Runs before each commit:
- Lints Common Lisp files (SBCL compilation check)
- Lints TypeScript files (ESLint with auto-fix)
- Type checking (tsc --noEmit)
- Format checking (Prettier)
- Quick tests (only if test files modified)

Skip with:
```bash
git commit --no-verify
```

Skip tests:
```bash
export HEMIS_SKIP_TESTS=1
git commit
```

### Commit Message Hook

Enforces conventional commits format:
```
<type>: <subject>

Types:
  feat:     New feature
  fix:      Bug fix
  docs:     Documentation
  style:    Code style
  refactor: Refactoring
  test:     Tests
  chore:    Maintenance
  perf:     Performance
  ci:       CI/CD
```

Example:
```bash
git commit -m "feat: Add keyboard shortcuts support"
```

## Development Workflow

### Before Committing

1. Make your changes
2. Run pre-commit checks manually (optional):
   ```bash
   ./scripts/pre-commit
   ```
3. Commit with conventional format:
   ```bash
   git commit -m "feat: Add new feature"
   ```

### Creating a Release

1. Ensure all changes are committed and pushed
2. Run quick release:
   ```bash
   ./scripts/quick-release.sh
   ```
3. Select release type
4. Confirm and proceed
5. Release is automatically created and pushed

### Hotfix Release

For urgent bug fixes:

```bash
# On main branch
git checkout -b hotfix/fix-critical-bug

# Make fix
git commit -m "fix: Critical bug fix"

# Push and create PR
git push origin hotfix/fix-critical-bug

# After merge, create patch release
git checkout main
git pull
./scripts/release.sh patch
```

## Troubleshooting

### "Working tree is not clean"

Commit or stash your changes:
```bash
git status
git add .
git commit -m "chore: Prepare for release"
```

### "Tests failed"

Fix the failing tests or skip (not recommended):
```bash
SKIP_TESTS=1 ./scripts/release.sh patch
```

### "Push failed"

Check network connection and permissions:
```bash
git remote -v
git push origin main  # Test manually
```

### "Version format invalid"

Ensure VERSION file contains semantic version:
```bash
echo "0.1.0" > VERSION
```

## Environment Variables

- `DRY_RUN=1` - Preview release without changes
- `SKIP_TESTS=1` - Skip test execution
- `SKIP_PUSH=1` - Don't push to remote
- `HEMIS_SKIP_TESTS=1` - Skip tests in pre-commit hook
- `GITHUB_TOKEN` - GitHub API token for releases

## Best Practices

1. **Use conventional commits** - Enables automatic changelog generation
2. **Test before releasing** - Don't skip tests unless absolutely necessary
3. **Review changelog** - Check generated changelog before pushing
4. **Dry run first** - Test release process with `DRY_RUN=1`
5. **Semantic versioning** - Follow semver principles:
   - Patch: Bug fixes, no API changes
   - Minor: New features, backwards compatible
   - Major: Breaking changes

## References

- [Semantic Versioning](https://semver.org/)
- [Conventional Commits](https://www.conventionalcommits.org/)
- [Keep a Changelog](https://keepachangelog.com/)
