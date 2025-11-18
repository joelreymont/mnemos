# GitHub Actions Workflows

This directory contains CI/CD workflows for Hemis.

## Workflows

### ci.yml - Continuous Integration

Runs on every push and pull request to main branches.

**Jobs:**
- `lint-backend`: Compile and check Common Lisp code
- `lint-frontend`: ESLint, TypeScript type checking, Prettier format check
- `test-backend`: Run unit and integration tests for backend
- `test-frontend`: Run frontend tests
- `build-backend`: Build executable backend binary
- `build-frontend`: Build production frontend bundle

**Artifacts:**
- Backend binary (7 days retention)
- Frontend dist (7 days retention)

**Triggers:**
- Push to main/master/develop
- Pull requests to main/master/develop

### release.yml - Release Automation

Runs when a version tag is pushed.

**Jobs:**
- `create-release`: Create GitHub release with changelog
- `build-backend-linux`: Build Linux backend binary
- `build-backend-macos`: Build macOS backend binary (future)
- `build-frontend`: Build frontend bundle
- `build-source`: Create source archive

**Artifacts:**
- Backend binaries for Linux/macOS
- Frontend production build
- Source tarball

**Triggers:**
- Push tag matching `v*` (e.g., v1.0.0)

**Usage:**
```bash
# Create release using release script
./scripts/release.sh patch

# Or manually
git tag v1.0.0
git push origin v1.0.0
```

### pr.yml - Pull Request Validation

Runs on pull request events.

**Jobs:**
- `validate`: Check PR title and description format
- `size-check`: Warn on large PRs
- `label-check`: Verify PR has labels
- `conflict-check`: Check for merge conflicts
- `dependency-check`: Detect dependency changes

**Triggers:**
- Pull request opened/updated/reopened

## Setup

### Required Secrets

For full functionality, configure these secrets in repository settings:

- `GITHUB_TOKEN` - Automatically provided by GitHub Actions

### Optional Secrets

- `CODECOV_TOKEN` - For code coverage reporting (future)
- `DOCKER_USERNAME` / `DOCKER_PASSWORD` - For Docker image publishing (future)

## Local Testing

### Test CI Workflow Locally

Using [act](https://github.com/nektos/act):

```bash
# Install act
brew install act  # macOS
# or
curl https://raw.githubusercontent.com/nektos/act/master/install.sh | sudo bash

# Run CI workflow
act push

# Run specific job
act -j lint-backend

# Run PR workflow
act pull_request
```

### Manual Testing

```bash
# Backend lint
cd packages/backend-v2
sbcl --eval "(require :asdf)" --eval "(asdf:load-system :hemis-v2)"

# Frontend lint
cd packages/ui-v2
npm run lint
npm run type-check

# Tests
./scripts/pre-commit
./tests/integration/e2e-tests.sh
```

## Workflow Status Badges

Add to README.md:

```markdown
![CI](https://github.com/joelreymont/hemis/workflows/CI/badge.svg)
![Release](https://github.com/joelreymont/hemis/workflows/Release/badge.svg)
```

## Troubleshooting

### Workflow Fails on SBCL Install

- Check SBCL version in `env.SBCL_VERSION`
- Verify download URL is valid
- Check SourceForge mirror availability

### Frontend Build Fails

- Verify Node version matches local development
- Check for missing dependencies in package-lock.json
- Ensure npm ci (not npm install) is used

### Tests Timeout

- Increase timeout in workflow YAML
- Check for infinite loops or blocking operations
- Review test logs in Actions tab

### Release Asset Upload Fails

- Verify GITHUB_TOKEN has write permissions
- Check asset file paths are correct
- Ensure release was created successfully

## Best Practices

1. **Keep workflows fast**: Parallelize independent jobs
2. **Cache dependencies**: Use actions/cache for npm, Quicklisp
3. **Fail fast**: Set job dependencies with `needs`
4. **Matrix builds**: Test multiple versions (future enhancement)
5. **Conditional steps**: Use `if` conditions to skip unnecessary steps

## Future Enhancements

- [ ] Docker image building and publishing
- [ ] Code coverage reporting with Codecov
- [ ] Performance benchmarking
- [ ] Security scanning with Snyk/Dependabot
- [ ] Multi-platform builds (Windows)
- [ ] Automated dependency updates
- [ ] Deployment to staging/production
- [ ] E2E testing with Playwright
- [ ] Documentation deployment to GitHub Pages

## Resources

- [GitHub Actions Documentation](https://docs.github.com/en/actions)
- [Workflow Syntax](https://docs.github.com/en/actions/reference/workflow-syntax-for-github-actions)
- [Available Actions](https://github.com/marketplace?type=actions)
