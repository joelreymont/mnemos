# Contributing to Hemis

Thank you for your interest in contributing to Hemis! This document provides guidelines and instructions for contributing.

## Table of Contents

- [Code of Conduct](#code-of-conduct)
- [Getting Started](#getting-started)
- [Development Workflow](#development-workflow)
- [Pull Request Process](#pull-request-process)
- [Coding Standards](#coding-standards)
- [Testing Guidelines](#testing-guidelines)
- [Documentation](#documentation)

## Code of Conduct

- Be respectful and inclusive
- Focus on constructive feedback
- Help others learn and grow
- Maintain a positive community

## Getting Started

### Prerequisites

1. **Required Tools:**
   - SBCL 2.2.9+ ([installation guide](http://www.sbcl.org/))
   - Quicklisp ([installation guide](https://www.quicklisp.org/beta/))
   - Node.js 18+ and npm
   - Git

2. **Optional (for macOS distribution):**
   - Apple Developer Account
   - Xcode Command Line Tools

### Initial Setup

```bash
# Fork and clone the repository
git clone https://github.com/YOUR_USERNAME/hemis.git
cd hemis

# Add upstream remote
git remote add upstream https://github.com/ORIGINAL_OWNER/hemis.git

# Install dependencies
make install-frontend
make install-backend  # Requires Quicklisp

# Verify setup
make quick-test
```

### Development Environment

Start the development environment:

```bash
make develop
```

This starts:
- Backend server on http://localhost:7777
- Frontend dev server on http://localhost:3000

Press `Ctrl+C` to stop both servers.

## Development Workflow

### 1. Create a Feature Branch

```bash
git checkout -b feature/your-feature-name
```

Use prefixes:
- `feature/` - New features
- `fix/` - Bug fixes
- `docs/` - Documentation updates
- `refactor/` - Code refactoring
- `test/` - Test additions/improvements

### 2. Make Changes

- Write clear, focused commits
- Follow coding standards (see below)
- Add tests for new features
- Update documentation as needed

### 3. Test Your Changes

```bash
# Run quick validation
make quick-test

# Run full test suite
make test

# Run specific tests
make test-backend
make test-frontend
make test-api
```

### 4. Commit Your Changes

```bash
git add .
git commit -m "Clear description of changes"
```

**Commit Message Format:**

```
<type>: <subject>

<body>

<footer>
```

**Types:**
- `feat`: New feature
- `fix`: Bug fix
- `docs`: Documentation only
- `style`: Code style changes (formatting, etc.)
- `refactor`: Code refactoring
- `test`: Test additions/improvements
- `chore`: Build process, tooling, etc.

**Example:**

```
feat: Add AST node caching for improved performance

Implement LRU cache for parsed AST nodes to reduce
repeated parsing overhead. Cache size is configurable
via HEMIS_AST_CACHE_SIZE environment variable.

- Add cache module with LRU eviction
- Update parser to use cache
- Add configuration option
- Add tests for cache behavior

Closes #123
```

### 5. Keep Your Branch Updated

```bash
git fetch upstream
git rebase upstream/main
```

### 6. Push and Create Pull Request

```bash
git push origin feature/your-feature-name
```

Then create a Pull Request on GitHub.

## Pull Request Process

### Before Submitting

- [ ] Code follows project style guidelines
- [ ] All tests pass (`make test`)
- [ ] New tests added for new features
- [ ] Documentation updated
- [ ] Commits are clear and logical
- [ ] Branch is up to date with `main`

### PR Description Template

```markdown
## Description
Brief description of the changes.

## Type of Change
- [ ] Bug fix
- [ ] New feature
- [ ] Breaking change
- [ ] Documentation update

## Testing
Describe how you tested these changes.

## Checklist
- [ ] Tests pass
- [ ] Documentation updated
- [ ] Code follows style guidelines
- [ ] Commits are clean and logical

## Related Issues
Closes #XXX
```

### Review Process

1. **Automated Checks:** CI/CD runs tests
2. **Code Review:** Maintainer reviews code
3. **Feedback:** Address review comments
4. **Approval:** Once approved, PR will be merged

## Coding Standards

### Common Lisp (Backend)

**Style:**
- Use lowercase for symbols, hyphen-separated words
- Indent with 2 spaces
- Descriptive function and variable names
- Docstrings for all public functions

**Example:**

```lisp
(defun calculate-note-score (note keywords)
  "Calculate relevance score for a note based on keywords.

Parameters:
  note - The note object
  keywords - List of search keywords

Returns:
  Integer score (higher = more relevant)"
  (let ((title-matches (count-keyword-matches (note-title note) keywords))
        (content-matches (count-keyword-matches (note-content note) keywords)))
    (+ (* title-matches 2) content-matches)))
```

**Best Practices:**
- Use `defpackage` and `in-package` properly
- Export only public API
- Handle errors with conditions
- Use `with-*` macros for resource management
- Document complex algorithms

### TypeScript/React (Frontend)

**Style:**
- Use TypeScript strict mode
- Functional components with hooks
- Named exports for components
- PascalCase for components, camelCase for functions

**Example:**

```typescript
interface NoteCardProps {
  note: Note;
  onEdit: (note: Note) => void;
  onDelete: (id: number) => void;
}

export function NoteCard({ note, onEdit, onDelete }: NoteCardProps) {
  const handleEdit = useCallback(() => {
    onEdit(note);
  }, [note, onEdit]);

  return (
    <Card className="note-card">
      <CardHeader>
        <CardTitle>{note.title}</CardTitle>
      </CardHeader>
      <CardContent>
        <p>{note.content.substring(0, 200)}</p>
      </CardContent>
    </Card>
  );
}
```

**Best Practices:**
- Define proper TypeScript interfaces
- Use hooks correctly (dependencies)
- Avoid prop drilling (use context/state management)
- Optimize re-renders with `memo`, `useCallback`, `useMemo`
- Accessibility: semantic HTML, ARIA labels

### General Guidelines

- **DRY:** Don't Repeat Yourself
- **KISS:** Keep It Simple, Stupid
- **YAGNI:** You Aren't Gonna Need It
- **Comments:** Explain *why*, not *what*
- **Naming:** Clear, descriptive names
- **Functions:** Small, focused, single responsibility
- **Error Handling:** Graceful degradation

## Testing Guidelines

### Backend Tests

Located in: `packages/backend-v2/tests/`

```lisp
(test test-create-note
  "Test note creation"
  (with-test-database ()
    (let ((note (create-note "Test Title" "Test Content")))
      (is (not (null note)))
      (is (string= (note-title note) "Test Title"))
      (is (string= (note-content note) "Test Content")))))
```

**Guidelines:**
- One test file per module
- Descriptive test names
- Use `with-test-database` for isolated tests
- Test edge cases and error conditions
- Aim for >80% code coverage

### Frontend Tests

Use Playwright for E2E tests:

```typescript
test('should create a new note', async ({ page }) => {
  await page.goto('http://localhost:3000');
  await page.click('[data-testid="new-note-button"]');
  await page.fill('[data-testid="note-title"]', 'Test Note');
  await page.fill('[data-testid="note-content"]', 'Test Content');
  await page.click('[data-testid="save-note"]');
  await expect(page.locator('.note-card')).toContainText('Test Note');
});
```

### API Integration Tests

Located in: `test-api-integration.sh`

```bash
# Example API test
test_create_note() {
  response=$(curl -s -X POST "$API_URL/api" \
    -H "Content-Type: application/json" \
    -d '{"jsonrpc":"2.0","method":"notes.create","params":{"title":"Test"},"id":1}')

  echo "$response" | grep -q '"result"'
  assert_equals $? 0 "Note creation should succeed"
}
```

## Documentation

### Code Documentation

- **Functions:** Docstrings for all public functions
- **Modules:** Package documentation
- **Complex Logic:** Inline comments explaining why
- **Types:** TypeScript interfaces and types

### User Documentation

Update relevant files when adding features:
- `README.md` - High-level overview
- `GETTING_STARTED_V2.md` - Getting started guide
- `DEVELOPMENT.md` - Development guide
- `README_MACOS_APP.md` / `README_LINUX.md` - Platform guides

### API Documentation

Document all API endpoints:
- Method name
- Parameters
- Return value
- Examples
- Error conditions

## Project Structure

```
hemis/
├── packages/
│   ├── backend-v2/       # Common Lisp backend
│   │   ├── src/
│   │   │   ├── notes/    # Note management
│   │   │   ├── ast/      # AST parsing
│   │   │   ├── tags/     # Tag system
│   │   │   ├── api/      # JSON-RPC API
│   │   │   ├── core/     # Core utilities
│   │   │   └── logging/  # Logging system
│   │   └── tests/        # Backend tests
│   └── ui-v2/            # React frontend
│       ├── src/
│       │   ├── components/
│       │   ├── hooks/
│       │   ├── services/
│       │   └── types/
│       └── tests/        # Frontend tests
├── scripts/              # Build and deployment scripts
├── deployment/           # Deployment files
└── docs/                # Documentation
```

## Getting Help

- **Documentation:** Check the [docs](./docs/) directory
- **Issues:** Search existing [issues](https://github.com/OWNER/hemis/issues)
- **Discussions:** Use [GitHub Discussions](https://github.com/OWNER/hemis/discussions)
- **Questions:** Open a new issue with the `question` label

## Recognition

Contributors will be recognized in:
- Project README
- Release notes
- Contributors list

Thank you for contributing to Hemis! 🚀
