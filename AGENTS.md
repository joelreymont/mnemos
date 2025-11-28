The docs describing this app are in hemis-spec/docs

## Development Guidelines

### Git Configuration

Author: `Joel Reymont <18791+joelreymont@users.noreply.github.com>`

### Commits

- One commit per logical feature with its tests
- Short, succinct summaries
- Combine "fixed this" commits with their implementation commits
- No emojis in commits, code, or documentation

### Testing

- Follow existing test infrastructure patterns
- Keep tests short and focused
- Add purpose comment at start, minimize other comments
- No colors or emojis in test output
- Ensure test coverage for new features

### Code Style

- No marketing language; use technical facts
- Avoid words like "comprehensive", "complete", "critical"
- If uncertain, ask for help

### Workflow

- Never ask the user to run tests; run them yourself
- Work continuously without pausing for confirmation unless blocked
- Prioritize optimal/performant solutions even if harder to implement
- Break work into small steps; execute end-to-end
- State assumptions briefly and continue
- Update CONTEXT.md after each major step (not checked into git)
- Do NOT read or update SESSION.md (deprecated, use CONTEXT.md instead)

### Backend Direction (branch `lisp` → moving to Rust)

- Rewrite the Lisp backend in Rust. Keep the Emacs UI and integration tests.
- Use a Cargo workspace with small crates per major feature to speed compilation.
- Use `insta` (cargo-insta) for snapshot testing of Rust code.

### Tools (Lisp/Elisp helpers)

- `scripts/check_parens.py` verifies parenthesis balance for Lisp/Elisp files; use it when editing Lisp code. (Used for emacs/hemis.el)

### Context and Compaction

- Before compaction, append the current session history in markdown to HISTORY.md and snapshot current context to CONTEXT.md
- After compaction, re-read AGENTS.md and CONTEXT.md to restore instructions and context
- Use `hooks/pre-compaction.sh` (stdin or file args) to perform the pre-compaction writes and `hooks/post-compaction.sh` to reload instructions after compaction
