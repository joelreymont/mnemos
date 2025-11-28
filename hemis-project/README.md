# Hemis – Second Brain for Your Codebase

This repo is transitioning from a Common Lisp backend to a Rust backend while keeping the Emacs UI (`../emacs/`). Current state:

- `backend/`: Common Lisp JSON-RPC backend over stdio (notes protocol v2, git-aware notes with stale detection)
- `../emacs/`: Emacs UI client (`hemis.el`) plus Doom module that talks to the backend

Planned Rust layout:

- Cargo workspace at repo root
- Small crates per feature (e.g., notes, index/search, git integration) to keep rebuilds fast
- Snapshot testing with `insta` (cargo-insta)

Until the Rust backend lands, the Lisp entrypoint remains `sbcl --script backend/hemis.lisp`.  
Protocol details: see `../docs/PROTOCOL.md`.
