# Agent Instructions (`cl-LILAC/cl-side2`)

`cl-side2` is the shared pure Common Lisp client library for the SIDE2 protocol used by Generix and LILAC OS tools.

## Engineering Rules

1. **Work in a dedicated git worktree** on a feature branch; never edit directly on `main`.
2. Keep zero external Quicklisp/Qlot dependencies, maintain docstrings on exported symbols, and verify wire compatibility with `cl-LILAC/side2d` and `cl-LILAC/generix`.

## Generix Handbook (Required on Every Change)

Whenever you add, modify, refactor, or remove user-visible behavior, apps, commands, settings, keybindings, Lisp APIs, wire protocols, or host/OS tools:

1. Check drift in the sibling [`cl-LILAC/generix-handbook`](https://github.com/cl-LILAC/generix-handbook) checkout (`make drift`, `make drift-os`, `make drift-repo REPO=<repo>`, or `bin/lilac-handbook which ...`).
2. Update, add, refactor, or remove the affected chapters under `generix-handbook/pages/` (plus `covers`, typed refs, `command-lines.sexp`, and `INVESTIGATIONS.md` when applicable) following `generix-handbook/CONTRIBUTING.md`.
3. Verify with `make test lint` and `make check` (plus the relevant volume/integration tests). Only advance a chapter's `verified` commit after running its checks against that revision.

Use `make drift-repo REPO=cl-side2` in `../generix-handbook` to catch affected chapters under `pages/agents/`.

## Post-Merge Generation Packaging

- Because `cl-side2` is compiled into Tier 1 Generix desktop cores (`--cl-side2-rev`), after merging changes to `main` (and updating the Handbook), automatically prepare and preflight the next Herbarium desktop generation (`gen-NNN`) via `../lilac-os/scripts/lilac-release` (`init`, `build`, `audit`, `verify-workers`, rehearsal, `fixture`, `preflight`), and **ask for explicit operator confirmation before publishing**.
