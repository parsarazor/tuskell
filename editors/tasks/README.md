# VS Code on-save diagnostics for `.tsk` files (no extensions required)

VS Code tasks cannot trigger automatically on save, and this intentionally is
**not** a full LSP. Instead, Tuskell ships a lightweight watch mode in the CLI
itself: one long-running background task per watched file re-runs the static
checker whenever the file — or any file in its transitive import closure — is
saved. Diagnostics flow into the VS Code *Problems* panel through a standard
problem matcher, and are cleared automatically on the next clean check.

Nothing to install beyond a `tuskell` binary: no JavaScript/TypeScript, no
VS Code extension, no extra Haskell dependencies.

## How it works

- `tuskell watch <file.tsk>` performs the same lexer, parser, semantic, type
  and undecidability checks as `--check-only`. **It never executes the
  program**: no machines are run, no assertions evaluated, no `.log`/`.dot`/`.png`
  output is produced.
- It polls (every 300 ms) the modification times of the entry file plus the
  transitive closure of its `import "..."` statements. Only source files are
  polled — output files under `out/` are never watched, so generated artifacts
  cannot trigger recheck loops.
- Imports are tracked **textually**, so dependencies are still watched while a
  file is temporarily broken mid-edit. Imports of files that don't exist yet
  are tracked too: creating the missing file is detected and triggers a recheck
  (missing-import recovery), as does fixing or deleting an import.
- Each round is bracketed by marker lines (`>>> tuskell watch: checking` /
  `<<< tuskell watch: check complete`). VS Code uses these to clear the
  previous round's diagnostics, so a successful check clears the Problems
  panel entries for the file (clear-on-success).
- Paths in diagnostics are absolute, so clicking a problem jumps to the exact
  file, line and column — including errors inside imported files.

## Setup

1. Build or install `tuskell` so it is on your `PATH`
   (`make build` produces `build/tuskell`; `sudo make install` puts it in
   `/usr/local/bin`). Alternatively, edit `command` in the task to point at
   the binary directly.
2. Copy [`tasks.json`](./tasks.json) into your project's `.vscode/tasks.json`
   (or merge the single task into your existing file).
3. Open the `.tsk` file you want checked, then run
   **Terminal → Run Task… → "tuskell: watch current file"**.
   The task watches the file that is open when you start it (`${file}`);
   start one task per entry file if you work on several.
4. Save (`Ctrl+S`) any watched file. Within a fraction of a second the task
   re-checks and the Problems panel updates. Stop the task from the terminal
   panel or with **Terminal → Terminate Task…**.

## Notes and limitations

- One task instance watches one entry file and its imports. Editing a shared
  imported file re-checks every entry that imports it.
- Because watching is opt-in and editor-triggered, plain CLI usage
  (`tuskell check`, `tuskell run`, the REPL) is unchanged.
- Windows: the regexes above match POSIX absolute paths (`/...`). On Windows
  the binary still works; adjust the first capture group to
  `([a-zA-Z]:[\\\\/][^:]+)` if needed.
- Editing a file *outside* the import closure of the watched entry does not
  trigger anything, by design.
