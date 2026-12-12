# VS Code on-save diagnostics for `.tsk` files (no extensions required)

VS Code tasks cannot trigger automatically on save, and this intentionally is
**not** a full LSP. Instead, Tuskell ships a lightweight watch mode in the CLI
itself: a background task re-runs the static checker whenever the watched file
— or any file in its transitive import closure — is saved. Diagnostics flow
into the VS Code *Problems* panel through a standard problem matcher, and are
cleared automatically on the next clean check.

Nothing to install beyond a `tuskell` binary: no JavaScript/TypeScript, no
VS Code extension, no extra Haskell dependencies (the `time` package used
internally is a boot library that ships with GHC itself).

## How it works

- `tuskell watch <file.tsk>` performs the same lexer, parser, semantic, type
  and undecidability checks as `--check-only`. **It never executes the
  program**: no machines are run, no assertions evaluated, no `.log`/`.dot`/`.png`
  output is produced.
- Dependencies are discovered by the compiler's real import resolver, so
  exactly the files the language semantics considers are tracked — however
  the import is written (whitespace variations, escapes, nested relative
  paths). Imports of files that don't exist yet are tracked too: creating
  the missing file is detected and triggers a recheck (missing-import
  recovery), as does editing any tracked file.
- It polls (every 300 ms) the modification times of those source files only —
  compiler output under `out/` is never watched, so generated artifacts
  cannot trigger recheck loops. Modification times are recorded before each
  file is read during a check round. Note that detection relies on mtimes:
  a write that preserves the modification time cannot be detected.
- Each round is bracketed by marker lines (`>>> tuskell watch: checking` /
  `<<< tuskell watch: check complete`). VS Code uses these to clear the
  previous round's diagnostics, so a successful check clears the Problems
  panel entries for the file (clear-on-success).
- Paths in diagnostics are absolute, so clicking a problem jumps to the exact
  file, line and column — including errors inside imported files.

## Setup

1. Build or install `tuskell` so it is on your `PATH`
   (`make build` produces `build/tuskell`; `sudo make install` puts it in
   `/usr/local/bin`). Alternatively, replace `"command": "tuskell"` in the
   task with an absolute path to the binary. The task uses
   `"type": "process"`, so the binary is executed directly without a shell
   and paths with spaces are safe.
2. Copy [`tasks.json`](./tasks.json) into your project's `.vscode/tasks.json`
   (or merge the single task into your existing file).
3. Open the `.tsk` file you want checked, then run
   **Terminal → Run Task… → "tuskell: watch current file"**.
   The task watches the file that is open when you start it (`${file}`).
   VS Code runs only one instance of a task at a time; to watch a different
   entry file, terminate the task and start it again with that file open
   (**Terminal → Terminate Task…**).
4. Save (`Ctrl+S`) any watched file. Within a fraction of a second the task
   re-checks and the Problems panel updates.

## Notes and limitations

- One task instance watches one entry file and its imports. Editing a file
  outside the import closure of the watched entry does not trigger anything,
  by design.
- Diagnostics carry `[ERROR]`/`[WARN]` severity; import/lexer/syntax errors
  (which are always errors) carry no tag and are treated as errors.
- Because watching is opt-in and editor-triggered, plain CLI usage
  (`tuskell check`, `tuskell run`, the REPL) is unchanged.
