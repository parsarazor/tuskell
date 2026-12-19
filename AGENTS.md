# AGENTS.md

Guide for coding agents working in `parsarazor/tuskell` — a standalone Haskell compiler and interactive engine for Theory of Computation (following Sipser) with zero external Hackage dependencies.

## Build, Test, Lint, and Example Commands

There is no separate linter or formatter configuration (no `hlint` or formatter config). Compiler hygiene is enforced with GHC `-Wall -Werror`.

### Makefile (primary workflow in CI)

```bash
make build      # builds build/tuskell with -O2 -Wall -Werror -isrc
make test       # builds and runs build/tuskell-test with -Wall -Werror -isrc
make examples   # runs 4 positive examples and verifies 7 expected errors in ch5_ch7_undecidability_errors.tsk
make install    # installs build/tuskell to $(PREFIX)/bin/tuskell (default PREFIX=/usr/local)
make clean      # removes build/ and out/
```

### Cabal (also run in CI; no `cabal.project` is present)

```bash
cabal build all --ghc-options=-Werror
cabal test all --test-show-details=direct --ghc-options=-Werror
```

### Direct GHC (used on Windows and in `release.yml`)

```bash
mkdir -p build/obj build/test-obj
ghc --make -O2 -Wall -Werror -isrc -outputdir build/obj app/Main.hs -o build/tuskell
ghc --make -Wall -Werror -isrc -outputdir build/test-obj test/TestMain.hs -o build/tuskell-test
./build/tuskell-test
```

### Docker (build and smoke test; fallback when GHC/Cabal are not installed)

```bash
docker build -t tuskell .
mkdir -p docker-out
docker run --rm -v "$PWD/docker-out:/out" tuskell examples/sipser_full_tour.tsk --out /out
test -f docker-out/ch3_tm_aabbcc.log
test -f docker-out/AnBnCn_profile.log
docker run --rm tuskell --help
```

Remove `docker-out/` after running the smoke test so untracked artifacts are not left behind.

## Code Layout

```text
app/Main.hs          CLI entry point (REPL, single-file, new/run/check/test/watch, flags)
src/                 16 exposed library modules (see tuskell.cabal)
test/TestMain.hs     Standalone regression & theory test suite (62 checks)
examples/            Sample .tsk programs run by make examples / CI / release verification
editors/             Declarative editor integrations (no LSP or runtime JS/Rust)
tuskell.cabal        Package metadata, boot-library bounds, explicit exposed-modules list
Makefile             Primary build, test, example, install, and clean targets
Dockerfile           haskell:9.10-slim-bookworm image with Graphviz and prebuilt binary
.github/workflows/   ci.yml and release.yml
```

### Compiler & Library Modules (`src/`)

- **Pipeline & shared types:** `AST.hs`, `Lexer.hs`, `Parser.hs`, `Semantic.hs` (static type, alphabet, closure, and undecidability checks), `Eval.hs` (evaluator, runtime environment, output path routing)
- **Theory engines:** `Automata.hs` (`DFA`/`NFA`/`Mealy`, determinization, minimization, equivalence, emptiness, subset, infiniteness), `Regex.hs` (parsing, `regexToNFA`, `dfaToRegex`), `CFG.hs` (`toCNF`, `cykParse`, `cfgToPDA`, `cfgIsEmpty`), `PDA.hs` (`runPDA`), `TM.hs` (`runTM`, `runTMProfile`, `renderTape`), `Decide.hs` (`solvePCP`, `solveSAT`, `verifySAT`, `reduceSATToClique`)
- **Output & tooling:** `Dot.hs` (DOT generation and `exportGraph`), `Trace.hs` (trace/profile/solver log formatters), `Project.hs` (project scaffolding, `tuskell.toml`, import resolution, `runProject`, `testProject`), `Repl.hs` (interactive REPL), `Watch.hs` (`watchFile` diagnostic loop)

### Example Programs (`examples/`)

- `ch1_times3.tsk` — Mealy multipliers (`3x` and `9x`)
- `ch2_cfg_pda.tsk` — CFG, CNF conversion, CYK parse tree, and `to_pda`
- `ch3_turing_and_complexity.tsk` — TM for `{ a^n b^n c^n }` and Time/Space profiler
- `ch5_ch7_undecidability_errors.tsk` — intentional negative demo for `--check-only` (must emit 7 `[ERROR]` diagnostics)
- `sipser_full_tour.tsk` — combined tour covering Sipser Ch. 1, 2, 3, 4, 5, and 7

### Editor Integrations (`editors/`)

- `vscode/` — TextMate grammar, language config, and snippets
- `zed/` — declarative Zed extension config, queries, and snippets
- `tree-sitter-tuskell/` — grammar authored directly as `src/grammar.json` with generated parser files
- `tasks/` — VS Code background task configuration for `tuskell watch`

## Conventions

- **Language & toolchain versions:** `default-language: Haskell2010` in `tuskell.cabal`. CI tests GHC `9.6` and `9.10` with Cabal `3.12`; `Dockerfile` uses `haskell:9.10-slim-bookworm`; `release.yml` uses GHC `9.10` and Cabal `3.12`.
- **Zero external Hackage dependencies:** rely only on the boot libraries in `tuskell.cabal` (`base >= 4.13 && < 5`, `containers >= 0.6`, `directory >= 1.3`, `filepath >= 1.4`, `process >= 1.6`, `time >= 1.8`) so `Makefile`, direct `ghc --make`, `Dockerfile`, and `cabal` all build cleanly without Hackage downloads.
- **Warnings as errors:** `tuskell.cabal` sets `-Wall`; `Makefile`, `Dockerfile`, `release.yml`, and CI Cabal commands add `-Werror`. Keep all changes warning-free under `-Wall -Werror`.
- **Explicit module list:** `tuskell.cabal` enumerates every `src/*.hs` module under `exposed-modules`, while `Makefile` globs `src/*.hs app/Main.hs`. Update `tuskell.cabal` whenever adding or removing a module in `src/`.
- **Testing pattern:** `test/TestMain.hs` is a standalone `exitcode-stdio-1.0` program (no HSpec/Tasty). Register new tests as `(String, IO TestResult)` entries in `runTests` (`type TestResult = Either String ()`) using `assertBool`, `assertEq`, and `checkSource` (`tokenize` -> `parseProgram` -> `checkProgram`). `main` sets UTF-8 locale and filesystem encoding. Existing tests check `.dot` outputs rather than `.png` images.
- **Commit style:** recent non-merge commits mix short conventional prefixes (`fix: ...`, `fix(project): ...`) with concise imperative subjects (e.g., `Force only new REPL bindings`, `Avoid reforcing REPL session logs`). PRs merge with GitHub merge commits.

## Gotchas and Prerequisites

- **Graphviz (`dot`):** Installed in CI and `Dockerfile` for `.png` rendering. In `src/Dot.hs`, `exportGraph` writes the `.dot` file first and calls `dot -Tpng` best-effort: if `dot` is missing or fails, it returns `Left` with a message rather than throwing. `test/TestMain.hs` passes without Graphviz (`release.yml` runs it without installing Graphviz).
- **GHC / Cabal prerequisites & Docker fallback:** Native builds need GHC (`9.6` or `9.10`; plus Cabal `3.12` for Cabal commands). On dynamic-only GHC installs (e.g., Arch Linux without `ghc-static`), `Makefile` detects `Prelude.dyn_hi` without `Prelude.hi` and adds `-dynamic` automatically. If GHC/Cabal are unavailable locally, use the Docker workflow above (note that the first `docker build` pulls `haskell:9.10-slim-bookworm`).
- **Negative example invariant:** `examples/ch5_ch7_undecidability_errors.tsk` must exit nonzero under `--check-only` with 7 `[ERROR]` diagnostics matching the substrings checked by `make examples` in `Makefile`. Do not modify it to pass static checks.
- **Release workflow (`.github/workflows/release.yml`):** Builds cross-platform binaries (`linux-x86_64`, `macos-arm64`, `windows-x86_64`) on `pull_request` for `app/**`, `src/**`, `test/**`, `examples/**`, `README.md`, `LICENSE`, `tuskell.cabal`, and `.github/workflows/release.yml`, on `workflow_dispatch`, and creates a draft release on tag pushes matching `v[0-9]*` (tag must match `v<version>` from `tuskell.cabal`). **Never dispatch `release.yml` or push release tags without explicit maintainer approval.**
- **Exact CI check names** (`.github/workflows/ci.yml`):
  - `build-and-test (9.6)`
  - `build-and-test (9.10)`
  - `docker-build`
