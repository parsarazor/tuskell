# Tuskell (`tuskell`)

A standalone compiler and interactive engine written in Haskell for **Theory of Computation** (following Michael Sipser's *Introduction to the Theory of Computation*). Write `.tsk` files or use the interactive REPL to build, test, minimize, trace, and visualize DFAs, NFAs, Mealy machines, regular expressions, CFGs, PDAs, Turing machines, PCP, and 3SAT/CLIQUE reductions.

Zero external Hackage dependencies — only `ghc` is required (plus Graphviz `dot` if you want `.png` images in addition to `.dot` files).

---

## Compiler Architecture

```mermaid
flowchart LR
  SRC[".tsk Source / REPL / Project<br/>(Main, Repl, Project)"] --> LEX["1. Lexical Analysis<br/>(Lexer.hs)"]
  LEX --> PARSE["2. Syntax Analysis<br/>(Parser.hs)"]
  PARSE --> SEM["3. Semantic, Type &<br/>Undecidability Analysis<br/>(Semantic.hs)"]
  SEM --> EVAL["4. Lowering & Evaluator<br/>(Eval.hs)"]

  AST["Shared AST<br/>(AST.hs)"] -.-> PARSE
  AST -.-> SEM
  AST -.-> EVAL

  EVAL --> REG["Regular Engines<br/>(Automata, Regex)"]
  EVAL --> CFL["Context-Free Engines<br/>(CFG, PDA)"]
  EVAL --> TMC["TM, Decidability & NP<br/>(TM, Decide)"]
  EVAL --> OUT[("Logs & Diagrams<br/>.log, .dot, .png<br/>(Trace, Dot)")]
```

---

## 1. Install & Build

**VS Code:** [Install highlighting and snippets for `.tsk` files](editors/vscode/README.md).

**Zed:** [Install the Tuskell dev extension](editors/zed/README.md) for highlighting, bracket matching, and snippets.

### Prebuilt binaries

For the **v0.1.0 CLI preview**, download the matching archive and `SHA256SUMS` from [GitHub Releases](https://github.com/parsarazor/tuskell/releases) when available. Until then, [build from source](#build-from-source). No GHC installation is needed to run a binary.

| Platform | Archive | Start the REPL |
|---|---|---|
| Linux x86-64 (Ubuntu 22.04 build) | `tuskell-v0.1.0-linux-x86_64.tar.gz` | `./tuskell` |
| macOS Apple Silicon | `tuskell-v0.1.0-macos-arm64.tar.gz` | `./tuskell` |
| Windows x86-64 | `tuskell-v0.1.0-windows-x86_64.zip` | `.\tuskell.exe` |

Before extracting, compare the archive's digest with its line in `SHA256SUMS`.
Use `sha256sum <archive>` on Linux, `shasum -a 256 <archive>` on macOS,
or `Get-FileHash <archive> -Algorithm SHA256` in PowerShell.
Open a terminal in the extracted folder and check `./tuskell --version`
(`.\tuskell.exe --version` on Windows). It should print `tuskell 0.1.0`.
Include that output and the commit from `REVISION` in [bug reports](https://github.com/parsarazor/tuskell/issues).

Graphviz is optional for PNGs. If your platform has no matching binary, build from source below.

### Try it: debug a binary multiplier

From the extracted folder (or the repository root after `make build`), start the REPL and enter:

```tuskell
import "examples/ch1_times3.tsk"
assert equiv(Times9Min, Times3)
run Times3 "10"
run Times9Min "10"
assert equiv(Times9Min, Times9)
```

The first assertion **should fail**. `Times9` feeds `Times3` into another `Times3` with `>>`, so its minimized form should multiply by nine, not three. Tuskell finds `"10"` as a counterexample. Replay it with the two `run` commands: the outputs are `"11"` and `"10"`. The second bit already differs.

The last assertion checks the correct pair for **all input strings**. To see a complete multiplication, try `trace Times9Min "1010000"`. The bits arrive least significant first: `101` is 5, four trailing zeros flush the carry, and `1011010` is 45. Enter `:quit` to exit.

### Build from source

> **Already have GHC installed?** Skip the OS package-install line below and just run `make build` (or `cabal run tuskell` if you have Cabal).

### Linux (Debian / Ubuntu)
```bash
sudo apt install ghc graphviz make
make build
```

### Linux (Arch)
```bash
sudo pacman -S ghc graphviz make
make build
```
> **Why Arch is special:** Arch's `ghc` package only ships dynamic libraries by default. `Makefile` detects this and passes `-dynamic` automatically. If you run `ghc` manually instead of `make`, pass `-dynamic` or install `sudo pacman -S ghc-static`.

### macOS
```bash
brew install ghc graphviz
make build
```

### After `make build` (Linux / macOS)
`make build` compiles the binary to **`./build/tuskell`** (it is **not** added to your `PATH` automatically):
- Run directly from the repo folder with `./build/tuskell ...`, **or**
- Install it globally once so plain `tuskell` works from anywhere:
  ```bash
  sudo make install   # installs to /usr/local/bin/tuskell
  ```
- Optional checks: `make test` (regression tests) and `make examples` (runs everything in `examples/`).

### Windows (PowerShell — no `make` needed)
1. Install GHC via [GHCup](https://www.haskell.org/ghcup/) (or `winget install Haskell.GHCup`), and optionally Graphviz (`winget install Graphviz.Graphviz`) for PNG diagrams.
2. Build in PowerShell from the repo root:
```powershell
mkdir build\obj -Force
ghc --make -O2 -Wall -Wno-unused-imports -Werror -isrc -outputdir build\obj app\Main.hs -o build\tuskell.exe
```
Run with `.\build\tuskell.exe` (or add the `build\` folder to your Windows `PATH` to run `tuskell` from anywhere).

To run the test suite on Windows:
```powershell
mkdir build\test-obj -Force
ghc --make -Wall -Wno-unused-imports -Werror -isrc -outputdir build\test-obj test\TestMain.hs -o build\tuskell-test.exe
.\build\tuskell-test.exe
```

### Alternative: Docker (Linux / macOS / Windows — no local GHC needed)
Note: the first `docker build` downloads `haskell:9.10-slim-bookworm` (~625 MB).

```bash
# Linux / macOS
docker build -t tuskell .
docker run --rm -v "$PWD/out:/out" tuskell examples/sipser_full_tour.tsk --out /out
docker run --rm -it -v "$PWD/out:/out" tuskell --out /out   # interactive REPL
```

```powershell
# Windows PowerShell
docker build -t tuskell .
docker run --rm -v "${PWD}/out:/out" tuskell examples/sipser_full_tour.tsk --out /out
docker run --rm -it -v "${PWD}/out:/out" tuskell --out /out
```

```cmd
:: Windows Command Prompt (CMD)
docker build -t tuskell .
docker run --rm -v "%cd%/out:/out" tuskell examples/sipser_full_tour.tsk --out /out
docker run --rm -it -v "%cd%/out:/out" tuskell --out /out
```

---

## 2. How to Run Tuskell

Replace `./build/tuskell` with `.\build\tuskell.exe` on Windows (or `tuskell` if installed on `PATH`).

### A. Interactive REPL
```bash
./build/tuskell
```
- Single-line commands (`alphabet`, `let`, `test`, `run`, `assert`, `to_regex`, `draw`, `trace`, `solve`, `reduce`, `profile`) run immediately and print results in the terminal.
- Multi-line definitions (`dfa`, `nfa`, `mealy`, `cfg`, `pda`, `tm`, `pcp`, `sat`) collect lines until you press Enter on a **blank line**.
- Diagrams (`draw`, `trace`, `reduce`) are saved to `out/images/` (`.dot` and `.png`) and logs to `out/logs/`; their file paths are printed in the terminal.
- Built-in commands: `:load <file.tsk>`, `:env`, `:reset`, `:help`, `:quit`.

### B. Structured Project (keeps code, logs, and images separate)
```bash
./build/tuskell new my_automata
./build/tuskell run my_automata     # runs src/main.tsk -> out/logs/ and out/images/
./build/tuskell check my_automata   # static & undecidability checks only
./build/tuskell test my_automata    # runs all tests/*.tsk
```

Layout created by `tuskell new my_automata`:
```text
my_automata/
├── tuskell.toml
├── src/
│   └── main.tsk      # Tuskell source code
├── tests/
│   └── basic.tsk     # Project test files
└── out/
    ├── logs/         # Session, trace, profile, PCP, and SAT logs
    └── images/       # Graphviz .dot and .png diagrams
```

**Using `tuskell test` in CI:** the summary counts files, not assertions. The command exits
zero only if it finds at least one `.tsk` file and every file passes.

| File result | Meaning |
|---|---|
| `PASS` | At least one `assert` or Mealy `test ... -> "output"` ran, all checks passed, and nothing timed out. |
| `FAIL` | An assertion or expected output was wrong. |
| `ERROR` | The file could not compile or run successfully. |
| `INCONCLUSIVE` | A PDA or TM timed out, even if other checks passed. A timeout is **not** rejection. |
| `UNVERIFIED` | No checks ran. Plain `test` and `run` show results but do not verify them. |

For exploration, run a file directly: `tuskell tests/basic.tsk`. A timeout in a plain
`test` or `run` then prints the result without failing the command. An assertion that
times out still exits nonzero.

### C. Single `.tsk` File
```bash
./build/tuskell examples/ch1_times3.tsk --out ./out
./build/tuskell examples/sipser_full_tour.tsk --out ./out
./build/tuskell examples/ch5_ch7_undecidability_errors.tsk --check-only
```
- Single-file mode writes all `.log`, `.dot`, and `.png` files directly into `--out` (default `./out`).
- Flags: `--out <dir>`, `--check-only`, `--dump-tokens`, `--dump-ast`, `--help`.

### D. Editor Watch Mode (on-save diagnostics)
```bash
./build/tuskell watch path/to/main.tsk   # re-checks on every save; never executes
```
`tuskell watch` re-runs the static checks whenever the file or anything in its
transitive import closure changes, printing absolute `path:line:col` diagnostics
bracketed by machine-readable begin/end markers. Diagnostic headers use
one-based lines and UTF-16 columns to match VS Code. VS Code users can wire this
into the Problems panel as a background task — no extension needed; see
[`editors/tasks/`](editors/tasks/README.md).

---

## 3. Tuskell Syntax Guide

Comments start with `//`. Identifiers are case-sensitive; input strings use double quotes `"..."`.

### Alphabets & Imports
```tuskell
import "../src/main.tsk"   // imports definitions (alphabet, machines, let) without running draw/trace/test

alphabet Bin = 0 1
alphabet AB  = a b
```

### Regular Languages: `dfa`, `nfa`, `mealy`, `regex`, and `let`
```tuskell
// DFA: each state lists symbol->target transitions
dfa EvenOnes : Bin
  start accept state q0  0->q0  1->q1
  state q1               0->q1  1->q0

// NFA: comma-separated targets and `eps` transitions
nfa EndsWith01 : Bin
  start state q0   0->q0,q1  1->q0
  state q1         1->q2
  accept state q2

// Mealy transducer: input/output->target, with InputAlphabet -> OutputAlphabet
mealy Times3 : Bin -> Bin
  start state c0   0/0->c0  1/1->c1
  state c1         0/1->c0  1/0->c2
  state c2         0/0->c1  1/1->c2

// Regular expressions & machine algebra
let R      = regex Bin "(0|1)*01"
let D      = minimize(determinize(EndsWith01))
let Both   = D & EvenOnes                // intersection
let Either = D | EvenOnes                // union
let Comp   = !EvenOnes                   // complement
let Seq    = (EvenOnes . D)*             // concatenation + Kleene star
let Times9 = minimize(Times3 >> Times3)  // Mealy composition

to_regex EvenOnes                        // GNFA state elimination -> regex
```

### Context-Free Languages: `cfg` and `pda`
```tuskell
// CFG: `eps` denotes the empty string
cfg AnBn : AB
  S -> a S b | eps

let AnBn_CNF = cnf(AnBn)                 // Chomsky Normal Form
let AnBn_PDA = to_pda(AnBn)              // Sipser Lemma 2.21 CFG -> PDA

// PDA: input,pop/push->target (`eps` for empty input/pop/push)
pda BalancedAB : AB
  start state p0   eps,eps/$->p1
  state p1         a,eps/A->p1  b,A/eps->p2  eps,$/eps->p3
  state p2         b,A/eps->p2  eps,$/eps->p3
  accept state p3
```

### Turing Machines: `tm`
`_` is the blank tape symbol (must not be in the input alphabet). Head directions are `L` (left), `R` (right), `S` (stay). Left moves at cell 0 stay at cell 0 (Sipser's one-way infinite tape).
```tuskell
alphabet ABC = a b c

tm AnBnCn : ABC
  start state q0   a/X,R->q1  Y/Y,R->q4  _/_,R->qacc
  state q1         a/a,R->q1  Y/Y,R->q1  b/Y,R->q2
  state q2         b/b,R->q2  Z/Z,R->q2  c/Z,L->q3
  state q3         a/a,L->q3  b/b,L->q3  Y/Y,L->q3  Z/Z,L->q3  X/X,R->q0
  state q4         Y/Y,R->q4  Z/Z,R->q4  _/_,R->qacc
  accept state qacc
  reject state qrej
```

### PCP, SAT (CNF), and SAT $\le_P$ CLIQUE
`sat` supports general CNF clauses (including 3SAT); `reduce F to clique` builds the Theorem 7.32 clique reduction graph.
```tuskell
pcp SipserPCP
  tile b/ca
  tile a/ab
  tile ca/a
  tile abc/c

solve SipserPCP limit 10

sat Sipser3SAT
  clause x1 | x1 | x2
  clause !x1 | !x2 | !x2
  clause !x1 | x2 | x2

solve Sipser3SAT
reduce Sipser3SAT to clique "ch7_3sat_clique"
```

### Testing, Assertions, Diagrams, Traces & Profiling
```tuskell
// Membership & transducer tests
test EvenOnes "1010"
test Times3 "10100" -> "11110"           // expected output check for Mealy
run AnBnCn "aabbcc" limit 5000           // optional step limit for PDA/TM

// Membership & decidable property assertions (fail with non-zero exit code on mismatch)
assert accepts(EvenOnes, "1010")
assert rejects(EvenOnes, "100")
assert accepts(AnBnCn, "aabbcc") limit 5000
assert equiv(R, EndsWith01)
assert empty(D & !D)
assert nonempty(EvenOnes)
assert subset(Both, EvenOnes)
assert infinite(EvenOnes)

// Diagrams (.dot + .png), traces (.log + graph), and complexity profiling
draw EvenOnes
trace AnBnCn "aabbcc" to "anbncn_trace.log"
profile AnBnCn "abc" "aabbcc" "aaabbbccc"
```

---

## 4. Sipser Book Coverage

| Sipser Chapter | Tuskell Constructs & Algorithms |
| :--- | :--- |
| **Ch. 1: Regular Languages** | `dfa`, `nfa`, `mealy`, `regex` (Thompson), `determinize`, `minimize`, `to_regex` (GNFA), `\|`, `&`, `!`, `.`, `*`, `>>` |
| **Ch. 2: Context-Free Languages** | `cfg`, `cnf()` (Chomsky Normal Form), CYK $O(n^3)$ parser + parse trees, `to_pda()` (Lemma 2.21), `pda` |
| **Ch. 3: Church-Turing Thesis** | `tm` (deterministic & nondeterministic), tape/head trace logs, Graphviz state diagrams |
| **Ch. 4: Decidability** | `test` ($A_{\text{DFA}}$, $A_{\text{NFA}}$, $A_{\text{CFG}}$), `assert equiv` ($EQ_{\text{DFA}}$, Mealy), `empty`/`nonempty` ($E_{\text{DFA}}$, $E_{\text{CFG}}$), `subset`, `infinite` |
| **Ch. 5 & 6: Undecidability** | Compile-time errors for undecidable operations ($EQ_{\text{CFG}}$, $EQ_{\text{PDA}}$, $E_{\text{TM}}$, $EQ_{\text{TM}}$, Rice's Theorem) & CFL non-closure (`!CFG`, `CFG & CFG`), plus `pcp` solver |
| **Ch. 7–8: Complexity** | `sat` (DPLL solver + verifier), `reduce F to clique` (Theorem 7.32), `profile` (Time($n$) & Space($n$)) |
