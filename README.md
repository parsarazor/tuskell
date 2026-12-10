# Tuskell (`tuskell`) — Turing + Haskell | Full Sipser Theory of Computation Language

A standalone compiler & formal computation engine written in **Haskell** (`.tsk` source files) covering **Michael Sipser's *Introduction to the Theory of Computation***.

## Coverage of Sipser's Book

| Sipser Chapter | First-Class Tuskell Constructs & Algorithms |
| :--- | :--- |
| **Ch. 1: Regular Languages** | `dfa`, `nfa`, `mealy`, `regex` (Thompson), `determinize` (Subset Construction), `minimize`, `to_regex` (GNFA State Elimination), `\|`, `&`, `!`, `.`, `*`, `>>` |
| **Ch. 2: Context-Free Languages** | `cfg`, `cnf()` (Chomsky Normal Form), CYK $O(n^3)$ Parser + Graphviz Parse Trees, `to_pda()` (Lemma 2.21), `pda` with bounded BFS stack simulation & trace logs |
| **Ch. 3: Church-Turing Thesis** | `tm` (Deterministic & Nondeterministic Turing Machines), tape/head trace logs, Graphviz state diagrams |
| **Ch. 4: Decidability** | `test` ($A_{\text{DFA}}$, $A_{\text{NFA}}$, $A_{\text{CFG}}$), `assert equiv` ($EQ_{\text{DFA}}$, Mealy), `assert empty`/`nonempty` ($E_{\text{DFA}}$, $E_{\text{CFG}}$), `assert subset`, `assert infinite` |
| **Ch. 5 & 6: Reducibility & Undecidability** | Compile-time static enforcement of undecidable operations ($EQ_{\text{CFG}}$, $EQ_{\text{PDA}}$, $E_{\text{TM}}$, $EQ_{\text{TM}}$, Rice's Theorem) & CFL non-closure (`!CFG`, `CFG & CFG`) + `pcp` (Post Correspondence Problem) solver |
| **Ch. 7–8: Complexity & NP-Completeness** | `sat` (3SAT DPLL Solver + Poly-Time Verifier), `reduce F to clique` (Theorem 7.32 3SAT $\le_P$ CLIQUE + Graphviz graph), and `profile` (Time($n$) & Space($n$) profiler) |

## Installation & Local Build

Tuskell has **zero external Hackage dependencies** — it only needs `ghc` (plus `graphviz` if you want `.png` diagrams in addition to `.dot` files).

```bash
# Debian / Ubuntu
sudo apt install ghc graphviz make

# Arch Linux (Makefile auto-detects Arch's dynamic-only GHC and passes -dynamic;
# optionally install ghc-static if you want statically linked binaries)
sudo pacman -S ghc graphviz make

# macOS
brew install ghc graphviz
```

Then build and test:

```bash
make build       # compiles ./build/tuskell
make test        # runs the regression test suite
make examples    # runs all example programs in examples/
sudo make install  # optional: installs `tuskell` to /usr/local/bin
```

> **Arch Linux note:** If you invoke `ghc` manually instead of `make`, pass `-dynamic` (or install `ghc-static`), because Arch's `ghc` package only ships dynamic libraries by default.

## Interactive REPL & Project Workflow

```bash
# Start the interactive REPL (outputs logs to out/logs/ and diagrams to out/images/)
./build/tuskell

# Scaffold a clean project separating code, logs, and images
./build/tuskell new my_automata
./build/tuskell run my_automata     # runs src/main.tsk -> out/logs/ and out/images/
./build/tuskell check my_automata   # static & undecidability checks only
./build/tuskell test my_automata    # runs all tests/*.tsk

# Or run a single .tsk file directly
./build/tuskell examples/sipser_full_tour.tsk --out ./out
```

Project layout created by `tuskell new <name>`:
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

### REPL Commands
- Single-line statements (`alphabet`, `let`, `test`, `run`, `assert`, `to_regex`, `draw`, `trace`, `solve`, `reduce`, `profile`) execute immediately.
- Multi-line blocks (`dfa`, `nfa`, `mealy`, `cfg`, `pda`, `tm`, `pcp`, `sat`) collect lines until you enter a **blank line**.
- `:load <file.tsk>` — load a file into the current REPL session
- `:env` — list defined alphabets and machines/variables
- `:reset` — clear the REPL session
- `:help` / `:quit` — show help or exit

## Tuskell Syntax Guide

Comments start with `//`. Identifiers are case-sensitive; strings use double quotes `"..."`.

### 1. Alphabets
```tuskell
alphabet Bin = 0 1
alphabet AB  = a b
```

### 2. Regular Languages: DFA, NFA, Regex, Mealy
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

// Mealy transducer: input/output->target, with input -> output alphabets
mealy Times3 : Bin -> Bin
  start state c0   0/0->c0  1/1->c1
  state c1         0/1->c0  1/0->c2
  state c2         0/0->c1  1/1->c2

// Regular expressions & algebraic machine operations
let R      = regex Bin "(0|1)*01"
let D      = minimize(determinize(EndsWith01))
let Both   = D & EvenOnes          // intersection
let Either = D | EvenOnes          // union
let Comp   = !EvenOnes             // complement
let Seq    = (EvenOnes . D)*       // concatenation + Kleene star
let Times9 = minimize(Times3 >> Times3)  // Mealy composition

to_regex EvenOnes                  // GNFA state elimination -> regex
```

### 3. Context-Free Languages: CFG & PDA
```tuskell
// CFG: `eps` denotes the empty string
cfg AnBn : AB
  S -> a S b | eps

let AnBn_CNF = cnf(AnBn)           // Chomsky Normal Form
let AnBn_PDA = to_pda(AnBn)        // Sipser Lemma 2.21 CFG -> PDA

// PDA: input,pop/push->target (use `eps` for empty input/pop/push)
pda BalancedAB : AB
  start state p0   eps,eps/$->p1
  state p1         a,eps/A->p1  b,A/eps->p2  eps,$/eps->p3
  state p2         b,A/eps->p2  eps,$/eps->p3
  accept state p3
```

### 4. Turing Machines
`_` is the blank tape symbol (must not be in the input alphabet); directions are `L` (left), `R` (right), `S` (stay).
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

### 5. PCP, 3SAT, and 3SAT $\le_P$ CLIQUE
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

### 6. Testing, Assertions, Diagrams, Traces & Profiling
```tuskell
// Membership & transducer tests
test EvenOnes "1010"
test Times3 "10100" -> "11110"     // expected output check for Mealy
run AnBnCn "aabbcc" limit 5000     // optional step limit for PDA/TM

// Decidable property assertions (undecidable ones fail at compile time!)
assert equiv(R, EndsWith01)
assert empty(D & !D)
assert nonempty(EvenOnes)
assert subset(Both, EvenOnes)
assert infinite(EvenOnes)

// Graphviz diagrams (.dot + .png), execution traces (.log + graph), and profiling
draw EvenOnes
trace AnBnCn "aabbcc" to "anbncn_trace.log"
profile AnBnCn "abc" "aabbcc" "aaabbbccc"
```

## Quick Start with Docker (Zero Local Setup)

```bash
# 1. Build the Tuskell compiler container (GHC 9.10 + Graphviz, zero Hackage downloads)
docker build -t tuskell .

# 2. Run the full Sipser tour (Chapters 1, 2, 3, 4, 5, 7)
docker run --rm -v "$PWD/out:/out" tuskell examples/sipser_full_tour.tsk --out /out

# 3. Inspect generated Graphviz diagrams (.png/.dot) and execution logs (.log)
ls -la out/
cat out/ch3_tm_aabbcc.log
cat out/AnBnCn_profile.log

# 4. Start the interactive REPL inside Docker
docker run --rm -it -v "$PWD/out:/out" tuskell --out /out

# 5. Demo: Compile-time Undecidability & Closure Property Errors!
docker run --rm tuskell examples/ch5_ch7_undecidability_errors.tsk --check-only

# 6. Run individual chapter demos
docker run --rm -v "$PWD/out:/out" tuskell examples/ch1_times3.tsk --out /out
docker run --rm -v "$PWD/out:/out" tuskell examples/ch2_cfg_pda.tsk --out /out
docker run --rm -v "$PWD/out:/out" tuskell examples/ch3_turing_and_complexity.tsk --out /out
```
