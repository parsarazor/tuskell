# Tuskell (`tuskell`) — Turing + Haskell | Full Sipser Theory of Computation Language

A standalone compiler & formal computation engine written in **Haskell** (`.tsk` source files) covering **Michael Sipser's *Introduction to the Theory of Computation*** from Chapter 1 through Chapter 10.

## Coverage of Sipser's Book

| Sipser Chapter | First-Class Tuskell Constructs & Algorithms |
| :--- | :--- |
| **Ch. 1: Regular Languages** | `dfa`, `nfa`, `mealy`, `regex` (Thompson), `determinize` (Subset Construction), `minimize`, `to_regex` (GNFA State Elimination), `\|`, `&`, `!`, `.`, `*`, `>>` |
| **Ch. 2: Context-Free Languages** | `cfg`, `cnf()` (Chomsky Normal Form), CYK $O(n^3)$ Parser + Graphviz Parse Trees, `to_pda()` (Lemma 2.21), `pda` with bounded BFS stack simulation & trace logs |
| **Ch. 3: Church-Turing Thesis** | `tm` (Deterministic & Nondeterministic Turing Machines), tape/head trace logs, Graphviz state diagrams |
| **Ch. 4: Decidability** | `test` ($A_{\text{DFA}}$, $A_{\text{NFA}}$, $A_{\text{CFG}}$), `assert equiv` ($EQ_{\text{DFA}}$, Mealy), `assert empty`/`nonempty` ($E_{\text{DFA}}$, $E_{\text{CFG}}$), `assert subset`, `assert infinite` |
| **Ch. 5 & 6: Reducibility & Undecidability** | Compile-time static enforcement of undecidable operations ($EQ_{\text{CFG}}$, $EQ_{\text{PDA}}$, $E_{\text{TM}}$, $EQ_{\text{TM}}$, Rice's Theorem) & CFL non-closure (`!CFG`, `CFG & CFG`) + `pcp` (Post Correspondence Problem) solver |
| **Ch. 7–10: Complexity & NP-Completeness** | `sat` (3SAT DPLL Solver + Poly-Time Verifier), `reduce F to clique` (Theorem 7.32 3SAT $\le_P$ CLIQUE + Graphviz graph), and `profile` (Time($n$) & Space($n$) profiler) |

## Local Build, Interactive REPL & Project Workflow

```bash
# Build and run the regression test suite
make build
make test

# Start the interactive REPL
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
