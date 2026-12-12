# Tuskell Language Support for VS Code

Syntax highlighting, bracket pairing and snippets for [Tuskell](https://github.com/parsarazor/tuskell) `.tsk` files.

Pure declarative extension: a TextMate grammar plus JSON configuration. No JavaScript, no language server, no diagnostics — error reporting stays with the `tuskell` compiler.

## Features

- Highlighting for `.tsk` syntax: `//` and `#` comments, strings and character literals, declaration keywords (`alphabet`, `dfa`, `nfa`, `mealy`, `cfg`, `pda`, `tm`, `pcp`, `sat`, `regex`), commands (`let`, `test`, `run`, `assert`, `draw`, `trace`, `solve`, `reduce`, `profile`, ...) and built-in operations (`equiv`, `cnf`, `determinize`, `minimize`, ...).
- Contextual `import`: `import "path/file.tsk"` at the start of a line is highlighted as an import statement; the word `import` elsewhere (e.g. inside `run import "x"` or an identifier) is not.
- Unclosed strings stop highlighting at end of line instead of bleeding through the rest of the file.
- Identifiers follow the Tuskell lexer: Unicode letters and digits plus `_` and `$` (so names in any script, e.g. Persian, work), and keyword matching does not fire inside identifiers like `$run`.
- Bracket pairing and autoclosing for `( )`, `"` and `'`.
- Snippets for machine definitions, imports, tests, assertions and common commands.

## Installation

### From source (symlink for development)

```bash
ln -s "$(pwd)/editors/vscode" ~/.vscode/extensions/tuskell-language
```

Restart VS Code (or run *Developer: Reload Window*).

### From a VSIX file

```bash
cd editors/vscode
npx @vscode/vsce package    # produces tuskell-language-0.1.0.vsix
code --install-extension tuskell-language-0.1.0.vsix
```

Or in VS Code: Extensions view → `...` menu → *Install from VSIX...*.

## Usage

Open a `.tsk` file, type `alphabet`, and select the snippet from the completion list (Ctrl+Space). Press Tab to move between fields. Try this example:

```tuskell
alphabet Bin = 0 1

dfa EvenOnes : Bin
  start accept Even   0->Even    1->Odd
  state Odd           0->Odd     1->Even

mealy Times3 : Bin -> Bin
  start state c0      0/0->c0    1/1->c1
  state c1            0/1->c0    1/0->c2
  state c2            0/0->c1    1/1->c2

assert accepts(EvenOnes, "10100")
test Times3 "10100" -> "11110"
trace EvenOnes "10100" to "trace.log"
```

Use `alphabet`, `dfa`, `mealy`, `assertaccepts`, `testout` and `trace` in order, filling in the machine names and inputs shown above.

Check a file with the compiler:

```bash
tuskell yourfile.tsk --check-only
```

## License

MIT — see [LICENSE](LICENSE).
