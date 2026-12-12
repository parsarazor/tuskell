# Tuskell Language Support for VS Code

Syntax highlighting, bracket pairing and snippets for [Tuskell](https://github.com/parsarazor/tuskell) `.tsk` files — the theory-of-computation language for DFAs, NFAs, Mealy machines, regular expressions, CFGs, PDAs, Turing machines, PCP and 3SAT.

Pure declarative extension: a TextMate grammar plus JSON configuration. No JavaScript, no language server, no diagnostics — error reporting stays with the `tuskell` compiler itself.

## Features

- **Accurate TextMate highlighting** matching the Tuskell lexer: `//` and `#` comments, string and character literals (with escapes), numbers, and every keyword (`alphabet`, `dfa`, `nfa`, `mealy`, `cfg`, `pda`, `tm`, `pcp`, `sat`, `regex`, `start`, `accept`, `reject`, `state`, `tile`, `clause`, `let`, `test`, `run`, `assert`, `draw`, `trace`, `to`, `solve`, `reduce`, `profile`, `limit`, `eps`).
- **Contextual `import`**: `import "path/file.tsk"` is highlighted as an import statement with the file path scoped as an import string (in plain `.tsk` code `import` is just a word — the grammar only treats it as a keyword when followed by a string, exactly like the compiler).
- **Machine names** in declarations (`dfa EvenOnes`, `let X = ...`) scoped as entity/variable definitions; built-in operations (`equiv`, `cnf`, `determinize`, `minimize`, `to_regex`, `to_pda`, `empty`, `nonempty`, `subset`, `infinite`) scoped as functions.
- **Bracket pairing and autoclosing** for `( )`, `"` and `'` via `language-configuration.json`.
- **Practical snippets** for every machine type and command — type `dfa`, `tm`, `testout`, `trace`, `profile`, ... and press Tab. All snippet bodies are validated against the real `tuskell` compiler (`--check-only` passes).

## Installation

### From a VSIX file (local/offline)

```bash
cd editors/vscode
npm install -g @vscode/vsce   # once, or: npx @vscode/vsce package
vsce package                  # produces tuskell-language-0.1.0.vsix
code --install-extension tuskell-language-0.1.0.vsix
```

Or in VS Code: Extensions view → `...` menu → *Install from VSIX...* → pick the `.vsix` file.

### From source (symlink for development)

```bash
ln -s "$(pwd)/editors/vscode" ~/.vscode/extensions/tuskell-language
```

Restart VS Code (or run *Developer: Reload Window*) after either install method.

## Usage

Open any `.tsk` file — it is automatically detected as *Tuskell*. Snippets expand with Tab completion; try `dfa`, `mealy`, `pcp`, `sat`, `reduce`, or `testout` in an empty file.

Compile and check your file with the Tuskell compiler:

```bash
tuskell yourfile.tsk --check-only
```

## License

MIT — see [LICENSE](LICENSE).
