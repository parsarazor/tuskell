# tree-sitter-tuskell

Declarative Tree-sitter grammar for Tuskell (`.tsk`) editor highlighting and bracket matching. The grammar is authored directly as `src/grammar.json`; there is intentionally no `grammar.js`, runtime binding, or hand-written C in this repository.

Only these generated files are committed for Zed's parser loader:

- `src/parser.c`
- `src/tree_sitter/parser.h`

They are marked as generated in `src/.gitattributes`.

## Regenerate

From this directory, using the pinned Tree-sitter CLI version 0.27.2:

```sh
npm install -g tree-sitter-cli@0.27.2
tree-sitter generate src/grammar.json --abi 14
rm -f src/node-types.json src/tree_sitter/alloc.h src/tree_sitter/array.h
```

The `rm` command removes generation byproducts that Tuskell does not commit.

## Test

```sh
tree-sitter test -p .
tree-sitter parse -p . ../../examples/*.tsk --json-summary
tree-sitter query ../zed/languages/tuskell/highlights.scm ../../examples/sipser_full_tour.tsk -p . --captures
tree-sitter query ../zed/languages/tuskell/brackets.scm ../../examples/sipser_full_tour.tsk -p . --captures
tree-sitter query ../zed/languages/tuskell/overrides.scm ../../examples/sipser_full_tour.tsk -p . --captures
printf 'run import "0"' >/tmp/tuskell-no-final-newline.tsk
tree-sitter parse -p . /tmp/tuskell-no-final-newline.tsk
```

The corpus covers nested expressions, declarations, transitions, contextual `import`/`assert accepts`/`assert rejects`, Unicode identifiers, comments, strings, escaped characters, CFG/PCP/SAT forms, and numeric limits. The parse command should report all example files as successful.
