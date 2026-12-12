# Tuskell Language Support for Zed

Tree-sitter highlighting, bracket pairing and snippets for [Tuskell](https://github.com/parsarazor/tuskell) `.tsk` files.

This is a declarative Zed extension: no Rust extension code and no language server. Parsing/highlighting comes from the `tuskell` Tree-sitter grammar registered in `extension.toml`; snippets are scoped to Tuskell by the `snippets/tuskell.json` filename.

## Install as a dev extension

1. With Git on your PATH, open Zed's Extensions page.
2. Choose **Install Dev Extension**.
3. Select the folder containing `extension.toml` (`editors/zed` in the repository).

Zed downloads any required build tools itself, checks out the grammar into `grammars/tuskell`, and compiles it to WebAssembly. Reinstall or rebuild the dev extension after changing the grammar revision.

## Snippets

Open a `.tsk` file and type a prefix such as `alphabet`, `dfa`, `mealy`, `pda`, `assertaccepts` or `trace`. Literal `$` stack symbols in the PDA template are escaped for Zed's snippet parser.

## Optional watch task

For terminal diagnostics, install `tuskell` on your PATH and add this task to `.zed/tasks.json` in a Tuskell project:

```json
[
  {
    "label": "tuskell: watch current file",
    "command": "tuskell",
    "args": ["watch", "$ZED_FILE"],
    "use_new_terminal": true,
    "allow_concurrent_runs": false,
    "reveal": "no_focus",
    "hide": "never",
    "save": "current"
  }
]
```

Run it with **task: spawn** → **tuskell: watch current file** while a `.tsk` entry file is open. The watcher re-runs static checks on save and follows that file's transitive imports, but it never executes machines and does not publish diagnostics to Zed's editor UI.

## License

MIT — see [LICENSE](https://github.com/parsarazor/tuskell/blob/main/LICENSE).
