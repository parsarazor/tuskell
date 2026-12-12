; Tuskell syntax highlighting for Zed.

(identifier) @variable

(alphabet_declaration
  name: (identifier) @type)

(machine_declaration
  name: (identifier) @type)

(cfg_declaration
  name: (identifier) @type)

(pcp_declaration
  name: (identifier) @type)

(sat_declaration
  name: (identifier) @type)

(let_statement
  name: (identifier) @variable.definition)

(state_declaration
  name: (identifier) @label)

(cfg_rule
  lhs: (identifier) @label)

(import_statement
  "import" @keyword.control.import
  path: (string) @string.special.path)

(assert_statement
  "assert" @keyword.control)

(assert_statement
  [
    "accepts"
    "rejects"
  ] @keyword.control)

(comment) @comment

(string) @string

(char_literal) @string

(escape_sequence) @string.escape

(number) @number

[
  "eps"
  "ε"
] @constant.builtin

[
  "alphabet"
  "dfa"
  "nfa"
  "mealy"
  "cfg"
  "pda"
  "tm"
  "pcp"
  "sat"
  "regex"
] @keyword

[
  "start"
  "accept"
  "reject"
  "state"
  "tile"
  "clause"
  "let"
  "test"
  "run"
  "draw"
  "trace"
  "to"
  "solve"
  "reduce"
  "profile"
  "limit"
] @keyword.control

[
  "equiv"
  "empty"
  "nonempty"
  "subset"
  "infinite"
  "cnf"
  "determinize"
  "minimize"
  "to_regex"
  "to_pda"
] @function.builtin

[
  "->"
  ">>"
  "/"
  ":"
  ","
  "."
  "*"
  "="
  "!"
  "&"
  "|"
] @operator

[
  "("
  ")"
] @punctuation.bracket
