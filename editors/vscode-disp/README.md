# Disp for VS Code

Syntax highlighting for `.disp` files (TextMate grammar, no language server).

The grammar mirrors the parser's design ([`SYNTAX.typ`](../../SYNTAX.typ)): almost nothing is a keyword, so highlighting is mostly positional rather than lexical.

- True keywords: `match`/`if`/`else`/`by` (control), `use`/`open`/`export` (modules), `data`/`record`/`impl`/`mutual` (declarations).
- Structural modifiers, highlighted in position: `raw` (prefix or `raw { ... }` block, and after `use`), `given` (top-level or after `open`). Elsewhere they are plain identifiers.
- Declaration heads are highlighted only in head position (member start, followed by the declared name and `:`/`:=`): `let`, `sig`, `base`, `given`, `data`, `record`, `impl`, `mutual`, and guard forms `guard(policy) NAME` with standard policies from `lib/guards.disp` (`freeze`, `equiv_guard`, `fn_equiv_guard`, `rel_guard`, `path_guard`, `iso_guard`). Mid-expression uses stay plain identifiers. `rec` (including `let rec`) is control-flow colored like `match`/`if`. `#syntax "..."` directives are highlighted at the top of a file.
- `test` is highlighted as the equation prefix at member start (and the equation's applied head gets call coloring, like any call site); `test : Tree -> Tree := …` is a plain declaration.
- Declared names: `entity.name.function` at top level (including after decorator heads and dotted names like `Nat.add`), `variable.other.member` in braces (record fields, `use "f" { fills }`, `open given { … }` entries, named args).
- Constants: booleans `true`/`false`, the bare leaf `t`, wildcard `_`, integers, `U64` (`0u`, `0xffu`), `F64` (`1.5`, `1e-3`), char literals (`'a'`), strings, comments (`//`, `/* */`), projections (`.field`), operators (`:=`, `:=>`, `==`, `!=`, `<=`, `>=`, `<`, `>`, `<=.`, `>=.`, `<.`, `>.`, `&&`, `||`, `|>`, `<->`, `<-`, `->`, `=>`, `++`, `+`, `-`, `*`, `/`, `%`, `+.`, `-.`, `*.`, `/.`, `|`, `...`, `?`, `:`, `=`), and capitalized identifiers as types/constructors.
- Doc annotations `name :: T` (unchecked signatures) render as a dimmed doc-comment block under any default theme — the not-live signal — ending at the live `:=`/`:=>`. Binder NAMES inside them stay live-colored (with `:=>` they really bind), only the types dim. See § Doc annotations to also keep type/operator differences inside the dim.
- Called names get call coloring (`entity.name.function`): an identifier glued to `(` or followed by a named-argument record, like Rust's `foo(...)` — e.g. `Nat.add(m, n)` or `Point.new{ x := 3, y := 4 }`.
- Lambda binder params `{n, m} =>` (and arrow params `{n, m} ->`) get `variable.parameter`; all other lowercase identifiers get `variable.other`. Under default themes both render the same light blue as Rust's variables and fields.

Known line-based limits: an annotation split across lines (`name` on one line,
`: T` on the next) loses the name highlight, and brace depth is not tracked
(a multi-line record's members on their own lines get top-level name coloring).
A named-arg default inside a doc annotation (`:: {y : B := d} -> …`) ends the
dim region early at its inner `:=`.

## Doc annotations

`:: T` is parsed for elaboration/documentation without kernel verification ([`SYNTAX.typ`](../../SYNTAX.typ)), so the
grammar scopes the whole annotation `comment.block.documentation.annotation.disp`:
every default theme dims it as one block, no customization needed. Two
exceptions stay fully live even inside the dim, because they are semantically
meaningful: the assignment that ends the region (`:=`/`:=>`), and binder
NAMES (`{x : A}` — an identifier after `{`/`,` before `:`/`,`/`}` gets the
real `variable.parameter` scope, since `:=>` genuinely binds them). All other
inner tokens carry `documentation.*` variant scopes (`…entity.name.type…`,
`…variable.other…`, `…keyword.operator…`, `…constant.numeric…`,
`…punctuation.bracket…`, `…punctuation.annotation…` for the `::` itself, plus
string/leaf/hole variants). Default themes don't match those prefixes, so they
inherit the dim — but to keep type/operator differences *inside* the dim too,
add the live palette at ~55% opacity (Dark+ hues shown; adjust to taste):

```jsonc
"editor.tokenColorCustomizations": {
  "textMateRules": [
    { "scope": "documentation.entity.name.type.disp",     "settings": { "foreground": "#4EC9B08C" } },
    { "scope": "documentation.variable.other.disp",       "settings": { "foreground": "#9CDCFE8C" } },
    { "scope": "documentation.keyword.operator.disp",     "settings": { "foreground": "#D4D4D48C" } },
    { "scope": "documentation.constant.numeric.disp",     "settings": { "foreground": "#B5CEA88C" } },
    { "scope": ["documentation.punctuation.bracket.disp",
                "documentation.punctuation.annotation.disp"],
                                                          "settings": { "foreground": "#8080808C" } },
    { "scope": ["documentation.string.disp",
                "documentation.constant.leaf.disp",
                "documentation.constant.hole.disp"],      "settings": { "foreground": "#CE91788C" } }
  ]
}
```

## Color model

The scope choices deliberately mirror Rust's distribution under any default
theme, so no `tokenColorCustomizations` are needed: yellow application heads
against a light-blue body of variables/params/fields, blue declaration
keywords and literals (`let`/`guard`/`test` like Rust's `let`, the leaf `t`
like `true`), purple control flow, teal types. Rust reads well with the same
six colors every language gets; the work is done by coloring the call sites,
and in disp the analog is the head of every application spine.
(`palette-preview.html` is an older v0.3.0 Dark+ color comparison snapshot.)

## Install (local)

```sh
ln -s "$(pwd)/editors/vscode-disp" ~/.vscode/extensions/disp-lang-0.4.0
```

Then reload VS Code (`Developer: Reload Window`). Grammar lives in
`syntaxes/disp.tmLanguage.json`; edit + reload to iterate.
