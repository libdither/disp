#set document(title: "Disp Surface Syntax")
#set page(margin: 2cm, numbering: "1")
#set text(font: "New Computer Modern", size: 10.5pt)
#set heading(numbering: "1.")
#show heading.where(level: 1): set text(size: 18pt, weight: "bold")
#show heading.where(level: 2): set text(size: 14pt)
#show heading.where(level: 3): set text(size: 11.5pt, style: "italic")
#show link: set text(fill: rgb("#0b63b0"))

// Production + optional note + disp-source example.
#let rule(name, production, example, note: none, breakable: false) = block(
  breakable: breakable,
  above: 1em, below: 0.8em,
  {
    grid(
      columns: (auto, 1fr),
      gutter: 8pt,
      text(weight: "bold")[#name],
      raw(production, lang: "ebnf"),
    )
    if note != none {
      block(
        inset: (left: 1.5em, top: 4pt, bottom: 0pt),
        text(style: "italic", fill: rgb("#555555"), size: 9.5pt, note),
      )
    }
    v(-0.2em)
    block(
      inset: (left: 1.5em, y: 4pt),
      raw(example, lang: "disp"),
    )
  }
)

#align(center, text(22pt, weight: "bold")[Disp Surface Syntax])
#v(0.5em)
#align(center)[
  Surface grammar and native AST specification of `.disp` source files.\
  Tokenized by #raw("lib/syntax/vm.disp") (#raw("vm_lex")), parsed into #raw("FrontSyntax") by #raw("lib/frontend/parse.disp"),\
  desugared into #raw("FrontItem") / #raw("FrontExpr") by #raw("lib/frontend/desugar.disp"),\
  and elaborated by #raw("lib/frontend/expr.disp"), #raw("lib/frontend/module.disp"), and #raw("lib/frontend/loader.disp").
]
#v(1em)

= Lexical structure

== Whitespace and comments

Whitespace (spaces, tabs, carriage returns, newlines) separates tokens and is
preserved as leading trivia on every token by `vm_lex` (`lib/syntax/vm.disp`).
Line comments start with `//` and run to the next newline (doc comments `///`
lex as ordinary line comments). Block comments `/* ... */` may span multiple
lines and do not nest. Comments whose body begins with `@disp` are emitted as
`"escape"` tokens for hosted syntax dialects rather than skipped as trivia.

```disp
// line comment
/// one-line doc comment
let x := t   // trailing comment
/* multi-line
   block comment */
```

== Tokens

`lib/frontend/parse.disp` compiles the canonical lexer table `disp_lex_table`
via `vm_compile_grammar` and exposes `disp_lex`.

#table(
  columns: (auto, 1fr, auto),
  align: (left, left, left),
  stroke: (x, y) => if y == 0 { (bottom: 0.6pt) } else { none },
  inset: (x: 6pt, y: 4pt),
  table.header[*Category*][*Pattern / members*][*Example*],
  [Contextual keywords],
  [`raw`, `mutual`, `impl`, `data`, `record`, `open`, `export`, `given`, `use`, `guard`, `keeps`, `let`, `rec`, `test`, `by`, `if`, `else`, `match`. All lex as `"id"` and are recognized by position; words like `test`, `raw`, `keeps`, `by`, and `let` can still be declared as identifiers where the lookahead shows a binding (`by := t`).],
  [`open use`, `if let`],
  [Identifier (`"id"`)],
  [`[A-Za-z_][A-Za-z0-9_.]*`. Dots inside an identifier lex together and are split by the parser: `a.b` becomes `Field(Var("a"), "b")` in expressions and a single dotted name in declarations. Only bare `t` is the leaf combinator; `_` is an identifier used as a discard binder.],
  [`foo_bar`, `Nat.add`, `_`],
  [Leaf],
  [Bare `t` (no adjacent identifier characters or digits; `ty` and `t1` are identifiers).],
  [`t`, `t(t)`],
  [`Nat` literal],
  [`[0-9]+` (decimal digits). Decodes to `("Num", n)` and elaborates through `zero` and `succ` in scope.],
  [`0`, `42`],
  [`U64` literal],
  [Decimal `[0-9]+u` or hex `0x[0-9a-fA-F]+u` / `0X[0-9a-fA-F]+u` with no intervening whitespace or comments. Decodes to `("U64Lit", text)`; overflow past `U64.max` is an elaboration error.],
  [`0u`, `42u`, `0xffu`],
  [`F64` literal],
  [`[0-9]+.[0-9]+([eE][+-]?[0-9]+)?` or `[0-9]+[eE][+-]?[0-9]+` with no intervening whitespace or comments. Decodes to `("F64Lit", text)` and elaborates via `F64.of_dec`. A `.` followed by an identifier stays field/UFCS projection (`0.to_str`).],
  [`1.5`, `1e-3`, `4.8e+00`],
  [Character (`"chr"`)],
  [Single-quoted `'c'` (any char except `'` or newline) or escape `'\x'` (`\n` = 10, `\t` = 9, `\r` = 13, `\0` = 0, otherwise the escaped character's codepoint). Decodes to a `Nat` codepoint (`("Num", c)` / `("LitNum", c)`).],
  [`'a'`, `'\n'`, `'\''`],
  [String (`"str"`)],
  [`"..."`, verbatim with *no escape sequences*: backslashes and newlines pass through literally until the closing `"`. Represented as `List(Nat)` of its character codepoints.],
  [`"lib/nat.disp"`, `"Ok"`],
  [Multi-char symbols],
  [Matched longest-first: `:=>`, `::`, `:=`, `=>`, `->`, `<-`, `<->`, `==`, `!=`, `<=.`, `>=.`, `<=`, `>=`, `<.`, `>.`, `&&`, `||`, `|>`, `++`, `--`, `...`, `+.`, `-.`, `*.`, `/.`.],
  [`:=>`, `<->`, `<=.`, `...`],
  [Single-char symbols],
  [`(` `)` `{` `}` `[` `]` `<` `>` `,` `.` `;` `:` `=` `+` `-` `*` `/` `%` `!` `?` `|` `#` `@`],
  [`?`, `|`, `!`, `@`],
)

== `#syntax` file header

Before invoking the default Disp parser, `lib/frontend/loader.disp` calls
`Hosted.header` (`lib/frontend/hosted.disp`) to inspect an optional leading
header line:

```ebnf
syntaxHeader ::= NEWLINE* "#syntax" (" " | "\t")+ "\"" SPEC "\"" (";"| "//" ...)? NEWLINE
```

- `#syntax "disp"` parses the remainder of the file with the standard Disp frontend.
- Built-in shorthand names `"sexp"` and `"ml"` resolve to `lib/syntax/sexp.disp`
  and `lib/syntax/ml.disp` (under `DISP_ROOT` or `.`).
- Any other quoted string resolves as a module path relative to the current file
  (falling back to `DISP_ROOT` for `lib/` and `core/` paths). The loaded syntax
  module is checked and must export `parse`, which returns `Ok(List(Item)) | Err(Str)`.

```disp
#syntax "disp"
#raw
open use raw "lib/prelude.disp"
```

An optional leading `#raw` header line wraps the entire module's top-level items in `RawBlock`, avoiding per-declaration `raw` prefixes in unverified modules.

= Top-level items

The grammar uses three separator conventions:

```ebnf
SEMI  ::= ";"?           (* optional semicolon; whitespace/newlines separate items & statements *)
SEP   ::= ("," | ";")?   (* optional comma or semicolon; newlines also separate entries *)
COMMA ::= ","?           (* optional comma between parameters *)
```

A `.disp` file is a sequence of top-level items parsed until EOF (or `}` inside
a `raw`, `mutual`, or `impl` block).

== Programs and declarations

#rule(
  "program & item",
  "program ::= (item SEMI)*
item    ::= rawItem | keepsBlock | mutualBlock | implBlock | dataDecl | recordDecl
          | openItem | exportItem | testItem | givenItem
          | guardDef | letDef | defItem",
  "open use \"lib/surface.disp\"
let helper := {x} => succ(x)
add_one : Nat -> Nat := {x} => helper(x)
test add_one(2) = 3",
  note: [Items execute in source order so later declarations can refer to earlier ones. Top-level `defItem` and `guardDef` export bindings; `letDef` keeps bindings private to the module.],
)

#rule(
  "defItem, letDef & guardDef",
  "defItem    ::= \"rec\"? declName declRhs
letDef     ::= \"let\" \"rec\"? declName declRhs
guardDef   ::= \"guard\" \"(\" expr \")\" \"rec\"? declName declRhs
declName   ::= IDENT (\".\" IDENT)*
declRhs    ::= (\":\" expr (\"keeps\" law)? | \"::\" expr)? (\":=\" | \":=>\") expr (\"by\" expr)?",
  "open use \"lib/surface.disp\"
open use raw \"core/kernel.disp\"
open use raw \"lib/nat.disp\"
guard(freeze) answer : Nat := 3
inc : {n : Nat} -> Nat :=> succ(n)
twice :: {n : Nat} -> Nat :=> inc(inc(n))
id_ok : Unit := t by ProofOp.Pure_Check(128)
Nat.double :: {n : Nat} -> Nat :=> n + n",
  note: [A checked annotation (`:`) schedules verification in `module.disp` / `loader.disp`. An unchecked annotation (`::`) skips verification but records the type for type-directed field resolution (`lib/frontend/fields.disp`). `:=>` peels leading named `Pi` groups from the annotation (skipping `[A] -> ...` implicit binders) and wraps the body in lambdas; with `rec`, earlier parameter groups stay outside `fix` and only the final group is recursive.

  A trailing `by expr` attaches an explicit proof expression or `{ ... }` proof/tactic block (`Proven`) to a checked (`:`) declaration (lookahead ensures a following declaration named `by := ...` starts a new item). In checked mode, `guard(policy)` evaluates `policy` and installs it on `declName`; subsequent rebindings (including via `open`) consult the incumbent guard. In raw mode, `guard(...)` takes the fast path without evaluating `policy`.],
)

== `raw`, `mutual`, and `impl` blocks

#rule(
  "rawItem",
  "rawItem ::= \"raw\" \"{\" (item SEMI)* \"}\"
          | \"raw\" item",
  "raw {
  open use raw \"lib/prelude.disp\"
  let id := {x} => x
}
raw helper :: {x : Tree} -> Tree :=> x",
  note: [Marks items for `use raw` loading and suppresses `Opaque` wrapping on checked `Eq`/`SimSquare` definitions during desugaring. Under a checked load, `module.disp` splices `RawBlock` items into the module stream and elaborates them in the active mode. Prefix `raw` triggers only when the next token is not `:`, `::`, `:=`, `:=>`, `=`, `(`, `.`, `,`, `;`, or `}`.],
)

#rule(
  "keeps (laws about functions)",
  "law        ::= expr (\"=>\" expr)+          // one relation per argument, then one for the result
keepsBlock ::= \"keeps\" \"(\" law \")\" \"{\" ((defItem | letDef) SEMI)* (defItem | letDef) SEMI? \"}\"",
  "open use \"lib/surface.disp\"
open use \"lib/meta/keeps.disp\"
bump : Pair(Nat, Nat) -> Nat keeps Low(Nat, Nat) => Eq := {p} => succ(p.fst)
keeps (Low(Nat, Nat) => Eq) {
  public : Pair(Nat, Nat) -> Nat := {p} => p.fst
}",
  note: [`f : A -> B keeps R => S := v` means `f : A -> B := v` followed by a theorem `f_keeps : Keeps(A, B, R, S, f)`, for which `Keeps.propose` suggests a proof. The function does not change. The theorem says that inputs related by `R` give outputs related by `S`, and an unproved theorem rejects the module. Each further argument takes its own relation. The relations are read before `f` is declared, or where the block starts, and the theorem is about exactly the value that was declared. So redefining a name, even `Keeps`, cannot change a law. A guard that drops the function or its theorem is an error. `f` needs a checked, plain arrow type. In a `keeps` block every declaration must have the law, and anything else in the block is a parse error. `keeps` is refused on `raw`, `mutual`, guarded and block-local declarations. It stays an ordinary identifier elsewhere. See `lib/meta/keeps.disp` for the relations and `test/keeps.cases` for accepted and rejected laws.],
)

#rule(
  "mutualBlock",
  "mutualBlock ::= \"mutual\" \"{\" (item SEMI)* \"}\"",
  "open use raw \"lib/prelude.disp\"
open use raw \"lib/nat.disp\"
mutual {
  is_ev := {n} => if (n == 0) { true } else { is_od(n - 1) }
  is_od := {n} => if (n == 0) { false } else { is_ev(n - 1) }
}",
  note: [Lowers in `lib/frontend/desugar_mutual.disp` to hoisted branch helpers (`__mut_<first>_b0`, ...), one balanced binary-tree dispatcher `let rec __mut_<first> := {__mcall} => ...`, and wrapper bindings for each member with mutual calls rewritten into direct dispatcher calls. A single-item `mutual` block lowers to a single `Rec`.],
)

#rule(
  "implBlock",
  "implBlock ::= \"impl\" declName \"{\" (item SEMI)* \"}\"",
  "open use raw \"lib/prelude.disp\"
open use raw \"lib/nat.disp\"
record mk_pt :: {x : Nat, y : Nat} -> Pt
impl Pt {
  get_x :: {p : Pt} -> Nat :=> p.x
  rec bump :: {n : Nat, p : Pt} -> Pt :=>
    if (n == 0) { p } else { bump(n - 1, mk_pt(p.x + 1, p.y)) }
}",
  note: [Every `Def` and `GuardDef` inside `impl Name { ... }` is prefixed with `Name.` (e.g. `Pt.get_x`, `Pt.bump`). For a `rec` member, `desugar.disp` binds the unqualified short name to the qualified `Name.f` inside the recursion so both `bump(...)` and `Pt.bump(...)` resolve.],
)

== `data` and `record` declarations

#rule(
  "dataDecl",
  "dataDecl    ::= \"data\" IDENT (\"(\" dataParam (\",\" dataParam)* \")\")? \":=\" \"|\"? dataVariant (\"|\" dataVariant)*
dataParam   ::= IDENT (\":\" expr)?
dataVariant ::= IDENT (\"(\" (dataField (\",\" dataField)*)? \")\")?   // \"(\" on same line
dataField   ::= IDENT \":\" expr | expr",
  "open use \"lib/surface.disp\"
data Maybe(A) := Nothing | Just(val : A)
data TreeList(A) := Nil | Cons(head : A, tail : TreeList(A))",
  note: [Lowers in `desugar.disp` into an `ItemGroup` defining: (1) the type `Name` via `ADT({self} => [...])` (wrapped in parameter lambdas; recursive occurrences of `Name` or `Name(ps...)` in field types rewrite to `self`), (2) each constructor `Ctor` with implicit type parameters `[ps...] -> ...` building tagged pairs `("Ctor", payload)`, and (3) the eliminator `Name_elim` taking the scrutinee and one `on_<Ctor>` handler per variant. Unnamed constructor fields get synthetic names `_0`, `_1`, ...],
)

#rule(
  "recordDecl",
  "recordDecl ::= \"record\" declName (\"::\" | \":\")? \"{\" param (COMMA param)* COMMA? \"}\" \"->\" expr",
  "open use raw \"lib/prelude.disp\"
record mk_pair :: {left : Nat, right : Nat} -> NatPair
test mk_pair(1, 2).left = 1",
  note: [Defines a positional constructor `ctor_name` (building a right-nested pair of the fields, typed with unchecked `::` arrows) plus qualified field getters `TypeName.f1`, `TypeName.f2`, ... projecting `.fst`/`.snd` from that layout. For named-field schema records with constructors and checked types, see `Record.new` and `Record { ... }` below.],
)

== `given`, `open`, `export`, and `test`

#rule(
  "givenItem",
  "givenItem  ::= \"given\" givenEntry
             | \"given\" \"{\" givenEntry (SEP givenEntry)* SEP? \"}\"
             | \"open\" \"given\" givenEntry
             | \"open\" \"given\" \"{\" givenEntry (SEP givenEntry)* SEP? \"}\"
givenEntry ::= IDENT (\":\" expr)? (\":=\" expr)?",
  "given {
  add : Nat -> Nat -> Nat
  start : Nat := 0
}
open given M : Tree := use raw \"lib/nat.disp\"",
  note: [Declares module parameters filled by callers via `use "path" { k := v }`. Empty `{}` blocks are rejected. `open given x : T := e` emits `Given` followed by `Open(Var("x"))`. In checked mode, every `given` requires a `: Type` annotation and queues a `CheckGiven` proof obligation against the supplied fill or evaluated default; raw mode skips checking.],
)

#rule(
  "openItem, exportItem & testItem",
  "openItem   ::= \"open\" expr
exportItem ::= \"export\" expr
testItem   ::= \"test\" expr \"=\" expr",
  "open use \"lib/surface.disp\"
export Enum.new(\"Color\", < Red, Green, Blue >)
export Record.new(\"Point\") { x : Nat, y : Nat }
test ({x} => x)(t) = t",
  note: [`open expr` brings the fields of a module import (`open use "path" { fills }`), a record variable, or a schema bundle into scope. `export expr` exports all fields of a module/record variable, inline record literal, or schema bundle (`Enum.new`, `Record.new`, `Effect.new`). `test lhs = rhs` evaluates both sides and checks structural tree equality (applying a shadowing `test` binding to `lhs` if `test` has been rebound).],
)

= Expressions

== Operator precedence and associativity

Verified directly from the mutually recursive grammar in `lib/frontend/parse.disp`:

#table(
  columns: (auto, auto, auto, 1fr),
  align: (right, left, left, left),
  stroke: (x, y) => if y == 0 { (bottom: 0.6pt) } else { none },
  inset: (x: 6pt, y: 4pt),
  table.header[*Tier*][*Operators*][*Assoc.*][*Lowering / notes*],
  [1], [`?` `(...)` `.id` `{...}` `<...>`], [Left], [Postfix chains (tightest). `(`, `{`, and `<` require being on the same line as the receiver.],
  [2], [`!` `-.` `-`], [Right], [Unary prefix. `!e` → `Sugar("not")(e)`; `-.e` → `F64.neg(e)`; `-e` → `op_neg(e)`. Leading `-`/`-.` on an `F64Lit` folds directly into the literal (double negation cancels: `-. -1.5` ≡ `1.5`).],
  [3], [`|>`], [Left], [Pipe: `a |> f` parses as `Pipe(a, f)` and elaborates to `App(f, a)`. Binds *tighter* than `*`, `+`, and comparisons.],
  [4], [`*` `/` `%` `*.` `/.`], [Left], [`*` → `op_mul`/`Nat.mul`/`raw_nat_mul` on non-type operands, else `Pair`; `/` → `op_div`/`Nat.div`; `%` → `op_rem`/`Nat.rem`/`Nat.mod`; `*.` → `F64.mul`; `/.` → `F64.div`.],
  [5], [`+` `-` `++` `+.` `-.`], [Left], [`+` merges two enum/effect schemas via `enum_merge`/`Enum.merge`, else on non-type operands uses `op_add` / `succ` (for `+ 1`) / `Nat.add` / `raw_nat_add`, else `Either`; `-` → `op_sub` / `nat_pred` (for `- 1`) / `Nat.sub` / `Nat.saturating_sub` / `raw_nat_sub`; `++` → `raw_append`/`append`/`List.append`; `+.` → `F64.add`; `-.` → `F64.sub`.],
  [6], [`==` `!=` `<` `<=` `>` `>=` `<.` `<=.` `>.` `>=.`], [Left], [`==` uses `is_leaf` when either side is `0`/`t`/`[]`, else `tree_eq`; `!=` negates `==` via `If`; `<`/`<=`/`>`/`>=` use `op_lt`/`nat_lt`/`Nat.lt` or `op_le`/`nat_le`/`Nat.le` (flipping `>`/`>=`); dotted ops use `F64.lt`/`F64.le`.],
  [7], [`&&`], [Right], [Short-circuiting conjunction: `a && b` elaborates to `If(a, b, false)`.],
  [8], [`||`], [Right], [Short-circuiting disjunction: `a || b` elaborates to `If(a, true, b)`.],
  [9], [`<->` `<->[T]` `=`], [Non-assoc.], [Path type `Path(T, a, b)` (inferring `T` without `[T]`) and propositional equality `Eq(a, b)` via `=`. Chaining `<->` or `=` is a parse error; `test lhs = rhs` parses `lhs` without top-level `=`.],
  [10], [`->`], [Right], [Function arrow (loosest): `A -> B` parses as `Arrow(A, B)` and elaborates to `Pi("_", A, B)`.],
)

Inside `< ... >` sum variants, single-type payloads and `EffOp` return types
parse with `p_sum_type_expr` (additive tier + `->`), so a closing `>` ends the
sum type instead of starting a comparison.

== Postfix chains and calls

#rule(
  "postfix",
  "postfix   ::= atom postOp*
postOp    ::= \"?\"
            | \"(\" (expr (\",\" expr)* \",\"?)? \")\"   // same line, not tuple-bind
            | \".\" IDENT
            | braceRecOrRecType                    // same line
            | \"<\" sumVariant* \">\"                  // same line",
  "f(a, b)                      // App(App(f, a), b)
thunk()                      // App(thunk, Leaf)
Point { x := 1, y := 2 }     // named-arg call or record constructor
Record { x : Nat, y : Nat }  // anonymous record type
Enum.for(\"MFrame\", MFrame) < To : [Tree], Res : [Tree] >
xs.map(succ).head",
  note: [
    - *`e?` (early return).* Produces `("Try", (nm, e))`. During desugaring, `?` bubbles upward through `App`, `BinOp`, `Pipe`, `Field`, `Let`, and `If` (stopping at lambdas), emitting `TryBind` / `TryIf`. In `expr.disp`, `TryBind` calls `<Type>.and_then` (e.g. `Option.and_then` or `Result.and_then`), or in raw/untyped `Tree` mode checks `r.fst == "Ok"` and unwraps `r.snd`.
    - *`e(...)` (call).* Must start on the same line as `e` and not begin a tuple bind `(...) <-`. Empty `e()` passes the leaf `t` (`App(e, Leaf)`). Multi-argument calls curry left-associatively.
    - *`e.field` (projection / UFCS).* Elaboration tries in order: (1) `.fst`/`.snd` pair accessors (`pair_fst`/`pair_snd` or `elab_settings`), (2) locally bound qualified recursive name (`Eff.bind` inside `impl Eff`), (3) static dotted binding or static module/record field, (4) anonymous `Record { ... }` field layout in checked mode, (5) recursive local method or type-directed record/impl owner (`lib/frontend/fields.disp`), (6) `dot` hook, (7) top-level function in scope (UFCS: `x.f(a)` ≡ `f(x, a)`), (8) recorded `__method__` entry, (9) runtime `field(e, "field")` hook or fallback application `e(("field", t))`.
    - *`e { ... }` (same-line brace application).* Triggers when `classify_brace` sees a record literal or record type. When `f` has tracked `__params__` metadata, `f { x := a, y := b }` checks names for duplicates/unknowns, fills defaults from `RecType` metadata, and reorders to positional calls. When `T` has tracked `__rec_fields__` metadata in checked mode, `T { x := a, y := b }` lowers directly to right-nested pairs.
    - *`e < ... >` (same-line sum application).* Triggers when `<` is followed by `>`, an uppercase identifier, or `ident :`; if parsing `< ... >` fails, falls back to the `<` comparison operator.
  ],
  breakable: true,
)

== Binders

#rule(
  "lambda, Pi & implicit binders",
  "lam      ::= \"{\" (param (COMMA param)* COMMA?)? \"}\" \"=>\" expr
pi       ::= \"{\" (param (COMMA param)* COMMA?)? \"}\" \"->\" expr
param    ::= IDENT (\":\" expr)?
implicit ::= \"[\" IDENT (\":\" expr)? (\",\" IDENT (\":\" expr)?)* \"]\" \"->\" expr",
  "{x, y} => pair(x, y)
{x : Nat, y : Nat} => x + y
{A : Type, x : A} -> A
[A, B] -> A -> B -> A",
  note: [Braced `{ ... }` is classified by balanced lookahead: followed by `=>` it is a value lambda (`Lam` / `TypedLam`), followed by `->` it is a dependent Pi type (`Pi` / `PiEnd`). Each parameter in `{ ... } ->` is parsed independently with no right-to-left type inheritance; an omitted `: Type` in a `Pi` defaults to `("Var", "Any")`. When `Pi` is in scope, `Pi`/`PiEnd`/`Arrow` elaborate through `Pi(dom, {x} => cod)`; in bootstrap scopes without `Pi`, they fall back to `TypedLam`.

  Untyped bracket binders `[A, B] -> body` parse as `ImplicitBinder` and desugar to erased `Implicit({A} => ...)`; `:=>` skips them when peeling runtime parameters. Typed bracket binders `[S : Sig, R : Type_0] -> body` parse as `ImplPi` (elaborating identically to `Pi`), are peeled by `:=>`, and are inferred automatically at checked call sites from explicit arguments and expected types; prefix `@fn` suppresses implicit insertion to pass them explicitly.],
)

== Blocks and statements

#rule(
  "block",
  "block ::= \"{\" stmt* expr SEMI? \"}\"
stmt  ::= \"let\" \"rec\"? IDENT declRhs SEMI
        | \"let\" \"rec\"? tuplePat \":=\" expr SEMI
        | \"let\" declName? \"{\" recPatField (SEP recPatField)* SEP? \"}\" \":=\" expr SEMI
        | IDENT (\"++\" | \"--\") SEMI                // followed by \";\", \"}\", or newline
        | IDENT \"<-\" expr SEMI
        | tuplePat \"<-\" expr SEMI
        | expr SEMI                                 // bare effect statement when not last
tuplePat    ::= \"(\" patElem (\",\" patElem)* \")\"
patElem     ::= IDENT | tuplePat
recPatField ::= IDENT (\":=\" IDENT)?",
  "{
  let (a, (b, _)) := nested_pair
  a++
  line <- IO.read_file(\"foo.disp\")
  IO.eprint(\"done\")
  (a, b)
}",
  note: [A brace expression that is not a lambda, Pi, record literal, or record type parses as a block. Statements bind sequentially:
    - `let (a, (b, c)) := e` supports arbitrarily nested tuple patterns (`_` discards a slot). Flat 2-element tuples lower to `LetPair`; deeper/n-ary patterns lower to a temporary plus `.fst`/`.snd` projections.
    - `let { x, y := yy } := e` and `let Point { x, y := yy } := e` destructure anonymous `Record { ... }` values by field name (with optional `field := local` renaming and automatic type propagation).
    - `seq([h1, h2, ...], goal)` desugars to right-nested `seq(h1, seq(h2, ..., goal))` (`seq([], goal)` lowers to `goal`).
    - `x++` and `x--` (when followed by `;`, `}`, or newline) parse as `IncDec` and desugar to `let x := x + 1` / `let x := x - 1`.
    - `x <- e` and `(a, b) <- e` desugar to `eff_bind(e, {x} => rest)` (resolving `eff_bind` in ambient scope).
    - Any non-final expression `e` before another statement desugars to a discarded effect bind `eff_bind(e, {_} => rest)`.
    - A block-level `let x : T := v` in checked mode emits a `CheckLet` obligation when both `v` and `T` are closed and non-recursive; `let x :: T := v` records the type locally without verification.],
)

== Conditionals and pattern matching

#rule(
  "if & if let",
  "ifExpr    ::= \"if\" (\"(\" expr \")\" | expr) block \"else\" (block | ifExpr | ifLetExpr)
ifLetExpr ::= \"if\" \"let\" pat \"=\" expr block \"else\" (block | ifExpr | ifLetExpr)",
  "if (n == 0) { 1 } else if (n == 1) { 1 } else { n }
if let Stem((k, v)) = entry { v } else { t }",
  note: [Parentheses around an `if` condition are optional, and both branches must be braced blocks (or `else if` / `else if let` chains). `if` elaborates via `cond`, closing each branch over the free variables shared by the branches so only the taken branch is evaluated. `if let pat = scrut { th } else { el }` desugars directly to a two-arm `Match` with a `_` wildcard fallback.],
)

#rule(
  "match & patterns",
  "matchExpr ::= \"match\" expr \"{\" matchArm (SEP matchArm)* SEP? \"}\"
matchArm  ::= pat \"=>\" expr
pat       ::= NAT | CHAR | STRING
            | \"[\" \"]\"
            | \"[\" IDENT (\",\" IDENT)* (\",\" \"...\" IDENT)? \"]\"
            | \"[\" \"...\" IDENT \"]\"
            | declName (\"(\" (patElem (\",\" patElem)*)? \")\" | (IDENT | tuplePat)*)",
  "match xs {
  [] => 0
  [h, ...tl] => 1 + length(tl)
}
match node {
  Leaf => 0
  Stem(c) => 1
  Fork(l, r) => 2
}
match tok {
  Frame.Tag(b, (l, r)) => l
  0 => t
  succ(k) => k
  \"Ok\" => t
  _ => t
}",
  note: [Patterns support:
    - *Literals & lists:* decimal `Nat` (`0`, `42`), char (`'a'`, `'\n'`), string (`"Ok"`), empty list `[]`, fixed-length lists `[a, b]`, and spread lists `[h, ...tl]` / `[...tl]`.
    - *Natural successor:* `succ(n)` or `succ n` (tests `is_fork`, binds `pair_snd`).
    - *Raw tree constructors:* `Leaf`, `Stem(c)`, `Fork(l, r)` (when all non-wildcard arms are raw tree constructors not shadowed by a registered enum tag; lowered via `is_leaf`/`is_stem`/`is_fork`/`stem_child`/`pair_fst`/`pair_snd`).
    - *Qualified and unqualified variants:* `Ctor`, `Enum.Ctor(a, b)`, or space-separated `Enum.Ctor a b`, with nested tuple destructuring in argument slots (`Frame.Tag(b, (l, r))` ≡ `Frame.Tag b (l, r)`). Ambiguous unqualified tags across multiple enums in scope are an elaboration error.
    - *Wildcard:* `_` matches any value without binding.],
  breakable: true,
)

== Tuples, lists, records, record types, and sum types

#rule(
  "tuples, ascription & lists",
  "parenExpr ::= \"(\" expr \")\"
            | \"(\" expr \":\" expr \")\"
            | \"(\" expr \",\" expr (\",\" expr)* \",\"? \")\"
listExpr  ::= \"[\" \"]\"
            | \"[\" expr (\",\" expr)* (\",\" \"...\" expr)? \",\"? \"]\"
            | \"[\" \"...\" expr \",\"? \"]\"",
  "(t : Unit)          // ascription
(a, b, c)           // Tuple -> pair(a, pair(b, c))
[1, 2, 3]           // List -> pair(1, pair(2, pair(3, t)))
[h, ...tl]          // ListSpread -> pair(h, tl)",
  note: [Ascription `(e : T)` evaluates to `e` (and in checked mode emits a `CutHint` obligation when both `e` and `T` are closed; `as(T, e)` elaborates identically when `as` is the standard erased binding). Tuples require at least two elements and desugar to right-nested `pair` calls. Lists are right-nested pairs terminated by `t`; `[h, ...tl]` terminates with `tl`.],
)

#rule(
  "records & record types",
  "recordVal    ::= \"{\" \"}\" | \"{\" recField (SEP recField)* SEP? \"}\"
               | \"{\" \"...\" expr (SEP recField)* SEP? \"}\"
recField     ::= IDENT \":=\" expr
recType      ::= \"{\" recTypeField (SEP recTypeField)* SEP? \"}\"
recTypeField ::= IDENT (\":\" expr)? (\":=\" expr)?",
  "{ x := 1, y := 2 }
Point { ...p, x := 10 }
{ ...elab_settings, seed_row := ROW_ELIM }
{ x : Nat, y : Nat := 0 }
Record { left : Nat, right : Nat }
export Record.new(\"Point\") { x : Nat, y : Nat }",
  note: [A brace starting with `IDENT :=` (where `IDENT` is not `let`, `if`, or `open`) or empty `{}` is a `Record` literal, elaborating through `make_record` and `list_const` (or directly to right-nested pairs when passed to a known record constructor). A brace starting with `...base` is a `RecordUpdate`: when applied to a known `Record { ... }` type or when `base` has a known `Record { ... }` type, it rebuilds the record pair replacing only the named fields; otherwise (such as `elab_settings`), it prepends `(key, val)` overrides onto `base`.

  A brace starting with `IDENT :` is a `RecType` literal. In `lib/frontend/expr.disp`, `RecType` elaborates directly to a schema tree:
  - In checked mode with `Record`, `Pi`, and `Type` in scope: to `CheckedDepRecSchema` when `Sigma` is in scope and any later field type mentions an earlier field name, otherwise to `CheckedRecSchema`.
  - In raw mode or when those formers are absent: to `RawRecSchema`.
  - Under `Record { ... }` in checked mode (with `Record`, `Pair`, `Sigma` in scope), `expr.disp` lowers the `RecType` directly into a zero-overhead `Pair`/`Sigma` telescope (or `Unit` if empty).
  Field defaults (`:= d`) are extracted by `module.disp` for named-argument calls.],
)

#rule(
  "sum types & effect schemas",
  "sumType    ::= \"<\" (sumVariant (SEP sumVariant)* SEP?)? \">\"
sumVariant ::= IDENT
             | IDENT \":\" \"[\" (expr (\",\" expr)* \",\"?)? \"]\"
             | IDENT \":\" \"{\" (param (COMMA param)* COMMA?)? \"}\" (\"->\" sumTyExpr)?
             | IDENT \":\" sumTyExpr",
  "export Enum.new(\"Color\", < Red, Green, Blue >)
export Enum.new(\"Option\", {A} => < None, Some : [A] >)
export Enum.new(\"Shape\", < Dot, Box : { w : Nat, h : Nat } >)
export Effect.new(\"State\", <
  Get : { } -> Nat
  Put : { val : Nat } -> Unit
>)",
  note: [A `SumType` `< ... >` supports five variant shapes: nullary `Tag`, single-type `Tag : T`, positional slot list `Tag : [A, B]`, named-field payload `Tag : { x : A, y : B }` (`Named`), and effect operation `Op : { x : A } -> R` (`EffOp`). In `expr.disp`, `SumType` elaborates to `CheckedSumSchema` (when not raw and `ADT`, `Implicit`, `Pi`, `Bool` are in scope) or `RawSumSchema`, wrapped in `TaggedSumSchema` when `enum_tag` is bound. Two enum/effect schemas combine with `+` (`Enum.merge`).],
)

#rule(
  "use expression",
  "useExpr ::= \"use\" \"raw\"? STRING (\"{\" recField (SEP recField)* SEP? \"}\")?",
  "let nat := use raw \"lib/nat.disp\"
let inst := use \"my_functor.disp\" { add := Nat.add, start := 0 }",
  note: [Loads a module and evaluates to its export record. Optional `{ k := v, ... }` fills satisfy the target module's `given` parameters. `use raw` loads values without verifying annotations or `given` constraints. Top-level `open use`, `x := use`, `let x := use`, and `given` defaults with `use` are resolved by `module.disp` and `loader.disp` with cycle detection and disk/session caching.],
)

== What the brackets mean

#table(
  columns: (auto, 1fr),
  stroke: (x, y) => if y == 0 { (bottom: 0.6pt) } else { none },
  inset: (x: 6pt, y: 4pt),
  table.header[*Bracket*][*Forms in `lib/frontend/parse.disp`*],
  [`{ ... }`], [Followed by `=>`: value lambda. Followed by `->`: dependent Pi type. Empty `{}` or leading `id :=`: record value. Leading `id :`: record type schema (`RecType`). Otherwise: statement block ending in an expression.],
  [`< ... >`], [Sum / enum / effect schema (`SumType`), standalone or in same-line postfix application `f < ... >`.],
  [`[ ... ]`], [Followed by `->`: erased implicit binder (`ImplicitBinder`). Otherwise: list literal (`List`) or spread list (`ListSpread`), or positional slot list directly after `:` in a sum variant.],
  [`( ... )`], [Grouping `(e)`, ascription `(e : T)`, tuple `(a, b, ...)`, tuple pattern in `let`/`<-`/`match`, or same-line call arguments `f(a, b)`.],
)

= Native frontend AST

The native frontend represents every AST node as a tagged Disp tree (right-nested
pairs `("Tag", payload)`). Optional fields use `t` (`Leaf`) for none and `t(v)`
(`Stem(v)`) for present; declaration types distinguish checked `:` (`t(ty)`) from
unchecked `::` (`(t, ty)`).

== Pipeline

1. *Lexer (`lib/syntax/vm.disp:vm_lex`, `disp_lex`)* → `List(GTok)` with leading trivia and byte offsets.
2. *Surface parser (`lib/frontend/parse.disp:parse_disp_surface`)* → `Ok(List(FrontSyntaxItem)) | Err(Str)`. Preserves all surface constructs and round-trips through `lib/frontend/pretty.disp`.
3. *Desugarer (`lib/frontend/desugar.disp:desugar_front_items`, `desugar_front_expr`)* → `List(FrontItem)` / `FrontExpr`. Eliminates surface-only items and expressions (`parse_disp_source` runs lex + parse + desugar).
4. *Expression elaborator (`lib/frontend/expr.disp:elab_expr`)* → `Ok((PreCir, DependencyLog)) | Err(Str)`, lowered to runtime `Tree` via `lib/frontend/cir.disp:cir_core_to_tree_checked`.
5. *Module driver & loader (`lib/frontend/module.disp:front_step`, `lib/frontend/loader.disp`)* → pull-driven state machine yielding `EmitItem`, `NeedFile`, `NeedVerify`, `Done`, or `Failed`, verifying checked batches against `core/kernel.disp:check_cert`.

== `FrontSyntax` and `FrontExpr` nodes

```
// Core & canonical FrontExpr nodes (accepted by lib/frontend/expr.disp)
("Leaf", t)
("Num", nat)
("U64Lit", text)
("F64Lit", text)
("Str", codepoints)
("Lit", tree_val)                           // pre-evaluated literal (internal)
("TagLit", (full_nm, short_nm))             // resolved enum tag (internal)
("Var", name)
("Sugar", hook_name)                        // resolved via elab_settings, then scope
("Span", ((line, col), expr))               // optional source-span wrapper

("App", (fn_e, arg_e))
("Lam", (name, body_e))
("TypedLam", (name, (ty_e, body_e)))
("ScopedLam", (name, (ty_e, body_e)))       // pre-elaborated local binder type (internal)
("Rec", (name, body_e))
("Pi", (name, (dom_e, cod_e)))              // non-final Pi in a { ... } -> group
("PiEnd", (name, (dom_e, cod_e)))           // final Pi in a { ... } -> group
("Arrow", (dom_e, cod_e))
("Ann", (val_e, ty_e))
("Opaque", (((ns_pfx, nm), ty_e), lam_e))   // added by desugar for checked Eq/SimSquare lambdas

("Let", (name, (val_e, body_e)))
("TypedLet", (name, (decl_ty, (val_e, body_e))))  // decl_ty: t(ty) for ':', (t, ty) for '::'
("LetPair", ((a, b), (val_e, body_e)))
("If", (cond_e, (then_e, else_e)))
("Match", (scrut_e, arms))                  // arm: (pat, body_e)
("BinOp", (op_str, (lhs_e, rhs_e)))
("Pipe", (arg_e, fn_e))
("Field", (recv_e, field_name))
("TryBind", (name, (val_e, body_e)))        // produced by desugaring Try
("TryIf", (cond_e, (then_e, else_e)))       // conditional containing TryBind

("List", elems)
("ListSpread", (elems, tail_e))
("Record", fields)                          // field: (name, val_e)
("RecType", fields)                         // field: (name, t | t(ty) | ("OptTyDef", (opt_ty, dflt)))
("SumType", variants)                       // variant: (name | ("Named", ...) | ("EffOp", ...), tys)
("Use", (path, (is_raw, opt_fills)))

// Surface-only FrontSyntax expression nodes (eliminated by lib/frontend/desugar.disp)
("Tuple", elems)                            // -> right-nested Sugar("pair") apps
("LetTup", (names, (val_e, body_e)))        // -> LetPair or nested Let + .fst/.snd
("IncDec", (name, (op_str, body_e)))        // -> Let(name, BinOp("+"|"-", Var(name), Num(1)), body)
("IfLet", (pat, (scrut_e, (th_e, el_e))))   // -> 2-arm Match with wildcard fallback
("ImplicitBinder", (params, body_e))        // -> nested App(Sugar("Implicit"), Lam(p, ...))
("Try", (unique_nm, expr))                  // -> bubbled TryBind / TryIf
("ArrowDef", (is_rec, (is_chk, (opt_ty, body_e))))  // -> peeled Lam chain (+ Rec)
("Proven", (val_e, proof_e))                // declaration RHS with explicit `by` proof
```

A `Match` / `IfLet` pattern `pat` has shape `(head, opt_binders)` where `head`
is `("LitNum", nat)`, `("LitStr", str)`, `("ListNil", [])`, `("ListCons", has_spread)`,
or `(full_name, short_name)`, and `opt_binders` is `t` or `t(slots)` (each slot
an identifier string or `("Tup", sub_slots)`).

== `FrontSyntaxItem` and `FrontItem` nodes

```
// Canonical FrontItem nodes (consumed by lib/frontend/module.disp)
("Def", (name, (opt_ty, val_e)))
("Let", (name, (opt_ty, val_e)))
("GuardDef", (guard_e, (name, (opt_ty, val_e))))
("Given", (name, (opt_ty, opt_dflt_e)))
("Open", expr)
("Export", expr)
("Test", (lhs_e, rhs_e))
("RawBlock", items)
("ItemGroup", items)

// Surface-only FrontSyntaxItem nodes (lowered to ItemGroup by lib/frontend/desugar.disp)
("MutualBlock", items)
("ImplBlock", (ns_name, items))
("DataDecl", (name, (params, variants)))
("RecordDecl", (ctor_name, (type_name, params)))
```

Internally, `module.disp` also pushes `("RestoreRaw", bool)` and
`("CheckGiven", (name, ty_e, defaults))` onto its item queue while stepping.

== Module visibility and verification

#table(
  columns: (auto, 1fr),
  stroke: (x, y) => if y == 0 { (bottom: 0.6pt) } else { none },
  inset: (x: 6pt, y: 4pt),
  table.header[*Item*][*Visibility & driver behavior*],
  [`name := expr` (`Def`)], [*Exported.* Compiles `expr`, consults any incumbent guard, binds `name`, and records a checked obligation if annotated with `:`.],
  [`let name := expr` (`Let`)], [*Private* under the pristine `let` binding (or passes through a shadowing `let` decorator when present).],
  [`guard(g) name := expr`], [*Exported.* Evaluates `g` in checked mode and installs it as the guard policy for `name`.],
  [`given name : T := d`], [Module parameter; fills from `use "p" { ... }` or default `d` are verified against `T` in checked mode.],
  [`open expr`], [Brings record/module/bundle fields into scope. Private in files with their own `Def`/`GuardDef`/`Export` items; re-exported in pure-open barrel files.],
  [`export expr`], [Exports all fields of a module/record variable, record literal, or schema bundle (`Enum.new`, `Record.new`, `Effect.new`).],
  [`test lhs = rhs`], [Evaluates both sides and checks structural tree equality.],
)

Each checked declaration keeps its certificate slot across aliases, re-exports,
and record fields; `lib/frontend/loader.disp` verifies each `NeedVerify` batch
against the pinned `core/kernel.disp:check_cert` under the configured capability
row, rechecking exact slots whenever an import is used under a weaker row.

= Appendix: Legacy browser editor parser

The browser editor's standalone TypeScript parser (`website/src/lib/editor/parse.ts`)
accepts several older or experimental forms that are *not* supported by the live
native frontend (`lib/frontend/parse.disp`):

- `if c then a else b` with `then` / unbraced branches (native requires braced `{ ... }` blocks).
- `match c : M { ... }` with a custom matcher expression `M`.
- Postfix indexing `xs[k]`.
- Bare `_` as a `Hole` metavariable expression (in native Disp, `_` is only a regular identifier / discard binder).
- Unicode aliases `△` (for `t`) and `→` (for `->`).
- Computed record keys `{ (K) := v }`, faced records `{ #name := v }`, and record field puns `{ a := 1, b }`.
- Parameter defaults inside lambda or Pi binders `{x : Nat := 30} => x` (native parses `:= d` defaults only on `RecType` fields `{ x : Nat := 30 }`).
- Right-to-left type inheritance in `{A, B : Type} -> ...` (in native Disp, each Pi parameter is parsed independently and untyped parameters default to `Any`).
- Empty call `x.f()` as a no-op (in native Disp, `e()` applies the leaf combinator: `App(e, Leaf)`).
