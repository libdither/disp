#set document(title: "Disp Surface Syntax")
#set page(margin: 2cm, numbering: "1")
#set text(font: "New Computer Modern", size: 10.5pt)
#set heading(numbering: "1.")
#show heading.where(level: 1): set text(size: 18pt, weight: "bold")
#show heading.where(level: 2): set text(size: 14pt)
#show heading.where(level: 3): set text(size: 11.5pt, style: "italic")
#show link: set text(fill: rgb("#0b63b0"))

// Production + optional one-line note + disp-source example.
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
  Surface grammar and AST of `.disp` source files.\
  The native frontend parses #raw("FrontSyntax") in #raw("lib/frontend/parse.disp").
  #raw("lib/frontend/desugar.disp") lowers it for #raw("lib/frontend/expr.disp")
  and #raw("lib/frontend/module.disp").
]
#v(1em)

= Lexical structure

== Whitespace and comments

Whitespace (spaces, tabs, newlines) separates tokens. Line comments
start with `//` and run to end of line. Block comments `/* ... */` may
span multiple lines and do not nest.

```disp
// line comment
let x := t   // trailing comments work too
/* block
   comment */
```

== Tokens

#table(
  columns: (auto, 1fr, auto),
  align: (left, left, left),
  stroke: (x, y) => if y == 0 { (bottom: 0.6pt) } else { none },
  table.header[*Category*][*Pattern / members*][*Example*],
  [Contextual words], [`use`, `open`, `match`, `if`, `else`, `let`, `test`, `guard` and `given`. The parser recognizes each in context. A module may also bind the names `let` and `test`.], [`use`],
  [Identifier],  [`[A-Za-z_][A-Za-z0-9_']*`, excluding the bare leaf `t`], [`foo_bar`, `x'`, `_priv`],
  [Leaf],        [`t` (not followed by an identifier char) or `△`],       [`t`, `△`],
  [String],      [`"..."` (no escape sequences). A `use` argument, or a term: a string literal is the `List` of its codepoint `Nat`s (so `"A"` ≡ `[65]`), giving a deterministic, distinct tree per spelling — used as record/coproduct field-name tags.], [`"lib/foo.disp"`, `"respond"`],
  [Punctuation], [`(`  `)`  `{`  `}`  `[`  `]`  `<`  `>`  `,`  `.`  `=`  `==`  `!=`  `&&`  `||`  `*`  `+`  `<->`  `:`  `::`  `:=`  `:=>`  `;`  `=>`  `->`  `→`  `<-`  `#`], [`{x} => x`, `{A, B : Type} -> A * B <-> B * A`],
)

A `t` adjacent to identifier characters is lexed as part of the identifier
(`ty`, `t1` --- only the bare `t` is the leaf).

== Hole marker `_`

`_` is the single-underscore *hole token*. Its meaning is position-sensitive:

#table(
  columns: (auto, 1fr),
  stroke: (x, y) => if y == 0 { (bottom: 0.6pt) } else { none },
  inset: (x: 6pt, y: 4pt),
  table.header[*Position*][*Meaning*],
  [binder name slot --- `{_ : T} -> e`],  [anonymous binder (equivalent to `T -> e`)],
  [type slot --- `{x : _} -> e`],         [omitted type; elaboration infers it],
  [atom --- `f _`],                       [fresh metavariable],
)

`_foo` remains a regular identifier; only the bare single underscore is a
hole token.

= Grammar

The `expr` grammar covers both term and type positions. Three separator
shorthands are used below:

```ebnf
COMMA ::= "," | NEWLINE
SEMI  ::= ";" | NEWLINE
ARROW ::= "->" | "→"    (* the type arrow: a thin binder is a Pi type *)
FAT   ::= "=>"          (* the value-lambda arrow *)
```

Trailing separators are always allowed.

== Programs, record bodies, and items

A file is an ordered sequence of declarations, imports and tests.
A bare declaration normally exports a binding. A module-level `let`
keeps it private. The parser recognizes `test lhs = rhs` as an
assertion. The form `open given { ... }` introduces module parameters.
The grammar below shows the common forms. See `lib/frontend/parse.disp`
for the complete item parser, including records, mutual definitions,
namespaces and raw blocks.

#rule(
  "program",
  "program  ::= recBody",
  "open use \"lib/prelude.disp\"
identity_here := {x} => x
test identity_here(t) = t",
  note: [A loaded module exposes its exported fields to `use`. The usual `let` keeps a declaration local to the module. Opening a module brings its exports into scope.],
)

#rule(
  "recBody",
  "recBody  ::= (recMember SEMI)* recMember? SEMI?
recMember ::= field | let | equation | \"open\" expr | givenBlock   // givenBlock: file level only",
  "open use \"lib/surface.disp\"
let helper := {x} => succ(x)
add_one : Nat -> Nat := {x} => helper(x)
test add_one(2) = 3",
  note: [The driver processes members in order so later declarations can reference earlier ones.],
)

#rule(
  "field",
  "field    ::= (\"guard\" \"(\" expr \")\")? \"rec\"? IDENT annotation? assign expr (\"by\" expr)?
annotation ::= \"::\" expr | \":\" expr (\"keeps\" law)?
assign     ::= \":=\" | \":=>\"",
  "open use \"lib/surface.disp\"
open use raw \"lib/guards.disp\"
guard(freeze) answer : Nat := 3
inc : {n : Nat} -> Nat :=> succ(n)
twice :: {n : Nat} -> Nat :=> inc(inc(n))",
  note: [A bare declaration requests an exported binding. The incumbent guard controls a reassignment, including one introduced by opening a module. The checker verifies the value the guard actually installs. See `lib/surface_core.disp` for the request vocabulary and `test/guards.cases` for accepted and rejected requests.

  In a checked module, `:` requests verification. A trailing `by` supplies an explicit proof for that request. The `::` form records an unchecked annotation that can guide field resolution. `:=>` binds the leading named parameters of the annotation around the body. With `rec`, the final named group is recursive and earlier groups stay outside the fixed point.],
)

#rule(
  "keeps (laws about functions)",
  "law        ::= expr (\"=>\" expr)+          // one relation per argument, then one for the result
keepsBlock ::= \"keeps\" \"(\" law \")\" \"{\" ((field | let) SEMI)* (field | let) SEMI? \"}\"",
  "open use \"lib/surface.disp\"
open use \"lib/keeps.disp\"
bump : Pair(Nat, Nat) -> Nat keeps Low(Nat, Nat) => Eq := {p} => succ(p.fst)
keeps (Low(Nat, Nat) => Eq) {
  public : Pair(Nat, Nat) -> Nat := {p} => p.fst
}",
  note: [`f : A -> B keeps R => S := v` means `f : A -> B := v` followed by a theorem `f_keeps : Keeps(A, B, R, S, f)`, for which `Keeps.propose` suggests a proof. The function does not change. The theorem says that inputs related by `R` give outputs related by `S`, and an unproved theorem rejects the module. Each further argument takes its own relation. The relations are read before `f` is declared, or where the block starts, and the theorem is about exactly the value that was declared. So redefining a name, even `Keeps`, cannot change a law. A guard that drops the function or its theorem is an error. `f` needs a checked, plain arrow type. In a `keeps` block every declaration must have the law, and anything else in the block is a parse error. `keeps` is refused on `raw`, `mutual`, guarded and block-local declarations. It stays an ordinary identifier elsewhere. See `lib/keeps.disp` for the relations and `test/keeps.cases` for accepted and rejected laws.],
)

#rule(
  "let",
  "let      ::= \"let\" \"rec\"? IDENT annotation? assign expr (\"by\" expr)?",
  "let local_id := {x} => x",
  note: [A module-level `let` normally makes its binding private. The parser emits a `Let` item. The module elaborator handles the original private-write operation directly and calls a shadowing decorator when present. A block-local `let` introduces a lexical binding.],
)

#rule(
  "equation (tests)",
  "equation ::= \"test\" expr \"=\" expr",
  "test ({x} => x)(t) = t",
  note: [The parser emits a `Test` item. In a module with the usual `test` binding, or none, the elaborator evaluates both sides directly. A shadowing `test` is applied to the left side first. The test compares trees by structure. A shared handle establishes equality immediately, but different handles may denote equal trees.],
)

#rule(
  "givenBlock (module dependencies)",
  "givenBlock ::= \"open\" \"given\" \"{\" givenEntry ((NL | \",\" | \";\") givenEntry)* \"}\"
givenEntry ::= IDENT \":\" lineExpr (\":=\" lineExpr)?",
  "open given {
  add : Nat -> Nat -> Nat
  start : Nat := 0
}",
  note: [Each entry becomes a `Given` item. The module loader checks the supplied value or the default against its declared type. See `test/modules.cases` and `lib/frontend/module.disp`.],
)

== Expressions

#rule(
  "expr",
  "expr     ::= binder | implicit | pathExpr (ARROW expr)?
pathExpr ::= orExpr ((\"<->\" | \"<->[\" expr \"]\") orExpr)?
orExpr   ::= andExpr (\"||\" orExpr)?
andExpr  ::= cmpExpr (\"&&\" andExpr)?
cmpExpr  ::= sumExpr ((\"==\" | \"!=\") sumExpr)?
sumExpr  ::= prodExpr (\"+\" sumExpr)?
prodExpr ::= app (\"*\" prodExpr)?",
  "{A, B : Type} -> A * B -> B * A
[A, B] -> A * (B + C) -> (A * B) + (A * C)
undistribute(distribute(p)) <-> p
f <->[Nat -> Nat] g",
  note: [Infix precedence (tightest to loosest): `*` (`Pair`, right-assoc), `+` (`Either`, right-assoc), `==`/`!=` (non-assoc), `&&` (right-assoc), `||` (right-assoc), `<->`/`<->[T]` (`Path(T, a, b)`, non-assoc, inferring `T` from local/annotated endpoint types unless overridden with glued `<->[T]`), and `ARROW` (`->`/`→`, right-assoc, desugaring to an anonymous `Binder`).],
)

#rule(
  "binder",
  "binder      ::= \"{\" binderParam (COMMA binderParam)* COMMA? \"}\" (ARROW | FAT) expr
implicit    ::= \"[\" IDENT (\":\" \"Type\")? (COMMA IDENT (\":\" \"Type\")?)* \"]\" ARROW expr
binderParam ::= (IDENT | \"_\") (\":\" expr)? (\":=\" expr)?",
  "{x} => x                       // value lambda
{A, B : Type, x : A} -> B      // grouped thin binder (`A` inherits `: Type`)
[A, B] -> A -> B -> A          // erased Implicit binder (skipped by `:=>`)
{x : Nat, t : Nat := 30} => x  // named-arg default on `t`
{x : Nat} -> Vec(x)            // Pi type: thin arrow, annotated params
{_ : Nat} -> B                 // anonymous domain (same as Nat -> B)",
  note: [The arrow decides the reading. A fat `=>` binder is a *value lambda*. A thin `->` binder is a *Pi type* wherever it appears: it desugars to an application of the library `Pi` former (`{x : A} -> B` compiles to the same tree as `Pi A ({x} => B)`), so every parameter needs its `: T` — a missing annotation is an elaboration error pointing at `=>`. In a thin `->` binder, untyped parameters immediately preceding a typed parameter inherit its type (`{A, B, C : Type}` ≡ `{A : Type, B : Type, C : Type}`). Bracket binders `[A, B] -> body` (optionally `[A, B : Type] -> body`) desugar to nested `Implicit({A} => …)` erased `Type` quantifiers; `:=>` skips leading/interleaved `Implicit` wrappers and binds only runtime named parameters. Scopes where no `Pi` former is bound (bootstrap files before the kernel) keep the legacy lambda reading of thin binders. A binder must have at least one param; `{} ARROW body` is a parse error. Multi-param `{p1, ..., pn}` desugars right-associatively to `{p1} => ... => {pn} => body` (same for `->`). A param's optional `:= expr` is a *named-argument default* (see § Calling convention): pure caller-side metadata, dropped from the binder itself (`{y := d} => b` compiles as `{y} => b`). Because `:=` otherwise classifies a brace as a recValue, a brace whose params carry defaults is recognised as a binder by its trailing arrow (`{ y : B := d } => body`).],
)

#rule(
  "app",
  "app      ::= atom bracedCall?\nbracedCall ::= recValue          // on the same line as the atom",
  "f(x, y)                          // f(x)(y): the same tree
F(A, B)
f { x := a, y := b }           // named call (any order; == f(a, b))
f { x := a }                   // uses the declared default for y",
  note: [Application is written with a call, `f(a, b)`, a postfix on the atom (see `atom`). `f(a, b)` and `f(a)(b)` are the same tree, and a function given too few arguments is a partial application. A space between a function and its argument is a parse error, so `f x`, `f (x)` and `f [x]` are all rejected. The only spaced forms left are not application: a declaration's decorator (`guard(g) NAME := v`), the test marker (`test f(x) = y`), and the fixed keywords.

  *Calling convention (named / default / reorderable arguments).* A brace call `f { x := a, y := b }` uses named arguments when the elaborator tracks parameter names for `f`, as it does for generated record constructors. Each supplied name must match a parameter and occur only once. The elaborator in `lib/frontend/expr.disp` fills omitted parameters with their declared defaults and orders the arguments by parameter position. For parameters `x` and `y`, both field orders produce the same tree as `f(a, b)`. If no parameter signature is tracked or a required parameter is missing, the call passes the record as an ordinary argument.],
)

#rule(
  "atom",
  "atom      ::= simple postfix*
postfix   ::= \".\" IDENT                     // projection
            | \"[\" expr \"]\"                   // index (glued): xs[1]
            | \"(\" (expr (\",\" expr)*)? \")\"    // call (glued): x.f(a, b)
simple    ::= \"(\" expr (\":\" expr | \",\" expr (\",\" expr)* \",\"?)? \")\"
            | match
            | if
            | implicit
            | braced
            | array
            | coproductType
            | \"use\" \"raw\"? STRING
            | STRING
            | LEAF
            | NUM
            | IDENT
            | \"_\"
match     ::= \"match\" app (\":\" simple)? \"{\" matchArm ((\",\" | SEMI) matchArm)* (\",\" | SEMI)? \"}\"
matchArm  ::= IDENT IDENT* \"=>\" matchExpr   // Ctor + zero or more binders (\"_\" discards)
matchExpr ::= expr that spans newlines freely but stops before the next arm (\"Ctor binder* =>\")
if        ::= \"if\" ifHead \"then\" ifBody \"else\" ifBody
            | \"if\" ifHead block \"else\" (block | if)   // braced branches
ifHead    ::= app                                    // boolean conditional -> `cond`
            | \"let\" IDENT IDENT* \"=\" app              // variant test-and-bind
ifBody    ::= matchExpr (multi-line) | newline-terminated expr (line mode)
braced    ::= recValue | recType | block
recValue  ::= \"{\" \"}\"
            | \"{\" recBody \"}\"      // fields: recField
recField  ::= \"#\"? (IDENT | \"(\" expr \")\") (\":\" expr)? \":=\" expr   // # face, (K) key
            | IDENT                            // pun
recType   ::= \"{\" typedField (COMMA typedField)* COMMA? \"}\"
            | \"{\" IDENT (\",\" IDENT)* (\":\" expr)? \"}\"   // bare fields
block     ::= \"{\" (stmt SEMI)* expr SEMI? \"}\"
array     ::= \"[\" (expr (COMMA expr)* COMMA?)? \"]\"
coproductType ::= \"<\" (sumVariant (COMMA sumVariant)* COMMA?)? \">\"
sumVariant ::= IDENT (\":\" (slotList | expr))?
slotList   ::= \"[\" (expr (COMMA expr)* COMMA?)? \"]\"
typedField ::= IDENT (\":\" expr)? (\":=\" expr)?
stmt       ::= let | bind | equation | \"open\" expr
let        ::= \"let\" (IDENT (\":\" expr)? | tuplePat) \":=\" expr
bind       ::= (IDENT | tuplePat) \"<-\" expr
tuplePat   ::= \"(\" IDENT \",\" IDENT (\",\" IDENT)* \")\"   // right-nested pair destructuring (\"_\" skips)",
  "(f(x) : Nat)                    // parenthesized ascription
{ x := t; y := t(t) }           // recValue (2 exported fields)
{ let h := t; x := h }         // recValue (1 exported field, 1 private let)
{ x : A, y : B }               // recType
{ let a := t; f(a) }            // block (no fields, trailing expr)
[1, 2, 3]                      // array: a list ending in the leaf
xs[1]                          // index (glued bracket)
< dot, line : Nat, box : [Nat, Nat] >   // coproductType: 0, 1 and 2 slots
use \"../prelude.disp\"        // loads the module and returns its export record
point.x.fst                    // chained projection",
  breakable: true,
  note: [`atom`'s postfix `.IDENT` binds tighter than application: `f.a(b)` is `(f.a)(b)`. A `(` GLUED to the chain (no space, like `idx[`) is a CALL argument list: `x.f(a, b)` applies a then b to `x.f` and stays postfix-chainable (`Trees.as_items.bounded(50).s_filter(Bool).s_take(5).s_items`); `x.f()` adds no arguments; a spaced `f (a)` is a parse error. A brace call `f{a := 1}` is a link in the same chain, as tight as `.` and a glued call, so the chain continues after it: `f{a := 1}.x` is `(f{a := 1}).x`, and `f{a := 1}(b)` applies `b` to the call's result. Projection first recognizes `.fst` and `.snd`, qualified bindings and statically known module or record fields. For a method, the frontend tries the receiver type (including recursive methods), the `dot` hook, a top-level function and then the recorded method. If none applies, `r.x` calls `field(r, "x")` when the hook is available. Otherwise it applies the receiver to the key, as in `r(pair("x", t))`.

  Both `(e : T)` and the standard `as(T, e)` evaluate to `e`. The checked loader collects a proof obligation when both `e` and `T` are closed. This includes annotations nested in parameter types and local declaration types, even when the local value mentions a binder. It also covers declared types, values, explicit `by` proofs, exported fields, evaluated record defaults, guards and both sides of a test. The importing scope checks annotations in module fills for both `use` and `open use`, even on a module cache hit. An annotation that captures a local binder creates no separate closed obligation for the whole expression. Closed annotations inside it are still collected. Raw loads erase annotations.

  `use STRING` returns the export record. `open use` brings its fields into scope. New bindings shadow old names even for equal values. Each checked signature keeps its proof slot across aliases and re-exports. Under a weaker capability row the loader rechecks the exact slots through each import, including the dependencies of any earlier private premise it reuses.

  Scalar aliases and record fields can forward values through inline lambdas, pipes, local `let` bindings and annotations. A simple local builder can return a parameter or a record of parameters. A local projection forwards a field only if no accessor, method, hook or function intercepts it. A fresh value or opaque call inherits no field certificate.

  Exported records keep field certificates through opens and qualified access. The first field of a given name wins, including in nested records. Reading a whole record uses all its fields. Reading `M.R.x` selects just that field. Scalar and record `given` defaults can use pending proofs in their own batch. Only verified field certificates pass through a fill to a child module.

  `if c then a else b` is the boolean conditional: it desugars to the prelude `cond` (`cond c a b`, a triage-driven select-then-apply — the case table applied to the raw-shape bool, TYPE_THEORY §2.7), with each branch closed over the free vars the two share so only the taken branch is forced (and recursive bodies dodge the eager compile-time K-reduction). `then`/`else` (keywords) bound the first two parts; the else body's tail is mode-sensitive (multi-line `matchExpr` vs newline-terminated). `else if …` chains right-associatively. `match` is now exclusively the *coproduct* cut: arms `Ctor binder* => body` where the constructor name is the tag *by spelling* (a string), desugaring to the §2.6 cut `(prod (pair [\"Ctor\"…] [handlers…])) c` (needs `prod` in scope). (The old boolean `match { true/false }` surface was removed.) A `_` constructor is the wildcard/default arm (its handler is appended past the names, so an unmatched tag falls to it). Multiple binders destructure a right-nested-pair payload (`Ctor a b c` ⇔ `inj \"Ctor\" (pair a (pair b c))`). Each arm body is `matchExpr`, which can span multiple lines — it stops before the next arm pattern. The annotated form `match c : M { arms }` hands the arms to the matcher `M` as a named record, `(M arms) c`, in place of the `prod` cut (e.g. `archive/live-kernel/`'s `case_of T B`). Branches of an `if` may be braced, `if c { a } else { b }`, with `else if` chaining; a braced branch is a block. `if let Tag b1 … bn = e` tests a variant and binds its payload: it desugars to `if (tree_eq (pair_fst e) "Tag")`, with the binders destructuring `pair_snd e` exactly as a `match` arm does, and takes either branch form. A `[` glued to the chain is an *index*: with a literal index, `xs[2]` unrolls to the projection chain `pair_fst (pair_snd (pair_snd xs))`; a computed index `xs[k]` applies the scope's `idx`. `use raw STRING` loads a file's values only: its annotations and `given`s are neither compiled nor verified, which is how files are opened where the kernel is not in scope (the raw prelude, the stream layer).],
)

The `braced` alternatives are distinguished by member shape. A braced
body that contains any `name := expr` field is a `recValue`; one with
only `let`/`bind`/equation/`open` statements and a trailing expression
is a `block`; one with only `let`/equation/`open` statements and no
trailing expression is an empty `recValue`. (The braced classifier keys
on structure: a leading `let` followed by an identifier or tuple pattern,
a depth-0 `:=`, a leading `IDENT <-` or `(a, b, ...) <-`, or a depth-0 bare
`=` each mark a recValue/block body — none of these can occur in binder or
recType content.) Both braced `let` and `bind` accept a right-nested pair
pattern `(a, b, ...)`: `let (a, b, c) := e` binds a fresh temporary to `e`
followed by `let a := tmp.fst`, `let b := tmp.snd.fst`, `let c := tmp.snd.snd`
(and `_` skips a slot); `(a, b) <- e` binds the temporary via `eff_bind` and
projects the slots the same way. The `bind` member `x <- e` is monadic
sequencing: the block desugars it to `eff_bind e ({x} => rest)` (`eff_bind`
resolves in the ambient scope, like `prod` for `match`), interleaving with
lexical `let`s in member order; a block with a `bind` requires a trailing
expression, and `bind` members are rejected in record literals and (for now)
in blocks that also carry equation/`open` members. `let` keeps meaning naming — the
arrow declares sequencing intent, so effects-as-values stays intact
(the value-directed alternative has two pinned holes; see
`archive/live-kernel/tests/effect_syntax_proto.test.disp`). A `braced` followed by an
arrow (`->` or `=>`) is reparsed as a `binder`: `{x : A}` alone is a
recType; `{x : A} -> B` and `{x} => e` are binders. The empty `{}` is a 0-field recValue
(Church unit; the record encoding lives in `lib/frontend/expr.disp`). Duplicate
field names in recValues and recTypes are rejected.

A `coproductType` `< Tag1 : T1, Tag2, … >` is the sum-type (coproduct)
literal, the dual of a `recType`: braces say "all of these entries", angle
brackets say "one of these". It desugars to a `Coproduct` application over
a list of variants, each a tag paired with its list of slot types:
`< dot, line : Nat, box : [Nat, Nat] >` ⟶ `Coproduct [pair "dot" [], pair
"line" [Nat], pair "box" [Nat, Nat]]`. A bare `Tag` is nullary; `Tag : T`
has one slot; `Tag : [A, B]` has one slot per element (a bracket directly
after the colon is a slot list, not one slot of list type); the empty `<>`
is the empty sum `Coproduct []` (⊥). Slot types compile like recType field
types, so a thin binder there is a Pi. `COMMA` is `,` or NEWLINE and a
trailing comma is allowed (as in record fields); duplicate variant names
are rejected. `<` / `>` are single-char tokens distinct from `->`/`=>`/`→`,
so a variant's `expr` type (e.g. `A -> B`) stops cleanly at the closing
`>`. Requires `Coproduct`/`pair` in scope. In `archive/provenance-kernel/`,
`Coproduct` is the identity on the variant list, and `Sum V variants` builds the
checked type from it (`Row := Sum Tree RowCode`). In the promoted evaluator-map
kernel (`lib/kernel/`), algebraic data types are built with `Data` (`data_t`).

*Payload encoding.* A value of a variant is `inj "Tag" payload`. A nullary
variant's payload is `t`, a one-slot variant's is the value itself, and an
n-slot variant's is the right-nested pair of its arguments with no
terminator: `box 2 3` is `inj "box" (pair 2 3)`. `match` arms and `if let`
binders destructure exactly that shape.

*Constructor auto-declaration.* A declaration whose value is a coproduct
literal — directly (`Color := < red, green, blue >`) or under a binder
chain (`Option := {A} => < some : A, none >`; constructors never mention
the params) — also binds each variant's constructor through the ordinary
declaration path (so they export): a nullary variant binds `Tag := inj
"Tag" t`, a one-slot variant `Tag := inj "Tag"` (the η-form of `{a} =>
inj "Tag" a`), and an n-slot variant a function of n arguments that builds
the right-nested payload. The literal must be the declaration's whole
value: `Shape := Sum Tree < … >` declares no constructors, so the variant
list is named first (`ShapeCode := < … >`, then `Shape := Sum Tree
ShapeCode`). A variant whose name is already in scope is *skipped*, so a
literal can describe constructor values that already exist without
rebinding them. The nullary and one-slot
cases are pinned in `archive/live-kernel/tests/sum_ctors.test.disp`.

recValue field members may be separated by `,` as well as `SEMI`
(`;` / newline), so a named call reads as `f { host := "h", port := 8000 }`
(see § Calling convention under `app`). A recValue desugars to
`make_record names payloads` (in `lib/surface_core.disp`, `pair(names, vals)`
read via `field`; `archive/live-kernel/`'s `make_record` additionally sorted
fields by name).

Two further field forms. A *computed key* `(K) := v` keys the field by the
value of the expression `K` (typically a type) instead of by a name, and
binds no name: `{ (Nat) := 7, (Bool) := true }` is read back with
`field(r, Nat)`. A *face* `#name := v` (at most one per literal) makes the
record applicable: the literal compiles through the scope's `faced`
former, so applying the record runs that field while the whole record
stays readable through `.` (used by `archive/provenance-kernel/` for tagged
types; `lib/kernel/` represents types as plain `pair(check, assume)`).

An `array` `[e1, …, en]` is a list: right-nested pairs ending in the
leaf, so `[1, 2]` is `pair 1 (pair 2 t)` and `[]` is `t`.

Three telescope-era refinements. (1) *Field puns*: inside a recValue, a
bare `IDENT` member is shorthand for `name := name`, the value resolving
in the *outer* scope (a field's value always compiles before its own
name binds). A pun needs at least one sibling `:=` field — a field-less
`{ x }` stays a bare recType / block trailing expression. (2) *Sequential
field scope*: later recValue fields see earlier ones by name
(`{ a := 2; b := double(a) }`), with the telescope discipline — a field's
own RHS resolves outward, so `respond := respond` refers to the enclosing
binding. (3) *recType = telescope type*: a recType in expression position
compiles to `Telescope ⟦entries⟧` (the dependent n-ary record former);
later field types may reference earlier field *names*
(`{ T : Type, x : T }`), and a `name := e` / `name : T := e` member is a
*derived* entry — the field is definitionally pinned to recipe `e` over
the prior fields (checked by `tree_eq`, filled by `mk`). A braced body
parseable as a multi-param `binder` (all members `name : T`, followed by
`ARROW`) still reparses as the *curried* binder; record-domain functions
are written `Arrow { a : Nat, b : Nat } R`. A colon-free `{a, b}` is a
*bare* recType whose fields default to `Tree`, and `{a, b : T}` gives every
field the type `T`.

*Status.* The formers a recType targets (`Telescope`, `proj_cell`,
`derive_cell`) are defined only by the archived kernel
(`archive/live-kernel/`). Against `lib/kernel/` a record type literal is an
elaboration error; structured types use `Sigma`, `Pair`, and `Data` (and
`archive/provenance-kernel/` used `Record`/`NamedRec`).

== What the brackets mean

Each bracket denotes one kind of object, and the members inside it decide
the reading. There is no separate type mode and term mode: `compileType`
and ordinary compilation produce the same tree, and a thin arrow is a Pi
type wherever it appears. What separates the type level from the value
level is the entry marker: `name : T` *declares* and `name := e`
*defines*, at the top level, in binders, in records, in sum variants and
in `given` blocks alike.

#table(
  columns: (auto, 1fr),
  stroke: (x, y) => if y == 0 { (bottom: 0.6pt) } else { none },
  inset: (x: 6pt, y: 4pt),
  table.header[*Form*][*Reading*],
  [`{ … }`], [A *telescope*: a sequence of named entries, each in scope for the later ones. Only declarations: its dependent product, a record type. Definitions: an instance of it, a record value; a file is the same thing at top level, and `use` returns both readings (`record` and `typ`). Followed by `->` or `=>`: a Pi type or a lambda over it. Ending in an expression: that expression in its scope, a block.],
  [`< … >`], [*One of*, where braces are *all of*: a sum over tagged entries, written with the same `Tag : T` entry shape.],
  [`[ … ]`], [Positional data: a list. Glued to an expression, an index into one. Directly after a variant's colon, its slot list.],
  [`( … )`], [Grouping, ascription `(e : T)`, and, glued to an expression, a call.],
)

=== Planned: sums of telescopes, positional instances

The agreed direction, *not implemented*: the grammar above is what the
parser accepts today.

- *A variant's payload is a telescope.* `< To : Tree, S : { b : Tree, x : Tree } >`
  gives a variant named slots. `Tag : T` stays shorthand for one anonymous
  slot and a bare `Tag` for none. Payloads keep today's encoding
  (right-nested pairs), so positional `match` arms are unchanged and access
  by name becomes possible. The slot list `Tag : [A, B]` then retires,
  leaving `[ … ]` with one meaning.
- *Positional instances.* A brace of bare expressions, `{ a, b }`, is an
  instance with anonymous entries: the right-nested pair `pair a b`, the
  tree an n-slot payload already uses. Its type is written with anonymous
  declarations, `{ _ : A, _ : B }`. The colon still marks the type level,
  so no type mode is needed: `{ Nat, Bool }` is the pair of two types,
  never the pair type. A single bare expression stays a block (`{ x }` is
  `x`; the product of one thing is that thing), and a bare identifier
  beside a `:=` field stays a pun. This replaces the bare recType
  (`{a, b}`, `{a, b : T}`), which has no live use.
- *Record types target the current kernel.* `{ x : A, y : B }` elaborates
  to the kernel's record former in place of the archived `Telescope`.

== Associativity and precedence

- `atom` projection `.`: highest, left-associative.
- `app`: an atom with an optional brace call; calls `f(a)` are postfix, tight as `.`.
- Infix tiers (looser than `app`, tighter than the `->` suffix):
  - Comparison (`==`, `!=`): tightest infix tier, NON-associative — chaining
    `a == b == c` or `a != b == c` is a parse error, parenthesize. `a == b`
    desugars to `tree_eq(a, b)`; `a != b` desugars to
    `if (tree_eq(a, b)) { false } else { true }`.
  - Conjunction (`&&`): looser than `==`/`!=`, right-associative
    (`a && b && c` parses as `a && (b && c)`). Desugars through `if` —
    `if a { b } else { false }` — so it short-circuits.
  - Disjunction (`||`): looser than `&&`, right-associative
    (`a || b || c` parses as `a || (b || c)`). Desugars through `if` —
    `if a { true } else { b }` — so it short-circuits.
  Together `a == b && c != d || e` parses as `((a == b) && (c != d)) || e`.
  The strict named forms remain `and`/`or`. Infix operators are not available
  in an unparenthesized `if` condition head (`if (a && b) { ... }`).
- The `->` suffix in `expr` and the `binder` form: right-associative.
  `a -> b -> c` parses as `a -> (b -> c)`.
- The binder body (after either arrow) is a full `expr`, so
  `{x : A} -> A -> B` parses as `{x : A} -> (A -> B)`.

= Abstract syntax tree

The following notation describes the roles of the syntax nodes. For the exact
tagged tree shapes before and after lowering, see `lib/frontend/parse.disp`
and `lib/frontend/desugar.disp`. For example, the parser emits `Arrow` for
a plain function type and `List` for a list literal.

```
Expr ::= Leaf | Num | Str | Var | Hole | App | Binder | Index | Ann | Proj
       | RecType | SumType | RecValue | Use | If | Match

Leaf     { }
Num      { value: number }
Str      { value: string }
Var      { name: string }
Hole     { }
App      { f: Expr, x: Expr }
Binder   { params: Param[], body: Expr, fat?: boolean }  -- fat ⇒ {x} => body (value lambda); thin -> is the Pi/type form
Index    { target: Expr, index: Expr }                   -- xs[k]
Ann      { expr: Expr, type: Expr }
Proj     { target: Expr, field: string }
RecType  { fields: TypedField[] }
SumType  { variants: SumVariant[] }
RecValue { fields: NamedField[], members?: RecMember[], trailing?: Expr }
Use      { path: string, raw?: boolean }
If       { cond: Expr, thenBody: Expr, elseBody: Expr }
Match    { cond: Expr, arms: Arm[], matcher?: Expr }

Param      { name: string | null, type: Expr | null, default?: Expr | null }  -- default ⇒ named-arg fallback
TypedField { name: string, type: Expr | null, value?: Expr | null }  -- value ⇒ derived entry
SumVariant { name: string, type: Expr | null, types?: Expr[] }       -- types ⇒ slot list
NamedField { name: string, type: Expr | null, value: Expr, faced?: boolean, keyExpr?: Expr }
Arm        { pat: string, binders: string[], body: Expr }

RecMember ::= Field | Let | Test | Open
Field  { name: string, type: Expr | null, value: Expr }  -- exported
Let    { name: string, type: Expr | null, body: Expr }    -- private
Test   { lhs: Expr, rhs: Expr }                           -- assertion
Open   { expr: Expr }                                     -- import

Program  { members: RecMember[] }
```

== Shape rules

- `RecType` is a separate node. A binder always has a non-null `body`;
  params may have null name (`_`) or null type (inferred).
- A list literal lowers to the cons chain
  of `App`/`Leaf` it denotes. `if let` has none either: the parser rewrites
  it to an `If` under a lambda.
- `A -> B` describes a binder with an unnamed parameter of type `A` and result `B`.
- `(e)` produces the same node as `e`; `(e : T)` produces
  `Ann { expr: e, type: T }`.
- Dependent scoping (later params / fields referring to earlier ones) is
  *not* encoded in AST structure. It arises from compilation walking
  `params` / `members` in order and extending the context.
- `Var.name` references either a compiled scope entry or a binder
  variable to be abstracted. Name resolution happens in `lib/frontend/expr.disp`.

== Export semantics

A `recBody` (file or inline `{ ... }`) distinguishes *exported* and
*private* members:

#table(
  columns: (auto, 1fr),
  stroke: (x, y) => if y == 0 { (bottom: 0.6pt) } else { none },
  inset: (x: 6pt, y: 4pt),
  table.header[*Member kind*][*Visibility*],
  [`name := expr`],       [*Exported* --- becomes a field of the enclosing record],
  [`let name := expr`],   [*Private* under the usual `let` binding],
  [`test lhs = rhs`],     [Records an equality check],
  [`open expr`],          [Brings record fields into scope],
)

A file with its own exported declarations exports those fields.
A file with no `Def`, `GuardDef` or `Export` items re-exports what
it opens. In either case, private bindings stay local.

== What the elaborator sees

The module driver in `lib/frontend/module.disp` walks the items in
order. When it needs an import or a verification result, the loader
resolves the request before the driver continues. Expression elaboration
uses the bindings, types and field owners available at that point.

A record declaration expands to a constructor and field accessors.
`lib/frontend/fields.disp` resolves a projection using the receiver and
available field names. An unchecked annotation can guide this choice
without supplying a proof. An unresolved tie between records is an error.

#table(
  columns: (auto, 1fr),
  stroke: (x, y) => if y == 0 { (bottom: 0.6pt) } else { none },
  inset: (x: 6pt, y: 4pt),
  table.header[*Node*][*Elaboration*],
  [`Field { name, type, value }`],
    [compiles `value`, binds `name` in scope, and records as an exported `Def` in the output.],
  [`Let { name, type, body }`],
    [binds a private name in the module or a lexical variable in a block.],
  [`Use { path }`],
    [loads a module and exposes its exports. The loader reports import cycles.],
  [`Test { lhs, rhs }`],
    [evaluates the two sides in the current scope and records the pair for comparison.],
  [`Open { expr }`],
    [resolves `expr` as a record and brings each field into scope. Private in field-export files; re-exported only in pure-open barrel files (a file with no exported fields of its own).],
  [`Block { members, trailing }`],
    [processes `members` in order (desugaring lets, discharging tests), leaving the Block reduced to `trailing`. Collapses to `trailing` when `members` is empty.],
  [`Program { members }`],
    [the root node. The driver iterates `members` in order, emitting each exported `Field`'s tree and discharging each `Test`.],
)

The native driver in `lib/frontend/cli.disp` uses the loader in
`lib/frontend/loader.disp`. The parser, expression elaborator and module
driver have executable examples in `lib/frontend/*.test.disp`.
