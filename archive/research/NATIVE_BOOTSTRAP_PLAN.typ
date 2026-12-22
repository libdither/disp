#set page(margin: (x: 1in, y: 0.85in))
#set text(size: 10.5pt)
#set par(justify: true, leading: 0.64em)
#set heading(numbering: "1.")
#show heading.where(level: 1): it => pagebreak(weak: true) + it
#show raw.where(block: true): it => block(
  width: 100%,
  inset: 9pt,
  radius: 3pt,
  fill: luma(246),
  stroke: luma(220),
  it,
)

#align(center)[
  #text(size: 19pt, weight: "bold")[Native Parser and Elaborator Bootstrap]

  #v(4pt)
  A kernel-certified, incremental native frontend design

  #v(4pt)
  #text(size: 8.5pt, fill: luma(90))[Initial audit: 2026-07-22 — Updated: 2026-12-09. Phases A–E landed (`lib/syntax/vm.disp`, `lib/parser.disp`, `lib/frontend/*.disp`, `src/frontend/native_driver.ts`, opt-in `--frontend=native`), Stage-0 === Stage-1 === Stage-2 fixed-point verified across all 14 frontend source files, standalone `DISPDAGB` binary images and `core/kernel.disp --verify` live.]
]

#v(12pt)

#block(inset: 10pt, fill: rgb("eef6ff"), stroke: rgb("b8d5ef"), radius: 3pt)[
  *Decision.* Implement the parser and elaborator as Disp programs without copying the
  legacy TypeScript call graph. Express the grammar declaratively using zero-closure fluent
  monadic parser combinators (`lib/parser.disp`, compiled to WebAssembly 1.0 via capture-avoiding
  beta-inlining) over the lossless `vm_lex` tokenizer (`lib/syntax/vm.disp`), and drive module
  elaboration as a pull-driven `FrontState -> FrontStep` state machine that yields one top-level
  item, verification batch, or external file request at a time. Keep OS I/O outside Disp, ship
  standalone compiled `DISP_DAG_V1` / `DISPDAGB` images, verify self-hosting by exact hash-consed
  fixed-point equality, and add `.opt.disp` replacements only after readable definitions are proven.
]

#block(inset: 10pt, fill: rgb("eefaf0"), stroke: rgb("b7e1c0"), radius: 3pt)[
  *Done (Phases A–E, Standalone Images, and Kernel Verification).* All five bootstrap phases
  are live and compile to zero-closure first-order `FO_IR` -> WebAssembly 1.0 under
  `strictKernel: true`:
  - *Phase A* (`lib/frontend/cir.disp`, 121 lines; `bracket.disp`, 171 lines; `readback.disp`,
    63 lines): exact two-IR `PreCir -> FlatCir -> Tree` lowering (including `COLLECT_MIN = 7`
    balanced-tuple argument collectors) plus `tree_subst`, `tree_readback`, and functor
    `abstract_face`.
  - *Phase B* (`lib/frontend/expr.disp`, 653 lines): core and surface expression elaborator
    emitting positive (`ReadBind`, `ReadSugar`, `ReadField`) and negative (`AbsentBind`)
    `DependencyLog` entries.
  - *Phase C* (`lib/syntax/vm.disp`, 570 lines; `lib/parser.disp`, 279 lines;
    `lib/frontend/parse.disp`, 928 lines; `lib/frontend/desugar_mutual.disp`, 288 lines):
    lossless `vm_lex` tokenizer; Chumsky/Willow/Parsec-style fluent receiver-first monadic
    combinators beta-inlined to zero-closure Wasm by `evaluators/wasm-eval/flywheel/auto-compile.ts`;
    full `raw mutual { ... }` Disp grammar lowered via `desugar_mutual_items`; plus `scan_givens`
    and `green_to_disp_items`.
  - *Phase D* (`lib/frontend/state.disp`, 119 lines; `module.disp`, 601 lines; `frontend.disp`,
    50 lines, 28 exports; `cli.disp`, 364 lines; `src/frontend/native_driver.ts`, 465 lines):
    pull-driven `FrontState -> FrontStep` (`NeedFile | EmitItem | NeedVerify | Done | Failed`)
    driver with hermetic scopes, `raw { ... }`, import cycle detection, `guard(...)` consultation,
    functor `given` / `abstract_face`, opt-in `src/run.ts --frontend=native` (TS host remains
    default), and pure-Disp standalone CLI (`lib/frontend/cli.disp`) over `lib/io.disp`.
  - *Phase E & Standalone Execution* (`scripts/bootstrap-frontend.ts`, 167 lines;
    `scripts/build-standalone-images.ts`, 161 lines; `test/native-frontend.test.ts`;
    `test/self-hosting-e2e.test.ts`): real Stage-0 -> Stage-1 -> Stage-2 self-compilation over
    all 14 frontend source files reaches an exact bit-for-bit hash-consed fixed point
    (`Stage-0 === Stage-1 === Stage-2`, 28/28 exports), cross-mode parity (`wasm-eval`
    accelerated vs pure `noNativeIntercept` reducer), zero-trust `[kernel-certified]` Wasm
    builds (`cir_to_tree`, `abstract_face`, `elab_expr_to_tree`, `parse_disp_source`,
    `front_step`), standalone `DISP_DAG_V1` ASCII and compact delta-LEB128 `DISPDAGB` binary
    images executed by `wasm-cli disp-io` with zero Node.js/TypeScript, and `disp-native --verify`
    backed by `core/kernel.disp` (471 lines).
]

#block(inset: 10pt, fill: rgb("fff8eb"), stroke: rgb("ebd19a"), radius: 3pt)[
  *Next Architectural Evolution (Not Yet Landed).* With Phases A–E bootstrapped, the remaining
  frontend work targets lossless syntax preservation, bidirectional projection, and incremental
  editor performance:
  1. *Split lossless `FrontSyntax` from desugaring*: separate concrete syntax construction in
     `lib/frontend/parse.disp` from inline desugaring (`match`, `if let`, `mutual`, `record`,
     `impl`, `<-`) so spans, trivia, and surface forms survive for tooling and lenses.
  2. *Defunctionalized reversible `BiSyn` in `lib/syntax/vm.disp`*: extend the first-order
     `Syn` VM so one declarative grammar executes both parsing and unparsing in Wasm.
  3. *Sub-item retentive CST lenses*: extend `lib/syntax/lens.disp`'s item-level retentive lenses
     to sub-item CST nodes for lossless round-tripping and multi-syntax views.
  4. *`DISPCST` and incremental replay*: add a compact binary/content-addressed CST format
     alongside `DISPDAGB`, wire dependency-projected item replay (Milestone 6), and switch
     `--frontend=native` to default once operational budgets are met.
]

#outline(depth: 3)

= What “native” means

In this plan, “native parser and elaborator” means that the semantics of tokenization,
parsing, desugaring, name resolution, module assembly, guard handling, combinator lowering,
and verification scheduling are defined by current-kernel-typed Disp code. It does *not*
mean that Disp code performs operating-system I/O, and it does not require deleting every
host implementation on the first day.

The boundary should be:

```text
host: read bytes, canonicalize path, persist opaque cache, run evaluator
                         |
                         v
typed Disp: Source -> FrontState -> FrontStep
                         |
                         v
host: satisfy NeedFile / display diagnostics / store final artifact
```

The canonical result is the tree emitted by the typed frontend. A TypeScript or Rust
implementation may temporarily execute an equivalent step faster, but it is an optimization
of that definition, not a second source of semantics. A fast path must produce the same
encoded step or module tree on the same input.

This split is useful for three reasons:

- It removes parser and elaborator behavior from an untyped host implementation while
  keeping unavoidable effects narrow and inspectable.
- It changes the evaluator interface from thousands of fine-grained construction and
  inspection calls to a small number of whole-source or whole-step calls.
- It makes parsing, elaboration, and their cache policies ordinary programs that can later
  be measured, licensed, and replaced by optimized definitions.

The parser and elaborator are not by themselves part of the kernel's logical soundness
base: the kernel still checks the produced term. They *are* part of the language's behavioral
contract, reproducible build story, diagnostics, and guard/module semantics. A bad frontend
cannot prove a false kernel judgment, but it can compile a different program, omit a required
verification request, or expose the wrong module field. Exact bootstrap comparison therefore
matters even where soundness alone would tolerate variation.

= Current system and migration surface

== Parser

Two parsers coexist in the repository while `--frontend=native` remains opt-in:

- *Legacy TypeScript host parser (`src/parse.ts`, 3,169 lines).* Remains the default CLI
  oracle and emits the host `Expr` and declaration structures consumed by `src/elab/*`.
- *Native Disp parser (2,065 lines across four modules, live and bootstrapped).* Built from
  `lib/syntax/vm.disp` (570 lines, lossless `vm_lex` tokenizer and first-order `Syn` VM),
  `lib/parser.disp` (279 lines, zero-closure Chumsky/Willow/Parsec-style fluent monadic
  combinators), `lib/frontend/parse.disp` (928 lines, `raw mutual { ... }` grammar,
  `scan_givens`, and `green_to_disp_items`), and `lib/frontend/desugar_mutual.disp` (288 lines,
  self-hosted `mutual { ... }` lowering).

Disp's surface grammar is not purely context-free; both parsers make several context-sensitive
decisions explicit:

- Newlines (tracked losslessly via `vm_lex` leading trivia and `has_nl_before` in `parse.disp`)
  delimit postfix call spines (`f\n(x)` vs `f(x)`), `i++`/`i--` statements, and item boundaries.
- Braces can mean a lambda binder (`{a} =>`), dependent function type (`{a : T} ->`), record
  value (`{ k := v }`), record type (`{ a : T }`), or statement block (`{ ... }`), resolved
  by `classify_brace` with bounded delimiter balancing.
- Top-level declarations cover `raw` / `raw { ... }`, `mutual { ... }`, `open` / `open given`,
  `export`, `test`, `given`, `record`, `impl`, `guard(...)`, `let [rec]`, and plain bindings
  with `:`, `::`, `:=`, and `:=>`.
- Pattern matching (`match`, `if let`) handles constructor tags, `Leaf`/`Stem`/`Fork`,
  `0`/`succ`, `[]`/`[h, ...tl]` list spreads, and numeric/string literals.

Phases C–E proved exact parity over the self-hosting and core `lib/` corpus (`Stage-0 ===
Stage-1 === Stage-2`). Today `parse.disp` still desugars `match`, `if let`, `mutual`,
`record`, `impl`, and `<-` inline while parsing; splitting a lossless `FrontSyntax` CST from
desugaring is the first item in the next architectural evolution.

== Elaborator

The native elaborator and pull-driven module driver are now implemented in `lib/frontend/`
(`cir.disp`, `bracket.disp`, `readback.disp`, `expr.disp`, `state.disp`, `module.disp`,
`frontend.disp`, and `cli.disp`), while `src/elab/*` remains the default host implementation
until the default switch. The full ordered semantics covers:

- Lowering literals, records, sums, recursion, matches, pipes, and dependent binders into
  `PreCir`, emitting positive (`ReadBind`, `ReadSugar`, `ReadField`) and negative (`AbsentBind`)
  `DependencyLog` entries (`expr.disp`).
- Eliminating lambdas with exact S/K/I bracket abstraction and `COLLECT_MIN = 7` balanced-tuple
  argument collectors (`cir.disp`, `bracket.disp`).
- Maintaining hermetic module scopes, imports, private `let` bindings, `raw { ... }` blocks,
  `open`, `export`, `given`, and fills (`state.disp`, `module.disp`).
- Scanning syntactic givens (`scan_givens`), building abstract module faces via pure tree
  readback (`readback.disp:abstract_face`), and substituting supplied fills (`tree_subst`).
- Enforcing `guard(...)` / `default_guard` protocols and queuing deferred `NeedVerify`
  verification batches checked by `native_driver.ts` or standalone `cli.disp --verify` against
  `core/kernel.disp`.

== Evaluator boundary

The coarse-grained frontend boundary is now live in two forms:

- *In-process Wasm-accelerated host trampoline (`src/frontend/native_driver.ts`, 465 lines).*
  Calls whole-source / whole-step native entrypoints (`disp_lex`, `parse_disp_source`,
  `front_start_source`, `front_step`, `front_supply_module`, `cir_core_to_tree`,
  `abstract_face`, `elab_expr_to_tree`) compiled to zero-closure WebAssembly 1.0 on `wasm-eval`.
- *Standalone zero-Node / zero-TypeScript images (`scripts/build-standalone-images.ts`,
  `lib/frontend/cli.disp`, `evaluators/wasm-eval/crate/src/lib.rs`).* Serializes `cli_main`
  and its accelerated frontend morphisms into `DISP_DAG_V1` ASCII or compact delta-LEB128
  `DISPDAGB` binary images (~4–6x smaller, ~10x faster load) executed directly by
  `wasm-cli disp-io` over `lib/io.disp`.

== Existing self-hosting material

The old self-hosted elaborator stages are useful as a semantic test oracle, not as the design
to resume unchanged. The recovered implementation encoded its AST and combinator IR as raw
trees, used untyped pattern matching, and deliberately omitted annotations around functions
that inspected those trees. Its bracket, AST, and expression-compiler stages did establish a
valuable precedent: randomized and golden tests can compare the native result with the host
result by exact hash-consed tree identity.

A previous self-hosting plan recorded those experiments, but its implementation stages were
removed and its parser and module-driver stages were never started. Its proposed structure
predated current coproduct recursors, guard behavior, and module verification, so the obsolete
plan has been deleted; its useful validation results and bracket-abstraction lesson are
preserved here and in repository history.

= What current-kernel typing requires

== Honest input types

Surface `String` is presently permissive and does not give typed Disp code a structural
eliminator over its characters. Runtime strings already have a codepoint-list tree shape, but
annotating a parser as `String -> ...` would not make recursive inspection of that shape
honestly typed.

The native boundary should therefore use an explicit type such as:

```text
SourceText := List(Nat)
SourceChunk := { id : ChunkId, text : SourceText, digest : Digest }
```

The host can expose the existing string tree under this honest type without changing its
physical representation. A future kernel or standard-library string type may add richer
invariants, but it is not a prerequisite. File names and diagnostic labels may remain opaque
strings where the typed code compares or carries them without destructing them.

== Recursive data

`Coproduct`, `Rec`, `rec_value`, `case_value`, and `Coproduct_ctx` are sufficient to define
typed tokens, syntax, combinator IR, parser states, diagnostics, and most mutually recursive
families. Small type-specific wrappers around generic recursors are important. They give the
kernel an explicit, reusable type and avoid repeatedly asking the elaborator to infer a large
generic telescope.

There are two constraints to design around:

- Generic recursion under an arbitrary functor is not complete. Avoid a representation whose
  only natural encoding needs unsupported `RecUnder F` traversal. Use a unified syntax-node
  coproduct, sibling recursive sorts in one context, or a dedicated list/syntax recursor.
- Large mutually recursive folds can create large bracket-abstracted terms and expensive
  verification. A small explicit state machine with shallow step functions is easier for the
  current kernel than a direct transliteration of nested host visitors.

Typed code must use the recursor for the type it is inspecting. Raw `match`, raw triage of a
hypothesis, host-style `if`, and untyped boolean operators can compute but fail current-kernel
checking. Branch on typed booleans with `bool_rec`; branch on sums with `case_value`; recurse
with a type-specific wrapper over `rec_value`.

One syntax trap deserves an explicit rule: where a type is returned as a value, write
`Pi A ({_} -> B)`, not the surface `A -> B`. The latter can parse as a term-level lambda in
value position. This exact issue made a working lazy-recursion prototype appear ill-typed
until the motive used an explicit `Pi`.

== Two combinator IRs

The current host IR permits literals, variables, applications, lambdas, S, K, and I in one
recursive type. A direct typed implementation of `eliminateLams` using a general fixed point
was both difficult for the recursion gate and extremely expensive.

The cleaner design is to make the invariant visible in the type:

```text
PreCir  = Lit Tree | Var Name | App PreCir PreCir | Lam Name PreCir | S | K | I
FlatCir = Lit Tree | Var Name | App FlatCir FlatCir              | S | K | I

abstract  : Name -> FlatCir -> FlatCir
eliminate : PreCir -> FlatCir
emit      : FlatCir -> Tree
```

`eliminate` is a structural fold over `PreCir`. Its lambda case receives an already flattened
body and calls `abstract`. `abstract` is a structural fold over `FlatCir`. No general fixed
point is needed, and the type prevents a supposedly lowered tree from retaining a lambda.

The exact current S/K/I rules can also be lazy. Give the `FlatCir` fold a motive
`Pi Unit ({_} -> FlatCir)`. Its induction hypotheses become thunks. In the application case:

- Return the unmodified function for eta reduction before forcing either transformed child.
- If the variable is absent, return `K (f x)` without forcing either transformed child.
- Otherwise force the children needed for `S`, `S (K p) I -> p`, or
  `S (K p) (K q) -> K (p q)`.

This is genuine laziness inside current typed recursion. It does not depend on the evaluator's
optional `applyLazy` interface, and it keeps the termination argument structural.

== Tree inspection

Abstract module faces need to inspect and substitute through a compiled tree. In Phase A
(`lib/frontend/readback.disp`), `tree_subst`, `tree_readback`, and `abstract_face` replace the
host `classify` walk using pure Disp `triage` recursion compiled to `[kernel-certified]`
WebAssembly 1.0. Hardening these `raw` first-order definitions into fully `tree_rec`-typed
definitions under `core/kernel.disp` remains an incremental follow-up, keeping module
abstraction out of the host.

= Architecture: realized design and next evolution

== One pull pipeline (Done for elaboration; incremental parsing Next)

The elaboration and module layer runs as a pull-driven persistent state machine rather than a
monolithic host pass:

```text
SourceText (List Nat)
    -> vm_lex lossless tokenizer (lib/syntax/vm.disp)
    -> GreenTok stream (with leading whitespace/comment trivia)
    -> zero-closure fluent monadic parser (lib/parser.disp + lib/frontend/parse.disp)
    -> FrontItem stream (with desugar_mutual.disp)
    -> pull elaboration machine (lib/frontend/state.disp + module.disp)
    -> verification-obligation batches (NeedVerify -> core/kernel.disp)
    -> ModArt / diagnostic
```

The public frontend state (`FrontState`) and step coproduct (`FrontStep`) are implemented in
`lib/frontend/state.disp` and `lib/frontend/module.disp`:

```text
FrontStep =
    NeedFile ModReq FrontState
  | EmitItem ItemSummary FrontState
  | NeedVerify VerifyBatch FrontState
  | Done ModArt
  | Failed Diagnostic

front_start_source  : FrontConfig -> SourceText -> FrontState
front_step          : FrontState -> FrontStep
front_supply_module : FrontState -> ModArt -> FrontState
front_verify_ok     : FrontState -> FrontState
```

`FrontState` is ordinary first-order data with no opaque host callbacks, so both the TypeScript
trampoline (`src/frontend/native_driver.ts`) and the zero-Node standalone CLI
(`lib/frontend/cli.disp` over `lib/io.disp`) drive the exact same machine.

This API already supports CLI builds (stepping until `Done`) and Wasm-accelerated whole-step
execution; editor-style stop-at-cursor pausing and chunked incremental lexing/parsing sit on
top of the same `FrontStep` boundary as next-phase work.

== Lexer (Done: lossless `vm_lex`; incremental chunks Next)

*Done.* Tokenization is implemented in `lib/syntax/vm.disp` (570 lines), a defunctionalized
first-order `Syn` VM compiled via the Flywheel into zero-closure WebAssembly 1.0.
`lib/frontend/parse.disp` compiles Disp's multi-character operator and comment table once via
`vm_compile_grammar` (`disp_lex_table`) and runs `vm_lex(disp_lex_table, src)` over
`SourceText = List(Nat)`. Every emitted `GreenTok` preserves its exact leading trivia
(whitespace, line comments, and block comments) alongside token kind (`"id"`, `"num"`, `"str"`,
`"sym"`, `"eof"`) and lexeme text, so `vm_flatten_green` reconstructs the original source
character-for-character and `has_nl_before` detects layout newlines without a separate lexer.

*Next (incremental chunks & relative spans).* Today `vm_lex` runs whole-source per module.
Chunked rope representation (`SourceChunk`), relative spans without absolute byte offsets, and
chunk-boundary `(chunk_digest, LexState)` caches belong to the incremental-editor evolution
(paired with `DISPCST` below).

== Token summaries (Next)

Several parser lookaheads — notably `classify_brace` (`skip_balanced` in
`lib/frontend/parse.disp`) and tuple-bind lookahead (`is_tup_bind_start`) — scan forward over
remaining tokens. On current whole-file builds in Wasm this is fast, so monoidal token-segment
summaries (net/minimum delimiter depth, zero-depth punctuation bitsets, first/last token
classes) were deferred. They remain the right optimization for incremental sub-file reparsing
in `.opt.disp` once edit traces justify them.

== Parser: zero-closure fluent monadic combinators (Done)

An earlier draft of this plan proposed writing the parser by hand as an explicit pushdown
state machine (`ParseState` / `ParseStep` with manual frame stacks) on the assumption that
parser combinators inevitably allocate higher-order closures and defeat first-order compilation.
In practice, the repository solved that problem more cleanly at the compiler layer:

- *Fluent monadic combinators (`lib/parser.disp`, 279 lines).* Implements receiver-first
  Chumsky/Willow/Parsec-style combinators over `vm_lex` token streams (`Parser(A) = Toks ->
  ("Ok", (A, Toks)) | ("Err", Str)`): `pure`, `fail`, `eff_bind` (hooked directly into Disp's
  `<-` monadic block notation), `sym`, `kw`, `ident`, `map_with`, `to_val`, `seq`,
  `ignore_then`, `then_ignore`, `delimited_by`, `or_else`, `or_not`, `chainl`, `chainr`,
  `many_until`, and `sep_until_sym`, with zero dependency on `enum.disp`.
- *Zero-closure compilation via capture-avoiding beta-inlining
  (`evaluators/wasm-eval/flywheel/auto-compile.ts`).* Before `FO_IR` -> `WTModule` ->
  WebAssembly 1.0 lowering, `auto-compile.ts` detects non-recursive higher-order combinators
  (`isNonRecHOCombinator`) and beta-inlines them using capture-avoiding substitution
  (`substVar` + `betaReduceLams`), while specializing recursive combinators (`chainl_go`,
  `chainr_go`, `many_until_go`) to direct first-order peer calls. The resulting Wasm has zero
  closures and is zero-trust certified under `strictKernel: true`.
- *Declarative `raw mutual { ... }` grammar (`lib/frontend/parse.disp`, 928 lines).* Expresses
  the full self-hosting Disp surface grammar (`p_expr`, precedence tiers `p_or`..`p_pipe`,
  `p_unary`, `p_postfix`, `p_atom`, `p_brace_expr`, `p_block`, `p_item`, `p_items`) using
  fluent combinator chains and `<-` blocks, plus public entrypoints `parse_disp_tokens`,
  `parse_disp_source`, `scan_givens`, and `green_to_disp_items`.
- *Self-hosted `mutual { ... }` lowering (`lib/frontend/desugar_mutual.disp`, 288 lines).*
  `desugar_mutual_items` lowers any `mutual { ... }` block into hoisted branch helpers
  (`__mut_<first>_b0`, ...), a single balanced binary-tree dispatcher (`let rec __mut_<first>`),
  and thin wrappers with capture-avoiding internal call rewriting (`mut_subst_e`), keeping
  `parse_disp_source` purely first-order and bit-for-bit identical across Stage-0 and Stage-1.

Incremental top-level item checkpoints (restarting at the nearest preceding item boundary after
an edit and stopping when an item and token-tail converge) are not yet wired into `parse.disp`
and remain part of the incremental evolution.

== Given-header scan (Done; summary-only pre-scan optional)

`scan_givens` in `lib/frontend/parse.disp` collects `(name, (opt_ty, opt_dflt))` across
top-level items, `RawBlock`s, and `ItemGroup`s so `module.disp` can instantiate functor modules
with fresh hypotheses and `abstract_face`. Today it operates on parsed `FrontItem`s; a
summary-only skeleton pre-scan (or an explicit module header syntax for givens) remains an
optional future optimization for true prefix laziness.

== Syntax representation, desugaring split, and reversible CST evolution

*Done.* `parse.disp` emits `FrontItem` / `FrontExpr` trees (`Def`, `Let`, `GuardDef`, `Given`,
`Open`, `Export`, `Test`, `RawBlock`, `ItemGroup`; `Var`, `App`, `Lam`, `Rec`, `Let`,
`LetPair`, `If`, `BinOp`, `Pipe`, `Field`, `Record`, `RecType`, `SumType`, `List`,
`ListSpread`, `Ann`, `Arrow`, `Pi`, `PiEnd`, `Use`, `Sugar`, `Num`, `Str`, `Leaf`).
`expr.disp` lowers `FrontExpr` into `PreCir` (logging positive/negative `DependencyLog` reads),
and `bracket.disp` + `cir.disp` lower `PreCir -> FlatCir -> Tree`.

*Next architectural evolution.* Four tightly coupled upgrades take the native frontend from a
bootstrapped batch compiler to a lossless, bidirectional, incremental syntax substrate:

1. *Split lossless `FrontSyntax` from desugaring.* Today `parse.disp` still desugars `match`,
   `if let`, `mutual { ... }`, `record`, `impl`, tuple/spread patterns, `i++`/`i--`, and `<-`
   into core `FrontExpr`/`FrontItem` forms inline during parsing. Splitting parsing into
   `Tokens -> FrontSyntax` (retaining concrete surface constructs, trivia, and relative spans)
   followed by an explicit `FrontSyntax -> CoreSyntax -> PreCir -> FlatCir -> Tree` desugaring
   stage lets formatters, linters, type diagnostics, and syntax lenses inspect exact surface
   structure without re-parsing, while keeping desugaring independently testable.
2. *Defunctionalized reversible `BiSyn` in `lib/syntax/vm.disp`.* `lib/syntax/vm.disp` already
   compiles forward `Syn` grammars to first-order `GrammarTable` data executed in Wasm.
   Extending `vm.disp` with a defunctionalized reversible `BiSyn` instruction set lets one
   grammar specification drive both parsing (`Source -> Green`) and pretty-printing / unparsing
   (`Green -> Source`) inside the same zero-closure Wasm VM, eliminating separate parser and
   printer drift across syntax dialects.
3. *Sub-item retentive CST lenses.* `lib/syntax/lens.disp` (432 lines) already provides a
   kernel-provable bidirectional `Lens` algebra (`lens_id`, `lens_comp`, `lens_retentive`,
   `lens_from_iso`, verified in `lib/syntax/lens_proofs.test.disp`) and first-order item-level
   retentive projection (`retentive_put_items`, `project_canon_items`). Extending these lenses
   below the top-level item boundary to sub-item CST nodes preserves untouched comments,
   formatting, and local idiom choices during round-trip edits and multi-syntax projection.
4. *`DISPCST` compact binary CST format.* Complementing `DISPDAGB` (compact binary DAG images
   for executable trees), a content-addressed binary `DISPCST` format stores lossless CST nodes
   with relative spans and trivia in the graph store so incremental edits, syntax lenses, and
   editor sessions share unchanged subtrees without re-lexing or re-parsing whole files.

= Incremental elaboration

== Persistent state and item deltas

Treat elaboration as an ordered transducer:

```text
elab_item : ElabState -> ItemSyntax -> ElabOutcome

ElabOutcome =
    ItemOk ItemResult StateDelta DependencyLog ElabState
  | ItemNeeds ModuleRequest SuspendedItem
  | ItemError Diagnostic
```

`ElabState` contains bindings, exports, guards, fills, open/module metadata, pending
verification obligations, and the pristine built-in identities. For the readable version,
use persistent association lists and explicit lookup functions. They are easy to audit and
their dependency behavior is obvious. Replace hot maps with a persistent trie/HAMT only in
`.opt.disp`, after exact result tests and edit-trace benchmarks justify it.

A `StateDelta` is a replayable list of ordered effects: add private binding, add export,
install guard, record open, enqueue obligation, or update module metadata. It is not an
unordered map diff. Guarded reassignments and opens are barriers whose order is observable.

== Dependency-projected cache keys

Keying an item by the identity of the entire incoming environment would invalidate every
later item after any earlier edit. Instead, record every semantic read during elaboration:

- resolved binding name and binding identity;
- named-parameter signature inspected by an application;
- the identities of `Pi` and other syntax/former values used by desugaring;
- pristine/current identities of `let`, `test`, and `default_guard`;
- the installed guard consulted for a declaration;
- module identity, fill identities, and abstract-face identity;
- any policy/version flag that changes compilation.

The reusable entry is conceptually:

```text
{ syntax_id,
  frontend_version,
  reads : List Dependency,
  result,
  delta }
```

On replay, resolve only the logged dependencies in the new state and compare their identities.
If all match, apply the cached ordered delta without recomputing the item. The lookup structure
may additionally index by `(syntax_id, dependency_projection_digest)`, but the explicit log is
the correctness definition.

The read log must include failed lookups. For example, adding a previously absent name can
change whether a record pun, open, or decorated declaration resolves. Represent absence as a
dependency on the relevant scope/version or on an authenticated negative lookup proof.

== Invalidation algorithm

For a file edit:

1. Re-lex changed chunks until the token checkpoint converges.
2. Reparse from the previous item checkpoint until item syntax and outgoing parser state
   converge.
3. Starting with the first changed item, attempt to replay each old elaboration entry.
4. If the syntax and all logged dependencies match, apply its delta and continue.
5. Otherwise elaborate the item, replace its entry, and continue. Stop as soon as the entire
   remaining state/checkpoint identity equals the old one.

This handles the common local-edit case without pretending items are independent. A change to
the type of a widely used name correctly invalidates consumers; a change to an unused private
binding does not.

== Laziness and evaluator memoization

The pull interface determines what is demanded. Hash-consing and the evaluator's application
memo then reuse deterministic calls on identical source tails, parser states, syntax nodes,
and environment projections. No special “incremental evaluator” is required for the first
version.

Laziness must remain explicit at coarse boundaries. Current experiments show that merely
using suspended evaluator applications can retain too much graph and run out of memory when
garbage collection is not available. Prefer small data thunks or resumable states with clear
ownership. Force a bounded unit, release its scope, then continue.

= Verification, tests, and observability

*Current status (Done for batch verification; per-item profiling Next).* `lib/frontend/module.disp`
defers annotation checks into explicit `NeedVerify` batches rather than forcing verification
inline during parsing. Both `src/frontend/native_driver.ts` and the pure-Disp standalone CLI
(`lib/frontend/cli.disp --verify`) discharge these batches: when `elab_settings` exposes the
verified core (`core/kernel.disp`, 471 lines), `cli_verify_batch` runs two-stage certificate
generation (`auto_cert_module_row`) and kernel checking (`check_module_eff`) directly inside
`wasm-cli disp-io` with zero Node.js/TypeScript; otherwise it falls back to predicate checking.

Elaboration should keep verification obligations explicit and memoizable by type tree, value
tree, source span, binding/module identity, and frontend/kernel version. An obligation may
remain lazy only while its result is not observable. It must be forced:

- before a typed binding is exported or opened into another module;
- before a module artifact is declared successfully built;
- before a guard or optimizer license based on that judgment is used;
- when a test result is requested;
- at the command-line build boundary, unless an explicitly partial/editor mode was selected.

Force obligations one at a time or in measured bounded batches. Give each batch an evaluator
scope and call the available scope cleanup afterward. Parallel verification is allowed only
after peak-memory measurements; it is not a default simply because obligations are independent.

Tests are an ordered kind of item. The pristine `test` binding enqueues a test obligation
(`art_tests` in `ModArt`, checked natively by `lib/frontend/cli.disp`); a shadowed `test`
remains an ordinary user value. Profiling should attach elapsed time, evaluator steps, and
peak/batch memory to every forced test and report the slowest tests above a threshold.

= Modules, guards, and external effects

== Pure module machine

The host remains responsible for canonical paths and file contents. Native Disp code
(`lib/frontend/state.disp`, `lib/frontend/module.disp`, `lib/frontend/cli.disp`) owns cycle
detection, fill checking, hermetic scopes, opens, exports, guards, face construction, and the
module cache decision. The request/reply protocol is pure data (`ModReq(path, is_raw, fills)`
and `ModArt(exports, rec_meta, tests, deltas)`).

Longer term (for long-lived incremental editor sessions), the module cache key should also
incorporate content digests, ordered fill identities, frontend version, and grammar version so
caching by path alone is never trusted when a file changes on disk. The host may store an
opaque cache entry, but native code verifies the key and decides whether to reuse its artifact.

== Guards and declaration protocol

The native driver preserves these distinctions:

- The pristine `let` and `test` values have special declaration behavior; shadowed values do
  not.
- Module-local `let` assignments remain private and may shadow according to module rules.
- Reassignment consults the installed name guard (`guard(...)`) or current `default_guard`.
- A guarded replacement is accepted only after its evidence is checked through the guard
  protocol.
- An `open` collision is accepted only when authorized by the guard/collision rule.

This area is an ordering barrier for incremental replay. A cache hit for a later declaration
is valid only if its logged guard dependencies and preceding guard state still match.

== Abstract/functor modules

For a module with `given`s, `module.disp` constructs fresh hypotheses, elaborates the module
under them, and uses pure Disp tree recursion (`lib/frontend/readback.disp:tree_readback`,
`tree_subst`, `abstract_face`) to read back the resulting face and substitute supplied fills.
The canonical first-order implementation already compiles to `[kernel-certified]` WebAssembly 1.0;
recording given order and type identities in incremental cache keys ensures named and positional
fills cannot collide.

= Bootstrap and trust story

== Seed, stage 1, and stage 2 (Done)

The seed-to-fixed-point bootstrap is implemented and continuously verified in
`scripts/bootstrap-frontend.ts` (167 lines) and `test/native-frontend.test.ts` (Phase E):

1. *Stage 0 (Seed).* The TypeScript host elaborates `lib/frontend/frontend.disp` (and its
   dependencies) and compiles the hot frontend functions to zero-closure WebAssembly 1.0.
2. *Stage 1 (Native).* Stage-0's native Disp frontend compiles all 14 frontend source files
   (`lib/prelude.disp`, `lib/list.disp`, `lib/raw_util.disp`, `lib/parser.disp`,
   `lib/syntax/vm.disp`, `lib/frontend/{cir,bracket,readback,expr,desugar_mutual,parse,state,
   module,frontend}.disp`) from source.
3. *Stage 2 (Fixed point).* Stage-1's own compiled exports compile the exact same 14 source
   files from scratch with a fresh cache.
4. *Exact identity.* `runBootstrap` asserts bit-for-bit hash-consed equality
   (`Stage-0 === Stage-1 === Stage-2`) across all 28/28 barrel exports and records source
   digests, export digests, step counts, and timings in a JSON `BootstrapManifest`.
5. *Cross-mode and zero-trust verification.* `test/native-frontend.test.ts` verifies identical
   export digests between Wasm-accelerated execution and the pure tree reducer
   (`noNativeIntercept: true`, replacing the retired `rust-eager` backend), and runs zero-trust
   `strictKernel: true` `[kernel-certified]` Wasm certification on `cir_to_tree`,
   `abstract_face`, `elab_expr_to_tree`, `parse_disp_source`, and `front_step`.

== Shipping (Done: standalone `DISPDAGB` / `DISP_DAG_V1` images)

Rather than re-elaborating the native frontend on every invocation, the compiled frontend and
CLI are shipped as self-contained DAG images:

- `scripts/build-standalone-images.ts` compiles `lib/frontend/cli.disp` (`cli_main`) and
  `lib/flywheel/driver.disp` (`flywheel_main`) together with their accelerated `WTModule`
  morphisms into standalone `DISP_DAG_V1` images (`disp-cli.dag`, `disp-flywheel.dag`).
- `evaluators/wasm-eval/crate/src/lib.rs` supports compact delta-LEB128 binary `DISPDAGB`
  images (~4–6x smaller and ~10x faster to load than ASCII `DISP_DAG_V1`) executed directly by
  `wasm-cli disp-io` with zero Node.js and zero TypeScript.
- `lib/frontend/cli.disp build` can itself emit `.dag` images (`IO.dump_dag`) or standalone
  executables (`IO.pack_bin`) completely inside Disp.

The readable `.disp` sources remain canonical; binary `DISPDAGB` images are caches with
provenance, not hand-maintained source.

== Optimized definitions

Follow the repository's intended split:

- Put the simplest readable implementation in ordinary `.disp` files.
- Put proven-faster replacements in `.opt.disp` files (or let the Flywheel certify Wasm views
  automatically under `strictKernel: true`).
- Validate every candidate on golden corpora, randomized generated inputs, edit traces, and
  full Stage-1 === Stage-2 bootstrap equality before enabling it.

The legacy TypeScript parser (`src/parse.ts`) and elaborator (`src/elab/*`) currently remain
as the default CLI path and differential oracle. Once the remaining incremental/ergonomic
criteria and operational budgets are met, `--frontend=native` will become the default and the
host semantic path can be retired.

= Expected overhead

== Costs that typing does and does not add

Type annotations and proofs mainly cost verification when the frontend module is built. They
do not need to be rechecked for every source file when the compiled artifact is shipped.
However, runtime data representations still determine execution cost:

- Unaccelerated codepoint-list lexing performs calculus reductions per character; compiling
  `disp_lex` and `parse_disp_source` to zero-closure Wasm eliminates this overhead.
- Association-list environments in `state.disp`/`expr.disp` make lookup linear in scope size
  and are a prime `.opt.disp` candidate (persistent trie/HAMT) for large modules.
- S/K/I abstraction can duplicate structure unless paired with the `PreCir`/`FlatCir` split
  and `COLLECT_MIN = 7` balanced-tuple argument collectors.
- Absolute source positions destroy sharing after edits; `DISPCST` and relative spans preserve
  structural sharing across edits.
- Unbounded lazy suspensions can retain whole evaluator graphs, so pulling at coarse item and
  `NeedVerify` boundaries keeps memory bounded.

== Historical pre-bootstrap probes (2026-07-22)

The table below preserves the directional probes from the initial 2026-07-22 investigation
that motivated the two-IR `PreCir`/`FlatCir` split:

#table(
  columns: (1.5fr, 1fr, 1fr, 1.2fr),
  inset: 5pt,
  align: (left, right, right, left),
  [*Probe (2026-07-22)*], [*Elapsed*], [*Peak RSS*], [*Result*],
  [Host TypeScript parser, one 560 kB `lib` corpus pass], [224 ms], [not isolated], [117 files; 2.38 MiB/s],
  [Typed recursive IR and simple two-phase abstraction, cold], [about 36 s], [about 1.12 GiB], [13/13 tests],
  [Same prototype after the kernel was warm], [2.90 s incremental], [not isolated], [22.54M added steps],
  [Exact lazy S/K/I abstraction, cold], [36.66 s], [1.113 GiB], [19/19; 263.67M steps],
)

A direct typed bracket abstraction using a general fixed point was the negative result: one
version requested a 1.5 GiB arena allocation and failed under a 12 GiB virtual-memory cap after
roughly 43 seconds, while a reordered version exceeded two minutes with several GiB resident.
That finding established the two-IR structural split (`PreCir`/`FlatCir`) now implemented in
`lib/frontend/cir.disp` and `bracket.disp`.

With Phases A–E complete, native lexing (`vm_lex`), fluent monadic parsing
(`parse_disp_source`), elaboration (`elab_expr_to_tree`), and module driving (`front_step`)
all run in kernel-certified WebAssembly 1.0 and standalone `DISPDAGB` images (verified end to
end in `test/native-frontend.test.ts` and `test/self-hosting-e2e.test.ts`). Remaining
benchmarking focuses on incremental edit-replay latency and default-switch corpus budgets.

== Performance targets

Record separate budgets rather than one wall-clock number:

- frontend image build: elapsed time, steps, and peak RSS;
- cold `DISPDAGB` image load: elapsed time and mapped/resident bytes;
- clean whole-corpus build: parse, elaboration, and `core/kernel.disp` verification time;
- one-character edit: tokens/items invalidated, evaluator steps, latency, and retained memory;
- module import hit/miss: requests, re-elaborated items, and verification obligations;
- individual tests: elapsed time and evaluator steps, with slowest tests reported.

The acceptance target for incremental replay is boundedness and correct reuse: a local edit
should re-lex/reparse a bounded region and re-elaborate only dependency-affected items.

= Validation workflow

== Test layers

Every stage needs both semantic and resource validation:

1. *Constructor/recursor tests.* Explicit `typecheck` or `param_apply` tests for every public
   typed function, including motives and case telescopes.
2. *Golden grammar tests.* Every current syntax form, error, newline edge, brace classification,
   decorated declaration, given, and match boundary.
3. *Differential property tests.* Generate host AST/IR values and require exact native/host
   encoded equality. Shrink failures to committed regression cases.
4. *Corpus tests.* Parse and elaborate every repository `.disp` file with both frontends and
   compare item streams, final exports, tests, and diagnostics.
5. *Module/guard tests.* Hermeticity, cycles, fills, abstract faces, opens, private lets,
   pristine versus shadowed `let`/`test`, default guards, installed guards, and allowed/denied
   reassignments.
6. *Incremental traces.* Apply edit sequences and compare every incremental result to a clean
   rebuild. Assert upper bounds on invalidated chunks/items for controlled edits.
7. *Bootstrap tests.* Stage-1 equals stage-2 exactly and agrees across selected evaluators.
8. *Resource tests.* Run under explicit maximum memory, collect per-item/per-test profiles, and
   flag long tests.

Random generators should operate at three levels: well-formed syntax trees, token streams with
layout noise, and source-preserving edits. Malformed-token fuzzing is necessary for diagnostic
and progress behavior; every parser step must either consume, reduce a bounded frame, finish,
or fail.

== Instrumentation to build first

Add one reusable frontend trace format rather than ad hoc logging. A trace event should carry:

```text
phase, module_id, item_id, action,
input_identity, output_identity,
steps_delta, elapsed, retained_nodes,
cache_hit_or_miss, invalidation_reason
```

The host supplies elapsed time and backend memory counters; typed code supplies semantic
identities, dependency logs, and invalidation reasons. A trace can then explain why an edit
re-elaborated a suffix instead of merely saying the cache missed.

The test runner should summarize total time, maximum memory, slowest tests/items, cache hit
rates, and the largest invalidation fan-out. Keep trace generation optional so normal execution
does not construct unused diagnostic data.

== Development loop

For each milestone:

1. Write the readable typed definition and focused tests.
2. Run it with a warm kernel for iteration, under a memory ceiling.
3. Run cold verification and record steps/RSS before merging the milestone.
4. Differentially compare against the current host oracle.
5. Add randomized inputs and commit minimized failures.
6. Only then benchmark or introduce an `.opt.disp` replacement.

Do not use a giant end-to-end native file as the first integration point. Large failures in
current-kernel checking are expensive and hard to localize. Compile small modules with explicit
interfaces and combine their already verified artifacts.

= Implementation sequence: status and roadmap

== Phases A–E (Done)

- *Phase A — Combinator lowering & readback (`lib/frontend/cir.disp`, `bracket.disp`,
  `readback.disp`).* *Done.* Exact `PreCir -> FlatCir -> Tree` with `COLLECT_MIN = 7`
  balanced-tuple collectors, `tree_subst`, `tree_readback`, and `abstract_face`; verified by
  120-case differential fuzzing against `src/elab/cir.ts:coreToTree` and zero-trust
  `[kernel-certified]` Wasm compilation.
- *Phase B — Expression elaboration (`lib/frontend/expr.disp`).* *Done.* Core and surface
  expression lowering to `PreCir` emitting positive (`ReadBind`, `ReadSugar`, `ReadField`) and
  negative (`AbsentBind`) `DependencyLog` entries.
- *Phase C — Lossless lexing & zero-closure fluent monadic parser (`lib/syntax/vm.disp`,
  `lib/parser.disp`, `lib/frontend/parse.disp`, `lib/frontend/desugar_mutual.disp`).* *Done.*
  `vm_lex` lossless tokenizer, capture-avoiding beta-inlined fluent combinators (`eff_bind`,
  `chainl`, `chainr`, `delimited_by`, `sep_until_sym`, `many_until`), declarative
  `raw mutual { ... }` grammar lowered via `desugar_mutual_items`, `scan_givens`, and
  `green_to_disp_items`.
- *Phase D — Pull-driven module driver & standalone CLI (`lib/frontend/state.disp`,
  `module.disp`, `frontend.disp`, `cli.disp`, `src/frontend/native_driver.ts`).* *Done.*
  `FrontState -> FrontStep` (`NeedFile | EmitItem | NeedVerify | Done | Failed`), hermetic
  scopes, `raw { ... }`, import cycle detection, `guard(...)`, functor `given` / `abstract_face`,
  opt-in `src/run.ts --frontend=native`, and zero-Node `cli.disp` over `lib/io.disp` with
  `--verify` backed by `core/kernel.disp`.
- *Phase E — Fixed-point bootstrap & standalone images (`scripts/bootstrap-frontend.ts`,
  `scripts/build-standalone-images.ts`, `test/native-frontend.test.ts`,
  `test/self-hosting-e2e.test.ts`).* *Done.* Real Stage-0 -> Stage-1 -> Stage-2 fixed point
  across all 14 frontend source files (`Stage-0 === Stage-1 === Stage-2`, 28/28 exports),
  cross-mode parity (`wasm-eval` vs pure `noNativeIntercept` reducer), `[kernel-certified]`
  Wasm builds, and standalone `DISP_DAG_V1` / `DISPDAGB` binary images running under
  `wasm-cli disp-io`.

== Next architectural evolution (Not yet landed)

- *Evolution 1 — Split lossless `FrontSyntax` from desugaring.* Separate concrete surface
  syntax construction in `lib/frontend/parse.disp` from inline desugaring (`match`, `if let`,
  `mutual`, `record`, `impl`, tuple/spread patterns, `i++`/`i--`, `<-`) into an explicit
  `FrontSyntax -> CoreSyntax` pass while preserving trivia and relative spans.
- *Evolution 2 — Defunctionalized reversible `BiSyn` in `lib/syntax/vm.disp`.* Extend the
  first-order Wasm `Syn` VM so a single grammar table executes both parsing and unparsing /
  pretty-printing with zero closures.
- *Evolution 3 — Sub-item retentive CST lenses.* Extend `lib/syntax/lens.disp` from item-level
  retentive lenses (`retentive_put_items`) to sub-item CST spans so edits preserve untouched
  comments, layout, and local surface idioms.
- *Evolution 4 — `DISPCST` & incremental replay (Milestone 6).* Introduce a compact
  content-addressed binary `DISPCST` representation alongside `DISPDAGB`, wire chunked
  re-lexing / item checkpoints and dependency-projected `StateDelta` replay with clean-build
  equivalence tests.
- *Evolution 5 — Default switch, kernel-typed hardening, & `.opt.disp`.* Harden `raw` frontend
  modules toward full `core/kernel.disp` typing, profile real corpus builds and edit traces
  (persistent trie/HAMT maps, token-summary lookahead), flip `--frontend=native` to default,
  and retire legacy `src/parse.ts` and `src/elab/*` semantics.

= Actual source layout and planned additions

Current live layout on `main`:

```text
lib/
  parser.disp                      # 279 lines: zero-closure fluent monadic combinators
  syntax/
    vm.disp                        # 570 lines: first-order Syn VM + lossless vm_lex
    lens.disp                      # 432 lines: kernel-provable Lens algebra + item lenses
  frontend/
    cir.disp                       # 121 lines: PreCir / FlatCir & free-var queries
    bracket.disp                   # 171 lines: exact S/K/I abstraction + COLLECT_MIN=7
    readback.disp                  #  63 lines: tree_subst, tree_readback, abstract_face
    expr.disp                      # 653 lines: FrontExpr -> (PreCir, DependencyLog)
    desugar_mutual.disp            # 288 lines: self-hosted mutual { ... } lowering
    parse.disp                     # 928 lines: raw mutual { ... } grammar & scan_givens
    state.disp                     # 119 lines: FrontState, FrontStep, ModArt, ModReq
    module.disp                    # 601 lines: pull-driven module/guard/functor machine
    frontend.disp                  #  50 lines: barrel re-exporting all 28 public defs
    cli.disp                       # 364 lines: standalone zero-Node CLI & --verify
    {cir,expr,parse,module}.test.disp  # focused unit tests

core/kernel.disp                   # 471 lines: verified core backing cli.disp --verify
src/frontend/native_driver.ts      # 465 lines: thin TS I/O trampoline (--frontend=native)
scripts/bootstrap-frontend.ts      # 167 lines: Stage-0 === Stage-1 === Stage-2 verifier
scripts/build-standalone-images.ts # 161 lines: DISP_DAG_V1 / DISPDAGB image builder
test/native-frontend.test.ts       # 317 lines: Phases A–E differential & cert suite
test/self-hosting-e2e.test.ts      # 601 lines: full corpus, wasm-cli disp-io, --verify
```

Planned additions for the next evolution:

```text
lib/frontend/
  syntax.disp                      # lossless FrontSyntax CST & relative spans (split from parse.disp)
  desugar.disp                     # explicit FrontSyntax -> CoreSyntax pass (match/if-let/record/impl/<-)
  replay.disp                      # dependency-projected StateDelta cache & edit invalidation
  *.opt.disp                       # measured, equivalence-validated replacements (e.g. HAMT env)
lib/syntax/vm.disp                 # extended with defunctionalized reversible BiSyn instructions
lib/syntax/lens.disp               # extended with sub-item retentive CST lenses
evaluators/wasm-eval/crate/        # DISPCST compact binary CST codec alongside DISPDAGB
```

= Risks and decisions

#table(
  columns: (1.25fr, 1.8fr, 2.3fr),
  inset: 5pt,
  align: left,
  [*Risk*], [*Consequence*], [*Mitigation / status*],
  [Character-level lexing/parsing too slow], [Native parser misses interactive targets], [*Mitigated*: `vm_lex` + beta-inlined `lib/parser.disp` compile to zero-closure `[kernel-certified]` Wasm; incremental chunks + `DISPCST` next.],
  [Large recursors explode during checking], [Frontend artifact cannot be built reliably], [*Mitigated*: small modules, `PreCir`/`FlatCir` two-IR split, and balanced binary-tree `mutual` dispatch.],
  [Inline parser desugaring blocks tooling], [Lenses, formatters, and diagnostics lose surface structure], [*Next*: split lossless `FrontSyntax` from desugaring, pair with `BiSyn` and sub-item retentive CST lenses.],
  [Incremental cache reuses stale semantics], [Wrong program after an edit], [*Planned (Evolution 4)*: ordered `art_deltas`, positive/negative `DependencyLog` (`ReadBind`/`AbsentBind`), clean-build comparison after every edit.],
  [Host keeps hidden semantics], [Rewrite is native in name only], [*Mitigated*: `native_driver.ts` is a pure I/O trampoline and `cli.disp` runs standalone under `wasm-cli disp-io` with zero Node/TS.],
  [Fast path diverges], [Backend-dependent language], [*Mitigated*: exact `Stage-0 === Stage-1 === Stage-2` hash-cons equality, cross-mode `noNativeIntercept` parity, and `strictKernel: true` Wasm certification.],
  [Given scan forces whole file], [Prefix parsing is not fully lazy], [Handled via `scan_givens` on parsed items today; summary-only pre-scan or explicit given header optional later.],
  [Diagnostics regress], [Correct parser is unpleasant to use], [Preserve relative spans in lossless `FrontSyntax` / `DISPCST` and compare malformed-input corpora against `src/parse.ts`.],
)

Three design decisions have held through bootstrap and remain firm:

1. The canonical frontend is Disp (`lib/frontend/*.disp` + `lib/syntax/vm.disp` +
   `lib/parser.disp`); host implementations are I/O trampolines or validated fast paths.
2. Zero-closure Wasm compilation via capture-avoiding beta-inlining lets the parser stay
   readable and declarative (fluent monadic combinators in `raw mutual { ... }`) without
   hand-written pushdown stacks.
3. Incrementality is item/checkpoint/dependency based (`DependencyLog` + ordered `StateDelta`
   + content-addressed `DISPCST`), not a memo over the entire incoming environment.

= Completion criteria

Progress against the full native-frontend goal:

- `[x]` Parser (`vm_lex` + `lib/parser.disp` + `parse.disp` + `desugar_mutual.disp`),
  elaborator (`cir.disp`, `bracket.disp`, `readback.disp`, `expr.disp`), and pull-driven
  module/guard driver (`state.disp`, `module.disp`) are live Disp definitions.
- `[x]` Host boundary reduced to file/path I/O and session execution (`native_driver.ts`),
  and eliminated entirely in standalone `wasm-cli disp-io` runs via `lib/frontend/cli.disp`
  and `DISP_DAG_V1` / `DISPDAGB` images.
- `[x]` Exact `Stage-0 === Stage-1 === Stage-2` hash-consed fixed point (28/28 exports across
  all 14 frontend source files), cross-mode `noNativeIntercept` parity, and `[kernel-certified]`
  Wasm certification (`strictKernel: true`).
- `[x]` Native `--verify` discharges `NeedVerify` batches directly against `core/kernel.disp`
  with zero Node.js/TypeScript.
- `[ ]` Lossless `FrontSyntax` split from inline parser desugaring, backed by reversible
  `BiSyn` in `lib/syntax/vm.disp`, sub-item retentive CST lenses, and binary `DISPCST`.
- `[ ]` Incremental edit replay (`StateDelta` + positive/negative `DependencyLog` convergence)
  matches clean rebuilds on edit traces with bounded invalidation.
- `[ ]` Native frontend modules hardened from `raw` to full `core/kernel.disp` typechecking
  where tractable, `--frontend=native` switched to default, and legacy `src/parse.ts` /
  `src/elab/*` semantics retired once corpus & latency budgets hold.
