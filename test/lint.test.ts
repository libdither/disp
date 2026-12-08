import { describe, it, expect } from "vitest"
import { dirname, resolve } from "node:path"
import { fileURLToPath } from "node:url"
import { defaultLintFiles, fixSource, formatDiagnostic, lintFiles, lintSource } from "../src/lint/index.js"
import type { LoadCategory } from "../src/tools/load-graph.js"

const REPO_ROOT = resolve(dirname(fileURLToPath(import.meta.url)), "..")

const rules = (src: string, rule?: string, load: LoadCategory = "root", file = "test.disp") =>
  lintSource(src, file, load, rule ? { rules: new Set([rule]) } : {}).map(d => d.rule)

describe("Disp linter rules", () => {
  it("prefer-neq flags not(a == b) and autofixes to a != b", () => {
    const src = "f := {a, b} => if (not(a == b)) { true } else { false }\n"
    expect(rules(src, "prefer-neq")).toEqual(["prefer-neq"])
    const fixed = fixSource(src, "test.disp", "root", { rules: new Set(["prefer-neq"]) })
    expect(fixed.output).toBe("f := {a, b} => if (a != b) { true } else { false }\n")
    expect(fixed.remaining).toEqual([])
    // Does not mis-rewrite `not(a == b && c)`
    expect(rules("f := {a, b, c} => not(a == b && c)\n", "prefer-neq")).toEqual([])
  })

  it("prefer-eq-op flags tree_eq(a, b) calls but not a == b or partial tree_eq(a)", () => {
    expect(rules("f := {a, b} => tree_eq(a, b)\n", "prefer-eq-op")).toEqual(["prefer-eq-op"])
    expect(rules("f := {a, b} => a == b\n", "prefer-eq-op")).toEqual([])
    expect(rules("f := {a} => tree_eq(a)\n", "prefer-eq-op")).toEqual([])
  })

  it("no-redundant-bool-parens unwraps nested &&/|| parens while preserving (a || b) && c", () => {
    const src = "f := {a, b, c} => if ((a == b) && ((b == c) && (a == c))) { 1 } else { 0 }\n"
    const fixed = fixSource(src, "test.disp", "root", { rules: new Set(["no-redundant-bool-parens"]) })
    expect(fixed.output).toBe("f := {a, b, c} => if (a == b && b == c && a == c) { 1 } else { 0 }\n")
    expect(fixed.remaining).toEqual([])
    // Required precedence parens stay untouched
    const keep = "f := {a, b, c} => if ((a || b) && c) { 1 } else { 0 }\n"
    expect(rules(keep, "no-redundant-bool-parens")).toEqual([])
  })

  it("prefer-short-circuit-bool flags 2-arg and/or calls but allows 1-arg partial application", () => {
    expect(rules("f := {a, b} => and(a, b)\n", "prefer-short-circuit-bool")).toEqual(["prefer-short-circuit-bool"])
    expect(rules("f := {a, b} => or(a, b)\n", "prefer-short-circuit-bool")).toEqual(["prefer-short-circuit-bool"])
    expect(rules("f := {a} => and(a)\n", "prefer-short-circuit-bool")).toEqual([])
  })

  it("prefer-rec flags top-level raw fix(...) but allows rec", () => {
    expect(rules("f := fix({self, n} => self(n))\n", "prefer-rec")).toEqual(["prefer-rec"])
    expect(rules("rec f := {n} => f(n)\n", "prefer-rec")).toEqual([])
  })

  it("prefer-bind-assign flags duplicated binder names and skips :=> and data", () => {
    expect(rules("f : {x : Nat} -> Nat := {x} => x\n", "prefer-bind-assign")).toEqual(["prefer-bind-assign"])
    expect(rules("f : {x : Nat} -> Nat :=> x\n", "prefer-bind-assign")).toEqual([])
    expect(rules("data Box := Wrap(v : Nat)\n", "prefer-bind-assign")).toEqual([])
  })

  it("prefer-pair-proj flags pair_fst(x)/pair_snd(x) calls but not .fst/.snd or values", () => {
    expect(rules("f := {p} => pair_fst(p)\n", "prefer-pair-proj")).toEqual(["prefer-pair-proj"])
    expect(rules("f := {p} => p.fst\n", "prefer-pair-proj")).toEqual([])
    expect(rules("f := pair_fst\n", "prefer-pair-proj")).toEqual([])
  })

  it("consistent-if-braces flags if-then-else and allows braced if", () => {
    expect(rules("f := {c} => if c then 1 else 0\n", "consistent-if-braces")).toEqual(["consistent-if-braces"])
    expect(rules("f := {c} => if (c) { 1 } else { 0 }\n", "consistent-if-braces")).toEqual([])
  })

  it("no-redundant-if-bool flags redundant boolean ifs, ignores !=, and autofixes", () => {
    const src = "f := {c} => if (c) { true } else { false }\ng := {a, b} => a != b\n"
    expect(rules(src, "no-redundant-if-bool")).toEqual(["no-redundant-if-bool"])
    const fixed = fixSource(src, "test.disp", "root", { rules: new Set(["no-redundant-if-bool"]) })
    expect(fixed.output).toBe("f := {c} => c\ng := {a, b} => a != b\n")
  })

  it("no-deep-pair-chain flags mixed .fst/.snd and nested Val.left/Val.right/Val.child but skips record/data and unpack_vN", () => {
    expect(rules("f := {p} => p.snd.snd\n", "no-deep-pair-chain")).toEqual(["no-deep-pair-chain"])
    expect(rules("f := {p} => p.snd.fst\n", "no-deep-pair-chain")).toEqual(["no-deep-pair-chain"])
    expect(rules("f := {p} => p.snd.fst.fst\n", "no-deep-pair-chain")).toEqual(["no-deep-pair-chain"])
    expect(rules("f := {p} => Val.right(Val.right(p))\n", "no-deep-pair-chain")).toEqual(["no-deep-pair-chain"])
    expect(rules("f := {p} => Val.left(Val.left(p))\n", "no-deep-pair-chain")).toEqual(["no-deep-pair-chain"])
    expect(rules("f := {p} => Val.child(Val.left(p))\n", "no-deep-pair-chain")).toEqual(["no-deep-pair-chain"])
    expect(rules("f := {p} => { let (a, b, c) := p; b }\n", "no-deep-pair-chain")).toEqual([])
    expect(rules("record mk :: {a : Nat, b : Nat, c : Nat} -> R\n", "no-deep-pair-chain")).toEqual([])
    expect(rules("unpack_v3 := {p} => pair(Val.left(p), pair(Val.left(Val.right(p)), Val.right(Val.right(p))))\n", "no-deep-pair-chain")).toEqual([])
  })

  it("prefer-if-let and prefer-match flag single and chained tag checks without flagging boolean predicates", () => {
    expect(rules(`f := {x} => if (x.fst == "Some") { x.snd } else { 0 }\n`, "prefer-if-let")).toEqual(["prefer-if-let"])
    expect(rules(`f := {x} => if (is_fork(x) && x.fst == "Some") { x.snd } else { 0 }\n`, "prefer-if-let")).toEqual(["prefer-if-let"])
    expect(rules(`is_some_tag := {x} => is_fork(x) && x.fst == "Some"\n`, "prefer-if-let")).toEqual([])
    const chain = `f := {x} => if (x.fst == "To") { x.snd } else if (x.fst == "Res") { x.snd } else { 0 }\n`
    expect(rules(chain, "prefer-match")).toEqual(["prefer-match"])
    expect(rules(chain, "prefer-if-let")).toEqual([])
  })

  it("no-raw-tag-pair, max-params, and prefer-match-found flag raw tags, long param lists, and is_found/nothing", () => {
    expect(rules(`f := {x} => pair("Done", x)\n`, "no-raw-tag-pair")).toEqual(["no-raw-tag-pair"])
    expect(rules(`f := {x} => pair("key", x)\n`, "no-raw-tag-pair")).toEqual([])
    expect(rules(`export enum_variants("M", [variant("Done", ["Tree"])])\n`, "no-raw-tag-pair")).toEqual([])

    expect(rules(`f := {a, b, c, d, e, g} => a\n`, "max-params")).toEqual(["max-params"])
    expect(rules(`rec f := {a, b, c, d, e} => f(a, b, c, d, e)\n`, "max-params")).toEqual([])
    expect(rules(`record mk :: {a : Nat, b : Nat, c : Nat, d : Nat, e : Nat, g : Nat} -> R\n`, "max-params")).toEqual([])

    expect(rules(`f := {r} => if (is_found(r)) { r.snd } else { nothing }\n`, "prefer-match-found")).toEqual(["prefer-match-found"])
    expect(rules(`f := {r} => if (is_some(r)) { r.snd } else { None }\n`, "prefer-match-found")).toEqual(["prefer-match-found"])
    expect(rules(`f := {r} => if let Found(v) = r { v } else { nothing }\n`, "prefer-match-found")).toEqual([])
  })

  it("no-unused-binding flags unused top lets, block lets, non-recursive rec, and unused params", () => {
    expect(rules("let dead := 1\nx := 2\n", "no-unused-binding")).toEqual(["no-unused-binding"])
    expect(rules("f := {x, y} => x\n", "no-unused-binding")).toEqual(["no-unused-binding"])
    expect(rules("f := {x, _y} => x\n", "no-unused-binding")).toEqual([])
    expect(rules("id : {A : Type} -> A -> A :=> {x} => x\n", "no-unused-binding")).toEqual([])
    expect(rules("rec fake := {x} => x\n", "no-unused-binding")).toEqual(["no-unused-binding"])
    expect(rules("let eff_bind := chk_bind\nx := 1\n", "no-unused-binding")).toEqual([])
  })

  it("no-shadow-sugar-builtin catches parameter named cond", () => {
    expect(rules("f := {cond} => if (cond) { 1 } else { 0 }\n", "no-shadow-sugar-builtin")).toEqual(["no-shadow-sugar-builtin"])
    expect(rules("f := {ok} => if (ok) { 1 } else { 0 }\n", "no-shadow-sugar-builtin")).toEqual([])
  })

  it("no-rec-eta-hoist warns on {x} => f(a, x) inside multi-arg rec f", () => {
    const bad = "rec go := {a, b, x} => { let sub := {y} => go(a, b, y); sub(x) }\n"
    expect(rules(bad, "no-rec-eta-hoist")).toEqual(["no-rec-eta-hoist"])
    const ok = "rec go :: {a : Tree, b : Tree} -> {x : Tree} -> Tree :=> go(x)\n"
    expect(rules(ok, "no-rec-eta-hoist")).toEqual([])
  })

  it("type rules enforce :, forbid :: in checked modules, and check *.opt.disp discipline", () => {
    expect(rules("f :: Nat := 0\n", "no-doc-annotation-in-checked", "checked")).toEqual(["no-doc-annotation-in-checked"])
    expect(rules("f :: Nat := 0\n", "no-doc-annotation-in-checked", "raw")).toEqual([])
    expect(rules("f := 0\n", "require-export-annotation", "checked")).toEqual(["require-export-annotation"])
    expect(rules("f : Nat := 0\n", "require-export-annotation", "checked")).toEqual([])
    expect(rules("f := 0\n", "opt-file-discipline", "checked", "foo.opt.disp")).toEqual(["opt-file-discipline"])
    expect(rules("f := { new := g; proof := pf }\n", "opt-file-discipline", "checked", "foo.opt.disp")).toEqual([])
  })

  it("checks impl and Type.method declarations while skipping generated record getters", () => {
    expect(rules("impl Box {\n\tf := {x, y} => x\n}\n", "no-unused-binding")).toEqual(["no-unused-binding"])
    expect(rules("impl Box {\n\trec go := {n} => Box.go(n)\n}\n", "no-unused-binding")).toEqual([])
    expect(rules("impl Box {\n\trec fake := {n} => n\n}\n", "no-unused-binding")).toEqual(["no-unused-binding"])
    expect(rules("Box.f := {x, y} => x\n", "no-unused-binding")).toEqual(["no-unused-binding"])
    expect(rules("impl Box {\n\tf := {cond} => if (cond) { 1 } else { 0 }\n}\n", "no-shadow-sugar-builtin")).toEqual(["no-shadow-sugar-builtin"])
    expect(rules("impl Box {\n\tf : {x : Nat} -> Nat := {x} => x\n}\n", "prefer-bind-assign")).toEqual(["prefer-bind-assign"])
    expect(rules("impl Box {\n\tf := 0\n}\n", "require-export-annotation", "checked")).toEqual(["require-export-annotation"])
    expect(rules("impl Box {\n\tf : Nat := 0\n}\n", "require-export-annotation", "checked")).toEqual([])
    expect(rules("impl Box {\n\tf := 0\n}\n", "opt-file-discipline", "checked", "foo.opt.disp")).toEqual(["opt-file-discipline"])
    expect(rules("record mk : {a : Nat, b : Nat} -> R\n", "require-export-annotation", "checked")).toEqual([])
    expect(rules("record mk : {a : Nat, b : Nat} -> R\n", "no-unused-binding")).toEqual([])
  })

  it("style rules catch trailing whitespace, space indentation, and autofix cleanly", () => {
    const src = "f := {x} => {\n  x  \n}\n"
    expect(rules(src, "indent-tabs")).toEqual(["indent-tabs"])
    expect(rules(src, "no-trailing-whitespace")).toEqual(["no-trailing-whitespace"])
    const fixed = fixSource(src, "test.disp")
    expect(fixed.output).toBe("f := {x} => {\n\tx\n}\n")
  })

  it("supports inline lint-allow(...) and file-wide lint-allow-file(...) opt-outs", () => {
    const inline = [
      "// lint-allow(prefer-neq)",
      "a := {x, y} => not(x == y)",
      "b := {x, y} => not(x == y) // lint-allow(prefer-neq)",
      "c := {x, y} => not(x == y)",
    ].join("\n") + "\n"
    const diags = lintSource(inline, "test.disp", "root", { rules: new Set(["prefer-neq"]) })
    expect(diags.map(d => d.line)).toEqual([4])

    const fileWide = "// lint-allow-file(prefer-neq, prefer-rec)\nf := fix({self, x} => if (not(x == t)) { self(t) } else { t })\n"
    expect(rules(fileWide, "prefer-neq")).toEqual([])
    expect(rules(fileWide, "prefer-rec")).toEqual([])
  })

  it("prefer-impl-namespace flags type-prefixed top-level functions and allows impl blocks, let locals, and theorems", () => {
    expect(rules("wt_add := {a, b} => a\n", "prefer-impl-namespace")).toEqual(["prefer-impl-namespace"])
    expect(rules("u64_add := {a, b} => a\n", "prefer-impl-namespace")).toEqual(["prefer-impl-namespace"])
    expect(rules("equiv_sym := {e} => e\n", "prefer-impl-namespace")).toEqual(["prefer-impl-namespace"])
    expect(rules("path_coe := {p, x} => x\n", "prefer-impl-namespace")).toEqual(["prefer-impl-namespace"])
    expect(rules("Score : Type := Nat\nscore_ok := {x} => x\n", "prefer-impl-namespace")).toEqual(["prefer-impl-namespace"])
    expect(rules("impl WTFunc {\n\tadd := {a, b} => a\n}\n", "prefer-impl-namespace")).toEqual([])
    expect(rules("let wt_helper := {x} => x\n", "prefer-impl-namespace")).toEqual([])
    expect(rules("m_step_done : {v : Tree} -> Eq(v, v) := {_v} => t\n", "prefer-impl-namespace")).toEqual([])
    expect(rules("nat_id_path : {n : Nat} -> Path(Nat, n, n) := {_n} => t\n", "prefer-impl-namespace")).toEqual([])
    expect(rules("path_t := {a} => a\nequiv_t := {a} => a\nequiv_guard := {a} => a\npath_chk_id := {a} => a\n", "prefer-impl-namespace")).toEqual([])
  })

  it("const-all-caps flags lowercase module constants and allows ALL_CAPS, primitives, constructors, and proofs", () => {
    expect(rules("check_fuel := 20000\n", "const-all-caps")).toEqual(["const-all-caps"])
    expect(rules("tag_name := \"Ok\"\n", "const-all-caps")).toEqual(["const-all-caps"])
    expect(rules("pruned_app := t(t)\n", "const-all-caps")).toEqual(["const-all-caps"])
    expect(rules("CHECK_FUEL := 20000\nPARTIAL_CTX := t(\"Partial\")\n", "const-all-caps")).toEqual([])
    expect(rules("true := t\nfalse := t(t)\nzero := t\nnil := t\n", "const-all-caps")).toEqual([])
    expect(rules("Less : Ordering := 0\nProved : Verdict := \"Proved\"\n", "const-all-caps")).toEqual([])
    expect(rules("law : Eq(1, 1) := t\n", "const-all-caps")).toEqual([])
    expect(rules("answer := 42\n", "const-all-caps", "root", "foo.test.disp")).toEqual([])
  })

  it("inline-single-use-lambda warns on single-use private/local lambdas and ignores multi-use or recursive ones", () => {
    expect(rules("let helper := {x} => x\nf := {a} => helper(a)\n", "inline-single-use-lambda")).toEqual(["inline-single-use-lambda"])
    expect(rules("f := {a} => {\n\tlet helper := {x} => x\n\thelper(a)\n}\n", "inline-single-use-lambda")).toEqual(["inline-single-use-lambda"])
    expect(rules("let helper := {x} => x\nf := {a} => pair(helper(a), helper(a))\n", "inline-single-use-lambda")).toEqual([])
    expect(rules("let rec go := {x} => go(x)\nf := {a} => go(a)\n", "inline-single-use-lambda")).toEqual([])
  })

  it("no-tree-type bans Tree in type annotations unless explicitly opted in", () => {
    expect(rules("f : Tree -> Nat := {_x} => 0\n", "no-tree-type")).toEqual(["no-tree-type"])
    expect(rules("f :: {x : List(Tree)} -> Bool :=> true\n", "no-tree-type")).toEqual(["no-tree-type"])
    expect(rules("MyT : Type := Refine(Tree, is_leaf)\n", "no-tree-type")).toEqual(["no-tree-type"])
    expect(rules("f := {x} => as(Tree, x)\n", "no-tree-type")).toEqual(["no-tree-type"])
    expect(rules("// lint-allow(no-tree-type)\nf : Tree -> Nat := {_x} => 0\n", "no-tree-type")).toEqual([])
    expect(rules("// lint-allow-file(no-tree-type)\nf : Tree -> Nat := {_x} => 0\n", "no-tree-type")).toEqual([])
    expect(rules("f : Nat -> Bool := {n} => is_zero(n)\n", "no-tree-type")).toEqual([])
  })

  it("no-unused-field flags unread record fields and supports the 'unused' lint group", () => {
    const unusedRec = [
      "export Record.new(\"Box\") {",
      "\tval : Nat",
      "\tdead : Bool",
      "}",
      "get_v : Box -> Nat := {b} => b.val",
    ].join("\n") + "\n"
    expect(rules(unusedRec, "no-unused-field")).toEqual(["no-unused-field"])

    // Used via setter `.with_dead` or `_`-prefixed or proof field is allowed
    const usedRec = [
      "export Record.new(\"Box\") {",
      "\tval : Nat",
      "\t_pad : Bool",
      "\tlaw : Eq(1, 1)",
      "}",
      "set_v : Box -> Box := {b} => b.with_val(1)",
    ].join("\n") + "\n"
    expect(rules(usedRec, "no-unused-field")).toEqual([])

    // `lint-allow(unused)` / `lint-allow-file(unused)` suppresses both `no-unused-binding` and `no-unused-field`
    const allowGroup = [
      "// lint-allow-file(unused)",
      "let dead_let := 1",
      "export Record.new(\"Box\") { dead_f : Nat }",
      "f := {x, y} => x",
    ].join("\n") + "\n"
    expect(rules(allowGroup, "no-unused-binding")).toEqual([])
    expect(rules(allowGroup, "no-unused-field")).toEqual([])
  })

  it("no-trivial-alias flags unannotated single-var rebindings and allows annotated or suppressed ones", () => {
    expect(rules("Foo := bar\n", "no-trivial-alias")).toEqual(["no-trivial-alias"])
    expect(rules("let Foo := bar\n", "no-trivial-alias")).toEqual(["no-trivial-alias"])
    expect(rules("Foo : Nat := bar\n", "no-trivial-alias")).toEqual([])
    expect(rules("Ok : Implicit({T} => T -> Option(T)) := Option.Some\n", "no-trivial-alias")).toEqual([])
    expect(rules("flag := true\n", "no-trivial-alias")).toEqual([])
    expect(rules("// lint-allow(no-trivial-alias)\nType := Type_0\n", "no-trivial-alias")).toEqual([])
  })

  it("no-raw-stem-option flags raw t(x)/Stem/is_stem/stem_child in checked modules while allowing forks, lists, 3-way triage, and raw items", () => {
    expect(rules("f : Nat -> Tree := {x} => t(x)\n", "no-raw-stem-option", "checked")).toEqual(["no-raw-stem-option"])
    expect(rules("f : Tree -> Nat := {v} => if let Stem(x) = v { x } else { 0 }\n", "no-raw-stem-option", "checked")).toEqual(["no-raw-stem-option"])
    expect(rules("f : Tree -> Bool := {v} => is_stem(v)\n", "no-raw-stem-option", "checked")).toEqual(["no-raw-stem-option"])
    expect(rules("f : Tree -> Tree := {v} => stem_child(v)\n", "no-raw-stem-option", "checked")).toEqual(["no-raw-stem-option"])
    // Allowed: 2-arg fork t(a, b), list literals, full Leaf/Stem/Fork triage, raw blocks, non-checked modules, and explicit opt-in
    expect(rules("f : Nat -> Nat -> Tree := {a, b} => t(a, b)\n", "no-raw-stem-option", "checked")).toEqual([])
    expect(rules("xs : List(Nat) := [1, 2, 3]\nempty : List(Nat) := []\n", "no-raw-stem-option", "checked")).toEqual([])
    expect(rules("f : Tree -> Nat := {v} => match v { Leaf => 0, Stem(c) => c, Fork(l, _r) => l }\n", "no-raw-stem-option", "checked")).toEqual([])
    expect(rules("raw {\n\tf := {x} => t(x)\n}\n", "no-raw-stem-option", "checked")).toEqual([])
    expect(rules("f := {x} => t(x)\n", "no-raw-stem-option", "raw")).toEqual([])
    expect(rules("// lint-allow(no-raw-stem-option)\nf : Nat -> Tree := {x} => t(x)\n", "no-raw-stem-option", "checked")).toEqual([])
  })

  it("no-bare-leaf warns on bare t in checked modules while ignoring [], t(x), raw items, and unit/qed", () => {
    expect(rules("u : Unit := t\n", "no-bare-leaf", "checked")).toEqual(["no-bare-leaf"])
    expect(rules("eq : Eq(1, 1) := t\n", "no-bare-leaf", "checked")).toEqual(["no-bare-leaf"])
    expect(rules("u : Unit := unit\neq : Eq(1, 1) := qed\nxs : List(Nat) := []\n", "no-bare-leaf", "checked")).toEqual([])
    expect(rules("f : Nat -> Tree := {x} => t(x)\n", "no-bare-leaf", "checked")).toEqual([])
    expect(rules("raw {\n\tu := t\n}\n", "no-bare-leaf", "checked")).toEqual([])
    expect(rules("u := t\n", "no-bare-leaf", "raw")).toEqual([])
  })
})

describe("Repo-wide Disp strict lint (lib/, examples/, bench/)", () => {
  it("reports zero lint errors across lib/, examples/, and bench/", () => {
    const files = defaultLintFiles(REPO_ROOT)
    expect(files.length).toBeGreaterThan(70)
    const { diagnostics } = lintFiles(files, REPO_ROOT, { minSeverity: "error" })
    expect(diagnostics.map(formatDiagnostic)).toEqual([])
  })
})
