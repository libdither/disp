// Exercises the grammar in SYNTAX.typ. The tokenizer and parseItems are
// covered at the unit level; parseProgram (the driver) is covered by
// end-to-end tests that verify scoping, use, and compilation semantics.

import { describe, it, expect } from "vitest"
import { mkdtempSync, writeFileSync } from "node:fs"
import { tmpdir } from "node:os"
import { join } from "node:path"

import {
  tokenize, parseItems, parseExpr,
  type Tok, type Expr, type Param,
} from "../src/parse.js"
import { parseProgram } from "../src/compile.js"
import {
  LEAF, stem, fork, treeEqual, applyTree,
} from "../src/core/tree.js"

// ─────────────────────────── helpers ────────────────────────────────────

const v = (name: string): Expr => ({ tag: "var", name })
const leaf: Expr = { tag: "leaf" }
const hole: Expr = { tag: "hole" }
const ap  = (f: Expr, x: Expr): Expr => ({ tag: "app", f, x })
const binder = (params: { name: string | null; type: Expr | null }[], body: Expr): Expr =>
  ({ tag: "binder", params, body })
// A desugar-emitted value lambda (block lets, eff binds): fat by construction.
const lam = (params: Param[], body: Expr): Expr =>
  ({ tag: "binder", fat: true, params, body })
const ann = (expr: Expr, type: Expr): Expr => ({ tag: "ann", expr, type })
const proj = (target: Expr, field: string): Expr => ({ tag: "proj", target, field })
const recType = (fields: { name: string; type: Expr | null }[]): Expr => ({ tag: "recType", fields })
const sumType = (variants: { name: string; type: Expr | null }[]): Expr => ({ tag: "sumType", variants })
const recValue = (fields: { name: string; type: Expr | null; value: Expr }[]): Expr =>
  ({ tag: "recValue", fields })
const use = (path: string): Expr => ({ tag: "use", path })

// A top-level `let x := e` is a decorated declaration: tag "field" whose head is
// the identifier `let` (the library private-write decorator).
function soleLet(src: string): { name: string; type: Expr | null; body: Expr } {
  const items = parseItems(src)
  expect(items).toHaveLength(1)
  const it = items[0]
  if (it.tag !== "field") throw new Error(`expected field, got ${it.tag}`)
  expect(it.head).toEqual({ tag: "var", name: "let" })
  if (it.value == null) throw new Error("expected a value")
  return { name: it.name, type: it.type, body: it.value }
}

function tmpFile(name: string, contents: string): string {
  const dir = mkdtempSync(join(tmpdir(), "disp-parse-"))
  const path = join(dir, name)
  writeFileSync(path, contents)
  return path
}

// ─────────────────────────── tokenizer ──────────────────────────────────

describe("tokenize", () => {
  // Tokens carry a source `line` (test-failure reporting); these pins are about
  // classification, so strip it before comparing.
  const tok = (src: string) => tokenize(src).map(({ line: _line, ...rest }) => rest)

  it("emits eof sentinel", () => {
    const toks = tok("")
    expect(toks).toEqual([{ t: "eof" }])
  })

  it("stamps 1-based source lines (block comments and strings span them)", () => {
    expect(tokenize("a\nb").map(t => t.line)).toEqual([1, 1, 2, 2]) // a, nl, b, eof
    expect(tokenize("/* x\ny */ c").map(t => t.line)).toEqual([2, 2]) // c, eof
  })

  it("skips spaces/tabs, preserves newlines", () => {
    const toks = tok("  \t foo \t ")
    expect(toks.filter(t => t.t !== "nl")).toEqual([{ t: "id", v: "foo" }, { t: "eof" }])
  })

  it("// line comments", () => {
    const toks = tok("// a comment\nfoo // tail\n")
    expect(toks.filter(t => t.t !== "nl")).toEqual([{ t: "id", v: "foo" }, { t: "eof" }])
  })

  it("/* block comments */", () => {
    const toks = tok("/* block\n   comment */foo")
    expect(toks.filter(t => t.t !== "nl")).toEqual([{ t: "id", v: "foo" }, { t: "eof" }])
  })

  it("unterminated block comment throws", () => {
    expect(() => tokenize("/* oops")).toThrow(/unterminated block comment/)
  })

  it("classifies keywords vs identifiers", () => {
    // `let` and `test` are ordinary identifiers now (library values, not syntax);
    // the keyword set is use/open/match/if/then/else.
    const toks = tok("let test use open lets tests")
    const nonNl = toks.filter(t => t.t !== "nl" && t.t !== "eof")
    expect(nonNl).toEqual([
      { t: "id", v: "let" }, { t: "id", v: "test" }, { t: "kw", v: "use" },
      { t: "kw", v: "open" }, { t: "id", v: "lets" }, { t: "id", v: "tests" },
    ])
  })

  it("numeric literals", () => {
    const toks = tok("0 12")
    expect(toks.filter(t => t.t !== "nl" && t.t !== "eof")).toEqual([
      { t: "num", v: 0 },
      { t: "num", v: 12 },
    ])
  })

  it("treats bare t as leaf, t-prefix as identifier", () => {
    expect(tok("t").filter(t => t.t !== "nl")).toEqual([{ t: "leaf" }, { t: "eof" }])
    expect(tok("ty").filter(t => t.t !== "nl")).toEqual([{ t: "id", v: "ty" }, { t: "eof" }])
    expect(tok("t1").filter(t => t.t !== "nl")).toEqual([{ t: "id", v: "t1" }, { t: "eof" }])
    expect(tok("t t").filter(t => t.t !== "nl")).toEqual([{ t: "leaf" }, { t: "leaf" }, { t: "eof" }])
    expect(tok("t'").filter(t => t.t !== "nl")).toEqual([{ t: "id", v: "t'" }, { t: "eof" }])
  })

  it("accepts △ as leaf", () => {
    expect(tok("△").filter(t => t.t !== "nl")).toEqual([{ t: "leaf" }, { t: "eof" }])
  })

  it("identifier extras (underscore, digits, primes)", () => {
    const toks = tok("foo_bar Foo1 x' _private").filter(t => t.t !== "nl" && t.t !== "eof")
    expect(toks).toEqual([
      { t: "id", v: "foo_bar" }, { t: "id", v: "Foo1" },
      { t: "id", v: "x'" }, { t: "id", v: "_private" },
    ])
  })

  it("multi-char punctuation before single-char", () => {
    const toks = tok(":= -> → . , ; = : ( ) { }").filter(t => t.t !== "nl" && t.t !== "eof")
    expect(toks).toEqual(
      [":=", "->", "→", ".", ",", ";", "=", ":", "(", ")", "{", "}"].map(v => ({ t: "punct", v })),
    )
  })

  it("parses string literals without escapes", () => {
    expect(tok(`"a/b.disp"`).filter(t => t.t !== "nl")).toEqual([{ t: "str", v: "a/b.disp" }, { t: "eof" }])
  })

  it("throws on unterminated strings", () => {
    expect(() => tokenize(`"oops`)).toThrow(/unterminated string/)
  })

  it("throws on unknown characters", () => {
    expect(() => tokenize("foo @ bar")).toThrow(/unexpected/)
  })
})

// ─────────────────────────── expressions ───────────────────────────────

describe("parse: expressions", () => {
  it("leaf literal", () => {
    expect(parseExpr("t")).toEqual(leaf)
    expect(parseExpr("△")).toEqual(leaf)
  })

  it("identifier", () => {
    expect(parseExpr("x")).toEqual(v("x"))
  })

  it("hole", () => {
    expect(parseExpr("_")).toEqual(hole)
  })

  it("string literal is a term", () => {
    expect(parseExpr('"respond"')).toEqual({ tag: "str", value: "respond" })
  })

  it("coproduct match (string tags, multi-binder, wildcard) parses to a match node", () => {
    // The cut desugar lives in compile.ts; the parser yields the arms verbatim.
    const e = parseExpr("match c { A x => x; B a b c => a; _ => c }")
    expect(e.tag).toBe("match")
  })

  it("use STRING still wins over a bare string literal", () => {
    expect(parseExpr('use "lib/foo.disp"')).toEqual(use("lib/foo.disp"))
  })

  it("_foo is an identifier, not a hole", () => {
    expect(parseExpr("_foo")).toEqual(v("_foo"))
  })

  it("application is left-associative", () => {
    expect(parseExpr("f(x, y, z)")).toEqual(ap(ap(ap(v("f"), v("x")), v("y")), v("z")))
  })

  it("parenthesized regroups", () => {
    expect(parseExpr("f(x(y), z)")).toEqual(ap(ap(v("f"), ap(v("x"), v("y"))), v("z")))
  })

  it("ascription in parens", () => {
    expect(parseExpr("(x : A)")).toEqual(ann(v("x"), v("A")))
  })

  it("arrow is right-associative", () => {
    // A -> B -> C  parses as  A -> (B -> C)
    expect(parseExpr("A -> B -> C")).toEqual(
      binder([{ name: null, type: v("A") }],
        binder([{ name: null, type: v("B") }], v("C"))),
    )
  })

  it("unicode arrow → is equivalent to ->", () => {
    expect(parseExpr("A → B")).toEqual(parseExpr("A -> B"))
  })

  it("single-param binder", () => {
    expect(parseExpr("{x} -> x")).toEqual(
      binder([{ name: "x", type: null }], v("x")),
    )
  })

  it("binder with type annotation", () => {
    expect(parseExpr("{x : A} -> x")).toEqual(
      binder([{ name: "x", type: v("A") }], v("x")),
    )
  })

  it("multi-param binder", () => {
    expect(parseExpr("{x, y} -> x")).toEqual(
      binder([{ name: "x", type: null }, { name: "y", type: null }], v("x")),
    )
  })

  it("anonymous binder", () => {
    expect(parseExpr("{_ : Nat} -> t")).toEqual(
      binder([{ name: null, type: v("Nat") }], leaf),
    )
  })

  it("binder body extends as far as possible", () => {
    // {x} -> f x y  parses as  {x} -> ((f x) y)
    expect(parseExpr("{x} -> f(x, y)")).toEqual(
      binder([{ name: "x", type: null }], ap(ap(v("f"), v("x")), v("y"))),
    )
  })

  it("binder at head of application needs parens", () => {
    expect(parseExpr("({x} -> x)(y)")).toEqual(
      ap(binder([{ name: "x", type: null }], v("x")), v("y")),
    )
  })

  it("projection", () => {
    expect(parseExpr("e.foo")).toEqual(proj(v("e"), "foo"))
  })

  it("chained projection", () => {
    expect(parseExpr("e.foo.bar")).toEqual(proj(proj(v("e"), "foo"), "bar"))
  })

  it("projection binds tighter than application", () => {
    // f.a b  parses as  (f.a) b
    expect(parseExpr("f.a(b)")).toEqual(ap(proj(v("f"), "a"), v("b")))
  })

  it("recType", () => {
    expect(parseExpr("{x : A, y : B}")).toEqual(
      recType([{ name: "x", type: v("A") }, { name: "y", type: v("B") }]),
    )
  })

  it("bare recType (no types)", () => {
    expect(parseExpr("({a, b, c})")).toEqual(
      recType([{ name: "a", type: null }, { name: "b", type: null }, { name: "c", type: null }]),
    )
  })

  it("bare recType with spread type", () => {
    expect(parseExpr("({a, b, c : A})")).toEqual(
      recType([{ name: "a", type: v("A") }, { name: "b", type: v("A") }, { name: "c", type: v("A") }]),
    )
  })

  it("recType with arrow becomes binder", () => {
    // {x : A} -> x  is a binder, not a recType
    expect(parseExpr("{x : A} -> x")).toEqual(
      binder([{ name: "x", type: v("A") }], v("x")),
    )
  })

  it("sum-type literal (single-arg + nullary variants)", () => {
    // < Tag : T > is a single-arg variant; bare < Tag > is nullary.
    expect(parseExpr("<a : Nat, b>")).toEqual(
      sumType([{ name: "a", type: v("Nat") }, { name: "b", type: null }]),
    )
  })

  it("empty sum-type literal <>", () => {
    expect(parseExpr("<>")).toEqual(sumType([]))
  })

  it("sum-type literal with trailing comma + record payload", () => {
    expect(parseExpr("< ok : {v : Nat}, err, >")).toEqual(
      sumType([{ name: "ok", type: recType([{ name: "v", type: v("Nat") }]) }, { name: "err", type: null }]),
    )
  })

  it("sum-type variant type with arrow stops at '>'", () => {
    // `>` is a distinct token from `->`, so `A -> B` parses cleanly inside `<…>`.
    expect(parseExpr("< f : A -> B >")).toEqual(
      sumType([{ name: "f", type: binder([{ name: null, type: v("A") }], v("B")) }]),
    )
  })

  it("recValue", () => {
    expect(parseExpr("{ x := t }")).toEqual(
      recValue([{ name: "x", type: null, value: leaf }]),
    )
  })

  it("recValue with type", () => {
    expect(parseExpr("{ x : A := t }")).toEqual(
      recValue([{ name: "x", type: v("A"), value: leaf }]),
    )
  })

  it("recValue multi-field semicolon separated", () => {
    expect(parseExpr("{ x := t; y := t(t) }")).toEqual(
      recValue([
        { name: "x", type: null, value: leaf },
        { name: "y", type: null, value: ap(leaf, leaf) },
      ]),
    )
  })

  it("empty braces are empty recValue", () => {
    expect(parseExpr("{}")).toEqual(recValue([]))
  })

  it("use expression", () => {
    expect(parseExpr(`use "foo.disp"`)).toEqual(use("foo.disp"))
  })
})

// ─────────────────── named / default / reorderable args ──────────────────

describe("parse: named-argument syntax", () => {
  it("binder param with a default (`:= d`)", () => {
    // A single-param binder with a default, followed by `->`, is a binder —
    // even though `:=` would otherwise classify the brace as a recValue.
    expect(parseExpr("{ y : B := d } -> y")).toEqual(
      binder([{ name: "y", type: v("B"), default: v("d") } as any], v("y")),
    )
  })

  it("multi-param binder with a default on the last param", () => {
    expect(parseExpr("{ x : A, y : B := d } -> x")).toEqual(
      binder([
        { name: "x", type: v("A") },
        { name: "y", type: v("B"), default: v("d") } as any,
      ], v("x")),
    )
  })

  it("default with no type annotation", () => {
    expect(parseExpr("{ y := t } -> y")).toEqual(
      binder([{ name: "y", type: null, default: leaf } as any], v("y")),
    )
  })

  it("plain params carry no `default` key (AST shape unchanged)", () => {
    // toEqual is strict about absent vs null: a plain param must NOT gain a key.
    expect(parseExpr("{ x : A } -> x")).toEqual(
      binder([{ name: "x", type: v("A") }], v("x")),
    )
  })

  it("recValue fields may be comma-separated (named-call spelling)", () => {
    expect(parseExpr("{ x := t, y := t(t) }")).toEqual(
      recValue([
        { name: "x", type: null, value: leaf },
        { name: "y", type: null, value: ap(leaf, leaf) },
      ]),
    )
  })

  it("comma- and semicolon-separated recValues agree", () => {
    expect(parseExpr("{ a := t, b := t(t) }")).toEqual(parseExpr("{ a := t; b := t(t) }"))
  })
})

// ─────────────────────────── items ──────────────────────────────────────

describe("parse: items", () => {
  it("let and test in sequence", () => {
    // `let a := t` is a decorated declaration (field with head `let`);
    // `test a = a` is an equation whose lhs carries the `test` marker var.
    const items = parseItems("let a := t\ntest a = a")
    expect(items.map(i => i.tag)).toEqual(["field", "test"])
    const d = items[0]; const t = items[1]
    if (d.tag !== "field" || t.tag !== "test") throw new Error("shape")
    expect(d.name).toBe("a")
    expect(d.head).toEqual(v("let"))
    expect(d.value).toEqual(leaf)
    expect(t.lhs).toEqual(ap(v("test"), v("a")))
    expect(t.rhs).toEqual(v("a"))
  })

  it("let with type annotation", () => {
    const d = soleLet("let x : A := t")
    expect(d.name).toBe("x")
    expect(d.type).toEqual(v("A"))
    expect(d.body).toEqual(leaf)
  })

  it("doc annotation (::) parses but is not a checked type", () => {
    const items = parseItems("foo :: Bar(Baz) := t")
    const d = items[0]
    if (d.tag !== "field") throw new Error("shape")
    expect(d.type).toBeNull()
    expect(d.docType).toEqual(ap(v("Bar"), v("Baz")))
    expect(d.value).toEqual(leaf)
  })

  it("doc annotation on a decorated (let) declaration", () => {
    const items = parseItems("let x :: A -> B := t")
    const d = items[0]
    if (d.tag !== "field") throw new Error("shape")
    expect(d.head).toEqual(v("let"))
    expect(d.type).toBeNull()
    expect(d.docType).toEqual(binder([{ name: null, type: v("A") }], v("B")))
  })

  it(":=> binds the annotation's named params around the body", () => {
    const items = parseItems("addx : {n : Nat} -> {m : Nat} -> Nat :=> f(n, m)")
    const d = items[0]
    if (d.tag !== "field") throw new Error("shape")
    expect(d.value).toEqual(lam([{ name: "n", type: null, doc: v("Nat") }, { name: "m", type: null, doc: v("Nat") }],
      ap(ap(v("f"), v("n")), v("m"))))
  })

  it(":=> from a doc annotation, stopping at the first unnamed arrow", () => {
    const items = parseItems("member :: {x : A} -> List(A) -> Bool :=> any(eq(x))")
    const d = items[0]
    if (d.tag !== "field") throw new Error("shape")
    expect(d.type).toBeNull()
    expect(d.value).toEqual(lam([{ name: "x", type: null, doc: v("A") }], ap(v("any"), ap(v("eq"), v("x")))))
  })

  it(":=> without an annotation, or without named binders, is an error", () => {
    expect(() => parseItems("k :=> 5")).toThrow(/requires a ':' or '::'/)
    expect(() => parseItems("k : Nat :=> 5")).toThrow(/named binder parameters/)
  })

  it("rec wraps the value in fix with the definition's own name bound", () => {
    const items = parseItems("rec f := g(f)")
    const d = items[0]
    if (d.tag !== "field") throw new Error("shape")
    expect(d.head).toBeUndefined()
    expect(d.value).toEqual(ap(v("fix"), lam([{ name: "f", type: null }], ap(v("g"), v("f")))))
  })

  it("rec composes with a decorator head and with :=>", () => {
    const items = parseItems("let rec go :: {n : Nat} -> Nat :=> go(n)")
    const d = items[0]
    if (d.tag !== "field") throw new Error("shape")
    expect(d.head).toEqual(v("let"))
    // one binder node {go, n}: same compiled tree as nested {go} => {n} =>
    expect(d.value).toEqual(ap(v("fix"), lam([{ name: "go", type: null }, { name: "n", type: null, doc: v("Nat") }],
      ap(v("go"), v("n")))))
  })

  it("rec with grouped binders takes the partial fixpoint at the last group", () => {
    const items = parseItems("rec red :: {s : F, b : C} -> {xs : L} -> C :=> s(red(xs))")
    const d = items[0]
    if (d.tag !== "field") throw new Error("shape")
    expect(d.value).toEqual(lam([{ name: "s", type: null, doc: v("F") }, { name: "b", type: null, doc: v("C") }],
      ap(v("fix"), lam([{ name: "red", type: null }, { name: "xs", type: null, doc: v("L") }],
        ap(v("s"), ap(v("red"), v("xs")))))))
  })

  it("rec as a plain definition name is untouched; rec without a value errors", () => {
    const items = parseItems("rec := 5")
    const d = items[0]
    if (d.tag !== "field") throw new Error("shape")
    expect(d.name).toBe("rec")
    expect(d.value).toEqual({ tag: "num", value: 5 })
    expect(() => parseItems("rec f : T")).toThrow(/requires a value/)
  })

  it("a brace call is a link in the postfix chain", () => {
    const d = parseItems("x := f{a := 1}.y(b){c := 2}.z")[0]
    if (d.tag !== "field" || d.value == null) throw new Error("shape")
    const outer = d.value
    expect(outer.tag === "proj" && outer.field).toBe("z")
    const call2 = outer.tag === "proj" ? outer.target : outer
    expect(call2.tag === "app" && call2.x.tag).toBe("recValue")
    const applied = call2.tag === "app" ? call2.f : call2
    expect(applied.tag === "app" && applied.x).toEqual(v("b"))
    const first = applied.tag === "app" ? applied.f : applied
    expect(first.tag === "proj" && first.field).toBe("y")
    expect(first.tag === "proj" && first.target.tag === "app" && first.target.x.tag).toBe("recValue")
  })

  it("record expands to a positional constructor plus one accessor per field", () => {
    const items = parseItems("record pt :: {x : N, y : N, z : N} -> P")
    expect(items.map(d => d.tag === "field" ? d.name : "?")).toEqual(["pt", "P.x", "P.y", "P.z"])
    expect(items[1].tag === "field" && items[1].recordField).toEqual({ type: "P", field: "x", fieldType: v("N"), generated: true })
    const [ctor, x, y, z] = items
    if (ctor.tag !== "field" || x.tag !== "field" || y.tag !== "field" || z.tag !== "field") throw new Error("shape")
    const ps = ["x", "y", "z"].map(name => ({ name, type: null }))
    expect(ctor.value).toEqual(lam(ps, ap(ap(v("pair"), v("x")), ap(ap(v("pair"), v("y")), v("z")))))
    const r = [{ name: "r", type: null }]
    expect(x.value).toEqual(lam(r, proj(v("r"), "fst")))
    expect(y.value).toEqual(lam(r, proj(proj(v("r"), "snd"), "fst")))
    expect(z.value).toEqual(lam(r, proj(proj(v("r"), "snd"), "snd")))
    const [one, inner] = parseItems("record w :: {inner : T} -> W")
    if (one.tag !== "field" || inner.tag !== "field") throw new Error("shape")
    expect(one.value).toEqual(lam([{ name: "inner", type: null }], v("inner")))
    expect(inner.value).toEqual(lam(r, v("r")))
    expect(() => parseItems("record pt :: {x : N} -> P := 5")).toThrow(/takes no ':='/)
    expect(() => parseItems("record pt :: {x : N} -> List(P)")).toThrow(/plain name/)
    expect(() => parseItems("record pt :: N -> P")).toThrow(/every field needs a name/)
    expect(() => parseItems("record pt :: P")).toThrow(/needs an annotation/)
  })

  it("record keeps its annotation's flavor on the constructor and every accessor", () => {
    const sig = (body: Expr): Expr => ({ tag: "binder", fat: false, params: [{ name: null, type: v("Pt") }], body })
    const checked = parseItems("record pt : {x : Nat, y : Nat} -> Pt")
    const doc = parseItems("record pt :: {x : Nat, y : Nat} -> Pt")
    for (const items of [checked, doc]) expect(items.map(d => d.tag === "field" ? d.name : "?")).toEqual(["pt", "Pt.x", "Pt.y"])
    const [cc, cx, cy] = checked, [dc, dx, dy] = doc
    if ([cc, cx, cy, dc, dx, dy].some(d => d.tag !== "field")) throw new Error("shape")
    const f = (d: (typeof checked)[number]) => d as Extract<typeof d, { tag: "field" }>
    expect(f(cc).type).toEqual(f(dc).docType)
    expect(f(cc).docType).toBeUndefined()
    expect(f(cx).type).toEqual(sig(v("Nat")))
    expect(f(cy).type).toEqual(sig(v("Nat")))
    expect([f(cx).docType, f(cy).docType]).toEqual([undefined, undefined])
    expect(f(dc).type).toBeNull()
    expect(f(dx).docType).toEqual(sig(v("Nat")))
    expect(f(dy).docType).toEqual(sig(v("Nat")))
    expect([f(dx).type, f(dy).type]).toEqual([null, null])
  })

  it("glued call parens feed the postfix chain; spaced parens stay application", () => {
    const d = parseItems("x := s.f(a, b).g(c)")[0]
    if (d.tag !== "field") throw new Error("shape")
    expect(d.value).toEqual(
      ap(proj(ap(ap(proj(v("s"), "f"), v("a")), v("b")), "g"), v("c")))
    const bare = parseItems("x := f(a, b)")[0]
    if (bare.tag !== "field") throw new Error("shape")
    expect(bare.value).toEqual(ap(ap(v("f"), v("a")), v("b")))
    const empty = parseItems("x := s.f()")[0]
    if (empty.tag !== "field") throw new Error("shape")
    expect(empty.value).toEqual(proj(v("s"), "f"))
    const spaced = parseItems("x := f(a)")[0]
    if (spaced.tag !== "field") throw new Error("shape")
    expect(spaced.value).toEqual(ap(v("f"), v("a")))
  })

  it("infix ==/&&/|| desugar; application binds tighter", () => {
    const eq = parseItems("x := f(a) == g(b)")[0]
    if (eq.tag !== "field") throw new Error("shape")
    expect(eq.value).toEqual(ap(ap(v("@sugar:tree_eq"), ap(v("f"), v("a"))), ap(v("g"), v("b"))))
    const and = parseItems("x := a && b")[0]
    if (and.tag !== "field") throw new Error("shape")
    expect(and.value).toEqual({ tag: "if", cond: v("a"), thenBody: v("b"), elseBody: v("false") })
    const or = parseItems("x := a || b")[0]
    if (or.tag !== "field") throw new Error("shape")
    expect(or.value).toEqual({ tag: "if", cond: v("a"), thenBody: v("true"), elseBody: v("b") })
  })

  it("comparison operators (==, !=) are non-associative, while && and || associate with ==/!= > && > ||", () => {
    expect(() => parseItems("x := a == b == c")).toThrow(/non-associative/)
    expect(() => parseItems("x := a != b == c")).toThrow(/non-associative/)
    const neq = parseItems("x := a != b")[0]
    if (neq.tag !== "field") throw new Error("shape")
    expect(neq.value).toEqual({ tag: "if", cond: ap(ap(v("@sugar:tree_eq"), v("a")), v("b")), thenBody: v("false"), elseBody: v("true") })
    const chain = parseItems("x := a == b && c != d || e")[0]
    if (chain.tag !== "field") throw new Error("shape")
    expect((chain.value as any).tag).toBe("if")
    expect((chain.value as any).elseBody).toEqual(v("e"))
  })

  it("tuple destructuring in let and <- blocks", () => {
    const e1 = parseExpr(`{ let (a, b, c) := p; a }`)
    expect(e1.tag).toBe("app")
    const e2 = parseExpr(`{ (hd, tl) <- split(p); hd }`)
    expect(e2.tag).toBe("app")
    expect((e2 as any).f.f).toEqual(v("@sugar:eff_bind"))
  })

  it("infix in an equation lhs coexists with the bare = item separator", () => {
    const items = parseItems("test(a) == b = true")
    const eq = items[0]
    if (eq.tag !== "test") throw new Error("shape")
    expect(eq.lhs).toEqual(ap(ap(v("@sugar:tree_eq"), ap(v("test"), v("a"))), v("b")))
    expect(eq.rhs).toEqual(v("true"))
  })

  it("arrow-bearing doc annotation still starts a new item after an expression", () => {
    // regression: isDeclStart must accept `::` before it sees the `->`,
    // else the previous item's expression swallows the line.
    const items = parseItems("zed := f(a)\nfoo :: A -> B := t")
    expect(items.map(i => (i.tag === "field" ? i.name : i.tag))).toEqual(["zed", "foo"])
  })

  it("empty program", () => {
    expect(parseItems("")).toEqual([])
    expect(parseItems("  \n // just a comment \n")).toEqual([])
  })

  it("semicolon as separator", () => {
    const items = parseItems("let a := t; let b := t")
    expect(items).toHaveLength(2)
  })

  // `open given { … }` — the module-dependency header block (MODULES.md § Surface).
  // Pure sugar: one member per entry, identical to the line form `given a : A (:= d)`
  // modulo `line` (source positions differ between the two spellings by nature).
  it("open given block desugars to per-name given declarations, in order", () => {
    const stripLine = (ms: ReturnType<typeof parseItems>) =>
      ms.map((m) => { const c = { ...m } as Record<string, unknown>; delete c.line; delete c.endLine; return c })
    const items = parseItems("open given {\n  a : A\n  b : B := d\n}\nx := t\n")
    expect(items).toHaveLength(3)
    const line = parseItems("given a : A\ngiven b : B := d\nx := t\n")
    expect(stripLine(items)).toEqual(stripLine(line))
    const [a, b] = items
    if (a.tag !== "field" || b.tag !== "field") throw new Error("expected fields")
    expect(a.head).toEqual(v("given"))
    expect(a.name).toBe("a")
    expect(b.value).toEqual(v("d"))
  })

  it("open given block: comma-separated single line, record-typed entry", () => {
    const items = parseItems("open given { x : Nat, ctx : { add : Nat, start : Nat } }")
    expect(items).toHaveLength(2)
    const ctx = items[1]
    if (ctx.tag !== "field") throw new Error("expected field")
    expect(ctx.name).toBe("ctx")
    expect(ctx.type?.tag).toBe("recType")
  })

  it("open given without a block falls through to a plain open item", () => {
    const items = parseItems("open given")
    expect(items).toEqual([{ tag: "open", expr: v("given") }])
  })

  it("open given block: malformed entries and the empty block are parse errors", () => {
    expect(() => parseItems("open given { a Nat }")).toThrow(/needs a type annotation/)
    expect(() => parseItems("open given {}")).toThrow(/empty dependency block/)
  })
})

// ─────────────────────────── compile / driver ───────────────────────────

describe("parseProgram (compile + driver)", () => {
  it("`let x := t` binds x to LEAF and is PRIVATE (no Def exported)", () => {
    const decls = parseProgram("let x := t\ntest x = t")
    expect(decls).toHaveLength(1) // the let is a private write: no Def
    expect(decls[0].kind).toBe("Test")
    if (decls[0].kind !== "Test") return
    expect(treeEqual(decls[0].lhs, LEAF)).toBe(true)
    expect(treeEqual(decls[0].rhs, LEAF)).toBe(true)
  })

  it("`{x} -> x` compiles to I", () => {
    const I_TREE = fork(fork(LEAF, LEAF), LEAF)
    const decls = parseProgram("id := {x} -> x\ntest id = id")
    const def = decls.find(d => d.kind === "Def" && d.name === "id")
    if (!def || def.kind !== "Def") throw new Error("missing")
    expect(treeEqual(def.tree, I_TREE)).toBe(true)
  })

  it("test equality uses hash-cons identity", () => {
    const decls = parseProgram("test ({x} -> x)(t) = t")
    expect(decls).toHaveLength(1)
    const t = decls[0]
    if (t.kind !== "Test") throw new Error("test")
    expect(treeEqual(t.lhs, t.rhs)).toBe(true)
  })

  it("multi-param binder compiles correctly", () => {
    // {x, y} -> x  desugars to \x.\y.x = K = stem(LEAF)
    const K_TREE = stem(LEAF)
    const decls = parseProgram("K := {x, y} -> x")
    const def = decls[0]
    if (def.kind !== "Def") throw new Error("def")
    expect(treeEqual(def.tree, K_TREE)).toBe(true)
  })

  it("arrow sugar A -> B compiles (anonymous binder)", () => {
    // A -> B  in untyped compilation: the type A is erased, so this is \_ -> B
    // which is K(B). With B = t, that's K(LEAF) = stem(LEAF) applied... no.
    // Actually {_ : A} -> B erases to \anon -> B which is K(B) since anon is unused.
    // K(LEAF) = stem(LEAF). Let's verify:
    const decls = parseProgram("f := t -> t")
    const def = decls[0]
    if (def.kind !== "Def") throw new Error("def")
    // \anon -> t = K t = stem(LEAF)... wait, K = stem(LEAF), K(t) = stem(LEAF)(LEAF) = fork(LEAF, LEAF)
    // No. K is \x y. x. K(t) = \y. t = K t which in tree form is apply(K_TREE, LEAF).
    // K_TREE = stem(LEAF). apply(stem(LEAF), LEAF) = fork(LEAF, LEAF).
    expect(treeEqual(def.tree, fork(LEAF, LEAF))).toBe(true)
  })

  it("scoping: inner let doesn't leak", () => {
    // We don't have block scoping in items yet (blocks are deferred).
    // But we can test that sequential lets see prior defs.
    const decls = parseProgram("let x := t\nlet y := x\ntest y = t")
    const test = decls.find(d => d.kind === "Test")
    if (!test || test.kind !== "Test") throw new Error("test")
    expect(treeEqual(test.lhs, test.rhs)).toBe(true)
  })

  it("numeric literals compile through in-scope zero/succ", () => {
    const decls = parseProgram("let zero := t\nlet succ := {n} -> t(t, n)\ntest 2 = succ(succ(zero))")
    const test = decls.find(d => d.kind === "Test")
    if (!test || test.kind !== "Test") throw new Error("test")
    expect(treeEqual(test.lhs, test.rhs)).toBe(true)
  })

  it("numeric literals require zero and succ in scope", () => {
    expect(() => parseProgram("test 0 = t")).toThrow(/zero and succ/)
  })

  it("`use` inlines another file's defs via projection", () => {
    const dep = tmpFile("dep.disp", "y := t(t)\n")
    const decls = parseProgram(
      `let lib := use "${dep}"\ntest lib.y = t(t)`,
      process.cwd() + "/anon.disp",
    )
    const test = decls.find(d => d.kind === "Test")
    if (!test || test.kind !== "Test") throw new Error("test")
    expect(treeEqual(test.lhs, test.rhs)).toBe(true)
  })

  it("`use` path resolves relative to the including file", () => {
    const dep = tmpFile("dep.disp", "y := t\n")
    const mainPath = join(dep.slice(0, dep.lastIndexOf("/")), "main.disp")
    writeFileSync(mainPath, `let lib := use "dep.disp"\ntest lib.y = t\n`)
    const decls = parseProgram(`m := use "${mainPath}"`, process.cwd() + "/anon.disp")
    // Should not throw (the nested use resolves correctly)
    expect(decls.length).toBeGreaterThan(0)
  })

  it("record fields shared by two records need the receiver's type", () => {
    const prelude = join(process.cwd(), "lib/prelude.disp")
    const head = `open use raw "${prelude}"\nrecord pt :: {x : Tree, y : Tree} -> P\nrecord px :: {c : Tree, x : Tree} -> X\n`
    expect(() => parseProgram(head + "f := {q} => q.x\n", process.cwd() + "/anon.disp")).toThrow(/'\.x' is ambiguous/)
    expect(() => parseProgram(head + "f := x\n", process.cwd() + "/anon.disp")).toThrow(/write P\.x or X\.x/)
    expect(() => parseProgram(head + "f := {q : Tree} => q.x\n", process.cwd() + "/anon.disp")).toThrow(/Tree has no field 'x'/)
    expect(parseProgram(head + "f := {q : X} => q.x\ntest f(px(1, 2)) = 2\n", process.cwd() + "/anon.disp").length).toBeGreaterThan(0)
  })

  it("`open use` brings names into scope but does not re-export them", () => {
    const dep = tmpFile("dep.disp", "y := t\n")
    const midPath = join(dep.slice(0, dep.lastIndexOf("/")), "mid.disp")
    // mid.disp is a pure-open barrel (no fields of its own): open re-exports
    writeFileSync(midPath, `open use "dep.disp"\n`)
    // (the barrel rule: a file exporting nothing of its own re-exports its opens)
    const decls = parseProgram(`let mid := use "${midPath}"\ntest mid.y = t`, process.cwd() + "/anon.disp")
    const test = decls.find(d => d.kind === "Test")
    if (!test || test.kind !== "Test") throw new Error("missing")
    expect(treeEqual(test.lhs, test.rhs)).toBe(true)
  })

  it("`open use` in new-style file does not re-export opened names", () => {
    const dep = tmpFile("dep.disp", "y := t\n")
    const midPath = join(dep.slice(0, dep.lastIndexOf("/")), "mid2.disp")
    // mid2.disp uses new field syntax: open brings y into scope, re-export explicitly
    writeFileSync(midPath, `open use "dep.disp"\nre_y := y\n`)
    const decls = parseProgram(`let mid := use "${midPath}"\ntest mid.re_y = t`, process.cwd() + "/anon.disp")
    const test = decls.find(d => d.kind === "Test")
    if (!test || test.kind !== "Test") throw new Error("missing")
    expect(treeEqual(test.lhs, test.rhs)).toBe(true)
  })

  // Record VALUES now compile to the §2.6 cut (`prod`, needs the kernel in
  // scope), so end-to-end field access is covered in the lib suite
  // (lib/tests/record.test.disp). Here we assert the parse/AST shape.
  it("record value { := } parses to a recValue", () => {
    expect(parseExpr("{ x := t; y := t(t) }")).toEqual(
      recValue([{ name: "x", type: null, value: leaf }, { name: "y", type: null, value: ap(leaf, leaf) }]),
    )
  })

  it("projection r.x parses to a proj node", () => {
    expect(parseExpr("r.x")).toEqual(proj(v("r"), "x"))
  })
})

// ─────────────────────────── parse errors ───────────────────────────────

describe("application syntax", () => {
  it("rejects spaced application everywhere", () => {
    for (const src of ["x := f y", "x := f (y)", "x := f [y]", "x := f 1", "x := t t", "test f x = 1", "x := if c then f y else z"])
      expect(() => parseItems(src), src).toThrow(/application is written f\(x\)/)
  })
  it("rejects it in block lines too", () => {
    expect(() => parseItems("x := { let y := f z; y }")).toThrow()
  })
  it("a call and curried calls are the same tree", () => {
    expect(parseExpr("f(a, b)")).toEqual(parseExpr("f(a)(b)"))
    expect(parseExpr("f(a, b)")).toEqual(ap(ap(v("f"), v("a")), v("b")))
    expect(parseExpr("△(t)")).toEqual(ap(leaf, leaf))
  })
  it("a brace call takes a record/schema literal, and not as an if condition", () => {
    expect(parseExpr("f { a := 1 }").tag).toBe("app")
    expect(parseExpr("Record { x : Nat, y : Bool }").tag).toBe("app")
    expect(parseExpr("Record.new(\"Knob\") { level : Nat, step : Nat := 1 }").tag).toBe("app")
    expect(parseExpr("Enum < Red, Rgb : [Nat, Nat, Nat] >").tag).toBe("app")
    expect(parseExpr("Enum.new(\"Color\") < Red, Rgb : [Nat, Nat, Nat] >").tag).toBe("app")
    expect(parseExpr("if f { a } else { b }").tag).toBe("if")
    expect(() => parseItems("x := f {y} z")).toThrow()
  })
})

describe("parse errors", () => {
  it("{} is empty recValue, not an empty binder", () => {
    // {} -> x  parses as arrow sugar: binder([{name: null, type: recValue([])}], x)
    expect(parseExpr("{}")).toEqual(recValue([]))
    const arrowExpr = parseExpr("{} -> x")
    expect(arrowExpr.tag).toBe("binder")
  })

  it("missing '=' in let", () => {
    expect(() => parseItems("let f t")).toThrow()
  })

  it("trailing tokens fail", () => {
    // A closing brace with no matching open brace is a trailing token error.
    expect(() => parseItems("let f := t\n}")).toThrow()
  })

  it("unmatched `}`", () => {
    expect(() => parseItems("}")).toThrow()
  })

  it("use with non-string arg", () => {
    expect(() => parseExpr("use foo")).toThrow()
  })

  it("block without trailing expression", () => {
    expect(() => parseExpr("{ let x := t }")).toThrow()
  })

  it("test inside braced body parses as block with test", () => {
    // { test t = t; t } parses as a recValue carrying the equation member
    // alongside a `trailing` expression. compile.ts evaluates the trailing
    // body after compiling each member (firing inline tests via sinks).
    // The lhs carries the `test` marker var (peeled at compile time while
    // `test` is unbound or pristine).
    const result = parseExpr("{ test t = t; t }")
    expect(result).toEqual({
      tag: "recValue",
      fields: [],
      members: [{ tag: "test", lhs: ap(v("test"), leaf), rhs: leaf, line: 1 }],
      trailing: leaf,
    })
  })

  it("rejects duplicate exported fields", () => {
    // Top-level redefinition is now legal SYNTAX (a guard-mediated rebind request);
    // the UNGUARDED-duplicate accident check moved to the driver, which still throws.
    expect(parseItems("x := t\nx := t(t)").length).toBe(2)
    expect(() => parseProgram("x := t\nx := t(t)")).toThrow(/duplicate exported field 'x'/)
    // Braced records are not declarations: still a parse error.
    expect(() => parseExpr("{ x := t; x := t(t) }")).toThrow(/duplicate exported field 'x'/)
  })

  it("parses decorated declarations (head spines)", () => {
    const items = parseItems("guard(g) X : T := v")
    expect(items.length).toBe(1)
    const f = items[0] as Extract<ReturnType<typeof parseItems>[number], { tag: "field" }>
    expect(f.tag).toBe("field")
    expect(f.name).toBe("X")
    expect(f.head).toBeTruthy()
    expect(f.value).toBeTruthy()
    // interface entry: head + annotation, no value
    const iface = parseItems("guard(g) X : T")[0] as typeof f
    expect(iface.name).toBe("X")
    expect(iface.value).toBeNull()
    // `let x := t` is itself a decorated declaration (head = the identifier `let`)
    const letItem = parseItems("let x := t")[0] as typeof f
    expect(letItem.tag).toBe("field")
    expect(letItem.name).toBe("x")
    expect(letItem.head).toEqual({ tag: "var", name: "let" })
    // the legacy binding spelling is gone, with a targeted error
    expect(() => parseItems("let x = t")).toThrow(/no longer a binding/)
    // a bare-variable equation lhs is rejected (almost always a ':=' typo)
    expect(() => parseItems("x = t")).toThrow(/compound lhs|expected/)
  })

  it("rejects duplicate record type fields", () => {
    expect(() => parseExpr("{x : A, x : B}")).toThrow(/duplicate record field 'x'/)
    expect(() => parseExpr("({x, x})")).toThrow(/duplicate record field 'x'/)
  })
})

// ──────────────────────── Block expressions ────────────────────────────
describe("block expressions", () => {
  it("single let binding", () => {
    // { let x := t; x } → App(Binder([x], Var(x)), Leaf)
    expect(parseExpr("{ let x := t; x }")).toEqual(
      ap(lam([{ name: "x", type: null }], v("x")), leaf)
    )
  })

  it("two let bindings", () => {
    // { let x := t; let y := t t; y } → App(Binder([x], App(Binder([y], Var(y)), App(Leaf, Leaf))), Leaf)
    expect(parseExpr("{ let x := t; let y := t(t); y }")).toEqual(
      ap(
        lam([{ name: "x", type: null }],
          ap(lam([{ name: "y", type: null }], v("y")), ap(leaf, leaf))),
        leaf,
      )
    )
  })

  it("let binding with type annotation", () => {
    // { let x : A := t; x } → App(Binder([x], Var(x)), Ann(Leaf, Var(A), letName))
    // — the ann carries the let's name so the elaborator can record the checked
    // annotation for the module verify batch.
    expect(parseExpr("{ let x : A := t; x }")).toEqual(
      ap(lam([{ name: "x", type: null }], v("x")), { tag: "ann", expr: leaf, type: v("A"), letName: "x" } as Expr)
    )
  })

  it("trailing expression uses binding", () => {
    // { let f := {x} -> x; f t } → App(Binder([f], App(Var(f), Leaf)), Binder([x], Var(x)))
    expect(parseExpr("{ let f := {x} -> x; f(t) }")).toEqual(
      ap(
        lam([{ name: "f", type: null }], ap(v("f"), leaf)),
        binder([{ name: "x", type: null }], v("x")),
      )
    )
  })

  it("newline-separated let bindings", () => {
    // Newlines work as separators between let bindings and before trailing expr.
    const src = `{
      let x := t
      let y := t(t)
      y
    }`
    expect(parseExpr(src)).toEqual(
      ap(
        lam([{ name: "x", type: null }],
          ap(lam([{ name: "y", type: null }], v("y")), ap(leaf, leaf))),
        leaf,
      )
    )
  })

  it("block as binder body (multi-line)", () => {
    // { let y := x\n y } as body of {x} -> ...
    // The newline should separate the let body from the trailing expression.
    const src = `{x} -> {
      let y := x
      y
    }`
    expect(parseExpr(src)).toEqual(
      binder([{ name: "x", type: null }],
        ap(lam([{ name: "y", type: null }], v("y")), v("x")))
    )
  })

  it("binder as block-let body", () => {
    // let y := {z} -> z inside a block — the binder body should not consume
    // past the newline into the trailing expression.
    const src = `{x} -> {
      let f := {z} -> z
      f(x)
    }`
    expect(parseExpr(src)).toEqual(
      binder([{ name: "x", type: null }],
        ap(
          lam([{ name: "f", type: null }], ap(v("f"), v("x"))),
          binder([{ name: "z", type: null }], v("z"))))
    )
  })

  it("nested blocks", () => {
    const src = `{x} -> {
      let y := {z} -> {
        let w := z
        w
      }
      y(x)
    }`
    expect(parseExpr(src)).toEqual(
      binder([{ name: "x", type: null }],
        ap(
          lam([{ name: "y", type: null }], ap(v("y"), v("x"))),
          binder([{ name: "z", type: null }],
            ap(lam([{ name: "w", type: null }], v("w")), v("z")))))
    )
  })

  it("multi-arg application in block-let body stays on line", () => {
    // let z := x(y) should parse as App(x, y), not consume the trailing expr
    const src = `{x, y} -> {
      let z := x(y)
      z
    }`
    expect(parseExpr(src)).toEqual(
      binder([{ name: "x", type: null }, { name: "y", type: null }],
        ap(lam([{ name: "z", type: null }], v("z")), ap(v("x"), v("y"))))
    )
  })
})

// ─────────────────────────── if / then / else ────────────────────────────

const mkIf = (cond: Expr, thenBody: Expr, elseBody: Expr): Expr =>
  ({ tag: "if", cond, thenBody, elseBody })

describe("if expression", () => {
  it("parses a basic if/then/else", () => {
    expect(parseExpr(`if c then a else b`)).toEqual(mkIf(v("c"), v("a"), v("b")))
  })

  it("spans newlines between cond / then / else", () => {
    const src = `if c
      then a
      else b`
    expect(parseExpr(src)).toEqual(mkIf(v("c"), v("a"), v("b")))
  })

  it("cond can be an application", () => {
    expect(parseExpr(`if (f(x)) then a else b`)).toEqual(mkIf(ap(v("f"), v("x")), v("a"), v("b")))
  })

  it("branch bodies can be applications", () => {
    expect(parseExpr(`if c then f(x) else g(y)`))
      .toEqual(mkIf(v("c"), ap(v("f"), v("x")), ap(v("g"), v("y"))))
  })

  it("nests inside binders", () => {
    expect(parseExpr(`{x} -> if x then a else b`)).toEqual(
      binder([{ name: "x", type: null }], mkIf(v("x"), v("a"), v("b"))))
  })

  it("nests in the then branch (parenthesised)", () => {
    expect(parseExpr(`if c then (if d then a else b) else e`)).toEqual(
      mkIf(v("c"), mkIf(v("d"), v("a"), v("b")), v("e")))
  })

  it("else-if chains right-associatively without parens", () => {
    expect(parseExpr(`if c then a else if d then b else e`)).toEqual(
      mkIf(v("c"), v("a"), mkIf(v("d"), v("b"), v("e"))))
  })

  it("multi-line branch body: application across newlines", () => {
    // The else body uses matchExpr, so it spans newlines but stops at the
    // enclosing boundary (here, EOF).
    const src = `if c
      then a
      else triage(
        arg1,
        arg2)`
    expect(parseExpr(src)).toEqual(
      mkIf(v("c"), v("a"), ap(ap(v("triage"), v("arg1")), v("arg2"))))
  })

  it("rejects the removed boolean-match surface (true/false and legacy TT/FF)", () => {
    expect(() => parseExpr(`match c { true => a; false => b }`)).toThrow(/boolean/)
    expect(() => parseExpr(`match c { TT => a; FF => b }`)).toThrow(/boolean/)
  })
})

// ─────────────────────────── coproduct match (the §2.6 cut) ───────────────

describe("coproduct match", () => {
  // Non-Bool arms parse to a `match` node (the cut desugar is compile.ts's);
  // check the scrutinee and the arms' tags/binders survive verbatim.
  const isMatchOf = (e: Expr, cond: Expr, arms: { pat: string; binders: string[] }[]) => {
    expect(e.tag).toBe("match")
    expect((e as any).cond).toEqual(cond)
    expect((e as any).arms.map((a: any) => ({ pat: a.pat, binders: a.binders }))).toEqual(arms)
  }

  it("parses a multi-constructor match", () => {
    isMatchOf(parseExpr(`match c { foo x => a; bar y => b }`), v("c"),
      [{ pat: "foo", binders: ["x"] }, { pat: "bar", binders: ["y"] }])
  })

  it("accepts a single-arm match (one-constructor cut)", () => {
    isMatchOf(parseExpr(`match c { A x => b }`), v("c"), [{ pat: "A", binders: ["x"] }])
  })

  it("a two-arm match with binders is the cut, not Bool", () => {
    isMatchOf(parseExpr(`match c { Ok x => a; Err y => b }`), v("c"),
      [{ pat: "Ok", binders: ["x"] }, { pat: "Err", binders: ["y"] }])
  })
})

// ─────────────────────────── keyword-first braced bodies ─────────────────

// A brace in expression position (a lambda body, a match-arm body, …) goes
// through the primary classifier, which reads the first IDENTIFIER to tell a
// block (`let x …`, `x := …`) from a binder (`x }`) or a record type. A brace
// whose first token is a KEYWORD (`if`/`match`/`use`) can be neither a binder
// nor a record type: it is a block whose trailing expression is that keyword
// form, exactly as a `let`-first body is.
describe("keyword-first braced bodies", () => {
  const x = { name: "x", type: null }

  it("lambda body starting with `if` is a block (braced and then/else spellings)", () => {
    expect(parseExpr(`{x} => { if x { a } else { b } }`)).toEqual(lam([x], mkIf(v("x"), v("a"), v("b"))))
    expect(parseExpr(`{x} => { if x then a else b }`)).toEqual(lam([x], mkIf(v("x"), v("a"), v("b"))))
    // Multi-line, as written in library code (the reported failure).
    const src = `{st} => {
      if (is_leaf(st)) { done }
      else { skip(t) }
    }`
    expect(parseExpr(src)).toEqual(
      lam([{ name: "st", type: null }], mkIf(ap(v("is_leaf"), v("st")), v("done"), ap(v("skip"), leaf))))
    // The same shape at item level.
    expect(parseItems(`f := {x} => { if (is_leaf(x)) { t } else { t(t) } }`).length).toBe(1)
  })

  it("lambda body starting with `match` is a block", () => {
    const e = parseExpr(`{x} => { match x { A y => y; B => t } }`)
    expect(e.tag).toBe("binder")
    expect((e as any).body.tag).toBe("match")
    expect((e as any).body.cond).toEqual(v("x"))
  })

  it("lambda body starting with `use` is a block", () => {
    expect(parseExpr(`{x} => { use "p" }`)).toEqual(lam([x], use("p")))
  })

  it("match-arm body starting with `if` is a block", () => {
    const e = parseExpr(`match m { A => { if (is_leaf(t)) { t } else { t(t) } }; B => t }`)
    expect((e as any).arms[0].body).toEqual(mkIf(ap(v("is_leaf"), leaf), leaf, ap(leaf, leaf)))
  })

  it("regression: `{ x }` is still a record TYPE as a primary and a block as an if branch", () => {
    expect(parseExpr(`{ x }`)).toEqual(recType([x]))
    expect(parseExpr(`{y} => { x }`)).toEqual(lam([{ name: "y", type: null }], recType([x])))
    expect(parseExpr(`if c { x } else { y }`)).toEqual(mkIf(v("c"), v("x"), v("y")))
    // `let`-first and `:=`-first braces keep their block / record-value readings.
    expect(parseExpr(`{y} => { let z := y; z }`)).toEqual(
      lam([{ name: "y", type: null }], ap(lam([{ name: "z", type: null }], v("z")), v("y"))))
    expect(parseExpr(`{ x := t }`)).toEqual(recValue([{ name: "x", type: null, value: leaf }]))
  })
})

describe("first-class data declarations", () => {
  it("parses simple enums, recursive ADTs, multi-line variants, and parameterized ADTs", () => {
    const color = parseItems(`data Color := Red | Green | Blue`)
    expect(color.map(m => (m as any).name)).toEqual(["Color", "Red", "Green", "Blue", "Color_elim"])

    const exprItems = parseItems(`data Expr :=
      | Lit(n : Nat)
      | Add(lhs : Expr, rhs : Expr)`)
    expect(exprItems.map(m => (m as any).name)).toEqual(["Expr", "Lit", "Add", "Expr_elim"])

    const opt = parseItems(`data Option(A : Type) := None | Some(val : A)`)
    expect(opt.map(m => (m as any).name)).toEqual(["Option", "None", "Some", "Option_elim"])

    const tree = parseItems(`data BinTree(A : Type) := Tip | Branch(BinTree(A), A, BinTree(A))`)
    expect(tree.map(m => (m as any).name)).toEqual(["BinTree", "Tip", "Branch", "BinTree_elim"])
  })

  it("rejects duplicate constructor names and keeps `data` usable as an ordinary identifier", () => {
    expect(() => parseItems(`data Dup := A | A`)).toThrow(/duplicate constructor 'A'/)
    const plain = parseItems(`data := 42`)
    expect(plain.length).toBe(1)
    expect((plain[0] as any).name).toBe("data")
  })
})

describe("export bundles, native enum, impl, match patterns, and method type propagation", () => {
  it("parses export items and keeps `export` and `enum` usable as plain identifiers", () => {
    const items = parseItems(`export enum_variants("Color", [variant("Red", []), variant("Rgb", ["Nat", "Nat", "Nat"])])`)
    expect(items.length).toBe(1)
    expect(items[0].tag).toBe("export")

    const plainExport = parseItems(`export := 1`)
    expect((plainExport[0] as any).name).toBe("export")
    const plainEnum = parseItems(`enum := 2`)
    expect((plainEnum[0] as any).name).toBe("enum")
    const plainRaw = parseItems(`raw := 3`)
    expect((plainRaw[0] as any).name).toBe("raw")
    expect((plainRaw[0] as any).isRaw).toBeUndefined()
  })

  it("parses raw blocks, single raw items, and raw members inside impl blocks", () => {
    const items = parseItems(`
      a := 1
      raw b := 2
      raw {
        c := 3
        impl Box {
          get := {x} => x
        }
      }
      impl Bag {
        raw put := {x} => x
        extra := {x} => x
      }
    `)
    expect(items.map(m => ({ name: (m as any).name, isRaw: Boolean((m as any).isRaw) }))).toEqual([
      { name: "a", isRaw: false },
      { name: "b", isRaw: true },
      { name: "c", isRaw: true },
      { name: "Box.get", isRaw: true },
      { name: "Bag.put", isRaw: true },
      { name: "Bag.extra", isRaw: false },
    ])

    // Single-record `open given K : T := d` desugars to `[given K : T := d, open K]`
    const og = parseItems(`open given K : K.Any := use raw "typeset.disp" {}`)
    expect(og.length).toBe(2)
    expect(og[0].tag).toBe("field")
    expect((og[0] as any).name).toBe("K")
    expect((og[0] as any).head?.name).toBe("given")
    expect(og[1].tag).toBe("open")
    expect((og[1] as any).expr?.name).toBe("K")
  })

  it("parses impl Type { ... } blocks (prefixing methods, keeping lets private, and keeping `impl` usable as an identifier)", () => {
    const items = parseItems(`impl Box {
      let helper := {x} => x
      get : Box -> Nat := {b} => helper(b)
      rec count :: {b : Box} -> Nat :=> count(b)
    }`)
    expect(items.map(m => (m as any).name)).toEqual(["helper", "Box.get", "Box.count"])
    expect((items[0] as any).recordField).toBeUndefined()
    expect((items[1] as any).recordField).toEqual({ type: "Box", field: "get", fieldType: null })
    expect((items[2] as any).recordField).toEqual({ type: "Box", field: "count", fieldType: null })
    const plain = parseItems(`impl := 2`)
    expect((plain[0] as any).name).toBe("impl")
  })

  it("parses paren and qualified patterns in match and unifies if let onto a 2-arm match", () => {
    const m = parseExpr(`match fr { Frame.To(a) => a; Frame.S(b, x) => b; _ => t }`)
    expect(m.tag).toBe("match")
    expect((m as any).arms.map((a: any) => ({ pat: a.pat, enumType: a.enumType, binders: a.binders }))).toEqual([
      { pat: "To", enumType: "Frame", binders: ["a"] },
      { pat: "S", enumType: "Frame", binders: ["b", "x"] },
      { pat: "_", enumType: undefined, binders: [] },
    ])

    const il = parseExpr(`if let Frame.S(b, x) = fr { b } else { t }`)
    expect(il.tag).toBe("match")
    expect((il as any).arms.map((a: any) => ({ pat: a.pat, enumType: a.enumType, binders: a.binders }))).toEqual([
      { pat: "S", enumType: "Frame", binders: ["b", "x"] },
      { pat: "_", enumType: undefined, binders: [] },
    ])
  })

  it("evaluates export enum_variants, open bundle, bare match, tree-shape match, stem-safe if let, impl methods, and type propagation", () => {
    const preludePath = process.cwd() + "/lib/prelude.disp"
    const listPath = process.cwd() + "/lib/list.disp"
    const enumPath = process.cwd() + "/lib/enum.disp"
    const src = `
open use raw "${preludePath}"
open use raw "${listPath}"
open use raw "${enumPath}"

export Enum.variants("BoxItem", [
  variant("Lit", ["Nat"]),
  variant("PairItem", ["Nat", "Nat"])
])

// Computed bundles also work with local \`open\`
let local_color_bundle := Enum.variants("LocalColor", [
  variant("Red", []),
  variant("Rgb", ["Nat", "Nat", "Nat"])
])
open local_color_bundle

impl BoxItem {
  value :: {item : BoxItem} -> Nat :=>
    match item {
      BoxItem.Lit(n) => n
      BoxItem.PairItem(a, b) => a
    }
  rec first_lit :: {xs : List(BoxItem)} -> Nat :=>
    if (xs.is_nil) { 0 }
    else {
      let hd := xs.head
      if (hd.is_lit) { hd.value } else { BoxItem.first_lit(xs.tail) }
    }
  rec countdown :: {item : BoxItem} -> Nat :=>
    match item {
      BoxItem.Lit(n) => if (is_zero(n)) { 0 } else { BoxItem.Lit(nat_pred(n)).countdown }
      BoxItem.PairItem(a, _b) => BoxItem.Lit(a).countdown
    }
}

shape_code :: {v : Tree} -> Nat :=>
  match v {
    Leaf => 0
    Stem(c) => if (is_leaf(c)) { 1 } else { 2 }
    Fork(l, _r) => if (is_leaf(l)) { 3 } else { 4 }
  }

// Stem safety: t("Lit") is a stem whose pair_fst is "Lit", so if let must NOT match it.
stem_check :: {v : Tree} -> Nat :=>
  if let BoxItem.Lit(n) = v { n } else { 99 }

test BoxItem.Lit(7).is_lit = true
test BoxItem.Lit(7).value = 7
test BoxItem.PairItem(3, 4).value = 3
test BoxItem.first_lit([BoxItem.PairItem(1, 2), BoxItem.Lit(5)]) = 5
test BoxItem.PairItem(3, 4).countdown = 0
test LocalColor.Red.is_red = true
test LocalColor.Rgb(1, 2, 3).is_rgb = true
test shape_code(t) = 0
test shape_code(t(t)) = 1
test shape_code(t(t, t(t))) = 3
test stem_check(BoxItem.Lit(4)) = 4
test stem_check(t("Lit")) = 99
`
    const decls = parseProgram(src, process.cwd() + "/anon.disp")
    const tests = decls.filter((d): d is Extract<typeof decls[number], { kind: "Test" }> => d.kind === "Test")
    expect(tests.length).toBe(12)
    for (const tc of tests) {
      expect(treeEqual(tc.lhs, tc.rhs)).toBe(true)
    }
  })

  it("parses grouped binders, implicit [A] binders, infix <-> / <->[T], tuples & * / +, and comma match arms", () => {
    // 1. Grouped binders in thin `->` arrows
    expect(parseExpr("{A, B, C : Type, x, y : A} -> B")).toEqual(
      binder(
        [
          { name: "A", type: v("Type") },
          { name: "B", type: v("Type") },
          { name: "C", type: v("Type") },
          { name: "x", type: v("A") },
          { name: "y", type: v("A") },
        ],
        v("B"),
      ),
    )

    // 2. Implicit bracket binder `[A, B] -> ...` and `:=>` skipping Implicit
    const imp = parseExpr("[A, B : Type] -> A -> B")
    expect(imp).toEqual(
      ap(v("@sugar:Implicit"), lam([{ name: "A", type: null, doc: v("Type") }],
        ap(v("@sugar:Implicit"), lam([{ name: "B", type: null, doc: v("Type") }],
          binder([{ name: null, type: v("A") }], v("B")))))),
    )
    expect(() => parseExpr("[n : Nat] -> n")).toThrow(/erased Type parameters/)
    // List literals remain unaffected
    expect(parseExpr("[a, b]")).toEqual(ap(ap(leaf, v("a")), ap(ap(leaf, v("b")), leaf)))
    // `:=>` skips leading Implicit wrappers and binds only runtime named params
    const [fnItem] = parseItems("id : [A] -> {x : A} -> A :=> x")
    expect(fnItem.tag === "field" && fnItem.value).toEqual(
      lam([{ name: "x", type: null, doc: v("A") }], v("x")),
    )

    // 3. Infix Path `<->` and explicit `<->[T]`
    expect(parseExpr("a <-> b")).toEqual({ tag: "path", lhs: v("a"), rhs: v("b") })
    expect(parseExpr("a <->[Nat] b")).toEqual({ tag: "path", lhs: v("a"), rhs: v("b"), type: v("Nat") })
    // Glued `<->[` vs spaced `<-> [1, 2]` (list literal on RHS)
    expect(parseExpr("xs <-> [a, b]")).toEqual({
      tag: "path",
      lhs: v("xs"),
      rhs: ap(ap(leaf, v("a")), ap(ap(leaf, v("b")), leaf)),
    })
    // Precedence: `<->` looser than `==`/`&&`/`||`, tighter than `->`
    expect(parseExpr("a == b <-> true -> c")).toEqual(
      binder(
        [{ name: null, type: { tag: "path", lhs: ap(ap(v("@sugar:tree_eq"), v("a")), v("b")), rhs: v("true") } }],
        v("c"),
      ),
    )
    expect(() => parseExpr("a <-> b <-> c")).toThrow(/non-associative/)

    // 4. Tuple `(a, b)` / `(a, b, c)` and algebraic type operators `*` / `+`
    expect(parseExpr("(a, b)")).toEqual(ap(ap(v("@sugar:pair"), v("a")), v("b")))
    expect(parseExpr("(a, b, c)")).toEqual(ap(ap(v("@sugar:pair"), v("a")), ap(ap(v("@sugar:pair"), v("b")), v("c"))))
    expect(parseExpr("A * B + C")).toEqual(
      ap(ap(v("@sugar:Either"), ap(ap(v("@sugar:Pair"), v("A")), v("B"))), v("C")),
    )
    expect(parseExpr("A * B * C")).toEqual(
      ap(ap(v("@sugar:Pair"), v("A")), ap(ap(v("@sugar:Pair"), v("B")), v("C"))),
    )

    // 6. Comma-separated `match` arms (with optional trailing comma)
    const m = parseExpr("match x { Either.Left(a) => a, Either.Right(b) => (a, b), }")
    expect(m).toEqual({
      tag: "match",
      cond: v("x"),
      arms: [
        { pat: "Left", enumType: "Either", binders: ["a"], body: v("a") },
        { pat: "Right", enumType: "Either", binders: ["b"], body: ap(ap(v("@sugar:pair"), v("a")), v("b")) },
      ],
    })

    // 7. Nested tuple destructuring in `if let`, `match`, and `let`
    const src = `
open use raw "lib/prelude.disp"
test (if let Stem((a, b)) = t(pair(1, 2)) { b } else { 0 }) = 2
test (if let Stem((a, (b, c))) = t(pair(1, pair(2, 3))) { c } else { 0 }) = 3
test (match t(pair(4, pair(5, 6))) { Stem((_, (x, _))) => x, _ => 0 }) = 5
test ({ let (a, (b, c)) := pair(7, pair(8, 9)); c }) = 9
`
    const decls = parseProgram(src, process.cwd() + "/nested-tup.disp")
    const tests = decls.filter((d): d is Extract<typeof decls[number], { kind: "Test" }> => d.kind === "Test")
    expect(tests.length).toBe(4)
    for (const tc of tests) expect(treeEqual(tc.lhs, tc.rhs)).toBe(true)
  })
})
