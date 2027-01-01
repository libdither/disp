import assert from 'node:assert/strict'
import { describe, it } from 'node:test'
// Grammar and AST behavior used by the editor's immediate syntax feedback.
import { tokenize, parseItems, parseExpr, type Tok, type Expr, type Param } from '../src/lib/editor/parse.ts'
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
  ({ tag: "recValue", fields: fields.map(f => ({ ...f, keyExpr: undefined, faced: undefined })) })
const use = (path: string): Expr => ({ tag: "use", path })

// A top-level `let x := e` is a decorated declaration: tag "field" whose head is
// the identifier `let` (the library private-write decorator).
function soleLet(src: string): { name: string; type: Expr | null; body: Expr } {
  const items = parseItems(src)
  assert.equal(items.length, 1)
  const it = items[0]
  if (it.tag !== "field") throw new Error(`expected field, got ${it.tag}`)
  assert.deepEqual(it.head, { tag: "var", name: "let" })
  if (it.value == null) throw new Error("expected a value")
  return { name: it.name, type: it.type, body: it.value }
}

describe("tokenize", () => {
  // Tokens carry a source `line` (test-failure reporting); these pins are about
  // classification, so strip it before comparing.
  const tok = (src: string) => tokenize(src).map(({ line: _line, ...rest }) => rest)

  it("emits eof sentinel", () => {
    const toks = tok("")
    assert.deepEqual(toks, [{ t: "eof" }])
  })

  it("stamps 1-based source lines (block comments and strings span them)", () => {
    assert.deepEqual(tokenize("a\nb").map(t => t.line), [1, 1, 2, 2]) // a, nl, b, eof
    assert.deepEqual(tokenize("/* x\ny */ c").map(t => t.line), [2, 2]) // c, eof
  })

  it("skips spaces/tabs, preserves newlines", () => {
    const toks = tok("  \t foo \t ")
    assert.deepEqual(toks.filter(t => t.t !== "nl"), [{ t: "id", v: "foo" }, { t: "eof" }])
  })

  it("// line comments", () => {
    const toks = tok("// a comment\nfoo // tail\n")
    assert.deepEqual(toks.filter(t => t.t !== "nl"), [{ t: "id", v: "foo" }, { t: "eof" }])
  })

  it("/* block comments */", () => {
    const toks = tok("/* block\n   comment */foo")
    assert.deepEqual(toks.filter(t => t.t !== "nl"), [{ t: "id", v: "foo" }, { t: "eof" }])
  })

  it("unterminated block comment throws", () => {
    assert.throws(() => tokenize("/* oops"), /unterminated block comment/)
  })

  it("classifies keywords vs identifiers", () => {
    // `let` and `test` are ordinary identifiers now (library values, not syntax);
    // the keyword set is use/open/match/if/then/else.
    const toks = tok("let test use open lets tests")
    const nonNl = toks.filter(t => t.t !== "nl" && t.t !== "eof")
    assert.deepEqual(nonNl, [
      { t: "id", v: "let" }, { t: "id", v: "test" }, { t: "kw", v: "use" },
      { t: "kw", v: "open" }, { t: "id", v: "lets" }, { t: "id", v: "tests" },
    ])
  })

  it("numeric literals", () => {
    const toks = tok("0 12")
    assert.deepEqual(toks.filter(t => t.t !== "nl" && t.t !== "eof"), [
      { t: "num", v: 0 },
      { t: "num", v: 12 },
    ])
  })

  it("treats bare t as leaf, t-prefix as identifier", () => {
    assert.deepEqual(tok("t").filter(t => t.t !== "nl"), [{ t: "leaf" }, { t: "eof" }])
    assert.deepEqual(tok("ty").filter(t => t.t !== "nl"), [{ t: "id", v: "ty" }, { t: "eof" }])
    assert.deepEqual(tok("t1").filter(t => t.t !== "nl"), [{ t: "id", v: "t1" }, { t: "eof" }])
    assert.deepEqual(tok("t t").filter(t => t.t !== "nl"), [{ t: "leaf" }, { t: "leaf" }, { t: "eof" }])
    assert.deepEqual(tok("t'").filter(t => t.t !== "nl"), [{ t: "id", v: "t'" }, { t: "eof" }])
  })

  it("accepts △ as leaf", () => {
    assert.deepEqual(tok("△").filter(t => t.t !== "nl"), [{ t: "leaf" }, { t: "eof" }])
  })

  it("identifier extras (underscore, digits, primes)", () => {
    const toks = tok("foo_bar Foo1 x' _private").filter(t => t.t !== "nl" && t.t !== "eof")
    assert.deepEqual(toks, [
      { t: "id", v: "foo_bar" }, { t: "id", v: "Foo1" },
      { t: "id", v: "x'" }, { t: "id", v: "_private" },
    ])
  })

  it("multi-char punctuation before single-char", () => {
    const toks = tok(":= -> → . , ; = : ( ) { }").filter(t => t.t !== "nl" && t.t !== "eof")
    assert.deepEqual(toks, [":=", "->", "→", ".", ",", ";", "=", ":", "(", ")", "{", "}"].map(v => ({ t: "punct", v })))
  })

  it("parses string literals without escapes", () => {
    assert.deepEqual(tok(`"a/b.disp"`).filter(t => t.t !== "nl"), [{ t: "str", v: "a/b.disp" }, { t: "eof" }])
  })

  it("throws on unterminated strings", () => {
    assert.throws(() => tokenize(`"oops`), /unterminated string/)
  })

  it("throws on unknown characters", () => {
    assert.throws(() => tokenize("foo $ bar"), /unexpected/)
  })
})

// ─────────────────────────── expressions ───────────────────────────────

describe("parse: expressions", () => {
  it("leaf literal", () => {
    assert.deepEqual(parseExpr("t"), leaf)
    assert.deepEqual(parseExpr("△"), leaf)
  })

  it("identifier", () => {
    assert.deepEqual(parseExpr("x"), v("x"))
  })

  it("hole", () => {
    assert.deepEqual(parseExpr("_"), hole)
  })

  it("string literal is a term", () => {
    assert.deepEqual(parseExpr('"respond"'), { tag: "str", value: "respond" })
  })

  it("coproduct match (string tags, multi-binder, wildcard) parses to a match node", () => {
    // The cut desugar lives in compile.ts; the parser yields the arms verbatim.
    const e = parseExpr("match c { A x => x; B a b c => a; _ => c }")
    assert.equal(e.tag, "match")
  })

  it("use STRING still wins over a bare string literal", () => {
    assert.deepEqual(parseExpr('use "lib/foo.disp"'), use("lib/foo.disp"))
  })

  it("_foo is an identifier, not a hole", () => {
    assert.deepEqual(parseExpr("_foo"), v("_foo"))
  })

  it("application is left-associative", () => {
    assert.deepEqual(parseExpr("f(x, y, z)"), ap(ap(ap(v("f"), v("x")), v("y")), v("z")))
  })

  it("parenthesized regroups", () => {
    assert.deepEqual(parseExpr("f(x(y), z)"), ap(ap(v("f"), ap(v("x"), v("y"))), v("z")))
  })

  it("ascription in parens", () => {
    assert.deepEqual(parseExpr("(x : A)"), ann(v("x"), v("A")))
  })

  it("arrow is right-associative", () => {
    // A -> B -> C  parses as  A -> (B -> C)
    assert.deepEqual(parseExpr("A -> B -> C"), binder([{ name: null, type: v("A") }],
        binder([{ name: null, type: v("B") }], v("C"))))
  })

  it("unicode arrow → is equivalent to ->", () => {
    assert.deepEqual(parseExpr("A → B"), parseExpr("A -> B"))
  })

  it("single-param binder", () => {
    assert.deepEqual(parseExpr("{x} -> x"), binder([{ name: "x", type: null }], v("x")))
  })

  it("binder with type annotation", () => {
    assert.deepEqual(parseExpr("{x : A} -> x"), binder([{ name: "x", type: v("A") }], v("x")))
  })

  it("multi-param binder", () => {
    assert.deepEqual(parseExpr("{x, y} -> x"), binder([{ name: "x", type: null }, { name: "y", type: null }], v("x")))
  })

  it("anonymous binder", () => {
    assert.deepEqual(parseExpr("{_ : Nat} -> t"), binder([{ name: null, type: v("Nat") }], leaf))
  })

  it("binder body extends as far as possible", () => {
    // {x} -> f x y  parses as  {x} -> ((f x) y)
    assert.deepEqual(parseExpr("{x} -> f(x, y)"), binder([{ name: "x", type: null }], ap(ap(v("f"), v("x")), v("y"))))
  })

  it("binder at head of application needs parens", () => {
    assert.deepEqual(parseExpr("({x} -> x)(y)"), ap(binder([{ name: "x", type: null }], v("x")), v("y")))
  })

  it("projection", () => {
    assert.deepEqual(parseExpr("e.foo"), proj(v("e"), "foo"))
  })

  it("chained projection", () => {
    assert.deepEqual(parseExpr("e.foo.bar"), proj(proj(v("e"), "foo"), "bar"))
  })

  it("projection binds tighter than application", () => {
    // f.a b  parses as  (f.a) b
    assert.deepEqual(parseExpr("f.a(b)"), ap(proj(v("f"), "a"), v("b")))
  })

  it("recType", () => {
    assert.deepEqual(parseExpr("{x : A, y : B}"), recType([{ name: "x", type: v("A") }, { name: "y", type: v("B") }]))
  })

  it("bare recType (no types)", () => {
    assert.deepEqual(parseExpr("({a, b, c})"), recType([{ name: "a", type: null }, { name: "b", type: null }, { name: "c", type: null }]))
  })

  it("bare recType with spread type", () => {
    assert.deepEqual(parseExpr("({a, b, c : A})"), recType([{ name: "a", type: v("A") }, { name: "b", type: v("A") }, { name: "c", type: v("A") }]))
  })

  it("recType with arrow becomes binder", () => {
    // {x : A} -> x  is a binder, not a recType
    assert.deepEqual(parseExpr("{x : A} -> x"), binder([{ name: "x", type: v("A") }], v("x")))
  })

  it("sum-type literal (single-arg + nullary variants)", () => {
    // < Tag : T > is a single-arg variant; bare < Tag > is nullary.
    assert.deepEqual(parseExpr("<a : Nat, b>"), sumType([{ name: "a", type: v("Nat") }, { name: "b", type: null }]))
  })

  it("empty sum-type literal <>", () => {
    assert.deepEqual(parseExpr("<>"), sumType([]))
  })

  it("sum-type literal with trailing comma + record payload", () => {
    assert.deepEqual(parseExpr("< ok : {v : Nat}, err, >"), sumType([{ name: "ok", type: recType([{ name: "v", type: v("Nat") }]) }, { name: "err", type: null }]))
  })

  it("sum-type variant type with arrow stops at '>'", () => {
    // `>` is a distinct token from `->`, so `A -> B` parses cleanly inside `<…>`.
    assert.deepEqual(parseExpr("< f : A -> B >"), sumType([{ name: "f", type: binder([{ name: null, type: v("A") }], v("B")) }]))
  })

  it("recValue", () => {
    assert.deepEqual(parseExpr("{ x := t }"), recValue([{ name: "x", type: null, value: leaf }]))
  })

  it("recValue with type", () => {
    assert.deepEqual(parseExpr("{ x : A := t }"), recValue([{ name: "x", type: v("A"), value: leaf }]))
  })

  it("recValue multi-field semicolon separated", () => {
    assert.deepEqual(parseExpr("{ x := t; y := t(t) }"), recValue([
        { name: "x", type: null, value: leaf },
        { name: "y", type: null, value: ap(leaf, leaf) },
      ]))
  })

  it("empty braces are empty recValue", () => {
    assert.deepEqual(parseExpr("{}"), recValue([]))
  })

  it("use expression", () => {
    assert.deepEqual(parseExpr(`use "foo.disp"`), use("foo.disp"))
  })
})

// ─────────────────── named / default / reorderable args ──────────────────

describe("parse: named-argument syntax", () => {
  it("binder param with a default (`:= d`)", () => {
    // A single-param binder with a default, followed by `->`, is a binder —
    // even though `:=` would otherwise classify the brace as a recValue.
    assert.deepEqual(parseExpr("{ y : B := d } -> y"), binder([{ name: "y", type: v("B"), default: v("d") } as any], v("y")))
  })

  it("multi-param binder with a default on the last param", () => {
    assert.deepEqual(parseExpr("{ x : A, y : B := d } -> x"), binder([
        { name: "x", type: v("A") },
        { name: "y", type: v("B"), default: v("d") } as any,
      ], v("x")))
  })

  it("default with no type annotation", () => {
    assert.deepEqual(parseExpr("{ y := t } -> y"), binder([{ name: "y", type: null, default: leaf } as any], v("y")))
  })

  it("plain params carry no `default` key (AST shape unchanged)", () => {
    // toEqual is strict about absent vs null: a plain param must NOT gain a key.
    assert.deepEqual(parseExpr("{ x : A } -> x"), binder([{ name: "x", type: v("A") }], v("x")))
  })

  it("recValue fields may be comma-separated (named-call spelling)", () => {
    assert.deepEqual(parseExpr("{ x := t, y := t(t) }"), recValue([
        { name: "x", type: null, value: leaf },
        { name: "y", type: null, value: ap(leaf, leaf) },
      ]))
  })

  it("comma- and semicolon-separated recValues agree", () => {
    assert.deepEqual(parseExpr("{ a := t, b := t(t) }"), parseExpr("{ a := t; b := t(t) }"))
  })
})

// ─────────────────────────── items ──────────────────────────────────────

describe("parse: items", () => {
  it("let and test in sequence", () => {
    // `let a := t` is a decorated declaration (field with head `let`);
    // `test a = a` is an equation whose lhs carries the `test` marker var.
    const items = parseItems("let a := t\ntest a = a")
    assert.deepEqual(items.map(i => i.tag), ["field", "test"])
    const d = items[0]; const t = items[1]
    if (d.tag !== "field" || t.tag !== "test") throw new Error("shape")
    assert.equal(d.name, "a")
    assert.deepEqual(d.head, v("let"))
    assert.deepEqual(d.value, leaf)
    assert.deepEqual(t.lhs, ap(v("test"), v("a")))
    assert.deepEqual(t.rhs, v("a"))
  })

  it("let with type annotation", () => {
    const d = soleLet("let x : A := t")
    assert.equal(d.name, "x")
    assert.deepEqual(d.type, v("A"))
    assert.deepEqual(d.body, leaf)
  })

  it("doc annotation (::) parses but is not a checked type", () => {
    const items = parseItems("foo :: Bar(Baz) := t")
    const d = items[0]
    if (d.tag !== "field") throw new Error("shape")
    assert.equal(d.type, null)
    assert.deepEqual(d.docType, ap(v("Bar"), v("Baz")))
    assert.deepEqual(d.value, leaf)
  })

  it("doc annotation on a decorated (let) declaration", () => {
    const items = parseItems("let x :: A -> B := t")
    const d = items[0]
    if (d.tag !== "field") throw new Error("shape")
    assert.deepEqual(d.head, v("let"))
    assert.equal(d.type, null)
    assert.deepEqual(d.docType, binder([{ name: null, type: v("A") }], v("B")))
  })

  it(":=> binds the annotation's named params around the body", () => {
    const items = parseItems("addx : {n : Nat} -> {m : Nat} -> Nat :=> f(n, m)")
    const d = items[0]
    if (d.tag !== "field") throw new Error("shape")
    assert.deepEqual(d.value, lam([{ name: "n", type: null, doc: v("Nat") }, { name: "m", type: null, doc: v("Nat") }],
      ap(ap(v("f"), v("n")), v("m"))))
  })

  it(":=> from a doc annotation, stopping at the first unnamed arrow", () => {
    const items = parseItems("member :: {x : A} -> List(A) -> Bool :=> any(eq(x))")
    const d = items[0]
    if (d.tag !== "field") throw new Error("shape")
    assert.equal(d.type, null)
    assert.deepEqual(d.value, lam([{ name: "x", type: null, doc: v("A") }], ap(v("any"), ap(v("eq"), v("x")))))
  })

  it(":=> without an annotation, or without named binders, is an error", () => {
    assert.throws(() => parseItems("k :=> 5"), /requires a ':' or '::'/)
    assert.throws(() => parseItems("k : Nat :=> 5"), /named binder parameters/)
  })

  it("rec wraps the value in fix with the definition's own name bound", () => {
    const items = parseItems("rec f := g(f)")
    const d = items[0]
    if (d.tag !== "field") throw new Error("shape")
    assert.equal(d.head, undefined)
    assert.deepEqual(d.value, ap(v("fix"), lam([{ name: "f", type: null }], ap(v("g"), v("f")))))
  })

  it("rec composes with a decorator head and with :=>", () => {
    const items = parseItems("let rec go :: {n : Nat} -> Nat :=> go(n)")
    const d = items[0]
    if (d.tag !== "field") throw new Error("shape")
    assert.deepEqual(d.head, v("let"))
    // one binder node {go, n}: same compiled tree as nested {go} => {n} =>
    assert.deepEqual(d.value, ap(v("fix"), lam([{ name: "go", type: null }, { name: "n", type: null, doc: v("Nat") }],
      ap(v("go"), v("n")))))
  })

  it("rec with grouped binders takes the partial fixpoint at the last group", () => {
    const items = parseItems("rec red :: {s : F, b : C} -> {xs : L} -> C :=> s(red(xs))")
    const d = items[0]
    if (d.tag !== "field") throw new Error("shape")
    assert.deepEqual(d.value, lam([{ name: "s", type: null, doc: v("F") }, { name: "b", type: null, doc: v("C") }],
      ap(v("fix"), lam([{ name: "red", type: null }, { name: "xs", type: null, doc: v("L") }],
        ap(v("s"), ap(v("red"), v("xs")))))))
  })

  it("rec as a plain definition name is untouched; rec without a value errors", () => {
    const items = parseItems("rec := 5")
    const d = items[0]
    if (d.tag !== "field") throw new Error("shape")
    assert.equal(d.name, "rec")
    assert.deepEqual(d.value, { tag: "num", value: 5 })
    assert.throws(() => parseItems("rec f : T"), /requires a value/)
  })

  it("a brace call is a link in the postfix chain", () => {
    const d = parseItems("x := f{a := 1}.y(b){c := 2}.z")[0]
    if (d.tag !== "field" || d.value == null) throw new Error("shape")
    const outer = d.value
    assert.equal(outer.tag === "proj" && outer.field, "z")
    const call2 = outer.tag === "proj" ? outer.target : outer
    assert.equal(call2.tag === "app" && call2.x.tag, "recValue")
    const applied = call2.tag === "app" ? call2.f : call2
    assert.deepEqual(applied.tag === "app" && applied.x, v("b"))
    const first = applied.tag === "app" ? applied.f : applied
    assert.equal(first.tag === "proj" && first.field, "y")
    assert.equal(first.tag === "proj" && first.target.tag === "app" && first.target.x.tag, "recValue")
  })

  it("record expands to a positional constructor plus one accessor per field", () => {
    const items = parseItems("record pt :: {x : N, y : N, z : N} -> P")
    assert.deepEqual(items.map(d => d.tag === "field" ? d.name : "?"), ["pt", "P.x", "P.y", "P.z"])
    assert.deepEqual(items[1].tag === "field" && items[1].recordField, { type: "P", field: "x", fieldType: v("N"), generated: true })
    const [ctor, x, y, z] = items
    if (ctor.tag !== "field" || x.tag !== "field" || y.tag !== "field" || z.tag !== "field") throw new Error("shape")
    const ps = ["x", "y", "z"].map(name => ({ name, type: null }))
    assert.deepEqual(ctor.value, lam(ps, ap(ap(v("pair"), v("x")), ap(ap(v("pair"), v("y")), v("z")))))
    const r = [{ name: "r", type: null }]
    assert.deepEqual(x.value, lam(r, proj(v("r"), "fst")))
    assert.deepEqual(y.value, lam(r, proj(proj(v("r"), "snd"), "fst")))
    assert.deepEqual(z.value, lam(r, proj(proj(v("r"), "snd"), "snd")))
    const [one, inner] = parseItems("record w :: {inner : T} -> W")
    if (one.tag !== "field" || inner.tag !== "field") throw new Error("shape")
    assert.deepEqual(one.value, lam([{ name: "inner", type: null }], v("inner")))
    assert.deepEqual(inner.value, lam(r, v("r")))
    assert.throws(() => parseItems("record pt :: {x : N} -> P := 5"), /takes no ':='/)
    assert.throws(() => parseItems("record pt :: {x : N} -> List(P)"), /plain name/)
    assert.throws(() => parseItems("record pt :: N -> P"), /every field needs a name/)
    assert.throws(() => parseItems("record pt :: P"), /needs an annotation/)
  })

  it("record keeps its annotation's flavor on the constructor and every accessor", () => {
    const sig = (body: Expr): Expr => ({ tag: "binder", fat: false, params: [{ name: null, type: v("Pt") }], body })
    const checked = parseItems("record pt : {x : Nat, y : Nat} -> Pt")
    const doc = parseItems("record pt :: {x : Nat, y : Nat} -> Pt")
    for (const items of [checked, doc]) assert.deepEqual(items.map(d => d.tag === "field" ? d.name : "?"), ["pt", "Pt.x", "Pt.y"])
    const [cc, cx, cy] = checked, [dc, dx, dy] = doc
    if ([cc, cx, cy, dc, dx, dy].some(d => d.tag !== "field")) throw new Error("shape")
    const f = (d: (typeof checked)[number]) => d as Extract<typeof d, { tag: "field" }>
    assert.deepEqual(f(cc).type, f(dc).docType)
    assert.equal(f(cc).docType, undefined)
    assert.deepEqual(f(cx).type, sig(v("Nat")))
    assert.deepEqual(f(cy).type, sig(v("Nat")))
    assert.deepEqual([f(cx).docType, f(cy).docType], [undefined, undefined])
    assert.equal(f(dc).type, null)
    assert.deepEqual(f(dx).docType, sig(v("Nat")))
    assert.deepEqual(f(dy).docType, sig(v("Nat")))
    assert.deepEqual([f(dx).type, f(dy).type], [null, null])
  })

  it("glued call parens feed the postfix chain; spaced parens stay application", () => {
    const d = parseItems("x := s.f(a, b).g(c)")[0]
    if (d.tag !== "field") throw new Error("shape")
    assert.deepEqual(d.value, ap(proj(ap(ap(proj(v("s"), "f"), v("a")), v("b")), "g"), v("c")))
    const bare = parseItems("x := f(a, b)")[0]
    if (bare.tag !== "field") throw new Error("shape")
    assert.deepEqual(bare.value, ap(ap(v("f"), v("a")), v("b")))
    const empty = parseItems("x := s.f()")[0]
    if (empty.tag !== "field") throw new Error("shape")
    assert.deepEqual(empty.value, proj(v("s"), "f"))
    const spaced = parseItems("x := f(a)")[0]
    if (spaced.tag !== "field") throw new Error("shape")
    assert.deepEqual(spaced.value, ap(v("f"), v("a")))
  })

  it("infix ==/&&/|| desugar; application binds tighter", () => {
    const eq = parseItems("x := f(a) == g(b)")[0]
    if (eq.tag !== "field") throw new Error("shape")
    assert.deepEqual(eq.value, ap(ap(v("@sugar:tree_eq"), ap(v("f"), v("a"))), ap(v("g"), v("b"))))
    const and = parseItems("x := a && b")[0]
    if (and.tag !== "field") throw new Error("shape")
    assert.deepEqual(and.value, { tag: "if", cond: v("a"), thenBody: v("b"), elseBody: v("false") })
    const or = parseItems("x := a || b")[0]
    if (or.tag !== "field") throw new Error("shape")
    assert.deepEqual(or.value, { tag: "if", cond: v("a"), thenBody: v("true"), elseBody: v("b") })
  })

  it("comparison operators (==, !=) are non-associative, while && and || associate with ==/!= > && > ||", () => {
    assert.throws(() => parseItems("x := a == b == c"), /non-associative/)
    assert.throws(() => parseItems("x := a != b == c"), /non-associative/)
    const neq = parseItems("x := a != b")[0]
    if (neq.tag !== "field") throw new Error("shape")
    assert.deepEqual(neq.value, { tag: "if", cond: ap(ap(v("@sugar:tree_eq"), v("a")), v("b")), thenBody: v("false"), elseBody: v("true") })
    const chain = parseItems("x := a == b && c != d || e")[0]
    if (chain.tag !== "field") throw new Error("shape")
    assert.equal((chain.value as any).tag, "if")
    assert.deepEqual((chain.value as any).elseBody, v("e"))
  })

  it("tuple destructuring in let and <- blocks", () => {
    const e1 = parseExpr(`{ let (a, b, c) := p; a }`)
    assert.equal(e1.tag, "app")
    const e2 = parseExpr(`{ (hd, tl) <- split(p); hd }`)
    assert.equal(e2.tag, "app")
    assert.deepEqual((e2 as any).f.f, v("@sugar:eff_bind"))
  })

  it("infix in an equation lhs coexists with the bare = item separator", () => {
    const items = parseItems("test(a) == b = true")
    const eq = items[0]
    if (eq.tag !== "test") throw new Error("shape")
    assert.deepEqual(eq.lhs, ap(ap(v("@sugar:tree_eq"), ap(v("test"), v("a"))), v("b")))
    assert.deepEqual(eq.rhs, v("true"))
  })

  it("arrow-bearing doc annotation still starts a new item after an expression", () => {
    // regression: isDeclStart must accept `::` before it sees the `->`,
    // else the previous item's expression swallows the line.
    const items = parseItems("zed := f(a)\nfoo :: A -> B := t")
    assert.deepEqual(items.map(i => (i.tag === "field" ? i.name : i.tag)), ["zed", "foo"])
  })

  it("empty program", () => {
    assert.deepEqual(parseItems(""), [])
    assert.deepEqual(parseItems("  \n // just a comment \n"), [])
  })

  it("semicolon as separator", () => {
    const items = parseItems("let a := t; let b := t")
    assert.equal(items.length, 2)
  })

  // `open given { … }` — the module-dependency header block (MODULES.md § Surface).
  // Pure sugar: one member per entry, identical to the line form `given a : A (:= d)`
  // modulo `line` (source positions differ between the two spellings by nature).
  it("open given block desugars to per-name given declarations, in order", () => {
    const stripLine = (ms: ReturnType<typeof parseItems>) =>
      ms.map(m => Object.fromEntries(Object.entries(m).filter(([key, value]) =>
        key !== 'line' && key !== 'endLine' && value !== undefined)))
    const items = parseItems("open given {\n  a : A\n  b : B := d\n}\nx := t\n")
    assert.equal(items.length, 3)
    const line = parseItems("given a : A\ngiven b : B := d\nx := t\n")
    assert.deepEqual(stripLine(items), stripLine(line))
    const [a, b] = items
    if (a.tag !== "field" || b.tag !== "field") throw new Error("expected fields")
    assert.deepEqual(a.head, v("given"))
    assert.equal(a.name, "a")
    assert.deepEqual(b.value, v("d"))
  })

  it("open given block: comma-separated single line, record-typed entry", () => {
    const items = parseItems("open given { x : Nat, ctx : { add : Nat, start : Nat } }")
    assert.equal(items.length, 2)
    const ctx = items[1]
    if (ctx.tag !== "field") throw new Error("expected field")
    assert.equal(ctx.name, "ctx")
    assert.equal(ctx.type?.tag, "recType")
  })

  it("open given without a block falls through to a plain open item", () => {
    const items = parseItems("open given")
    assert.deepEqual(items, [{ tag: "open", expr: v("given") }])
  })

  it("open given block: malformed entries and the empty block are parse errors", () => {
    assert.throws(() => parseItems("open given { a Nat }"), /needs a type annotation/)
    assert.throws(() => parseItems("open given {}"), /empty dependency block/)
  })
})

// ─────────────────────────── compile / driver ───────────────────────────

describe("Record expressions", () => {

  // Record VALUES now compile to the §2.6 cut (`prod`, needs the kernel in
  // scope), so end-to-end field access is covered in the lib suite
  // (lib/tests/record.test.disp). Here we assert the parse/AST shape.
  it("record value { := } parses to a recValue", () => {
    assert.deepEqual(parseExpr("{ x := t; y := t(t) }"), recValue([{ name: "x", type: null, value: leaf }, { name: "y", type: null, value: ap(leaf, leaf) }]))
  })

  it("projection r.x parses to a proj node", () => {
    assert.deepEqual(parseExpr("r.x"), proj(v("r"), "x"))
  })
})

// ─────────────────────────── parse errors ───────────────────────────────

describe("application syntax", () => {
  it("rejects spaced application everywhere", () => {
    for (const src of ["x := f y", "x := f (y)", "x := f [y]", "x := f 1", "x := t t", "test f x = 1", "x := if c then f y else z"])
      assert.throws(() => parseItems(src), /application is written f\(x\)/, src)
  })
  it("rejects it in block lines too", () => {
    assert.throws(() => parseItems("x := { let y := f z; y }"))
  })
  it("a call and curried calls are the same tree", () => {
    assert.deepEqual(parseExpr("f(a, b)"), parseExpr("f(a)(b)"))
    assert.deepEqual(parseExpr("f(a, b)"), ap(ap(v("f"), v("a")), v("b")))
    assert.deepEqual(parseExpr("△(t)"), ap(leaf, leaf))
  })
  it("a brace call takes a record/schema literal, and not as an if condition", () => {
    assert.equal(parseExpr("f { a := 1 }").tag, "app")
    assert.equal(parseExpr("Record { x : Nat, y : Bool }").tag, "app")
    assert.equal(parseExpr("Record.new(\"Knob\") { level : Nat, step : Nat := 1 }").tag, "app")
    assert.equal(parseExpr("Enum < Red, Rgb : [Nat, Nat, Nat] >").tag, "app")
    assert.equal(parseExpr("Enum.new(\"Color\") < Red, Rgb : [Nat, Nat, Nat] >").tag, "app")
    assert.equal(parseExpr("if f { a } else { b }").tag, "if")
    assert.throws(() => parseItems("x := f {y} z"))
  })
})

describe("parse errors", () => {
  it("{} is empty recValue, not an empty binder", () => {
    // {} -> x  parses as arrow sugar: binder([{name: null, type: recValue([])}], x)
    assert.deepEqual(parseExpr("{}"), recValue([]))
    const arrowExpr = parseExpr("{} -> x")
    assert.equal(arrowExpr.tag, "binder")
  })

  it("missing '=' in let", () => {
    assert.throws(() => parseItems("let f t"))
  })

  it("trailing tokens fail", () => {
    // A closing brace with no matching open brace is a trailing token error.
    assert.throws(() => parseItems("let f := t\n}"))
  })

  it("unmatched `}`", () => {
    assert.throws(() => parseItems("}"))
  })

  it("use with non-string arg", () => {
    assert.throws(() => parseExpr("use foo"))
  })

  it("block without trailing expression", () => {
    assert.throws(() => parseExpr("{ let x := t }"))
  })

  it("test inside braced body parses as block with test", () => {
    // { test t = t; t } parses as a recValue carrying the equation member
    // alongside a `trailing` expression. compile.ts evaluates the trailing
    // body after compiling each member (firing inline tests via sinks).
    // The lhs carries the `test` marker var (peeled at compile time while
    // `test` is unbound or pristine).
    const result = parseExpr("{ test t = t; t }")
    assert.deepEqual(result, {
      tag: "recValue",
      fields: [],
      members: [{ tag: "test", lhs: ap(v("test"), leaf), rhs: leaf, line: 1 }],
      trailing: leaf,
    })
  })

  it("parses decorated declarations (head spines)", () => {
    const items = parseItems("guard(g) X : T := v")
    assert.equal(items.length, 1)
    const f = items[0] as Extract<ReturnType<typeof parseItems>[number], { tag: "field" }>
    assert.equal(f.tag, "field")
    assert.equal(f.name, "X")
    assert.ok(f.head)
    assert.ok(f.value)
    // interface entry: head + annotation, no value
    const iface = parseItems("guard(g) X : T")[0] as typeof f
    assert.equal(iface.name, "X")
    assert.equal(iface.value, null)
    // `let x := t` is itself a decorated declaration (head = the identifier `let`)
    const letItem = parseItems("let x := t")[0] as typeof f
    assert.equal(letItem.tag, "field")
    assert.equal(letItem.name, "x")
    assert.deepEqual(letItem.head, { tag: "var", name: "let" })
    // the legacy binding spelling is gone, with a targeted error
    assert.throws(() => parseItems("let x = t"), /no longer a binding/)
    // a bare-variable equation lhs is rejected (almost always a ':=' typo)
    assert.throws(() => parseItems("x = t"), /compound lhs|expected/)
  })

  it("rejects duplicate record type fields", () => {
    assert.throws(() => parseExpr("{x : A, x : B}"), /duplicate record field 'x'/)
    assert.throws(() => parseExpr("({x, x})"), /duplicate record field 'x'/)
  })
})

// ──────────────────────── Block expressions ────────────────────────────
describe("block expressions", () => {
  it("single let binding", () => {
    // { let x := t; x } → App(Binder([x], Var(x)), Leaf)
    assert.deepEqual(parseExpr("{ let x := t; x }"), ap(lam([{ name: "x", type: null }], v("x")), leaf))
  })

  it("two let bindings", () => {
    // { let x := t; let y := t t; y } → App(Binder([x], App(Binder([y], Var(y)), App(Leaf, Leaf))), Leaf)
    assert.deepEqual(parseExpr("{ let x := t; let y := t(t); y }"), ap(
        lam([{ name: "x", type: null }],
          ap(lam([{ name: "y", type: null }], v("y")), ap(leaf, leaf))),
        leaf,
      ))
  })

  it("let binding with type annotation", () => {
    // { let x : A := t; x } → App(Binder([x], Var(x)), Ann(Leaf, Var(A), letName))
    // — the ann carries the let's name so the elaborator can record the checked
    // annotation for the module verify batch.
    assert.deepEqual(parseExpr("{ let x : A := t; x }"), ap(lam([{ name: "x", type: null }], v("x")), { tag: "ann", expr: leaf, type: v("A"), letName: "x" } as Expr))
  })

  it("trailing expression uses binding", () => {
    // { let f := {x} -> x; f t } → App(Binder([f], App(Var(f), Leaf)), Binder([x], Var(x)))
    assert.deepEqual(parseExpr("{ let f := {x} -> x; f(t) }"), ap(
        lam([{ name: "f", type: null }], ap(v("f"), leaf)),
        binder([{ name: "x", type: null }], v("x")),
      ))
  })

  it("newline-separated let bindings", () => {
    // Newlines work as separators between let bindings and before trailing expr.
    const src = `{
      let x := t
      let y := t(t)
      y
    }`
    assert.deepEqual(parseExpr(src), ap(
        lam([{ name: "x", type: null }],
          ap(lam([{ name: "y", type: null }], v("y")), ap(leaf, leaf))),
        leaf,
      ))
  })

  it("block as binder body (multi-line)", () => {
    // { let y := x\n y } as body of {x} -> ...
    // The newline should separate the let body from the trailing expression.
    const src = `{x} -> {
      let y := x
      y
    }`
    assert.deepEqual(parseExpr(src), binder([{ name: "x", type: null }],
        ap(lam([{ name: "y", type: null }], v("y")), v("x"))))
  })

  it("binder as block-let body", () => {
    // let y := {z} -> z inside a block — the binder body should not consume
    // past the newline into the trailing expression.
    const src = `{x} -> {
      let f := {z} -> z
      f(x)
    }`
    assert.deepEqual(parseExpr(src), binder([{ name: "x", type: null }],
        ap(
          lam([{ name: "f", type: null }], ap(v("f"), v("x"))),
          binder([{ name: "z", type: null }], v("z")))))
  })

  it("nested blocks", () => {
    const src = `{x} -> {
      let y := {z} -> {
        let w := z
        w
      }
      y(x)
    }`
    assert.deepEqual(parseExpr(src), binder([{ name: "x", type: null }],
        ap(
          lam([{ name: "y", type: null }], ap(v("y"), v("x"))),
          binder([{ name: "z", type: null }],
            ap(lam([{ name: "w", type: null }], v("w")), v("z"))))))
  })

  it("multi-arg application in block-let body stays on line", () => {
    // let z := x(y) should parse as App(x, y), not consume the trailing expr
    const src = `{x, y} -> {
      let z := x(y)
      z
    }`
    assert.deepEqual(parseExpr(src), binder([{ name: "x", type: null }, { name: "y", type: null }],
        ap(lam([{ name: "z", type: null }], v("z")), ap(v("x"), v("y")))))
  })
})

// ─────────────────────────── if / then / else ────────────────────────────

const mkIf = (cond: Expr, thenBody: Expr, elseBody: Expr): Expr =>
  ({ tag: "if", cond, thenBody, elseBody })

describe("if expression", () => {
  it("parses a basic if/then/else", () => {
    assert.deepEqual(parseExpr(`if c then a else b`), mkIf(v("c"), v("a"), v("b")))
  })

  it("spans newlines between cond / then / else", () => {
    const src = `if c
      then a
      else b`
    assert.deepEqual(parseExpr(src), mkIf(v("c"), v("a"), v("b")))
  })

  it("cond can be an application", () => {
    assert.deepEqual(parseExpr(`if (f(x)) then a else b`), mkIf(ap(v("f"), v("x")), v("a"), v("b")))
  })

  it("branch bodies can be applications", () => {
    assert.deepEqual(parseExpr(`if c then f(x) else g(y)`), mkIf(v("c"), ap(v("f"), v("x")), ap(v("g"), v("y"))))
  })

  it("nests inside binders", () => {
    assert.deepEqual(parseExpr(`{x} -> if x then a else b`), binder([{ name: "x", type: null }], mkIf(v("x"), v("a"), v("b"))))
  })

  it("nests in the then branch (parenthesised)", () => {
    assert.deepEqual(parseExpr(`if c then (if d then a else b) else e`), mkIf(v("c"), mkIf(v("d"), v("a"), v("b")), v("e")))
  })

  it("else-if chains right-associatively without parens", () => {
    assert.deepEqual(parseExpr(`if c then a else if d then b else e`), mkIf(v("c"), v("a"), mkIf(v("d"), v("b"), v("e"))))
  })

  it("multi-line branch body: application across newlines", () => {
    // The else body uses matchExpr, so it spans newlines but stops at the
    // enclosing boundary (here, EOF).
    const src = `if c
      then a
      else triage(
        arg1,
        arg2)`
    assert.deepEqual(parseExpr(src), mkIf(v("c"), v("a"), ap(ap(v("triage"), v("arg1")), v("arg2"))))
  })

  it("rejects the removed boolean-match surface (true/false and legacy TT/FF)", () => {
    assert.throws(() => parseExpr(`match c { true => a; false => b }`), /boolean/)
    assert.throws(() => parseExpr(`match c { TT => a; FF => b }`), /boolean/)
  })
})

// ─────────────────────────── coproduct match (the §2.6 cut) ───────────────

describe("coproduct match", () => {
  // Non-Bool arms parse to a `match` node (the cut desugar is compile.ts's);
  // check the scrutinee and the arms' tags/binders survive verbatim.
  const isMatchOf = (e: Expr, cond: Expr, arms: { pat: string; binders: string[] }[]) => {
    assert.equal(e.tag, "match")
    assert.deepEqual((e as any).cond, cond)
    assert.deepEqual((e as any).arms.map((a: any) => ({ pat: a.pat, binders: a.binders })), arms)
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
    assert.deepEqual(parseExpr(`{x} => { if x { a } else { b } }`), lam([x], mkIf(v("x"), v("a"), v("b"))))
    assert.deepEqual(parseExpr(`{x} => { if x then a else b }`), lam([x], mkIf(v("x"), v("a"), v("b"))))
    // Multi-line, as written in library code (the reported failure).
    const src = `{st} => {
      if (is_leaf(st)) { done }
      else { skip(t) }
    }`
    assert.deepEqual(parseExpr(src), lam([{ name: "st", type: null }], mkIf(ap(v("is_leaf"), v("st")), v("done"), ap(v("skip"), leaf))))
    // The same shape at item level.
    assert.equal(parseItems(`f := {x} => { if (is_leaf(x)) { t } else { t(t) } }`).length, 1)
  })

  it("lambda body starting with `match` is a block", () => {
    const e = parseExpr(`{x} => { match x { A y => y; B => t } }`)
    assert.equal(e.tag, "binder")
    assert.equal((e as any).body.tag, "match")
    assert.deepEqual((e as any).body.cond, v("x"))
  })

  it("lambda body starting with `use` is a block", () => {
    assert.deepEqual(parseExpr(`{x} => { use "p" }`), lam([x], use("p")))
  })

  it("match-arm body starting with `if` is a block", () => {
    const e = parseExpr(`match m { A => { if (is_leaf(t)) { t } else { t(t) } }; B => t }`)
    assert.deepEqual((e as any).arms[0].body, mkIf(ap(v("is_leaf"), leaf), leaf, ap(leaf, leaf)))
  })

  it("regression: `{ x }` is still a record TYPE as a primary and a block as an if branch", () => {
    assert.deepEqual(parseExpr(`{ x }`), recType([x]))
    assert.deepEqual(parseExpr(`{y} => { x }`), lam([{ name: "y", type: null }], recType([x])))
    assert.deepEqual(parseExpr(`if c { x } else { y }`), mkIf(v("c"), v("x"), v("y")))
    // `let`-first and `:=`-first braces keep their block / record-value readings.
    assert.deepEqual(parseExpr(`{y} => { let z := y; z }`), lam([{ name: "y", type: null }], ap(lam([{ name: "z", type: null }], v("z")), v("y"))))
    assert.deepEqual(parseExpr(`{ x := t }`), recValue([{ name: "x", type: null, value: leaf }]))
  })
})

describe("first-class data declarations", () => {
  it("parses simple enums, recursive ADTs, multi-line variants, and parameterized ADTs", () => {
    const color = parseItems(`data Color := Red | Green | Blue`)
    assert.deepEqual(color.map(m => (m as any).name), ["Color", "Red", "Green", "Blue", "Color_elim"])

    const exprItems = parseItems(`data Expr :=
      | Lit(n : Nat)
      | Add(lhs : Expr, rhs : Expr)`)
    assert.deepEqual(exprItems.map(m => (m as any).name), ["Expr", "Lit", "Add", "Expr_elim"])

    const opt = parseItems(`data Option(A : Type) := None | Some(val : A)`)
    assert.deepEqual(opt.map(m => (m as any).name), ["Option", "None", "Some", "Option_elim"])

    const tree = parseItems(`data BinTree(A : Type) := Tip | Branch(BinTree(A), A, BinTree(A))`)
    assert.deepEqual(tree.map(m => (m as any).name), ["BinTree", "Tip", "Branch", "BinTree_elim"])
  })

  it("rejects duplicate constructor names and keeps `data` usable as an ordinary identifier", () => {
    assert.throws(() => parseItems(`data Dup := A | A`), /duplicate constructor 'A'/)
    const plain = parseItems(`data := 42`)
    assert.equal(plain.length, 1)
    assert.equal((plain[0] as any).name, "data")
  })
})

describe("export bundles, native enum, impl, match patterns, and method type propagation", () => {
  it("parses export items and keeps `export` and `enum` usable as plain identifiers", () => {
    const items = parseItems(`export enum_variants("Color", [variant("Red", []), variant("Rgb", ["Nat", "Nat", "Nat"])])`)
    assert.equal(items.length, 1)
    assert.equal(items[0].tag, "export")

    const plainExport = parseItems(`export := 1`)
    assert.equal((plainExport[0] as any).name, "export")
    const plainEnum = parseItems(`enum := 2`)
    assert.equal((plainEnum[0] as any).name, "enum")
    const plainRaw = parseItems(`raw := 3`)
    assert.equal((plainRaw[0] as any).name, "raw")
    assert.equal((plainRaw[0] as any).isRaw, undefined)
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
    assert.deepEqual(items.map(m => ({ name: (m as any).name, isRaw: Boolean((m as any).isRaw) })), [
      { name: "a", isRaw: false },
      { name: "b", isRaw: true },
      { name: "c", isRaw: true },
      { name: "Box.get", isRaw: true },
      { name: "Bag.put", isRaw: true },
      { name: "Bag.extra", isRaw: false },
    ])

    // Single-record `open given K : T := d` desugars to `[given K : T := d, open K]`
    const og = parseItems(`open given K : K.Any := use raw "typeset.disp" {}`)
    assert.equal(og.length, 2)
    assert.equal(og[0].tag, "field")
    assert.equal((og[0] as any).name, "K")
    assert.equal((og[0] as any).head?.name, "given")
    assert.equal(og[1].tag, "open")
    assert.equal((og[1] as any).expr?.name, "K")
  })

  it("parses impl Type { ... } blocks (prefixing methods, keeping lets private, and keeping `impl` usable as an identifier)", () => {
    const items = parseItems(`impl Box {
      let helper := {x} => x
      get : Box -> Nat := {b} => helper(b)
      rec count :: {b : Box} -> Nat :=> count(b)
    }`)
    assert.deepEqual(items.map(m => (m as any).name), ["helper", "Box.get", "Box.count"])
    assert.equal((items[0] as any).recordField, undefined)
    assert.deepEqual((items[1] as any).recordField, { type: "Box", field: "get", fieldType: null })
    assert.deepEqual((items[2] as any).recordField, { type: "Box", field: "count", fieldType: null })
    const plain = parseItems(`impl := 2`)
    assert.equal((plain[0] as any).name, "impl")
  })

  it("parses paren and qualified patterns in match and unifies if let onto a 2-arm match", () => {
    const m = parseExpr(`match fr { Frame.To(a) => a; Frame.S(b, x) => b; _ => t }`)
    assert.equal(m.tag, "match")
    assert.deepEqual((m as any).arms.map((a: any) => ({ pat: a.pat, enumType: a.enumType, binders: a.binders })), [
      { pat: "To", enumType: "Frame", binders: ["a"] },
      { pat: "S", enumType: "Frame", binders: ["b", "x"] },
      { pat: "_", enumType: undefined, binders: [] },
    ])

    const il = parseExpr(`if let Frame.S(b, x) = fr { b } else { t }`)
    assert.equal(il.tag, "match")
    assert.deepEqual((il as any).arms.map((a: any) => ({ pat: a.pat, enumType: a.enumType, binders: a.binders })), [
      { pat: "S", enumType: "Frame", binders: ["b", "x"] },
      { pat: "_", enumType: undefined, binders: [] },
    ])
  })

  it("parses fixed-length list patterns, multiline dot chains, multiline decorators, contextual open, braced calls, and multiline by-proofs", () => {
    const m = parseExpr(`match xs { [] => 0; [h] => h; [a, b, c] => a; [h, ...tl] => h }`)
    assert.equal(m.tag, "match")
    assert.deepEqual((m as any).arms.map((a: any) => ({ kind: a.kind, binders: a.binders })), [
      { kind: "listNil", binders: [] },
      { kind: "listExact", binders: ["h"] },
      { kind: "listExact", binders: ["a", "b", "c"] },
      { kind: "listCons", binders: ["h", "tl"] },
    ])

    const chain = parseExpr(`a.foo(1)\n\t.bar(2)`)
    assert.equal(chain.tag, "app")

    const bracedCall = parseExpr(`{ Sigma(Obj, {b} => b) }`)
    assert.equal(bracedCall.tag, "app")

    const items = parseItems(`
raw let f := {dst, open, ps} => if (ps) { not(open) } else { dst }
guard(g)
ap : Nat -> Nat := {x} => x
sum_spec : Nat -> Nat := f
\tby proof_fn(1)
`)
    assert.deepEqual(items.map((it: any) => it.name), ["f", "ap", "sum_spec"])
    assert.ok((items[1] as any).head)
    assert.ok((items[2] as any).proof)
  })

  it("parses multiline call arguments containing infix equality", () => {
    const e = parseExpr(`Pair(\n\ta = b,\n\tc = d\n)`)
    assert.equal(e.tag, "app")
  })

})
